import asyncio
import base64
import hashlib
import struct


WEBSOCKET_GUID = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"
MAX_MESSAGE_SIZE = 16 * 1024 * 1024

OPCODE_CONTINUATION = 0x0
OPCODE_TEXT = 0x1
OPCODE_BINARY = 0x2
OPCODE_CLOSE = 0x8
OPCODE_PING = 0x9
OPCODE_PONG = 0xA

CLOSE_NORMAL = 1000
CLOSE_PROTOCOL_ERROR = 1002
CLOSE_UNSUPPORTED_DATA = 1003
CLOSE_INVALID_DATA = 1007
CLOSE_MESSAGE_TOO_BIG = 1009


class WebSocketClosed(Exception):
    """The connection has closed, cleanly or not, and no more messages will arrive."""


class WebSocketProtocolError(Exception):
    """The peer broke the WebSocket protocol, so the connection has to be closed."""

    def __init__(self, message: str, close_code: int) -> None:
        """
        Record why the connection is being closed.

        Args:
            message: What the peer did wrong.
            close_code: The close status code to send the peer.
        """
        super().__init__(message)
        self.close_code = close_code


def accept_key(key: str) -> str:
    """
    Return the Sec-WebSocket-Accept value that answers a client's Sec-WebSocket-Key.

    Args:
        key: The client's Sec-WebSocket-Key header value.

    Returns:
        The value the server's handshake response must carry.
    """
    digest = hashlib.sha1((key + WEBSOCKET_GUID).encode("ascii")).digest()
    return base64.b64encode(digest).decode("ascii")


def encode_frame(opcode: int, payload: bytes) -> bytes:
    """
    Encode one unfragmented, unmasked frame, as a server sends it.

    Args:
        opcode: The frame's opcode.
        payload: The frame's payload.

    Returns:
        The frame's bytes.
    """
    header = bytes([0x80 | opcode])
    length = len(payload)
    if length < 126:
        header += bytes([length])

    elif length < 0x10000:
        header += bytes([126]) + struct.pack("!H", length)

    else:
        header += bytes([127]) + struct.pack("!Q", length)

    return header + payload


class WebSocket:
    """
    The server's end of a WebSocket connection whose handshake has completed (RFC 6455).

    Only text messages are exchanged.  Pings are answered as they arrive, and a
    message may arrive fragmented, but is only returned once it is complete.
    """

    def __init__(self, reader: asyncio.StreamReader, writer: asyncio.StreamWriter) -> None:
        """
        Take over a connection whose handshake response has been sent.

        Args:
            reader: The connection's reader.
            writer: The connection's writer.
        """
        self._reader = reader
        self._writer = writer
        self._closed = False

    async def receive(self) -> str:
        """
        Return the next text message from the peer.

        Returns:
            The message.

        Raises:
            WebSocketClosed: The connection closed, or the peer broke the protocol
                and the connection has been closed because of it.
        """
        try:
            return await self._receive()

        except WebSocketProtocolError as e:
            await self.close(e.close_code)
            raise WebSocketClosed(str(e)) from e

        except (asyncio.IncompleteReadError, ConnectionError) as e:
            self._closed = True
            raise WebSocketClosed("Connection lost") from e

    async def _receive(self) -> str:
        """Read frames until a complete text message has arrived."""
        fragments: list[bytes] = []
        size = 0
        while True:
            fin, opcode, payload = await self._read_frame()
            if opcode == OPCODE_PING:
                await self._send_frame(OPCODE_PONG, payload)
                continue

            if opcode == OPCODE_PONG:
                continue

            if opcode == OPCODE_CLOSE:
                await self.close(CLOSE_NORMAL)
                raise WebSocketClosed("Closed by the peer")

            if opcode == OPCODE_BINARY:
                raise WebSocketProtocolError("Binary messages are not supported", CLOSE_UNSUPPORTED_DATA)

            if opcode == OPCODE_TEXT and fragments:
                raise WebSocketProtocolError("A new message started before the last one ended", CLOSE_PROTOCOL_ERROR)

            if opcode == OPCODE_CONTINUATION and not fragments:
                raise WebSocketProtocolError("A continuation frame has no message to continue", CLOSE_PROTOCOL_ERROR)

            if opcode not in (OPCODE_TEXT, OPCODE_CONTINUATION):
                raise WebSocketProtocolError(f"Unknown opcode {opcode:#x}", CLOSE_PROTOCOL_ERROR)

            size += len(payload)
            if size > MAX_MESSAGE_SIZE:
                raise WebSocketProtocolError("Message too big", CLOSE_MESSAGE_TOO_BIG)

            fragments.append(payload)
            if fin:
                try:
                    return b"".join(fragments).decode("utf-8")

                except UnicodeDecodeError as e:
                    raise WebSocketProtocolError("Text message is not UTF-8", CLOSE_INVALID_DATA) from e

    async def _read_frame(self) -> tuple[bool, int, bytes]:
        """
        Read one frame from the peer and unmask its payload.

        Returns:
            Whether the frame ends its message, its opcode, and its payload.
        """
        first, second = await self._reader.readexactly(2)
        if first & 0x70:
            raise WebSocketProtocolError("Reserved bits are set", CLOSE_PROTOCOL_ERROR)

        fin = bool(first & 0x80)
        opcode = first & 0x0F

        # A client must mask every frame it sends.
        if not second & 0x80:
            raise WebSocketProtocolError("Client frame is not masked", CLOSE_PROTOCOL_ERROR)

        length = second & 0x7F
        if length == 126:
            (length,) = struct.unpack("!H", await self._reader.readexactly(2))

        elif length == 127:
            (length,) = struct.unpack("!Q", await self._reader.readexactly(8))

        if opcode & 0x8 and (length > 125 or not fin):
            raise WebSocketProtocolError("Control frame is too long or fragmented", CLOSE_PROTOCOL_ERROR)

        if length > MAX_MESSAGE_SIZE:
            raise WebSocketProtocolError("Message too big", CLOSE_MESSAGE_TOO_BIG)

        mask = await self._reader.readexactly(4)
        masked = await self._reader.readexactly(length)
        repeated_mask = (mask * (length // 4 + 1))[:length]
        payload = (int.from_bytes(masked, "big") ^ int.from_bytes(repeated_mask, "big")).to_bytes(length, "big")
        return fin, opcode, payload

    async def send(self, text: str) -> None:
        """
        Send a text message to the peer.

        Args:
            text: The message.

        Raises:
            WebSocketClosed: The connection has closed.
        """
        if self._closed:
            raise WebSocketClosed("Connection is closed")

        try:
            await self._send_frame(OPCODE_TEXT, text.encode("utf-8"))

        except ConnectionError as e:
            self._closed = True
            raise WebSocketClosed("Connection lost") from e

    async def _send_frame(self, opcode: int, payload: bytes) -> None:
        """Write one frame and wait until the transport can take more."""
        self._writer.write(encode_frame(opcode, payload))
        await self._writer.drain()

    async def close(self, code: int = CLOSE_NORMAL) -> None:
        """
        Close the connection, telling the peer why if it is still there.

        Args:
            code: The close status code to send.
        """
        if self._closed:
            return

        self._closed = True
        try:
            await self._send_frame(OPCODE_CLOSE, struct.pack("!H", code))

        except ConnectionError:
            pass

        self._writer.close()
