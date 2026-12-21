"""Tests for the server end of a WebSocket connection."""

import asyncio
import os
import struct

import pytest

from ui.websocket import (
    CLOSE_INVALID_DATA, CLOSE_MESSAGE_TOO_BIG, CLOSE_NORMAL, CLOSE_PROTOCOL_ERROR, CLOSE_UNSUPPORTED_DATA,
    MAX_MESSAGE_SIZE, OPCODE_BINARY, OPCODE_CLOSE, OPCODE_CONTINUATION, OPCODE_PING, OPCODE_PONG, OPCODE_TEXT,
    WebSocket, WebSocketClosed, accept_key, encode_frame
)


def client_frame(opcode: int, payload: bytes, fin: bool = True, masked: bool = True) -> bytes:
    """Encode a frame the way a client sends it, masked unless told otherwise."""
    first = (0x80 if fin else 0) | opcode
    length = len(payload)
    if length < 126:
        header = bytes([first, (0x80 if masked else 0) | length])

    elif length < 0x10000:
        header = bytes([first, (0x80 if masked else 0) | 126]) + struct.pack("!H", length)

    else:
        header = bytes([first, (0x80 if masked else 0) | 127]) + struct.pack("!Q", length)

    if not masked:
        return header + payload

    mask = os.urandom(4)
    return header + mask + bytes(byte ^ mask[index % 4] for index, byte in enumerate(payload))


def decode_server_frame(data: bytes) -> tuple[int, bytes, bytes]:
    """Decode one unmasked frame from the start of data, returning its opcode, payload and the rest."""
    opcode = data[0] & 0x0F
    length = data[1] & 0x7F
    offset = 2
    if length == 126:
        (length,) = struct.unpack("!H", data[2:4])
        offset = 4

    elif length == 127:
        (length,) = struct.unpack("!Q", data[2:10])
        offset = 10

    return opcode, data[offset:offset + length], data[offset + length:]


class _FakeWriter:
    """Collects what the WebSocket writes."""

    def __init__(self) -> None:
        self.data = b""
        self.closed = False

    def write(self, data: bytes) -> None:
        self.data += data

    async def drain(self) -> None:
        pass

    def close(self) -> None:
        self.closed = True


def _socket(incoming: bytes, eof: bool = True) -> tuple[WebSocket, _FakeWriter]:
    """Return a WebSocket that will read incoming, and the writer it writes to.  Call with a loop running."""
    reader = asyncio.StreamReader()
    reader.feed_data(incoming)
    if eof:
        reader.feed_eof()

    writer = _FakeWriter()
    return WebSocket(reader, writer), writer  # type: ignore[arg-type]


def _receive(incoming: bytes) -> tuple[str | WebSocketClosed, _FakeWriter]:
    """Receive one message from incoming, returning it, or the closure that ended it, and what was written."""
    async def receive() -> tuple[str | WebSocketClosed, _FakeWriter]:
        socket, writer = _socket(incoming)
        try:
            return await socket.receive(), writer

        except WebSocketClosed as e:
            return e, writer

    return asyncio.run(receive())


def _close_code(data: bytes) -> int:
    """Return the status code of the close frame data holds."""
    opcode, payload, _ = decode_server_frame(data)
    assert opcode == OPCODE_CLOSE
    (code,) = struct.unpack("!H", payload)
    return code


class TestAcceptKey:
    """The handshake's accept value."""

    def test_answers_the_rfc_example_key(self):
        """The accept value for the RFC 6455 example key is the RFC's answer."""
        assert accept_key("dGhlIHNhbXBsZSBub25jZQ==") == "s3pPLMBiTxaQ9kYGzzhZRbK+xOo="


class TestEncodeFrame:
    """Frames the server sends."""

    @pytest.mark.parametrize("length", [0, 125, 126, 0xFFFF, 0x10000])
    def test_a_frame_carries_its_payload_unmasked(self, length):
        """A payload of any length decodes back to itself, as a final text frame with no mask."""
        payload = b"x" * length
        frame = encode_frame(OPCODE_TEXT, payload)
        assert frame[0] == 0x80 | OPCODE_TEXT
        assert not frame[1] & 0x80
        opcode, decoded, rest = decode_server_frame(frame)
        assert (opcode, decoded, rest) == (OPCODE_TEXT, payload, b"")


class TestReceive:
    """Reading messages from a client."""

    def test_returns_a_text_message(self):
        """A masked text frame is returned as its text."""
        assert _receive(client_frame(OPCODE_TEXT, "héllo".encode()))[0] == "héllo"

    def test_returns_a_long_message(self):
        """A message too long for the short length forms is read in full."""
        text = "y" * 70000
        assert _receive(client_frame(OPCODE_TEXT, text.encode()))[0] == text

    def test_joins_a_fragmented_message(self):
        """A message sent in fragments is returned once, whole."""
        incoming = client_frame(OPCODE_TEXT, b"ab", fin=False) + client_frame(OPCODE_CONTINUATION, b"cd")
        assert _receive(incoming)[0] == "abcd"

    def test_answers_a_ping_and_keeps_reading(self):
        """A ping between fragments is answered with a pong carrying its payload, and the message still arrives."""
        incoming = (
            client_frame(OPCODE_TEXT, b"ab", fin=False)
            + client_frame(OPCODE_PING, b"beat")
            + client_frame(OPCODE_CONTINUATION, b"cd")
        )
        message, writer = _receive(incoming)
        assert message == "abcd"
        assert decode_server_frame(writer.data)[:2] == (OPCODE_PONG, b"beat")

    def test_ignores_a_pong(self):
        """An unsolicited pong is skipped."""
        assert _receive(client_frame(OPCODE_PONG, b"") + client_frame(OPCODE_TEXT, b"next"))[0] == "next"

    def test_a_close_frame_is_answered_and_ends_the_connection(self):
        """A close from the client is answered with a normal close, and no message is returned."""
        message, writer = _receive(client_frame(OPCODE_CLOSE, struct.pack("!H", CLOSE_NORMAL)))
        assert isinstance(message, WebSocketClosed)
        assert _close_code(writer.data) == CLOSE_NORMAL
        assert writer.closed

    def test_a_lost_connection_ends_the_connection(self):
        """A connection that ends mid-frame is reported as closed."""
        message, _ = _receive(client_frame(OPCODE_TEXT, b"hello")[:4])
        assert isinstance(message, WebSocketClosed)

    @pytest.mark.parametrize("incoming, code", [
        (client_frame(OPCODE_TEXT, b"hi", masked=False), CLOSE_PROTOCOL_ERROR),
        (client_frame(OPCODE_BINARY, b"\x00"), CLOSE_UNSUPPORTED_DATA),
        (client_frame(OPCODE_TEXT, b"\xff\xfe"), CLOSE_INVALID_DATA),
        (client_frame(OPCODE_CONTINUATION, b"orphan"), CLOSE_PROTOCOL_ERROR),
        (client_frame(OPCODE_TEXT, b"a", fin=False) + client_frame(OPCODE_TEXT, b"b"), CLOSE_PROTOCOL_ERROR),
        (client_frame(OPCODE_PING, b"p", fin=False), CLOSE_PROTOCOL_ERROR),
        (client_frame(OPCODE_PING, b"p" * 126), CLOSE_PROTOCOL_ERROR),
        (client_frame(0x3, b""), CLOSE_PROTOCOL_ERROR),
        (bytes([0x80 | 0x40 | OPCODE_TEXT, 0x80]) + b"\x00\x00\x00\x00", CLOSE_PROTOCOL_ERROR),
        (bytes([0x80 | OPCODE_TEXT, 0x80 | 127]) + struct.pack("!Q", MAX_MESSAGE_SIZE + 1), CLOSE_MESSAGE_TOO_BIG),
    ], ids=[
        "unmasked", "binary", "not-utf8", "orphan-continuation", "interleaved-message",
        "fragmented-control", "long-control", "unknown-opcode", "reserved-bits", "too-big",
    ])
    def test_a_protocol_violation_closes_the_connection_with_its_code(self, incoming, code):
        """A frame that breaks the protocol closes the connection, telling the client why."""
        message, writer = _receive(incoming)
        assert isinstance(message, WebSocketClosed)
        assert _close_code(writer.data) == code
        assert writer.closed


class TestSendAndClose:
    """Sending messages and closing."""

    def test_sends_a_text_frame(self):
        """A message is sent as one unmasked text frame."""
        async def send() -> _FakeWriter:
            socket, writer = _socket(b"", eof=False)
            await socket.send("hello")
            return writer

        assert decode_server_frame(asyncio.run(send()).data) == (OPCODE_TEXT, b"hello", b"")

    def test_close_sends_one_close_frame(self):
        """Closing twice sends a single close frame."""
        async def close_twice() -> _FakeWriter:
            socket, writer = _socket(b"", eof=False)
            await socket.close()
            await socket.close()
            return writer

        opcode, _, rest = decode_server_frame(asyncio.run(close_twice()).data)
        assert opcode == OPCODE_CLOSE
        assert rest == b""

    def test_sending_after_close_fails(self):
        """A closed connection refuses to send."""
        async def send_after_close() -> None:
            socket, _ = _socket(b"", eof=False)
            await socket.close()
            await socket.send("late")

        with pytest.raises(WebSocketClosed):
            asyncio.run(send_after_close())
