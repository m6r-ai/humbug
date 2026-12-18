import asyncio
import base64
import binascii
import hmac
import json
import logging
from typing import Any
from urllib.parse import parse_qs, urlsplit

from context.context_registry import ContextEvent, ContextRegistry

from ui.websocket import WebSocket, WebSocketClosed, accept_key


LOOPBACK_HOST = "127.0.0.1"
WEBSOCKET_PATH = "/ws"
MAX_REQUEST_SIZE = 8192
REQUEST_TIMEOUT = 10.0
ALLOWED_HOSTS = frozenset({"127.0.0.1", "localhost"})


class HandshakeRejected(Exception):
    """A connection's opening request is refused with an HTTP error response."""

    def __init__(self, status: int, reason: str) -> None:
        """
        Record the response the request is refused with.

        Args:
            status: The HTTP status code.
            reason: The HTTP reason phrase.
        """
        super().__init__(f"{status} {reason}")
        self.status = status
        self.reason = reason


class UIServer:
    """
    Serves the open mindspace's contexts to one client at a time over a WebSocket.

    The server listens only on the loopback interface, and accepts a connection only
    when it presents the token the server was started with.  The client is sent the
    layout of the open contexts when it connects, and again whenever the layout
    changes.  See ADR-0027.
    """

    def __init__(self, registry: ContextRegistry, token: str) -> None:
        """
        Prepare a server for a mindspace's contexts.

        Args:
            registry: The open mindspace's context registry.
            token: The secret a client must present to connect.
        """
        self._registry = registry
        self._token = token
        self._server: asyncio.Server | None = None
        self._client: WebSocket | None = None
        self._outgoing: asyncio.Queue[str] = asyncio.Queue()
        self._layout_pending = False
        self._logger = logging.getLogger("UIServer")

    async def start(self, port: int = 0) -> int:
        """
        Start listening on the loopback interface.

        Args:
            port: The port to listen on, or 0 for any free port.

        Returns:
            The port the server is listening on.
        """
        self._server = await asyncio.start_server(self._handle_connection, LOOPBACK_HOST, port)
        return self._server.sockets[0].getsockname()[1]

    async def close(self) -> None:
        """Stop listening and close the client's connection, if there is one."""
        if self._client is not None:
            await self._client.close()

        if self._server is not None:
            self._server.close()
            await self._server.wait_closed()
            self._server = None

    async def _handle_connection(self, reader: asyncio.StreamReader, writer: asyncio.StreamWriter) -> None:
        """Answer one connection's handshake and, if it is accepted, serve it until it closes."""
        try:
            key = await asyncio.wait_for(self._read_handshake(reader), REQUEST_TIMEOUT)
            if self._client is not None:
                raise HandshakeRejected(409, "Conflict")

        except HandshakeRejected as e:
            writer.write(f"HTTP/1.1 {e.status} {e.reason}\r\nContent-Length: 0\r\nConnection: close\r\n\r\n".encode("ascii"))
            await self._close_writer(writer)
            return

        except (asyncio.TimeoutError, asyncio.IncompleteReadError, asyncio.LimitOverrunError, ConnectionError):
            await self._close_writer(writer)
            return

        writer.write(
            "HTTP/1.1 101 Switching Protocols\r\n"
            "Upgrade: websocket\r\n"
            "Connection: Upgrade\r\n"
            f"Sec-WebSocket-Accept: {accept_key(key)}\r\n\r\n".encode("ascii")
        )
        client = WebSocket(reader, writer)
        await self._serve(client)

    async def _read_handshake(self, reader: asyncio.StreamReader) -> str:
        """
        Read a connection's opening request and check it may open a WebSocket.

        The request line is never logged, because its query carries the token.

        Returns:
            The client's Sec-WebSocket-Key.

        Raises:
            HandshakeRejected: The request is refused.
        """
        data = await reader.readuntil(b"\r\n\r\n")
        if len(data) > MAX_REQUEST_SIZE:
            raise HandshakeRejected(431, "Request Header Fields Too Large")

        try:
            lines = data.decode("ascii").split("\r\n")

        except UnicodeDecodeError as e:
            raise HandshakeRejected(400, "Bad Request") from e

        parts = lines[0].split(" ")
        if len(parts) != 3 or parts[0] != "GET" or not parts[2].startswith("HTTP/1."):
            raise HandshakeRejected(400, "Bad Request")

        headers: dict[str, str] = {}
        for line in lines[1:]:
            if not line:
                continue

            name, separator, value = line.partition(":")
            if not separator:
                raise HandshakeRejected(400, "Bad Request")

            headers[name.strip().lower()] = value.strip()

        # A page served from anywhere can ask the browser to open a connection to the
        # loopback interface under a name it controls (DNS rebinding), so the Host the
        # request was addressed to has to be a loopback name.
        host = urlsplit(f"//{headers.get('host', '')}").hostname
        if host not in ALLOWED_HOSTS:
            raise HandshakeRejected(403, "Forbidden")

        target = urlsplit(parts[1])
        if target.path != WEBSOCKET_PATH:
            raise HandshakeRejected(404, "Not Found")

        tokens = parse_qs(target.query).get("token", [])
        if len(tokens) != 1 or not hmac.compare_digest(tokens[0].encode("utf-8"), self._token.encode("utf-8")):
            raise HandshakeRejected(401, "Unauthorized")

        if headers.get("upgrade", "").lower() != "websocket":
            raise HandshakeRejected(400, "Bad Request")

        if "upgrade" not in [token.strip().lower() for token in headers.get("connection", "").split(",")]:
            raise HandshakeRejected(400, "Bad Request")

        if headers.get("sec-websocket-version") != "13":
            raise HandshakeRejected(426, "Upgrade Required")

        key = headers.get("sec-websocket-key", "")
        try:
            if len(base64.b64decode(key, validate=True)) != 16:
                raise HandshakeRejected(400, "Bad Request")

        except binascii.Error as e:
            raise HandshakeRejected(400, "Bad Request") from e

        return key

    async def _serve(self, client: WebSocket) -> None:
        """Send the client the layout and its changes, and read its messages, until it disconnects."""
        self._client = client
        self._outgoing = asyncio.Queue()
        for event in ContextEvent:
            self._registry.register_callback(event, self._on_layout_changed)

        sender = asyncio.create_task(self._send_outgoing(client))
        self._queue_layout()
        try:
            while True:
                message = await client.receive()
                self._handle_message(message)

        except WebSocketClosed:
            pass

        finally:
            for event in ContextEvent:
                self._registry.unregister_callback(event, self._on_layout_changed)

            sender.cancel()
            self._client = None

    def _handle_message(self, message: str) -> None:
        """
        Act on a message from the client.

        No requests are defined yet, so every message is answered with an error.

        Args:
            message: The message text.
        """
        try:
            message_type = json.loads(message).get("type")

        except (json.JSONDecodeError, AttributeError):
            message_type = None

        self._queue({"type": "error", "message": f"Unknown message type: {message_type!r}"})

    async def _send_outgoing(self, client: WebSocket) -> None:
        """Send queued messages to the client in order."""
        try:
            while True:
                await client.send(await self._outgoing.get())

        except WebSocketClosed:
            pass

    def _on_layout_changed(self, *_args: Any) -> None:
        """Queue the layout for the client when any context event fires."""
        self._queue_layout()

    def _queue_layout(self) -> None:
        """
        Queue the layout to be sent once the current burst of events is over.

        Restoring a session or splitting a column fires one event per context, and
        sending the whole layout once afterwards is simpler for a client than
        applying each event.
        """
        if self._layout_pending:
            return

        self._layout_pending = True
        asyncio.get_running_loop().call_soon(self._send_layout)

    def _send_layout(self) -> None:
        """Queue the registry's current layout for the client."""
        self._layout_pending = False
        if self._client is None:
            return

        self._queue({"type": "layout", **self._layout()})

    def _queue(self, message: dict[str, Any]) -> None:
        """Queue a message for the client."""
        self._outgoing.put_nowait(json.dumps(message))

    def _layout(self) -> dict[str, Any]:
        """
        Return the open contexts and how they are arranged.

        Returns:
            The contexts in column and position order, the focused context, the
            number of columns, and the context visible in each column.
        """
        contexts = sorted(self._registry.list_all(), key=lambda info: (info.column, info.position))
        return {
            "contexts": [
                {
                    "context_id": info.context_id,
                    "context_type": info.context_type,
                    "path": info.path,
                    "title": info.title,
                    "is_modified": info.is_modified,
                    "is_ephemeral": info.is_ephemeral,
                    "read_only": info.read_only,
                    "column": info.column,
                    "position": info.position,
                }
                for info in contexts
            ],
            "focused_id": self._registry.current_context_id(),
            "num_columns": self._registry.num_columns(),
            "current_by_column": {
                str(column): context_id for column, context_id in self._registry.get_current_by_column().items()
            },
        }

    @staticmethod
    async def _close_writer(writer: asyncio.StreamWriter) -> None:
        """Close a connection, ignoring a peer that has already gone."""
        writer.close()
        try:
            await writer.wait_closed()

        except ConnectionError:
            pass
