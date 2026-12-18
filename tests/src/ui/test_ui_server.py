"""Tests for the UI server's handshake and the layout it sends."""

import asyncio
import base64
import json
import os
import struct

import pytest

from context.context_registry import ContextRegistry
from ui.ui_server import UIServer
from ui.websocket import OPCODE_CLOSE, OPCODE_TEXT, accept_key

from tests.src.ui.test_websocket import client_frame


TOKEN = "secret-token"


class _Client:
    """A minimal WebSocket client talking to the server over a real connection."""

    def __init__(self, reader: asyncio.StreamReader, writer: asyncio.StreamWriter) -> None:
        self.reader = reader
        self.writer = writer

    async def receive(self) -> dict:
        """Return the next message from the server, decoded from JSON."""
        first, second = await self.reader.readexactly(2)
        assert first & 0x0F == OPCODE_TEXT
        length = second & 0x7F
        if length == 126:
            (length,) = struct.unpack("!H", await self.reader.readexactly(2))

        elif length == 127:
            (length,) = struct.unpack("!Q", await self.reader.readexactly(8))

        return json.loads(await self.reader.readexactly(length))

    async def send(self, text: str) -> None:
        """Send a text message to the server."""
        self.writer.write(client_frame(OPCODE_TEXT, text.encode()))
        await self.writer.drain()

    async def close(self) -> None:
        """Close the connection from the client's side."""
        self.writer.write(client_frame(OPCODE_CLOSE, struct.pack("!H", 1000)))
        await self.writer.drain()
        self.writer.close()


def _request(port: int, **overrides: str | None) -> bytes:
    """Return a valid handshake request, with any header or request line part overridden or removed."""
    parts = {
        "target": f"/ws?token={TOKEN}",
        "host": f"127.0.0.1:{port}",
        "upgrade": "websocket",
        "connection": "keep-alive, Upgrade",
        "version": "13",
        "key": base64.b64encode(os.urandom(16)).decode(),
    }
    parts.update(overrides)
    lines = [f"GET {parts['target']} HTTP/1.1"]
    for header, name in (
        ("host", "Host"),
        ("upgrade", "Upgrade"),
        ("connection", "Connection"),
        ("version", "Sec-WebSocket-Version"),
        ("key", "Sec-WebSocket-Key"),
    ):
        if parts[header] is not None:
            lines.append(f"{name}: {parts[header]}")

    return ("\r\n".join(lines) + "\r\n\r\n").encode()


async def _handshake(port: int, request: bytes) -> tuple[str, dict[str, str], asyncio.StreamReader, asyncio.StreamWriter]:
    """Send a handshake request and return the status line, headers, and the open connection."""
    reader, writer = await asyncio.open_connection("127.0.0.1", port)
    writer.write(request)
    await writer.drain()
    response = (await reader.readuntil(b"\r\n\r\n")).decode().split("\r\n")
    headers = {}
    for line in response[1:]:
        if line:
            name, _, value = line.partition(":")
            headers[name.strip().lower()] = value.strip()

    return response[0], headers, reader, writer


async def _connect(port: int) -> _Client:
    """Open an accepted connection to the server."""
    status, _, reader, writer = await _handshake(port, _request(port))
    assert status == "HTTP/1.1 101 Switching Protocols"
    return _Client(reader, writer)


def _run(test, registry: ContextRegistry | None = None):
    """Start a server for registry, run test(server, port), and stop the server afterwards."""
    async def run():
        server = UIServer(registry if registry is not None else ContextRegistry(), TOKEN)
        port = await server.start()
        try:
            return await asyncio.wait_for(test(server, port), 5)

        finally:
            await server.close()

    return asyncio.run(run())


class TestHandshake:
    """Which connections the server accepts."""

    def test_accepts_a_valid_request(self):
        """A request with the token is upgraded, with the accept value for its key."""
        async def test(_server, port):
            key = base64.b64encode(os.urandom(16)).decode()
            status, headers, _, writer = await _handshake(port, _request(port, key=key))
            writer.close()
            return status, headers

        status, headers = _run(test)
        assert status == "HTTP/1.1 101 Switching Protocols"
        assert headers["upgrade"] == "websocket"
        assert headers["sec-websocket-accept"] != ""

    def test_the_accept_value_answers_the_key(self):
        """The accept header answers the request's key."""
        key = base64.b64encode(os.urandom(16)).decode()

        async def test(_server, port):
            _, headers, _, writer = await _handshake(port, _request(port, key=key))
            writer.close()
            return headers

        assert _run(test)["sec-websocket-accept"] == accept_key(key)

    def test_accepts_localhost_as_the_host(self):
        """A request addressed to localhost is accepted."""
        async def test(_server, port):
            status, _, _, writer = await _handshake(port, _request(port, host=f"localhost:{port}"))
            writer.close()
            return status

        assert _run(test) == "HTTP/1.1 101 Switching Protocols"

    @pytest.mark.parametrize("overrides, status", [
        ({"target": "/ws"}, "401 Unauthorized"),
        ({"target": "/ws?token=wrong"}, "401 Unauthorized"),
        ({"target": f"/ws?token={TOKEN}&token={TOKEN}"}, "401 Unauthorized"),
        ({"target": f"/other?token={TOKEN}"}, "404 Not Found"),
        ({"host": "evil.example:80"}, "403 Forbidden"),
        ({"host": None}, "403 Forbidden"),
        ({"upgrade": None}, "400 Bad Request"),
        ({"connection": "keep-alive"}, "400 Bad Request"),
        ({"version": "8"}, "426 Upgrade Required"),
        ({"key": "not base64!"}, "400 Bad Request"),
        ({"key": base64.b64encode(b"short").decode()}, "400 Bad Request"),
    ], ids=[
        "no-token", "wrong-token", "two-tokens", "wrong-path", "foreign-host", "no-host",
        "no-upgrade", "no-connection-upgrade", "old-version", "bad-key", "short-key",
    ])
    def test_refuses_an_invalid_request(self, overrides, status):
        """A request that may not open a connection is refused with the matching HTTP error."""
        async def test(_server, port):
            line, _, _, writer = await _handshake(port, _request(port, **overrides))
            writer.close()
            return line

        assert _run(test) == f"HTTP/1.1 {status}"

    def test_refuses_a_request_that_is_not_get(self):
        """Only a GET request can open a connection."""
        async def test(_server, port):
            request = _request(port).replace(b"GET ", b"POST ", 1)
            line, _, _, writer = await _handshake(port, request)
            writer.close()
            return line

        assert _run(test) == "HTTP/1.1 400 Bad Request"

    def test_refuses_a_second_client(self):
        """While one client is connected, another is refused."""
        async def test(_server, port):
            first = await _connect(port)
            await first.receive()
            line, _, _, writer = await _handshake(port, _request(port))
            writer.close()
            await first.close()
            return line

        assert _run(test) == "HTTP/1.1 409 Conflict"

    def test_accepts_a_new_client_once_the_first_has_gone(self):
        """A client can connect after the previous one has disconnected."""
        async def test(_server, port):
            first = await _connect(port)
            await first.receive()
            await first.close()
            await asyncio.sleep(0.05)
            second = await _connect(port)
            message = await second.receive()
            await second.close()
            return message

        assert _run(test)["type"] == "layout"


class TestLayout:
    """The layout the client is sent."""

    def test_a_client_is_sent_the_layout_when_it_connects(self):
        """On connecting, the client receives the open contexts and their arrangement."""
        registry = ContextRegistry()
        first = registry.open("editor", path="/m/a.py", title="a.py")
        second = registry.open("terminal", title="Terminal")

        async def test(_server, port):
            client = await _connect(port)
            message = await client.receive()
            await client.close()
            return message

        message = _run(test, registry)
        assert message["type"] == "layout"
        assert [context["context_id"] for context in message["contexts"]] == [first, second]
        assert message["contexts"][0] == {
            "context_id": first,
            "context_type": "editor",
            "path": "/m/a.py",
            "title": "a.py",
            "is_modified": False,
            "is_ephemeral": False,
            "read_only": False,
            "column": 0,
            "position": 0,
        }
        assert message["focused_id"] == registry.current_context_id()
        assert message["num_columns"] == registry.num_columns()

    def test_a_change_sends_the_new_layout(self):
        """Opening a context while a client is connected sends it the new layout."""
        registry = ContextRegistry()

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            context_id = registry.open("editor", path="/m/b.py", title="b.py")
            message = await client.receive()
            await client.close()
            return context_id, message

        context_id, message = _run(test, registry)
        assert [context["context_id"] for context in message["contexts"]] == [context_id]

    def test_a_burst_of_changes_sends_one_layout(self):
        """Several changes made together are sent as a single layout."""
        registry = ContextRegistry()

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            for name in ("a", "b", "c"):
                registry.open("editor", path=f"/m/{name}.py", title=name)

            message = await client.receive()
            await client.send(json.dumps({"type": "ping"}))
            following = await client.receive()
            await client.close()
            return message, following

        message, following = _run(test, registry)
        assert len(message["contexts"]) == 3
        assert following["type"] == "error"

    def test_a_disconnected_client_stops_receiving_changes(self):
        """Once the client has gone, changes to the layout are no longer sent anywhere."""
        registry = ContextRegistry()

        async def test(server, port):
            client = await _connect(port)
            await client.receive()
            await client.close()
            await asyncio.sleep(0.05)
            registry.open("editor", path="/m/c.py", title="c.py")
            await asyncio.sleep(0)
            return server._outgoing.qsize()  # pylint: disable=protected-access

        assert _run(test, registry) == 0


class TestMessages:
    """Messages from the client."""

    @pytest.mark.parametrize("text, reported", [
        ('{"type": "unknown"}', "'unknown'"),
        ("not json", "None"),
        ("[1, 2]", "None"),
    ])
    def test_an_unknown_message_is_answered_with_an_error(self, text, reported):
        """A message the server does not understand is answered with an error naming its type."""
        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(text)
            message = await client.receive()
            await client.close()
            return message

        assert _run(test) == {"type": "error", "message": f"Unknown message type: {reported}"}
