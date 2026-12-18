"""Tests for the UI server's handshake and the layout it sends."""

import asyncio
import base64
import json
import os
import struct
from unittest.mock import MagicMock
from urllib.parse import quote

import pytest

from diff_context.diff_context import DiffContext, create_diff_context
from diff_context.diff_loader import DiffLoad
from diff_context.diff_row import DiffRow, DiffRowType
from mindspace.journal_entry import JournalActor
from mindspace.mindspace import Mindspace
from ai import AIConversationHistory, AIConversationSettings, AIMessage, AIMessageSource, AIReasoningCapability
from conversation_context.conversation_context import ConversationContext, create_conversation_context
from editor_context.editor_context import EditorContext, create_editor_context
from preview_context.preview_context import create_preview_context
from terminal.terminal_state import TerminalState
from user.user_settings import UserSettings
from terminal_context.terminal_context import TerminalContext
from ui import remote_diff_view as remote_diff_view_module
from ui.ui_file_watcher import UIFileWatcher
from ui.ui_server import UIServer
from ui.websocket import OPCODE_CLOSE, OPCODE_TEXT, accept_key

# pylint: disable=unused-import
import syntax.parser_imports
# pylint: enable=unused-import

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


def _mindspace() -> Mindspace:
    """Return a mindspace model whose registry the tests open contexts in."""
    return Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)


def _run(test, mindspace: Mindspace | None = None):
    """Start a server for mindspace, run test(server, port), and stop the server afterwards."""
    async def run():
        server = UIServer(mindspace if mindspace is not None else _mindspace(), TOKEN, UIFileWatcher(), UserSettings)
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
        mindspace = _mindspace()
        registry = mindspace.contexts()
        first = registry.open("editor", path="/m/a.py", title="a.py")
        second = registry.open("terminal", title="Terminal")

        async def test(_server, port):
            client = await _connect(port)
            message = await client.receive()
            await client.close()
            return message

        message = _run(test, mindspace)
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
        mindspace = _mindspace()
        registry = mindspace.contexts()

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            context_id = registry.open("editor", path="/m/b.py", title="b.py")
            message = await client.receive()
            await client.close()
            return context_id, message

        context_id, message = _run(test, mindspace)
        assert [context["context_id"] for context in message["contexts"]] == [context_id]

    def test_a_burst_of_changes_sends_one_layout(self):
        """Several changes made together are sent as a single layout."""
        mindspace = _mindspace()
        registry = mindspace.contexts()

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

        message, following = _run(test, mindspace)
        assert len(message["contexts"]) == 3
        assert following["type"] == "error"

    def test_a_disconnected_client_stops_receiving_changes(self):
        """Once the client has gone, changes to the layout are no longer sent anywhere."""
        mindspace = _mindspace()
        registry = mindspace.contexts()

        async def test(server, port):
            client = await _connect(port)
            await client.receive()
            await client.close()
            await asyncio.sleep(0.05)
            registry.open("editor", path="/m/c.py", title="c.py")
            await asyncio.sleep(0)
            return server._outgoing.qsize()  # pylint: disable=protected-access

        assert _run(test, mindspace) == 0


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


def _diff_mindspace(monkeypatch) -> Mindspace:
    """Return a mindspace whose diffs have models, each loading as one unchanged row."""
    monkeypatch.setattr(
        remote_diff_view_module,
        "load_diff",
        lambda path, sequence, mindspace, mode: DiffLoad(rows=[DiffRow(DiffRowType.CONTEXT, path, path, 1, 1)], message=None),
    )
    mindspace = _mindspace()
    mindspace.contexts().register_model_factory("diff", create_diff_context)
    return mindspace


async def _receive_type(client: _Client, message_type: str) -> dict:
    """Return the next message of the given type, skipping layouts."""
    while True:
        message = await client.receive()
        if message["type"] == message_type:
            return message


class TestShowingContexts:
    """The contexts the client says it is showing."""

    def test_a_shown_diff_is_sent_its_rows(self, monkeypatch):
        """Showing a diff sends the client its rows."""
        mindspace = _diff_mindspace(monkeypatch)
        context_id = mindspace.contexts().open("diff", path="/m/a.py", title="a.py")

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "show", "context_ids": [context_id]}))
            message = await _receive_type(client, "diff")
            await client.close()
            return message

        message = _run(test, mindspace)
        assert message["context_id"] == context_id
        assert message["rows"] == [["context", "/m/a.py", "/m/a.py", 1, 1]]

    def test_a_shown_diff_has_a_view_until_it_is_no_longer_shown(self, monkeypatch):
        """A diff's model can reach the window while it is shown, and not after."""
        mindspace = _diff_mindspace(monkeypatch)
        context_id = mindspace.contexts().open("diff", path="/m/a.py", title="a.py")
        model = mindspace.contexts().get_model(context_id, DiffContext)

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "show", "context_ids": [context_id]}))
            await _receive_type(client, "diff")
            while_shown = model.scroll_to_line(1)
            await client.send(json.dumps({"type": "show", "context_ids": []}))
            await client.send(json.dumps({"type": "ping"}))
            await _receive_type(client, "error")
            after = model.scroll_to_line(1)
            await client.close()
            return while_shown, after

        assert _run(test, mindspace) == (True, False)

    def test_showing_a_diff_again_does_not_resend_it(self, monkeypatch):
        """A diff that stays shown is not sent again when the client repeats itself."""
        mindspace = _diff_mindspace(monkeypatch)
        context_id = mindspace.contexts().open("diff", path="/m/a.py", title="a.py")

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            show = json.dumps({"type": "show", "context_ids": [context_id]})
            await client.send(show)
            await _receive_type(client, "diff")
            await client.send(show)
            await client.send(json.dumps({"type": "ping"}))
            message = await client.receive()
            await client.close()
            return message

        assert _run(test, mindspace)["type"] == "error"

    def test_a_closed_diff_loses_its_view(self, monkeypatch):
        """Closing a shown diff detaches its view."""
        mindspace = _diff_mindspace(monkeypatch)
        context_id = mindspace.contexts().open("diff", path="/m/a.py", title="a.py")
        model = mindspace.contexts().get_model(context_id, DiffContext)

        async def test(server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "show", "context_ids": [context_id]}))
            await _receive_type(client, "diff")
            mindspace.contexts().close(context_id)
            views = dict(server._views)  # pylint: disable=protected-access
            await client.close()
            return views

        assert _run(test, mindspace) == {}
        assert model.scroll_to_line(1) is False

    def test_a_disconnected_client_leaves_no_views(self, monkeypatch):
        """When the client goes, every view it had is detached."""
        mindspace = _diff_mindspace(monkeypatch)
        context_id = mindspace.contexts().open("diff", path="/m/a.py", title="a.py")
        model = mindspace.contexts().get_model(context_id, DiffContext)

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "show", "context_ids": [context_id]}))
            await _receive_type(client, "diff")
            await client.close()
            await asyncio.sleep(0.05)

        _run(test, mindspace)
        assert model.scroll_to_line(1) is False

    def test_contexts_without_a_view_are_ignored(self, monkeypatch):
        """Showing a context the window has no view for, or one that does not exist, sends nothing."""
        mindspace = _diff_mindspace(monkeypatch)
        editor_id = mindspace.contexts().open("editor", path="/m/a.py", title="a.py")

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "show", "context_ids": [editor_id, "missing"]}))
            await client.send(json.dumps({"type": "ping"}))
            message = await client.receive()
            await client.close()
            return message

        assert _run(test, mindspace)["type"] == "error"

    @pytest.mark.parametrize("message", [
        {"type": "show"},
        {"type": "show", "context_ids": "abc"},
        {"type": "show", "context_ids": [1]},
    ])
    def test_a_malformed_show_message_is_answered_with_an_error(self, message):
        """A show message without a list of context IDs is refused."""
        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps(message))
            reply = await client.receive()
            await client.close()
            return reply

        assert _run(test) == {"type": "error", "message": "A show message needs a list of context IDs"}


@pytest.fixture
def open_mindspace(tmp_path):
    """A real mindspace, open, with previews built by their factory."""
    model = _mindspace()
    path = os.path.realpath(str(tmp_path / "ms"))
    model.create_mindspace(path, [])
    model.open_mindspace(path)
    model.contexts().register_model_factory(
        "preview", lambda info, parameters: create_preview_context(info, parameters, model)
    )
    model.contexts().register_model_factory(
        "conversation",
        lambda info, parameters: create_conversation_context(info, parameters, None, lambda _c, _t, _e: None),
    )
    yield model

    model.close_mindspace()


def _write_file(mindspace: Mindspace, name: str, data: bytes) -> str:
    path = os.path.join(mindspace.mindspace_path(), name)
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "wb") as f:
        f.write(data)

    return path


async def _http_get(port: int, target: str) -> tuple[str, dict[str, str], bytes]:
    """Make one plain GET request, returning the status line, headers and body."""
    reader, writer = await asyncio.open_connection("127.0.0.1", port)
    writer.write(f"GET {target} HTTP/1.1\r\nHost: 127.0.0.1:{port}\r\n\r\n".encode())
    await writer.drain()
    response = await reader.read()
    writer.close()
    head, _, body = response.partition(b"\r\n\r\n")
    lines = head.decode().split("\r\n")
    headers = {}
    for line in lines[1:]:
        name, _, value = line.partition(":")
        headers[name.strip().lower()] = value.strip()

    return lines[0], headers, body


def _record_browser(monkeypatch) -> list[str]:
    """Record the URLs opened in the system's browser instead of opening them."""
    opened: list[str] = []
    monkeypatch.setattr("ui.ui_server.webbrowser.open", opened.append)
    return opened


def _link_error(mindspace: Mindspace, context_id: str, url: str) -> str:
    """Follow a link in a context from the window, and return the error the window is sent."""
    async def test(_server, port):
        client = await _connect(port)
        await client.receive()
        await client.send(json.dumps({"type": "open_link", "context_id": context_id, "url": url}))
        message = await _receive_type(client, "error")
        await client.close()
        return message

    return str(_run(test, mindspace)["message"])


def _follow(mindspace: Mindspace, context_id: str, url: str, opened: list[str]) -> list[str]:
    """Follow a link in a context from the window, and return what was opened in the browser."""
    async def test(_server, port):
        client = await _connect(port)
        await client.receive()
        await client.send(json.dumps({"type": "open_link", "context_id": context_id, "url": url}))
        for _ in range(100):
            if opened:
                break

            await asyncio.sleep(0.01)

        await client.close()

    _run(test, mindspace)
    return opened


class TestPreviews:
    """Previews shown in the window."""

    def test_a_shown_preview_is_sent_its_content(self, open_mindspace):
        """Showing a preview sends the window its blocks."""
        path = _write_file(open_mindspace, "notes.md", b"# Notes\n")
        context_id = open_mindspace.contexts().open("preview", path=path, title="notes.md")

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "show", "context_ids": [context_id]}))
            message = await _receive_type(client, "preview")
            await client.close()
            return message

        message = _run(test, open_mindspace)
        assert message["context_id"] == context_id
        assert message["blocks"][0]["tree"]["children"][0]["kind"] == "heading"

    def test_a_followed_link_opens_a_preview_of_its_target(self, open_mindspace):
        """Following a local link from a preview opens a preview of the path it names."""
        target = _write_file(open_mindspace, "other.md", b"other\n")
        path = _write_file(open_mindspace, "notes.md", b"[other](other.md)\n")
        contexts = open_mindspace.contexts()
        context_id = contexts.open("preview", path=path, title="notes.md")

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "open_link", "context_id": context_id, "url": "other.md"}))
            message = await client.receive()
            await client.close()
            return message

        message = _run(test, open_mindspace)
        opened = contexts.get_by_path_and_type(target, "preview")
        assert opened is not None
        assert opened.context_id in [context["context_id"] for context in message["contexts"]]

    def test_a_link_to_a_missing_path_is_answered_with_an_error(self, open_mindspace):
        """A link naming a path that does not exist is answered with an error."""
        path = _write_file(open_mindspace, "notes.md", b"text\n")
        context_id = open_mindspace.contexts().open("preview", path=path, title="notes.md")

        assert "does not exist" in _link_error(open_mindspace, context_id, "missing.md")

    @pytest.mark.parametrize("message", [
        {"type": "open_link", "url": "a.md"},
        {"type": "open_link", "context_id": "p", "url": 3},
    ])
    def test_a_malformed_link_message_is_answered_with_an_error(self, message):
        """An open_link message without a context and a URL is refused."""
        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps(message))
            reply = await client.receive()
            await client.close()
            return reply

        assert _run(test) == {"type": "error", "message": "An open_link message needs a context ID and a URL"}

    def test_a_web_link_in_a_preview_opens_in_the_browser(self, open_mindspace, monkeypatch):
        """A web link followed from a preview is opened in the system's browser."""
        opened = _record_browser(monkeypatch)
        path = _write_file(open_mindspace, "notes.md", b"text\n")
        context_id = open_mindspace.contexts().open("preview", path=path, title="notes.md")

        assert _follow(open_mindspace, context_id, "https://example.com/a?b=1", opened) == ["https://example.com/a?b=1"]

    def test_links_can_only_be_followed_from_a_preview_or_a_conversation(self):
        """A link followed from something other than a preview or a conversation is refused."""
        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "open_link", "context_id": "missing", "url": "a.md"}))
            reply = await client.receive()
            await client.close()
            return reply

        assert _run(test) == {"type": "error", "message": "Links can only be followed from a preview or a conversation"}


class TestImages:
    """Images served for previews."""

    def test_an_image_in_the_mindspace_is_served(self, open_mindspace):
        """An image inside the mindspace is returned with its content type."""
        path = _write_file(open_mindspace, "img/pic.png", b"\x89PNG data")

        async def test(_server, port):
            return await _http_get(port, f"/image?token={TOKEN}&path={quote(path)}")

        status, headers, body = _run(test, open_mindspace)
        assert status == "HTTP/1.1 200 OK"
        assert headers["content-type"] == "image/png"
        assert headers["cache-control"] == "no-store"
        assert body == b"\x89PNG data"

    def test_an_image_needs_the_token(self, open_mindspace):
        """An image request without the token is refused."""
        path = _write_file(open_mindspace, "pic.png", b"data")

        async def test(_server, port):
            return await _http_get(port, f"/image?path={quote(path)}")

        assert _run(test, open_mindspace)[0] == "HTTP/1.1 401 Unauthorized"

    def test_files_outside_the_mindspace_are_refused(self, open_mindspace, tmp_path):
        """An image outside the mindspace is not served."""
        outside = tmp_path / "outside.png"
        outside.write_bytes(b"data")

        async def test(_server, port):
            return await _http_get(port, f"/image?token={TOKEN}&path={quote(str(outside))}")

        assert _run(test, open_mindspace)[0] == "HTTP/1.1 403 Forbidden"

    def test_humbug_files_are_refused(self, open_mindspace):
        """Nothing under .humbug is served, even an image."""
        path = _write_file(open_mindspace, ".humbug/pic.png", b"data")

        async def test(_server, port):
            return await _http_get(port, f"/image?token={TOKEN}&path={quote(path)}")

        assert _run(test, open_mindspace)[0] == "HTTP/1.1 403 Forbidden"

    def test_files_that_are_not_images_are_refused(self, open_mindspace):
        """Only images are served."""
        path = _write_file(open_mindspace, "secret.txt", b"data")

        async def test(_server, port):
            return await _http_get(port, f"/image?token={TOKEN}&path={quote(path)}")

        assert _run(test, open_mindspace)[0] == "HTTP/1.1 403 Forbidden"

    def test_a_missing_image_is_not_found(self, open_mindspace):
        """An image that does not exist is reported as not found."""
        path = os.path.join(open_mindspace.mindspace_path(), "missing.png")

        async def test(_server, port):
            return await _http_get(port, f"/image?token={TOKEN}&path={quote(path)}")

        assert _run(test, open_mindspace)[0] == "HTTP/1.1 404 Not Found"

    def test_a_request_without_a_path_is_refused(self, open_mindspace):
        """An image request must name one path."""
        async def test(_server, port):
            return await _http_get(port, f"/image?token={TOKEN}")

        assert _run(test, open_mindspace)[0] == "HTTP/1.1 400 Bad Request"


class TestConversations:
    """Conversations shown in the window, and what the user asks of them."""

    def _open(self, mindspace: Mindspace) -> str:
        path = os.path.join(mindspace.conversations_dir(), "chat.conv")
        return mindspace.contexts().open("conversation", path=path, title="chat")

    def test_a_shown_conversation_is_sent(self, open_mindspace):
        """Showing a conversation sends the client its messages and state."""
        context_id = self._open(open_mindspace)

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "show", "context_ids": [context_id]}))
            message = await _receive_type(client, "conversation")
            await client.close()
            return message

        message = _run(test, open_mindspace)
        assert (message["context_id"], message["messages"], message["busy"]) == (context_id, [], False)

    @pytest.mark.parametrize("url, expected", [
        ("https://example.com", "https://example.com"),
        ("example.com/page", "https://example.com/page"),
    ])
    def test_a_link_in_a_conversation_opens_in_the_browser(self, open_mindspace, monkeypatch, url, expected):
        """A link in a conversation is opened in the system's browser, as a web address if it has no scheme."""
        opened = _record_browser(monkeypatch)

        assert _follow(open_mindspace, self._open(open_mindspace), url, opened) == [expected]

    @pytest.mark.parametrize("url", ["mailto:someone@example.com", "javascript:alert(1)", "file:///etc/hosts", "https://"])
    def test_only_web_links_are_opened(self, open_mindspace, monkeypatch, url):
        """A link that is not to a web address is refused, and nothing is opened."""
        opened = _record_browser(monkeypatch)

        assert _link_error(open_mindspace, self._open(open_mindspace), url) == f"Only web links can be opened: {url}"
        assert not opened

    def test_a_prompt_is_sent_to_the_conversation(self, open_mindspace):
        """A prompt the user writes reaches the conversation, which sends it back as a message."""
        context_id = self._open(open_mindspace)

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "show", "context_ids": [context_id]}))
            await _receive_type(client, "conversation")
            await client.send(json.dumps({
                "type": "conversation_action", "context_id": context_id, "action": "submit", "text": " Hello ",
            }))
            message = await _receive_type(client, "conversation_message")
            await client.close()
            return message

        message = _run(test, open_mindspace)["message"]
        assert message["source"] == "user"
        assert message["tree"]["children"][0]["children"][0]["text"] == "Hello"

    def _with_backend(self, monkeypatch) -> tuple[str, str]:
        """Give the AI one configured backend, and return a model it offers."""
        model, provider = next(iter(AIConversationSettings.MODELS))

        class _Manager:
            def get_backends(self):
                return {provider: object()}

        monkeypatch.setattr("ui.ui_server.AIManager", _Manager)
        return model, provider

    def _chosen(self, model: str, provider: str) -> dict:
        capabilities = AIConversationSettings.get_reasoning_capability(model, provider)
        efforts = AIConversationSettings.get_supported_reasoning_efforts(model, provider)
        return {
            "model": model,
            "provider": provider,
            "temperature": 0.3,
            "reasoning": next(capability for capability in AIReasoningCapability if capability & capabilities).name,
            "reasoning_effort": efforts[-1] if efforts else None,
        }

    def _settings_session(self, mindspace: Mindspace, context_id: str, *messages: dict, reply: str) -> list[dict]:
        """Show a conversation, send settings messages, and return the replies of one type."""
        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "show", "context_ids": [context_id]}))
            await _receive_type(client, "conversation")
            replies = []
            for message in messages:
                await client.send(json.dumps({"type": "conversation_action", "context_id": context_id, **message}))
                replies.append(await _receive_type(client, reply))

            await client.close()
            return replies

        return _run(test, mindspace)

    def test_the_settings_choices_are_sent(self, open_mindspace, monkeypatch):
        """Asking for a conversation's settings sends them with the models that can be chosen."""
        model, provider = self._with_backend(monkeypatch)
        context_id = self._open(open_mindspace)
        reply = self._settings_session(open_mindspace, context_id, {"action": "get_settings"}, reply="conversation_settings")[0]

        assert reply["context_id"] == context_id
        assert (model, provider) in [(entry["model"], entry["provider"]) for entry in reply["models"]]

    def test_chosen_settings_change_the_conversation(self, open_mindspace, monkeypatch):
        """Settings the user chooses become this conversation's alone, and the window is told the model now used."""
        model, provider = self._with_backend(monkeypatch)
        context_id = self._open(open_mindspace)
        chosen = self._chosen(model, provider)
        state = self._settings_session(
            open_mindspace, context_id, {"action": "set_settings", "settings": chosen, "all": False},
            reply="conversation_state",
        )[0]
        conversation = open_mindspace.contexts().get_model(context_id, ConversationContext)

        assert conversation.ai_transcript_conversation().conversation_settings().to_dict() == chosen
        assert state["model"] == AIConversationSettings.get_display_name(model, provider)
        assert open_mindspace.settings().model != model or open_mindspace.settings().temperature != 0.3

    def test_settings_applied_to_all_become_the_default(self, open_mindspace, monkeypatch):
        """Settings applied to all open conversations are saved as the mindspace's default too."""
        model, provider = self._with_backend(monkeypatch)
        context_id = self._open(open_mindspace)
        self._settings_session(
            open_mindspace, context_id,
            {"action": "set_settings", "settings": self._chosen(model, provider), "all": True},
            reply="conversation_state",
        )

        assert (open_mindspace.settings().model, open_mindspace.settings().temperature) == (model, 0.3)

    def test_settings_that_were_not_offered_are_refused(self, open_mindspace, monkeypatch):
        """Settings naming a model that cannot be used are refused, and the conversation is unchanged."""
        self._with_backend(monkeypatch)
        context_id = self._open(open_mindspace)
        reply = self._settings_session(
            open_mindspace, context_id,
            {"action": "set_settings", "settings": {"model": "no-such-model"}, "all": False},
            reply="error",
        )[0]

        assert reply["message"] == "Those settings are not ones this conversation can use"

    def test_a_failed_turn_is_retried_and_sent_again(self, open_mindspace):
        """Retrying a failed turn removes the failure and sends the conversation again without it."""
        context_id = self._open(open_mindspace)
        transcript = open_mindspace.contexts().get_model(context_id, ConversationContext).ai_transcript_conversation()
        failure = AIMessage.create(AIMessageSource.SYSTEM, "Failed", error={"code": "x"})
        transcript.set_conversation_history(AIConversationHistory(messages=[
            AIMessage.create(AIMessageSource.USER, "Hello"), failure,
        ]))

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "show", "context_ids": [context_id]}))
            first = await _receive_type(client, "conversation")
            await client.send(json.dumps({"type": "conversation_action", "context_id": context_id, "action": "retry"}))
            again = await _receive_type(client, "conversation")
            await client.close()
            return first, again

        first, again = _run(test, open_mindspace)
        assert (len(first["messages"]), first["can_retry"]) == (2, True)
        assert again["messages"][0]["source"] == "user"
        assert failure.id not in [message["id"] for message in again["messages"]]

    @pytest.mark.parametrize("action, expected", [
        ({"action": "dance"}, "Unknown conversation action: 'dance'"),
        ({"action": "submit", "text": "   "}, "Unknown conversation action: 'submit'"),
        ({"action": "auto_approve", "enabled": "yes"}, "Unknown conversation action: 'auto_approve'"),
    ])
    def test_an_action_that_cannot_be_done_is_answered_with_an_error(self, open_mindspace, action, expected):
        """An unknown action, or one missing what it needs, is refused."""
        context_id = self._open(open_mindspace)

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "conversation_action", "context_id": context_id, **action}))
            message = await _receive_type(client, "error")
            await client.close()
            return message

        assert _run(test, open_mindspace)["message"] == expected

    def test_actions_need_a_conversation(self):
        """An action naming something other than an open conversation is refused."""
        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "conversation_action", "context_id": "nope", "action": "cancel"}))
            reply = await client.receive()
            await client.close()
            return reply

        assert _run(test) == {"type": "error", "message": "A conversation action needs an open conversation"}


class TestEditors:
    """Editors shown in the window, and what the window reports of them."""

    def _open(self, mindspace: Mindspace, text: str = "hello\n") -> tuple[str, str]:
        path = os.path.join(mindspace.mindspace_path(), "a.txt")
        with open(path, "w", encoding="utf-8") as f:
            f.write(text)

        mindspace.contexts().register_model_factory(
            "editor", lambda info, parameters: create_editor_context(info, parameters, mindspace)
        )
        return mindspace.contexts().open("editor", path=path, title="a.txt"), path

    def test_an_edited_and_saved_editor_writes_its_file(self, open_mindspace):
        """An edit from the window changes the editor, which is marked modified, and saving writes the file."""
        context_id, path = self._open(open_mindspace)

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "show", "context_ids": [context_id]}))
            editor = await _receive_type(client, "editor")
            await client.send(json.dumps({
                "type": "editor_edit", "context_id": context_id, "version": 0, "start": 0, "end": 5, "text": "bye",
            }))
            modified = await _receive_type(client, "layout")
            await client.send(json.dumps({"type": "editor_save", "context_id": context_id}))
            saved = await _receive_type(client, "layout")
            await client.close()
            return editor, modified, saved

        editor, modified, saved = _run(test, open_mindspace)
        assert editor["text"] == "hello\n"
        assert modified["contexts"][0]["is_modified"] is True
        assert saved["contexts"][0]["is_modified"] is False
        with open(path, encoding="utf-8") as f:
            assert f.read() == "bye\n"

    def test_a_malformed_edit_is_answered_with_an_error(self, open_mindspace):
        """An edit without its version and range is refused."""
        context_id, _ = self._open(open_mindspace)

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "show", "context_ids": [context_id]}))
            await _receive_type(client, "editor")
            await client.send(json.dumps({"type": "editor_edit", "context_id": context_id, "text": "x"}))
            message = await _receive_type(client, "error")
            await client.close()
            return message

        assert _run(test, open_mindspace)["message"] == "An editor edit needs a version, a range and its text"

    def test_editor_messages_need_a_shown_editor(self, open_mindspace):
        """Editor messages for an editor the window is not showing are refused."""
        context_id, _ = self._open(open_mindspace)

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "editor_save", "context_id": context_id}))
            message = await _receive_type(client, "error")
            await client.close()
            return message

        assert _run(test, open_mindspace)["message"] == "Editor messages need an editor the window is showing"


class TestTerminals:
    """Terminals shown in the window, and what the user does in them."""

    def _open(self, mindspace: Mindspace) -> tuple[str, list[bytes]]:
        received: list[bytes] = []

        def factory(info, _parameters):
            process = MagicMock()
            process.get_process_name.return_value = "zsh"
            context = TerminalContext(info.context_id, process, TerminalState(4, 20), None, lambda: None, lambda: None)
            context.write_input = received.append  # type: ignore[method-assign]
            return context

        mindspace.contexts().register_model_factory("terminal", factory)
        return mindspace.contexts().open("terminal", title="zsh"), received

    def test_a_shown_terminal_is_sent_and_takes_keys(self, open_mindspace):
        """Showing a terminal sends its lines, and a key the user presses reaches the process."""
        context_id, received = self._open(open_mindspace)

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "show", "context_ids": [context_id]}))
            frame = await _receive_type(client, "terminal")
            await client.send(json.dumps({
                "type": "terminal_key", "context_id": context_id, "key": "c", "ctrl": True, "alt": False, "shift": False,
            }))
            await client.send(json.dumps({"type": "terminal_paste", "context_id": context_id, "text": "ls\n"}))
            await client.send(json.dumps({"type": "terminal_resize", "context_id": context_id, "rows": 3, "cols": 30}))
            resized = await _receive_type(client, "terminal")
            await client.close()
            return frame, resized

        frame, resized = _run(test, open_mindspace)
        assert (frame["reset"], frame["rows"], frame["cols"], frame["title"]) == (True, 4, 20, "zsh")
        assert received == [b"\x03", b"ls\r"]
        assert (resized["rows"], resized["cols"]) == (3, 30)

    @pytest.mark.parametrize("message", [
        {"type": "terminal_key", "key": "a"},
        {"type": "terminal_paste", "text": 1},
        {"type": "terminal_resize", "rows": 0, "cols": 80},
        {"type": "terminal_resize", "rows": True, "cols": 80},
        {"type": "terminal_resize", "rows": 24, "cols": 5000},
    ])
    def test_a_malformed_terminal_message_is_answered_with_an_error(self, open_mindspace, message):
        """A terminal message without what it needs, or with a size out of range, is refused."""
        context_id, _ = self._open(open_mindspace)

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "show", "context_ids": [context_id]}))
            await _receive_type(client, "terminal")
            await client.send(json.dumps({**message, "context_id": context_id}))
            reply = await _receive_type(client, "error")
            await client.close()
            return reply

        assert _run(test, open_mindspace)["message"] == f"A {message['type']} message is missing what it needs"

    def test_terminal_messages_need_a_shown_terminal(self, open_mindspace):
        """A terminal message for a terminal the window is not showing is refused."""
        context_id, received = self._open(open_mindspace)

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "terminal_paste", "context_id": context_id, "text": "x"}))
            reply = await _receive_type(client, "error")
            await client.close()
            return reply

        assert _run(test, open_mindspace)["message"] == "Terminal messages need a terminal the window is showing"
        assert received == []


def _session(mindspace: Mindspace, messages: list[dict], wanted: list[str]):
    """Send messages to the server in turn, and after each one return the first reply of the wanted type."""
    async def test(_server, port):
        client = await _connect(port)
        await client.receive()
        replies = []
        for message, reply_type in zip(messages, wanted):
            await client.send(json.dumps(message))
            replies.append(await _receive_type(client, reply_type) if reply_type else None)

        await client.close()
        return replies

    return _run(test, mindspace)


class TestTabs:
    """Opening, focusing and closing tabs from the window."""

    def _editors(self, mindspace: Mindspace) -> None:
        mindspace.contexts().register_model_factory(
            "editor", lambda info, parameters: create_editor_context(info, parameters, mindspace)
        )

    def test_opening_a_file_sends_a_layout_with_it_focused(self, open_mindspace):
        """A file the window opens appears in the layout as the focused tab."""
        self._editors(open_mindspace)
        _write_file(open_mindspace, "a.txt", b"hello\n")
        layout = _session(
            open_mindspace, [{"type": "open_path", "path": "a.txt", "context_type": None, "ephemeral": True}], ["layout"]
        )[0]

        assert [(context["title"], context["is_ephemeral"]) for context in layout["contexts"]] == [("a.txt", True)]
        assert layout["focused_id"] == layout["contexts"][0]["context_id"]

    def test_new_tabs_open_conversations_and_terminals(self, open_mindspace):
        """New conversation and terminal tabs open from the window."""
        open_mindspace.contexts().register_model_factory("terminal", lambda info, parameters: object())
        layouts = _session(
            open_mindspace,
            [{"type": "new_tab", "context_type": "conversation"}, {"type": "new_tab", "context_type": "terminal"}],
            ["layout", "layout"],
        )

        assert [context["context_type"] for context in layouts[-1]["contexts"]] == ["conversation", "terminal"]

    @pytest.mark.parametrize("message, expected", [
        ({"type": "open_path", "path": "missing.txt", "context_type": None, "ephemeral": False}, "missing.txt does not exist"),
        ({"type": "open_path", "path": "../x", "context_type": None, "ephemeral": False}, "outside mindspace"),
        ({"type": "open_path", "path": "a.txt", "context_type": "terminal", "ephemeral": False}, "missing what it needs"),
        ({"type": "new_tab", "context_type": "spreadsheet"}, "A new_tab message is missing what it needs"),
        ({"type": "focus_tab", "context_id": "nope"}, "A focus_tab message is missing what it needs"),
        ({"type": "move_tab", "context_id": "TAB", "column": 9}, "There is no column 10"),
    ])
    def test_a_tab_message_that_cannot_be_done_is_answered_with_an_error(self, open_mindspace, message, expected):
        """An open of a path that cannot be opened, or an action on no tab, is answered with an error."""
        context_id = open_mindspace.contexts().open("preview", title="p", path=open_mindspace.mindspace_path())
        message = {key: context_id if value == "TAB" else value for key, value in message.items()}
        reply = _session(open_mindspace, [message], ["error"])[0]

        assert expected in reply["message"]

    def test_focusing_a_tab_is_sent_back_in_the_layout(self, open_mindspace):
        """Focusing a tab makes it the focused tab of the layout."""
        registry = open_mindspace.contexts()
        first = registry.open("preview", title="a", path=open_mindspace.mindspace_path())
        registry.open("conversation", title="b", path=os.path.join(open_mindspace.conversations_dir(), "b.conv"))
        layout = _session(open_mindspace, [{"type": "focus_tab", "context_id": first}], ["layout"])[0]

        assert layout["focused_id"] == first

    def test_the_tabs_shown_are_saved_as_each_columns_current_tab(self, open_mindspace):
        """The tab the window shows in each column is what is saved as that column's current tab."""
        registry = open_mindspace.contexts()
        registry.open("preview", title="a", path=open_mindspace.mindspace_path())
        shown = registry.open("conversation", title="b", path=os.path.join(open_mindspace.conversations_dir(), "b.conv"))

        async def test(server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "show", "context_ids": [shown]}))
            await _receive_type(client, "conversation")
            await client.close()
            return server.current_by_column()

        assert _run(test, open_mindspace) == {0: shown}


class TestClosingTabs:
    """Closing tabs, and what is asked first."""

    def _modified_editor(self, mindspace: Mindspace, name: str = "a.txt") -> tuple[str, str]:
        mindspace.contexts().register_model_factory(
            "editor", lambda info, parameters: create_editor_context(info, parameters, mindspace)
        )
        path = _write_file(mindspace, name, b"one\n") if name else ""
        context_id = mindspace.contexts().open("editor", path=path, title=name or "Untitled-1")
        editor = mindspace.contexts().get_model(context_id, EditorContext)
        editor.document().set_text("two\n")
        mindspace.contexts().update(context_id, is_modified=True)
        return context_id, path

    def test_a_tab_without_unsaved_work_closes(self, open_mindspace):
        """A tab with nothing to lose closes straight away."""
        context_id = open_mindspace.contexts().open("preview", title="p", path=open_mindspace.mindspace_path())
        layout = _session(open_mindspace, [{"type": "close_tab", "context_id": context_id}], ["layout"])[0]

        assert layout["contexts"] == []

    def test_unsaved_changes_are_confirmed_then_saved(self, open_mindspace):
        """Closing an editor with unsaved changes asks first, and saving then writes the file and closes it."""
        context_id, path = self._modified_editor(open_mindspace)
        asked, closed = _session(open_mindspace, [
            {"type": "close_tab", "context_id": context_id},
            {"type": "close_tab", "context_id": context_id, "confirmed": "save"},
        ], ["confirm_close", "layout"])

        assert asked == {"type": "confirm_close", "context_id": context_id, "reason": "unsaved", "title": "a.txt"}
        assert closed["contexts"] == []
        with open(path, encoding="utf-8") as f:
            assert f.read() == "two\n"

        assert open_mindspace.file_journal().all_entries()[-1].actor == JournalActor.HUMAN

    def test_unsaved_changes_can_be_discarded(self, open_mindspace):
        """Discarding closes the editor and leaves the file as it was."""
        context_id, path = self._modified_editor(open_mindspace)
        _session(open_mindspace, [{"type": "close_tab", "context_id": context_id, "confirmed": "discard"}], ["layout"])

        with open(path, encoding="utf-8") as f:
            assert f.read() == "one\n"

    def test_a_save_that_cannot_be_made_leaves_the_tab_open(self, open_mindspace):
        """An editor that cannot be saved stays open, and the window is told why."""
        context_id, _ = self._modified_editor(open_mindspace, name="")
        reply = _session(
            open_mindspace, [{"type": "close_tab", "context_id": context_id, "confirmed": "save"}], ["error"]
        )[0]

        assert reply["message"] == "This window cannot save a file that has no name yet"
        assert open_mindspace.contexts().get(context_id) is not None

    def test_a_responding_conversation_is_confirmed_then_stopped(self, open_mindspace):
        """Closing a conversation that is responding asks first, then stops the turn and closes it."""
        path = os.path.join(open_mindspace.conversations_dir(), "c.conv")
        context_id = open_mindspace.contexts().open("conversation", path=path, title="c")
        conversation = open_mindspace.contexts().get_model(context_id, ConversationContext)
        conversation._busy = True  # pylint: disable=protected-access
        asked, closed = _session(open_mindspace, [
            {"type": "close_tab", "context_id": context_id},
            {"type": "close_tab", "context_id": context_id, "confirmed": "close"},
        ], ["confirm_close", "layout"])

        assert asked["reason"] == "busy"
        assert closed["contexts"] == []
        assert conversation.is_busy() is False


class TestFolders:
    """The folders the Files panel shows."""

    def test_listed_folders_are_sent_and_sent_again_when_they_change(self, open_mindspace):
        """Each folder the window lists is sent, and sent again when a file is added to it."""
        _write_file(open_mindspace, "docs/a.md", b"a")

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "list_folders", "paths": ["", "docs"]}))
            first = [await _receive_type(client, "folder"), await _receive_type(client, "folder")]
            await asyncio.sleep(1.1)
            _write_file(open_mindspace, "docs/b.md", b"b")
            changed = await asyncio.wait_for(_receive_type(client, "folder"), 4)
            await client.close()
            return first, changed

        first, changed = _run(test, open_mindspace)
        assert [folder["path"] for folder in first] == ["", "docs"]
        assert "docs" in [entry["name"] for entry in first[0]["entries"]]
        assert ".humbug" not in [entry["name"] for entry in first[0]["entries"]]
        assert (changed["path"], [entry["name"] for entry in changed["entries"]]) == ("docs", ["a.md", "b.md"])

    def test_a_folder_that_cannot_be_listed_is_refused(self, open_mindspace):
        """A folder outside the mindspace is answered with an error, and a missing one is sent as missing."""
        replies = _session(
            open_mindspace,
            [{"type": "list_folders", "paths": [".."]}, {"type": "list_folders", "paths": ["gone"]}],
            ["error", "folder"],
        )

        assert "outside mindspace" in replies[0]["message"]
        assert (replies[1]["path"], replies[1]["missing"]) == ("gone", True)
