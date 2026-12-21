"""Tests for the UI server's handshake and the layout it sends."""

import asyncio
import base64
import dataclasses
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
from mindspace.mindspace_error import MindspaceAlreadyOpenError, MindspaceError
from ai import AIConversationHistory, AIConversationSettings, AIMessage, AIMessageSource, AIReasoningCapability
from conversation_context.conversation_context import ConversationContext, create_conversation_context
from editor_context.editor_context import EditorContext, create_editor_context
from preview_context.preview_context import create_preview_context
from terminal.terminal_state import TerminalState
from user.color_theme import ColorTheme
from user.onboarding_tour_status import OnboardingTourStatus
from user.language_code import LanguageCode
from user.user_settings import UserSettings
from version import CURRENT_VERSION
from terminal_context.terminal_context import TerminalContext
from ui import remote_diff_view as remote_diff_view_module
from ui.ui_file_watcher import UIFileWatcher
from ui.ui_server import UIServer, cannot_open_message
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


class _Host:
    """A backend for the server that opens and closes mindspaces in one mindspace model."""

    def __init__(self, mindspace: Mindspace, settings: UserSettings | None = None) -> None:
        self._mindspace = mindspace
        self.settings = settings if settings is not None else UserSettings()
        self.recent: list[str] = []
        self.closed_with: dict[int, str] | None = None

    def mindspace(self) -> Mindspace:
        return self._mindspace

    def user_settings(self) -> UserSettings:
        return self.settings

    def recent_mindspaces(self) -> list[str]:
        return self.recent

    def is_mindspace(self, path: str) -> bool:
        return self._mindspace.check_mindspace(path)

    def update_user_settings(self, **fields: object) -> None:
        self.settings = dataclasses.replace(self.settings, **fields)

    def create_mindspace(self, path: str) -> None:
        self._mindspace.create_mindspace(path, [])

    def open_mindspace(self, path: str) -> None:
        self._mindspace.open_mindspace(path)

    def close_mindspace(self, current_by_column: dict[int, str]) -> None:
        self.closed_with = current_by_column
        self._mindspace.close_mindspace()


def _run(test, mindspace: Mindspace | None = None, host: _Host | None = None):
    """Start a server for a mindspace, or a backend, run test(server, port), and stop the server afterwards."""
    async def run():
        server_host = host if host is not None else _Host(mindspace if mindspace is not None else _mindspace())
        server = UIServer(server_host, TOKEN, UIFileWatcher())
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
            "file": "",
            "conversation": "",
            "title": "a.py",
            "is_modified": False,
            "is_ephemeral": False,
            "activity": "",
            "read_only": False,
            "column": 0,
            "position": 0,
        }
        assert message["focused_id"] == registry.current_context_id()
        assert message["num_columns"] == registry.num_columns()
        assert message["version"] == CURRENT_VERSION

    def test_a_tab_names_its_file_as_the_files_panel_does(self, open_mindspace):
        """A tab of a file in the mindspace names that file relative to the mindspace, with "/" between its parts."""
        path = _write_file(open_mindspace, os.path.join("src", "a.py"), b"x = 1\n")
        open_mindspace.contexts().open("editor", path=path, title="a.py")

        async def test(_server, port):
            client = await _connect(port)
            message = await client.receive()
            await client.close()
            return message

        assert [context["file"] for context in _run(test, open_mindspace)["contexts"]] == ["src/a.py"]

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

    def test_a_shown_diff_is_sent_its_versions(self, monkeypatch):
        """Showing a diff sends the client the versions it compares."""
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
        assert (message["old_text"], message["new_text"]) == ("/m/a.py", "/m/a.py")

    def test_a_diff_named_relative_to_the_mindspace_is_of_the_file_within_it(self, monkeypatch, tmp_path):
        """A diff whose path is relative, as the journal's are, compares the file of that name in the mindspace."""
        mindspace = _diff_mindspace(monkeypatch)
        root = os.path.realpath(str(tmp_path / "ms"))
        mindspace.create_mindspace(root, [])
        mindspace.open_mindspace(root)
        context_id = mindspace.contexts().open("diff", path="notes/a.py", title="a.py")

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "show", "context_ids": [context_id]}))
            message = await _receive_type(client, "diff")
            await client.close()
            return message

        message = _run(test, mindspace)
        assert message["new_text"] == os.path.join(root, "notes", "a.py")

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


def _link_message(context_id: str | None, url: str) -> dict[str, str]:
    """Return the message following a link sends, from a context or, with none, from the window itself."""
    message = {"type": "open_link", "url": url}
    if context_id is not None:
        message["context_id"] = context_id

    return message


def _link_error(mindspace: Mindspace, context_id: str | None, url: str) -> str:
    """Follow a link in a context from the window, and return the error the window is sent."""
    async def test(_server, port):
        client = await _connect(port)
        await client.receive()
        await client.send(json.dumps(_link_message(context_id, url)))
        message = await _receive_type(client, "error")
        await client.close()
        return message

    return str(_run(test, mindspace)["message"])


def _follow(mindspace: Mindspace, context_id: str | None, url: str, opened: list[str]) -> list[str]:
    """Follow a link in a context from the window, and return what was opened in the browser."""
    async def test(_server, port):
        client = await _connect(port)
        await client.receive()
        await client.send(json.dumps(_link_message(context_id, url)))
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
        {"type": "open_link", "context_id": "p"},
        {"type": "open_link", "context_id": "p", "url": 3},
        {"type": "open_link", "context_id": 3, "url": "a.md"},
    ])
    def test_a_malformed_link_message_is_answered_with_an_error(self, message):
        """An open_link message without a URL, or with a context that is not a context ID, is refused."""
        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps(message))
            reply = await client.receive()
            await client.close()
            return reply

        assert _run(test) == {
            "type": "error",
            "message": "An open_link message needs a URL, and a context ID if it has one",
        }

    def test_a_web_link_in_a_preview_opens_in_the_browser(self, open_mindspace, monkeypatch):
        """A web link followed from a preview is opened in the system's browser."""
        opened = _record_browser(monkeypatch)
        path = _write_file(open_mindspace, "notes.md", b"text\n")
        context_id = open_mindspace.contexts().open("preview", path=path, title="notes.md")

        assert _follow(open_mindspace, context_id, "https://example.com/a?b=1", opened) == ["https://example.com/a?b=1"]

    def test_a_web_link_from_the_window_itself_opens_in_the_browser(self, open_mindspace, monkeypatch):
        """A web link followed from no tab, such as About's, is opened in the system's browser."""
        opened = _record_browser(monkeypatch)

        assert _follow(open_mindspace, None, "https://github.com/m6r-ai/humbug", opened) == ["https://github.com/m6r-ai/humbug"]

    @pytest.mark.parametrize("url", ["mailto:someone@example.com", "file:///etc/hosts", "javascript:alert(1)"])
    def test_a_link_from_the_window_itself_is_only_ever_a_web_link(self, open_mindspace, monkeypatch, url):
        """A link followed from no tab is opened only if it is a web link."""
        opened = _record_browser(monkeypatch)

        assert _link_error(open_mindspace, None, url) == f"Only web links can be opened: {url}"
        assert not opened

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

    def test_a_prompt_takes_the_files_attached_to_it(self, open_mindspace):
        """A file attached before a prompt is sent with it, named on the prompt, and the next prompt has none."""
        context_id = self._open(open_mindspace)
        with open(os.path.join(open_mindspace.mindspace_path(), "notes.md"), "w", encoding="utf-8") as f:
            f.write("# Notes\n")

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "show", "context_ids": [context_id]}))
            await _receive_type(client, "conversation")
            await client.send(json.dumps({
                "type": "conversation_action", "context_id": context_id, "action": "attach", "path": "notes.md",
            }))
            attached = await _receive_type(client, "attachments")
            await client.send(json.dumps({
                "type": "conversation_action", "context_id": context_id, "action": "submit", "text": "",
            }))
            emptied = await _receive_type(client, "attachments")
            message = await _receive_type(client, "conversation_message")
            await client.close()
            return attached, emptied, message

        attached, emptied, message = _run(test, open_mindspace)
        assert [item["name"] for item in attached["attachments"]] == ["notes.md"]
        assert emptied["attachments"] == []
        assert (message["message"]["source"], message["message"]["attachments"]) == ("user", ["notes.md"])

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

    def test_save_as_writes_another_file_which_the_tab_then_shows(self, open_mindspace):
        """Save As writes the editor's text to a new file, confirming first before replacing one already there."""
        context_id, path = self._open(open_mindspace)
        other = os.path.join(open_mindspace.mindspace_path(), "b.txt")
        with open(other, "w", encoding="utf-8") as f:
            f.write("old\n")

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "show", "context_ids": [context_id]}))
            await _receive_type(client, "editor")
            await client.send(json.dumps({"type": "editor_save_as", "context_id": context_id, "path": "b.txt"}))
            confirm = await _receive_type(client, "save_as_confirm")
            await client.send(json.dumps(
                {"type": "editor_save_as", "context_id": context_id, "path": "b.txt", "confirmed": True}
            ))
            layout = await _receive_type(client, "layout")
            await client.send(json.dumps({"type": "editor_save_as", "context_id": context_id, "path": "../x.txt"}))
            error = await _receive_type(client, "error")
            await client.close()
            return confirm, layout, error

        confirm, layout, error = _run(test, open_mindspace)
        assert confirm == {"type": "save_as_confirm", "context_id": context_id, "path": "b.txt"}
        [shown] = layout["contexts"]
        assert (shown["title"], shown["path"]) == ("b.txt", other)
        with open(other, encoding="utf-8") as f:
            assert f.read() == "hello\n"

        assert error["type"] == "error"
        assert not os.path.exists(os.path.join(os.path.dirname(open_mindspace.mindspace_path()), "x.txt"))

    def test_a_new_file_is_an_untitled_editor(self, open_mindspace):
        """New File opens an empty editor named Untitled, numbered past those already open."""
        self._open(open_mindspace)

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "new_tab", "context_type": "editor"}))
            await _receive_type(client, "layout")
            await client.send(json.dumps({"type": "new_tab", "context_type": "editor"}))
            layout = await _receive_type(client, "layout")
            await client.close()
            return layout

        titles = [context["title"] for context in _run(test, open_mindspace)["contexts"]]
        assert sorted(titles) == ["Untitled-1", "Untitled-2", "a.txt"]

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


def _modified_editor(mindspace: Mindspace, name: str = "a.txt") -> tuple[str, str]:
    """Open an editor on a file holding "one", changed to "two" and not saved."""
    mindspace.contexts().register_model_factory(
        "editor", lambda info, parameters: create_editor_context(info, parameters, mindspace)
    )
    path = _write_file(mindspace, name, b"one\n") if name else ""
    context_id = mindspace.contexts().open("editor", path=path, title=name or "Untitled-1")
    editor = mindspace.contexts().get_model(context_id, EditorContext)
    editor.document().set_text("two\n")
    mindspace.contexts().update(context_id, is_modified=True)
    return context_id, path


class TestClosingTabs:
    """Closing tabs, and what is asked first."""

    def test_a_tab_without_unsaved_work_closes(self, open_mindspace):
        """A tab with nothing to lose closes straight away."""
        context_id = open_mindspace.contexts().open("preview", title="p", path=open_mindspace.mindspace_path())
        layout = _session(open_mindspace, [{"type": "close_tab", "context_id": context_id}], ["layout"])[0]

        assert layout["contexts"] == []

    def test_unsaved_changes_are_confirmed_then_saved(self, open_mindspace):
        """Closing an editor with unsaved changes asks first, and saving then writes the file and closes it."""
        context_id, path = _modified_editor(open_mindspace)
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
        context_id, path = _modified_editor(open_mindspace)
        _session(open_mindspace, [{"type": "close_tab", "context_id": context_id, "confirmed": "discard"}], ["layout"])

        with open(path, encoding="utf-8") as f:
            assert f.read() == "one\n"

    def test_a_save_that_cannot_be_made_leaves_the_tab_open(self, open_mindspace):
        """An editor that cannot be saved stays open, and the window is told why."""
        context_id, _ = _modified_editor(open_mindspace, name="")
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


def _quit(mindspace: Mindspace, messages: list[dict], wanted: str | None) -> tuple[dict | None, bool]:
    """Send messages, and return the first reply of the wanted type and whether the server then quit."""
    async def test(server, port):
        client = await _connect(port)
        await client.receive()
        for message in messages:
            await client.send(json.dumps(message))

        reply = await _receive_type(client, wanted) if wanted else None
        try:
            await asyncio.wait_for(server.wait_for_quit(), 0.5)
            quit_now = True

        except TimeoutError:
            quit_now = False

        await client.close()
        return reply, quit_now

    return _run(test, mindspace)


class TestQuitting:
    """Quitting, and what is asked first."""

    def test_with_nothing_to_lose_quitting_is_at_once(self, open_mindspace):
        """Quitting with no unsaved changes and no responding conversation quits straight away."""
        assert _quit(open_mindspace, [{"type": "quit"}], None) == (None, True)

    def test_unsaved_changes_are_confirmed_then_saved(self, open_mindspace):
        """Quitting with unsaved changes asks first, naming them; saving then writes the file and quits."""
        _, path = _modified_editor(open_mindspace)
        asked, quit_now = _quit(open_mindspace, [{"type": "quit"}], "confirm_quit")

        assert asked == {"type": "confirm_quit", "unsaved": ["a.txt"], "responding": []}
        assert quit_now is False
        assert _quit(open_mindspace, [{"type": "quit", "choice": "save"}], None) == (None, True)
        with open(path, encoding="utf-8") as f:
            assert f.read() == "two\n"

    def test_unsaved_changes_can_be_discarded(self, open_mindspace):
        """Quitting without saving leaves the file as it was."""
        _, path = _modified_editor(open_mindspace)

        assert _quit(open_mindspace, [{"type": "quit", "choice": "discard"}], None) == (None, True)
        with open(path, encoding="utf-8") as f:
            assert f.read() == "one\n"

    def test_a_save_that_cannot_be_made_stops_the_quit(self, open_mindspace):
        """If an editor cannot be saved, Humbug does not quit, and the window is told why."""
        _modified_editor(open_mindspace, name="")
        reply, quit_now = _quit(open_mindspace, [{"type": "quit", "choice": "save"}], "error")

        assert reply["message"] == "Humbug did not quit. This window cannot save a file that has no name yet"
        assert quit_now is False

    def test_a_responding_conversation_is_named_then_stopped(self, open_mindspace):
        """Quitting while a conversation responds asks first, then stops the turn."""
        path = os.path.join(open_mindspace.conversations_dir(), "c.conv")
        context_id = open_mindspace.contexts().open("conversation", path=path, title="c")
        conversation = open_mindspace.contexts().get_model(context_id, ConversationContext)
        conversation._busy = True  # pylint: disable=protected-access
        asked, _ = _quit(open_mindspace, [{"type": "quit"}], "confirm_quit")

        assert asked["responding"] == ["c"]
        assert _quit(open_mindspace, [{"type": "quit", "choice": "discard"}], None) == (None, True)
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


class TestMindspaces:
    """Choosing, opening and closing mindspaces from the window."""

    def _folder(self, tmp_path, name: str, mindspace: bool) -> str:
        path = os.path.realpath(str(tmp_path / name))
        os.makedirs(path)
        if mindspace:
            _mindspace().create_mindspace(path, [])

        return path

    def test_the_layout_names_the_open_mindspace_and_the_theme_follows_it(self, open_mindspace):
        """The window is told which mindspace is open, and the colours the user's theme asks for."""
        async def test(_server, port):
            client = await _connect(port)
            layout = await _receive_type(client, "layout")
            await client.close()
            return layout

        layout = _run(test, host=_Host(open_mindspace, UserSettings(theme=ColorTheme.OCEAN_LIGHT)))
        assert (layout["mindspace"], layout["theme"]) == (open_mindspace.mindspace_path(), "light")

    def test_with_no_mindspace_open_the_layout_names_none(self):
        """With no mindspace open, the layout's mindspace is empty."""
        async def test(_server, port):
            client = await _connect(port)
            layout = await _receive_type(client, "layout")
            await client.close()
            return layout

        assert _run(test)["mindspace"] == ""

    def test_a_settings_change_resends_the_theme(self, open_mindspace):
        """When the user's settings change, the window is sent its colours again."""
        host = _Host(open_mindspace)

        async def test(server, port):
            client = await _connect(port)
            await _receive_type(client, "layout")
            host.settings = UserSettings(theme=ColorTheme.DARK)
            server.settings_changed()
            layout = await _receive_type(client, "layout")
            await client.close()
            return layout

        assert _run(test, host=host)["theme"] == "dark"

    def test_the_layout_carries_the_palette_the_font_and_the_language(self, open_mindspace):
        """The window is sent the user's theme by name with the custom theme's colours, the font size and ligatures, and the language."""
        host = _Host(open_mindspace)
        host.settings = UserSettings(
            theme=ColorTheme.CUSTOM, custom_colors={"TEXT_PRIMARY": {"LIGHT": "#000000"}}, font_size=15.0, font_ligatures=False,
            language=LanguageCode.AR,
        )

        async def test(_server, port):
            client = await _connect(port)
            layout = await _receive_type(client, "layout")
            await client.close()
            return layout

        layout = _run(test, host=host)
        assert layout["theme"] == "light"
        assert layout["palette"] == {"theme": "CUSTOM", "custom": {"TEXT_PRIMARY": {"LIGHT": "#000000"}}}
        assert (layout["font_size"], layout["font_ligatures"]) == (15.0, False)
        assert layout["language"] == "AR"

    def test_prompt_markers_are_shown_and_kept_in_the_mindspace_settings(self, open_mindspace):
        """Showing prompt markers is saved in the mindspace's settings, and the layout sent next says they are shown."""
        async def test(_server, port):
            client = await _connect(port)
            before = await _receive_type(client, "layout")
            await client.send(json.dumps({"type": "set_prompt_markers", "visible": True}))
            after = await _receive_type(client, "layout")
            await client.close()
            return before, after

        before, after = _run(test, open_mindspace)
        assert (before["prompt_markers"], after["prompt_markers"]) == (False, True)
        settings = open_mindspace.settings()
        assert settings is not None and settings.prompt_markers_visible is True

    def test_the_tour_is_due_until_the_user_has_seen_it_in_either_window(self, open_mindspace):
        """A user who has not seen the tour is told it is due; one who has seen the Qt desktop's is not."""
        async def test(_server, port):
            client = await _connect(port)
            layout = await _receive_type(client, "layout")
            await client.close()
            return layout

        assert _run(test, host=_Host(open_mindspace))["tour_due"] is True
        assert _run(test, host=_Host(open_mindspace, UserSettings(onboarding_tour_version=1)))["tour_due"] is False

    @pytest.mark.parametrize("status, kept", [("completed", OnboardingTourStatus.COMPLETED), ("skipped", OnboardingTourStatus.SKIPPED)])
    def test_ending_the_tour_is_kept_where_the_qt_desktop_keeps_it(self, open_mindspace, status, kept):
        """Finishing or skipping the tour records it, with the tour's version, in the user's shared settings."""
        host = _Host(open_mindspace)

        async def test(_server, port):
            client = await _connect(port)
            await _receive_type(client, "layout")
            await client.send(json.dumps({"type": "tour_done", "status": status}))
            await client.send(json.dumps({"type": "list_mindspaces"}))
            await _receive_type(client, "mindspaces")
            await client.close()

        _run(test, host=host)
        assert (host.settings.onboarding_tour_status, host.settings.onboarding_tour_version) == (kept, 1)

    def test_a_tour_cannot_end_any_other_way(self, open_mindspace):
        """A tour's end that is neither completed nor skipped is refused, and nothing is recorded."""
        host = _Host(open_mindspace)

        async def test(_server, port):
            client = await _connect(port)
            await _receive_type(client, "layout")
            await client.send(json.dumps({"type": "tour_done", "status": "abandoned"}))
            error = await _receive_type(client, "error")
            await client.close()
            return error

        assert "completed or skipped" in _run(test, host=host)["message"]
        assert host.settings.onboarding_tour_version == 0

    def test_switching_saves_the_shown_tabs_and_opens_the_other_mindspace(self, open_mindspace, tmp_path):
        """Opening another mindspace closes this one with the tabs shown, and sends the new layout."""
        other = self._folder(tmp_path, "other", mindspace=True)
        shown = open_mindspace.contexts().open("preview", title="p", path=open_mindspace.mindspace_path())
        host = _Host(open_mindspace)
        async def test(_server, port):
            client = await _connect(port)
            await _receive_type(client, "layout")
            await client.send(json.dumps({"type": "show", "context_ids": [shown]}))
            await _receive_type(client, "preview")
            await client.send(json.dumps({"type": "open_mindspace", "path": other}))
            layout = await _receive_type(client, "layout")
            await client.close()
            return layout

        layout = _run(test, host=host)
        assert host.closed_with == {0: shown}
        assert (layout["mindspace"], layout["contexts"]) == (other, [])

    def test_a_folder_that_is_not_a_mindspace_is_made_one_only_when_asked(self, open_mindspace, tmp_path):
        """A plain folder is offered back to the window to ask about, and made a mindspace when it says so."""
        plain = self._folder(tmp_path, "plain", mindspace=False)
        asked, layout = _session(open_mindspace, [
            {"type": "open_mindspace", "path": plain},
            {"type": "open_mindspace", "path": plain, "create": True},
        ], ["not_a_mindspace", "layout"])

        assert asked == {"type": "not_a_mindspace", "path": plain}
        assert layout["mindspace"] == plain
        assert os.path.isdir(os.path.join(plain, Mindspace.MINDSPACE_DIR))

    def test_unsaved_work_stops_a_switch(self, open_mindspace, tmp_path):
        """A mindspace is not closed while an editor has unsaved changes."""
        other = self._folder(tmp_path, "other", mindspace=True)
        _modified_editor(open_mindspace)
        reply = _session(open_mindspace, [{"type": "open_mindspace", "path": other}], ["error"])[0]

        assert reply["message"] == "Save or close these tabs first: a.txt"
        assert open_mindspace.mindspace_path() != other

    def test_a_mindspace_that_cannot_be_opened_leaves_the_previous_one_open(self, open_mindspace, tmp_path):
        """If the new mindspace fails to open, the one that was open is opened again."""
        previous = open_mindspace.mindspace_path()
        other = self._folder(tmp_path, "other", mindspace=True)
        host = _Host(open_mindspace)

        def refuse(path: str) -> None:
            if path == other:
                raise MindspaceError("already open elsewhere")

            open_mindspace.open_mindspace(path)

        host.open_mindspace = refuse  # type: ignore[method-assign]

        async def test(_server, port):
            client = await _connect(port)
            await _receive_type(client, "layout")
            await client.send(json.dumps({"type": "open_mindspace", "path": other}))
            error = await _receive_type(client, "error")
            layout = await _receive_type(client, "layout")
            await client.close()
            return error, layout

        error, layout = _run(test, host=host)
        assert "already open elsewhere" in error["message"]
        assert layout["mindspace"] == previous

    def test_a_mindspace_open_in_another_window_is_said_to_be_so(self, open_mindspace, tmp_path):
        """A mindspace another Humbug window holds is refused in words that say so, naming the mindspace."""
        other = self._folder(tmp_path, "DLT", mindspace=True)
        host = _Host(open_mindspace)

        def refuse(path: str) -> None:
            if path == other:
                raise MindspaceAlreadyOpenError(path)

            open_mindspace.open_mindspace(path)

        host.open_mindspace = refuse  # type: ignore[method-assign]

        async def test(_server, port):
            client = await _connect(port)
            await _receive_type(client, "layout")
            await client.send(json.dumps({"type": "open_mindspace", "path": other}))
            error = await _receive_type(client, "error")
            await client.close()
            return error

        error = _run(test, host=host)
        assert error["message"] == (
            "DLT is already open in another Humbug window, so it cannot be opened here.  Close it there first."
        )

    def test_why_the_mindspace_asked_for_at_startup_is_not_open_is_told_to_the_window(self, open_mindspace):
        """A problem opening the mindspace Humbug was started for is sent when the window connects."""
        async def test(server, port):
            server.report_startup_problem("DLT is already open in another Humbug window")
            client = await _connect(port)
            error = await _receive_type(client, "error")
            await client.close()
            return error

        error = _run(test, open_mindspace)
        assert error["message"] == "DLT is already open in another Humbug window"

    def test_any_other_reason_a_mindspace_cannot_be_opened_is_given_with_its_path(self):
        """A failure other than another window holding the mindspace names the path and the failure."""
        message = cannot_open_message("/work/DLT", MindspaceError("Failed to open mindspace: disk full"))

        assert message == "Cannot open the mindspace at /work/DLT: Failed to open mindspace: disk full"

    def test_closing_leaves_no_mindspace_open(self, open_mindspace):
        """Closing the mindspace sends a layout with none open."""
        layout = _session(open_mindspace, [{"type": "close_mindspace"}], ["layout"])[0]

        assert (layout["mindspace"], open_mindspace.has_mindspace()) == ("", False)

    def test_recent_mindspaces_and_folders_can_be_listed(self, open_mindspace, tmp_path):
        """The window can ask for the recent mindspaces, and for the folders in a folder."""
        self._folder(tmp_path, "inner", mindspace=True)
        host = _Host(open_mindspace)
        host.recent = ["/somewhere"]

        async def test(_server, port):
            client = await _connect(port)
            await client.send(json.dumps({"type": "list_mindspaces"}))
            recent = await _receive_type(client, "mindspaces")
            await client.send(json.dumps({"type": "browse_folders", "path": str(tmp_path)}))
            browsed = await _receive_type(client, "folders_browsed")
            await client.send(json.dumps({"type": "browse_folders", "path": "relative"}))
            error = await _receive_type(client, "error")
            await client.close()
            return recent, browsed, error

        recent, browsed, error = _run(test, host=host)
        assert recent["recent"] == ["/somewhere"]
        assert {"name": "inner", "is_mindspace": True} in browsed["entries"]
        assert "relative is not a full path" in error["message"]


class TestPanels:
    """The sidebar panels the window shows."""

    def test_the_shown_panel_is_sent_and_an_unknown_one_refused(self, open_mindspace):
        """Showing the Conversations panel sends its tree; a panel that does not exist is refused."""
        tree, error = _session(open_mindspace, [
            {"type": "panel", "name": "conversations"},
            {"type": "panel", "name": "gossip"},
        ], ["conversations", "error"])

        assert tree["tree"] == []
        assert error["message"] == "There is no 'gossip' panel"

    def test_a_journal_action_on_no_entry_is_refused(self, open_mindspace):
        """Acting on a journal entry that does not exist is answered with an error."""
        reply = _session(
            open_mindspace, [{"type": "journal_action", "action": "compare", "sequence": 5}], ["error"]
        )[0]

        assert reply["message"] == "That change is no longer in the journal"

    def test_the_trash_panel_is_sent_and_acted_on(self, open_mindspace):
        """Showing the Trash panel sends what is in the trash; emptying it is confirmed first, and a bad name refused."""
        listing, confirm, error = _session(open_mindspace, [
            {"type": "panel", "name": "trash"},
            {"type": "trash_action", "action": "empty"},
            {"type": "trash_action", "action": "restore", "name": "../settings.json"},
        ], ["trash", "trash_confirm", "error"])

        assert listing["entries"] == []
        assert confirm["action"] == "empty"
        assert error["message"] == "There is nothing called '../settings.json' in the trash"

    def test_a_search_sends_its_results_with_its_request_id(self, open_mindspace):
        """A search is answered with what it found, tagged with the window's number for it."""
        _write_file(open_mindspace, "notes.md", b"find the needle\n")
        reply = _session(
            open_mindspace, [{"type": "search", "request_id": 7, "query": "needle"}], ["search_results"]
        )[0]

        assert reply["request_id"] == 7
        assert reply["problem"] is None
        assert [group["path"] for group in reply["results"]] == ["notes.md"]

    def test_a_bad_regular_expression_is_explained_instead_of_searched(self, open_mindspace):
        """A search for a regular expression that cannot be compiled is answered with the problem."""
        reply = _session(
            open_mindspace, [{"type": "search", "request_id": 1, "query": "(", "regexp": True}], ["search_results"]
        )[0]

        assert "not a regular expression" in reply["problem"]

    def test_a_search_result_opens_at_its_line_once_shown(self, open_mindspace):
        """Opening a file's search result moves its editor to the line once the window shows the tab."""
        open_mindspace.contexts().register_model_factory(
            "editor", lambda info, parameters: create_editor_context(info, parameters, open_mindspace)
        )
        _write_file(open_mindspace, "notes.md", b"one\ntwo\nthe three\n")

        async def test(_server, port):
            client = await _connect(port)
            await _receive_type(client, "layout")
            await client.send(json.dumps({
                "type": "open_search_result", "kind": "file", "path": "notes.md", "line": 3,
                "message_id": None, "ephemeral": True, "query": "THREE",
            }))
            layout = await _receive_type(client, "layout")
            context_id = layout["contexts"][0]["context_id"]
            await client.send(json.dumps({"type": "show", "context_ids": [context_id]}))
            goto = await _receive_type(client, "editor_goto")
            select = await _receive_type(client, "editor_select")
            await client.close()
            return goto, select

        goto, select = _run(test, open_mindspace)
        assert (goto["line"], goto["column"]) == (3, 5)
        assert (select["line"], select["column"], select["length"]) == (3, 5, 5)


class TestConversationFileActions:
    """Acting on conversations from the Conversations panel."""

    def test_an_action_sends_the_conversations_again(self, open_mindspace):
        """After a folder is made, the shown Conversations panel is sent again with it."""
        os.makedirs(open_mindspace.conversations_dir(), exist_ok=True)
        first, after = _session(open_mindspace, [
            {"type": "panel", "name": "conversations"},
            {"type": "conversation_file_action", "action": "new_folder", "path": "", "name": "Work"},
        ], ["conversations", "conversations"])

        assert first["tree"] == []
        assert [node["name"] for node in after["tree"]] == ["Work"]

    @pytest.mark.parametrize("message, expected", [
        ({"type": "conversation_file_action", "action": "rename"}, "needs an action and a path"),
        ({"type": "conversation_file_action", "action": "delete", "path": "missing.conv"}, "There is no conversation"),
    ])
    def test_an_action_that_cannot_be_done_is_refused(self, open_mindspace, message, expected):
        """A malformed action, or one on a conversation that does not exist, is answered with an error."""
        assert expected in _session(open_mindspace, [message], ["error"])[0]["message"]


class TestBackendActions:
    """The AI Backends page's actions, beyond saving settings."""

    def test_a_backend_s_fetched_models_are_listed(self):
        """Asking for a backend's fetched models is answered with its status and the models that can be removed."""
        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "backend_action", "action": "fetched_models", "backend": "openai"}))
            message = await _receive_type(client, "backend_status")
            await client.close()
            return message

        message = _run(test)
        assert (message["backend"], message["action"], message["state"], message["message"]) == ("openai", "fetched_models", "success", "")
        assert isinstance(message["models"], list)

    @pytest.mark.parametrize("message", [
        {"type": "backend_action", "action": "format_disk", "backend": "openai"},
        {"type": "backend_action", "action": "test"},
        {"type": "backend_action", "action": "test", "backend": "openai", "api_key": 3},
    ])
    def test_a_malformed_backend_action_is_refused(self, message):
        """An unknown action, a missing backend, or a key that is not text is refused."""
        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps(message))
            reply = await _receive_type(client, "error")
            await client.close()
            return reply

        assert _run(test)["message"] == "A backend_action message needs a known action and a backend"


class TestReports:
    """The Mindspace Log, Token Usage and opening a new window, through the server."""

    def test_the_log_and_the_usage_are_sent_and_the_usage_reset(self, open_mindspace):
        """The newest log entries are sent, then the usage, and again with none once it is reset."""
        open_mindspace.update_usage("openai", "small", 10, 5)

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "get_log", "before": None}))
            log = await _receive_type(client, "log")
            await client.send(json.dumps({"type": "get_usage"}))
            usage = await _receive_type(client, "usage")
            await client.send(json.dumps({"type": "reset_usage"}))
            reset = await _receive_type(client, "usage")
            await client.close()
            return log, usage, reset

        log, usage, reset = _run(test, open_mindspace)
        assert log["before"] is None and isinstance(log["entries"], list)
        assert [model["model"] for model in usage["models"]] == ["small"]
        assert reset["models"] == []

    @pytest.mark.parametrize("message, error", [
        ({"type": "get_log", "before": 0}, "A log page starts before a sequence number"),
        ({"type": "get_log", "before": "x"}, "A log page starts before a sequence number"),
        ({"type": "open_in_new_window", "path": "relative/folder"}, "A new window opens a folder, given as an absolute path"),
        ({"type": "open_in_new_window", "path": "/no/such/folder/anywhere"}, "A new window opens a folder, given as an absolute path"),
    ])
    def test_a_malformed_request_is_refused(self, open_mindspace, message, error):
        """A log page before something that is not a sequence number, or a new window for no folder, is refused."""
        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps(message))
            reply = await _receive_type(client, "error")
            await client.close()
            return reply

        assert _run(test, open_mindspace)["message"] == error


class TestMindspaceSettings:
    """Reading and changing the open mindspace's settings from the window."""

    def test_settings_are_sent_and_a_change_is_saved(self, open_mindspace):
        """The mindspace's settings are sent on request, and a change is saved to the mindspace and sent back."""
        async def test(_server, port):
            client = await _connect(port)
            await _receive_type(client, "layout")
            await client.send(json.dumps({"type": "get_mindspace_settings"}))
            offered = (await _receive_type(client, "mindspace_settings"))["settings"]
            changed = {
                **offered,
                "tab_size": 2,
                "tools": {tool["name"]: tool["enabled"] for tool in offered["tools"]},
                "ai": offered["ai"]["settings"],
            }
            await client.send(json.dumps({"type": "set_mindspace_settings", "settings": changed}))
            saved = (await _receive_type(client, "mindspace_settings"))["settings"]
            await client.close()
            return offered, saved

        offered, saved = _run(test, open_mindspace)
        assert offered["tab_size"] == 4
        assert saved["tab_size"] == 2
        assert open_mindspace.settings().tab_size == 2

    def test_settings_that_cannot_be_offered_are_refused(self, open_mindspace):
        """Settings the window could not have chosen are not saved, and the mindspace keeps its own."""
        reply = _session(open_mindspace, [{"type": "set_mindspace_settings", "settings": {"tab_size": 99}}], ["error"])[0]

        assert reply["message"].startswith("The mindspace settings were not saved")
        assert open_mindspace.settings().tab_size == 4


class TestUserSettings:
    """Reading and changing the user's settings from the window."""

    def test_settings_are_sent_and_changed(self, open_mindspace):
        """The settings are sent on request, and a change is saved and sent back, with the theme in the layout."""
        host = _Host(open_mindspace)

        async def test(server, port):
            client = await _connect(port)
            await _receive_type(client, "layout")
            await client.send(json.dumps({"type": "get_user_settings"}))
            offered = (await _receive_type(client, "user_settings"))["settings"]
            offered["theme"] = "LIGHT"
            offered["backends"] = []
            await client.send(json.dumps({"type": "set_user_settings", "settings": offered}))
            saved = (await _receive_type(client, "user_settings"))["settings"]
            server.settings_changed()
            layout = await _receive_type(client, "layout")
            await client.close()
            return saved, layout

        saved, layout = _run(test, host=host)
        assert saved["theme"] == "LIGHT"
        assert host.settings.theme == ColorTheme.LIGHT
        assert layout["theme"] == "light"

    def test_settings_that_cannot_be_offered_are_refused(self, open_mindspace):
        """Settings the window could not have chosen are not saved."""
        reply = _session(open_mindspace, [{"type": "set_user_settings", "settings": {"theme": "NEON"}}], ["error"])[0]

        assert reply["message"].startswith("The settings were not saved: Unknown theme")


class TestTheme:
    """Changing the theme from the window's View menu."""

    def test_a_theme_is_set_and_an_unknown_one_refused(self, open_mindspace):
        """A theme from the menu becomes the user's theme; a name that is not a theme is refused."""
        host = _Host(open_mindspace)

        async def test(_server, port):
            client = await _connect(port)
            await _receive_type(client, "layout")
            await client.send(json.dumps({"type": "set_theme", "theme": "DARK"}))
            await client.send(json.dumps({"type": "set_theme", "theme": "NEON"}))
            error = await _receive_type(client, "error")
            await client.close()
            return error

        error = _run(test, host=host)
        assert host.settings.theme == ColorTheme.DARK
        assert error["message"] == "There is no 'NEON' theme"

    def test_the_colour_picker_s_colours_are_saved_and_bad_ones_refused(self, open_mindspace):
        """The colour picker's theme, colours and saved themes are saved and sent back; colours it could not choose are refused."""
        host = _Host(open_mindspace)
        colours = {
            "theme": "CUSTOM",
            "custom_colors": {"TEXT_PRIMARY": {"DARK": "#ffffff"}},
            "saved_color_themes": {"Mine": {"TEXT_PRIMARY": {"DARK": "#ffffff"}}},
            "active_custom_theme_name": "Mine",
        }

        async def test(_server, port):
            client = await _connect(port)
            await _receive_type(client, "layout")
            await client.send(json.dumps({"type": "set_colours", "colours": colours}))
            settings = await _receive_type(client, "user_settings")
            await client.send(json.dumps({"type": "set_colours", "colours": {**colours, "custom_colors": {"TEXT_PRIMARY": {"DARK": "white"}}}}))
            error = await _receive_type(client, "error")
            await client.close()
            return settings, error

        settings, error = _run(test, host=host)
        assert (host.settings.theme, host.settings.active_custom_theme_name) == (ColorTheme.CUSTOM, "Mine")
        assert settings["settings"]["custom_colors"] == {"TEXT_PRIMARY": {"DARK": "#ffffff"}}
        assert error["message"].startswith("The colours were not saved:")


class TestFileActions:
    """The Files panel's actions, through the server."""

    def test_a_new_file_is_listed_at_once_and_a_bad_request_refused(self, open_mindspace):
        """Making a file sends the open folders again with it; a malformed request is refused."""
        open_mindspace.contexts().register_model_factory(
            "editor", lambda info, parameters: create_editor_context(info, parameters, open_mindspace)
        )

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps({"type": "list_folders", "paths": [""]}))
            await _receive_type(client, "folder")
            await client.send(json.dumps({"type": "file_action", "action": "new_file", "path": "", "name": "a.md"}))
            listing = await _receive_type(client, "folder")
            await client.send(json.dumps({"type": "file_action", "action": "delete"}))
            error = await _receive_type(client, "error")
            await client.close()
            return listing, error

        listing, error = _run(test, open_mindspace)
        assert "a.md" in [entry["name"] for entry in listing["entries"]]
        assert error["message"] == "A file_action message needs an action and a path"


class TestQuickSwitcher:
    """The Quick Switcher, through the server."""

    def test_a_query_is_answered_and_a_malformed_one_refused(self, open_mindspace):
        """A query gets the matching entries; one without its flags is refused."""
        with open(os.path.join(open_mindspace.mindspace_path(), "notes.md"), "w", encoding="utf-8") as f:
            f.write("x")

        async def test(_server, port):
            client = await _connect(port)
            await client.receive()
            await client.send(json.dumps(
                {
                    "type": "quick_switcher", "query": "notes", "commands": [],
                    "goto_line": False, "fresh": True, "files_only": False,
                }
            ))
            results = await _receive_type(client, "quick_switcher_results")
            await client.send(json.dumps({"type": "quick_switcher", "query": "notes"}))
            error = await _receive_type(client, "error")
            await client.close()
            return results, error

        results, error = _run(test, open_mindspace)
        assert results["entries"][0]["title"] == "notes.md"
        assert error["message"] == "A quick_switcher message needs a query, commands and flags"
