import asyncio
import base64
import binascii
import dataclasses
import hmac
import json
import logging
import mimetypes
import os
import subprocess
import sys
import webbrowser
from collections.abc import Callable, Coroutine
from typing import Any, Protocol, TypeGuard
from urllib.parse import parse_qs, urlsplit

from ai import AIManager
from ai_tool import AIToolManager
from context.context_registry import ContextEvent
from conversation_context.conversation_context import ConversationContext
from diff_context.diff_context import DiffContext
from editor_context.editor_context import EditorContext
from mindspace.mindspace_log_level import MindspaceLogLevel
from mindspace.mindspace import Mindspace
from mindspace.journal_entry import JournalActor
from mindspace.mindspace_error import MindspaceAlreadyOpenError, MindspaceError
from preview_context.preview_content import IMAGE_EXTENSIONS
from preview_context.preview_context import PreviewContext, follow_preview_link
from preview_context.preview_error import PreviewIOError
from terminal_context.terminal_context import TerminalContext
from user.color_theme import ColorTheme
from user.onboarding_tour_status import OnboardingTourStatus
from user.user_settings import UserSettings
from user.user_settings_store import UserError
from version import CURRENT_VERSION

from ui.attachments import Attachments
from ui.message_actions import MessageActions
from ui.backend_actions import BackendActions
from ui.mindspace_reports import UsageRecorder, log_page, usage_report
from ui.conversation_settings import settings_from_window, settings_options
from ui.conversation_actions import ConversationActions
from ui.conversation_activity import ConversationActivity, conversation_activity
from ui.file_actions import FileActions
from ui.conversation_panel import ConversationPanel, conversation_file
from ui.folder_browser import browse_folders
from ui.git_summary import GitSummary
from ui.folder_listing import list_folder, mindspace_file
from ui.quick_switch import QuickSwitch
from ui.remote_conversation_view import RemoteConversationView
from ui.remote_diff_view import RemoteDiffView
from ui.remote_editor_view import RemoteEditorView
from ui.remote_preview_view import RemotePreviewView
from ui.remote_terminal_view import RemoteTerminalView
from ui.ui_file_watcher import UIFileWatcher
from ui.journal_panel import JournalPanel
from ui.mindspace_settings_form import mindspace_settings_for_window, mindspace_settings_from_window
from ui.trash_panel import TrashPanel
from ui.search_results import match_span, pattern_problem, search_mindspace
from ui.ui_tabs import UITabs
from ui.user_settings_form import changes_from_window, colours_from_window, settings_for_window
from ui.vcs_panel import VCSPanel
from ui.window_theme import window_theme
from ui.websocket import WebSocket, WebSocketClosed, accept_key


LOOPBACK_HOST = "127.0.0.1"
WEBSOCKET_PATH = "/ws"
IMAGE_PATH = "/image"
MAX_IMAGE_SIZE = 50 * 1024 * 1024
MAX_REQUEST_SIZE = 8192
REQUEST_TIMEOUT = 10.0
TAB_MESSAGES = (
    "open_path", "open_conversation", "open_diff", "open_search_result",
    "new_tab", "focus_tab", "keep_tab", "move_tab", "arrange_tab", "close_tab",
)
SEARCH_OPTIONS = ("case_sensitive", "whole_word", "regexp", "include_hidden")
MINDSPACE_MESSAGES = ("list_mindspaces", "browse_folders", "open_mindspace", "close_mindspace")
MAX_TERMINAL_SIZE = 1000
ALLOWED_HOSTS = frozenset({"127.0.0.1", "localhost"})



# The version of the tour the window gives, the same as the Qt desktop's (its CURRENT_TOUR_VERSION), so a
# user who has seen either tour is not shown the other.  Both raise it together when the tour changes.
TOUR_VERSION = 1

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


def _is_terminal_size(value: Any) -> TypeGuard[int]:
    """Return True if a value is a number of rows or columns a terminal can have."""
    return isinstance(value, int) and not isinstance(value, bool) and 1 <= value <= MAX_TERMINAL_SIZE


class RemoteView(Protocol):
    """A context shown in the window, attached to its model while it is shown."""

    def show(self) -> None:
        """Attach to the model and send the window what it needs to draw the context."""

    def hide(self) -> None:
        """Detach from the model and stop whatever keeps the window up to date."""


class Panel(Protocol):
    """A sidebar panel the server keeps the window's copy of current while the window shows it."""

    def start(self) -> None:
        """Send the window the panel's content, and again whenever it changes."""

    def stop(self) -> None:
        """Stop following what the panel shows."""


class UIHost(Protocol):
    """What the server needs of the backend: its mindspace, the user's settings, and opening and closing mindspaces."""

    def mindspace(self) -> Mindspace:
        """Return the mindspace model, which is the same object whichever mindspace is open."""

    def user_settings(self) -> UserSettings:
        """Return the user's settings."""

    def update_user_settings(self, **fields: object) -> None:
        """Change some of the user's settings, raising UserError if they cannot be saved."""

    def recent_mindspaces(self) -> list[str]:
        """Return the mindspaces opened recently, most recent first, leaving out the open one."""

    def is_mindspace(self, path: str) -> bool:
        """Return True if a folder is a mindspace."""

    def create_mindspace(self, path: str) -> None:
        """Make a folder a mindspace."""

    def open_mindspace(self, path: str) -> None:
        """Open a mindspace and restore the contexts it had open."""

    def close_mindspace(self, current_by_column: dict[int, str]) -> None:
        """Save the open contexts and close the mindspace."""


class UIServer:
    """
    Serves the open mindspace's contexts to one client at a time over a WebSocket.

    The server listens only on the loopback interface, and accepts a connection only
    when it presents the token the server was started with.  The client is sent the
    layout of the open contexts when it connects, and again whenever the layout
    changes.  The client says which contexts it is showing, and the server attaches
    a view to each of their models, which sends the client what it needs to show
    that context.  See ADR-0027.
    """

    def __init__(self, host: UIHost, token: str, file_watcher: UIFileWatcher) -> None:
        """
        Prepare a server for a mindspace's contexts.

        Args:
            host: The backend, with the mindspace that is open, if one is.
            token: The secret a client must present to connect.
            file_watcher: Watches the files the shown contexts depend on.
        """
        self._host = host
        mindspace = host.mindspace()
        self._mindspace = mindspace
        self._registry = mindspace.contexts()
        self._token = token
        self._file_watcher = file_watcher
        self._startup_problem: str | None = None
        self._views: dict[str, RemoteView] = {}
        self._tabs = UITabs(mindspace)
        self._usage = UsageRecorder(mindspace)
        self._activity = ConversationActivity(mindspace.contexts(), self._queue_layout)
        self._conversation_panel = ConversationPanel(mindspace, file_watcher, host.user_settings, self._queue)
        self._conversation_actions = ConversationActions(mindspace, self._tabs, self._queue)
        self._file_actions = FileActions(mindspace, self._tabs, self._queue)
        self._attachments = Attachments(mindspace, self._queue)
        self._message_actions = MessageActions(self._tabs, self._attachments, self._queue, self._resend_conversation)
        self._git_summary = GitSummary(file_watcher, self._queue)
        self._quick_switch = QuickSwitch(mindspace, self._tabs, self._when_shown, self._queue)
        self._journal_panel = JournalPanel(mindspace, file_watcher, self._tabs, self._queue)
        self._trash_panel = TrashPanel(mindspace, file_watcher, self._tabs, self._queue)
        self._panels: dict[str, Panel] = {
            "conversations": self._conversation_panel,
            "vcs": VCSPanel(mindspace, file_watcher, self._queue),
            "journal": self._journal_panel,
            "trash": self._trash_panel,
        }
        self._panel: str | None = None
        self._arrivals: dict[str, Callable[[], object]] = {}
        self._shown_ids: list[str] = []
        self._folders: dict[str, tuple[str, Callable[[str], None]]] = {}
        self._actions: set[asyncio.Task] = set()
        self._backend_actions = BackendActions(host.user_settings)
        self._quit = asyncio.Event()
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
        self._tabs.start()
        self._usage.start()
        self._activity.start()
        self._server = await asyncio.start_server(self._handle_connection, LOOPBACK_HOST, port)
        return self._server.sockets[0].getsockname()[1]

    async def wait_for_quit(self) -> None:
        """Wait until the user has asked to quit, and nothing that would lose work is left."""
        await self._quit.wait()

    async def close(self) -> None:
        """Stop listening and close the client's connection, if there is one."""
        if self._client is not None:
            await self._client.close()

        if self._server is not None:
            self._server.close()
            await self._server.wait_closed()
            self._server = None

        self._tabs.stop()
        self._usage.stop()
        self._activity.stop()

    def report_startup_problem(self, message: str) -> None:
        """Tell the window, once it connects, why the mindspace Humbug was started for is not open."""
        self._startup_problem = message

    def settings_changed(self) -> None:
        """Send the window what the user's settings decide: its colours, in the layout, and the order of files."""
        if self._client is None:
            return

        self._queue_layout()
        self._conversation_panel.resend()
        for path in self._folders:
            self._send_folder(path)

    def current_by_column(self) -> dict[int, str]:
        """
        Return the tab the window last showed in each column, to be saved with the session.

        Before the window has said what it shows, this is what the session was
        restored with.
        """
        if not self._shown_ids:
            return self._registry.get_current_by_column()

        current: dict[int, str] = {}
        for context_id in self._shown_ids:
            info = self._registry.get(context_id)
            if info is not None:
                current[info.column] = context_id

        return current

    async def _handle_connection(self, reader: asyncio.StreamReader, writer: asyncio.StreamWriter) -> None:
        """
        Answer one connection's request.

        A request for an image is answered with the image.  A request to open a
        WebSocket is answered with the handshake and, if it is accepted, served
        until it closes.
        """
        try:
            path, query, headers = await asyncio.wait_for(self._read_request(reader), REQUEST_TIMEOUT)
            if path == IMAGE_PATH:
                body, content_type = self._read_image(query)
                writer.write(
                    "HTTP/1.1 200 OK\r\n"
                    f"Content-Type: {content_type}\r\n"
                    f"Content-Length: {len(body)}\r\n"
                    "Cache-Control: no-store\r\n"
                    "X-Content-Type-Options: nosniff\r\n"
                    "Connection: close\r\n\r\n".encode("ascii") + body
                )
                await self._close_writer(writer)
                return

            if path != WEBSOCKET_PATH:
                raise HandshakeRejected(404, "Not Found")

            key = self._websocket_key(headers)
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

    async def _read_request(self, reader: asyncio.StreamReader) -> tuple[str, dict[str, list[str]], dict[str, str]]:
        """
        Read a connection's request, and check it is a GET from this machine with the token.

        The request line is never logged, because its query carries the token.

        Returns:
            The request's path, its query, and its headers keyed by lower-case name.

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
        query = parse_qs(target.query)
        tokens = query.get("token", [])
        if len(tokens) != 1 or not hmac.compare_digest(tokens[0].encode("utf-8"), self._token.encode("utf-8")):
            raise HandshakeRejected(401, "Unauthorized")

        return target.path, query, headers

    @staticmethod
    def _websocket_key(headers: dict[str, str]) -> str:
        """
        Check a request asks to open a WebSocket the server can speak.

        Args:
            headers: The request's headers, keyed by lower-case name.

        Returns:
            The client's Sec-WebSocket-Key.

        Raises:
            HandshakeRejected: The request is not a usable WebSocket handshake.
        """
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

        self._registry.register_callback(ContextEvent.CLOSED, self._on_context_closed)
        sender = asyncio.create_task(self._send_outgoing(client))
        self._logger.info("Client connected")
        self._queue_layout()
        self._follow_git()
        if self._startup_problem is not None:
            self._queue({"type": "error", "message": self._startup_problem})
            self._startup_problem = None

        try:
            while True:
                message = await client.receive()
                self._handle_message(message)

        except WebSocketClosed:
            pass

        finally:
            for event in ContextEvent:
                self._registry.unregister_callback(event, self._on_layout_changed)

            self._registry.unregister_callback(ContextEvent.CLOSED, self._on_context_closed)
            self._show([])
            self._watch_folders([])
            self._show_panel(None)
            self._git_summary.follow("")
            sender.cancel()
            self._client = None
            self._logger.info("Client disconnected")

    def _handle_message(self, message: str) -> None:
        """
        Act on a message from the client, answering with an error if it cannot.

        Args:
            message: The message text.
        """
        try:
            data = json.loads(message)

        except json.JSONDecodeError:
            data = None

        if not isinstance(data, dict):
            self._queue({"type": "error", "message": "Unknown message type: None"})
            return

        message_type = data.get("type")
        if message_type == "show":
            context_ids = data.get("context_ids")
            if not isinstance(context_ids, list) or not all(isinstance(context_id, str) for context_id in context_ids):
                self._queue({"type": "error", "message": "A show message needs a list of context IDs"})
                return

            self._shown_ids = context_ids
            self._show(context_ids)
            return

        if message_type in TAB_MESSAGES:
            self._tab_message(message_type, data)
            return

        if message_type in MINDSPACE_MESSAGES:
            self._mindspace_message(message_type, data)
            return

        if message_type == "panel":
            name = data.get("name")
            if name is not None and name not in self._panels:
                self._queue({"type": "error", "message": f"There is no {name!r} panel"})
                return

            self._show_panel(name)
            return

        if message_type == "journal_action":
            self._journal_action(data)
            return

        if message_type == "quit":
            self._quit_message(data.get("choice"))
            return

        if message_type == "trash_action":
            self._trash_action(data)
            return

        if message_type == "set_theme":
            self._set_theme(data.get("theme"))
            return

        if message_type == "tour_done":
            self._tour_done(data.get("status"))
            return

        if message_type == "set_colours":
            self._set_colours(data)
            return

        if message_type in ("get_user_settings", "set_user_settings"):
            self._user_settings_message(message_type, data)
            return

        if message_type == "set_prompt_markers":
            self._set_prompt_markers(data.get("visible"))
            return

        if message_type in ("get_mindspace_settings", "set_mindspace_settings"):
            self._mindspace_settings_message(message_type, data)
            return

        if message_type == "backend_action":
            self._backend_action(data)
            return

        if message_type in ("get_log", "get_usage", "reset_usage"):
            self._report(message_type, data)
            return

        if message_type == "open_in_new_window":
            self._open_in_new_window(data.get("path"))
            return

        if message_type == "file_action":
            self._file_action(data)
            return

        if message_type in ("quick_switcher", "quick_switcher_pick"):
            self._quick_switcher_message(message_type, data)
            return

        if message_type == "conversation_file_action":
            self._conversation_file_action(data)
            return

        if message_type == "search":
            self._search(data)
            return

        if message_type == "list_folders":
            paths = data.get("paths")
            if not isinstance(paths, list) or not all(isinstance(path, str) for path in paths):
                self._queue({"type": "error", "message": "A list_folders message needs a list of folder paths"})
                return

            self._watch_folders(paths)
            return

        if message_type == "conversation_action":
            self._conversation_action(data)
            return

        if message_type in ("editor_edit", "editor_cursor", "editor_save", "editor_save_as"):
            self._editor_message(message_type, data)
            return

        if message_type in ("terminal_key", "terminal_paste", "terminal_resize"):
            self._terminal_message(message_type, data)
            return

        if message_type == "open_link":
            context_id = data.get("context_id")
            url = data.get("url")
            if not isinstance(context_id, str | None) or not isinstance(url, str):
                self._queue({"type": "error", "message": "An open_link message needs a URL, and a context ID if it has one"})
                return

            # A link with no tab, such as About's, is from the window itself, and only ever a web link.
            if context_id is None:
                self._open_web_link(url)
                return

            self._open_link(context_id, url)
            return

        self._queue({"type": "error", "message": f"Unknown message type: {message_type!r}"})

    def _conversation_action(self, data: dict[str, Any]) -> None:
        """
        Do what the user asked of a conversation: send a prompt, answer a tool call, or stop the turn.

        Args:
            data: The message, naming the conversation, the action, and what the action needs.
        """
        context_id = data.get("context_id")
        model = self._registry.get_model(context_id, ConversationContext) if isinstance(context_id, str) else None
        if model is None:
            self._queue({"type": "error", "message": "A conversation action needs an open conversation"})
            return

        action = data.get("action")
        text = data.get("text")
        enabled = data.get("enabled")
        message_id = data.get("message_id")
        if action in ("fork", "delete", "edit", "regenerate") and isinstance(message_id, str):
            try:
                turn = self._message_actions.act(model, action, message_id, data.get("confirmed") is True)

            except ValueError as e:
                self._queue({"type": "error", "message": str(e)})
                return

            if turn is not None:
                self._run(turn)

        elif action == "cancel_edit":
            self._attachments.take(model.context_id())

        elif action == "submit" and isinstance(text, str) and (text.strip() or self._attachments.has(model.context_id())):
            # An edited prompt replaces itself and everything after it, as the Qt desktop's edit does.
            edit_from = data.get("edit_from")
            if isinstance(edit_from, str):
                try:
                    self._message_actions.truncate(model, edit_from, "Human edited a prompt")

                except ValueError as e:
                    self._queue({"type": "error", "message": str(e)})
                    return

            # Each attached file is kept in the conversation's history, which the prompt refers to.
            history = model.ai_transcript_conversation().get_conversation_history()
            guids = [history.add_attachment(content, name, "file") for name, content in self._attachments.take(model.context_id())]
            self._run(model.submit(text.strip(), attachment_guids=guids or None))

        elif action == "attach" and isinstance(data.get("path"), str):
            self._attach(model, data["path"], data.get("confirmed") is True)

        elif action == "detach" and isinstance(data.get("attachment_id"), str):
            self._attachments.remove(model.context_id(), data["attachment_id"])

        elif action == "approve":
            self._run(model.approve_tool_call())

        elif action == "reject" and isinstance(text, str):
            self._run(model.reject_tool_call(text or "User rejected tool call"))

        elif action == "unsure":
            self._run(model.answer_unsure())

        elif action == "interrupt_wait":
            self._run(model.interrupt_wait())

        elif action == "get_settings":
            self._queue({
                "type": "conversation_settings",
                "context_id": context_id,
                **settings_options(model.ai_transcript_conversation().conversation_settings(), AIManager().get_backends()),
            })

        elif action == "set_settings" and isinstance(data.get("all"), bool):
            self._set_conversation_settings(model, data.get("settings"), data["all"])

        elif action == "retry":
            self._run(self._retry(model.context_id(), model))

        elif action == "cancel":
            model.cancel()

        elif action == "auto_approve" and isinstance(enabled, bool):
            model.set_auto_approve_file_changes(enabled)

        else:
            self._queue({"type": "error", "message": f"Unknown conversation action: {action!r}"})
            return

        self._queue_layout()

    def _attach(self, model: ConversationContext, path: str, confirmed: bool) -> None:
        """
        Attach a file to a conversation's next prompt, recording it in the interaction log as the Qt desktop does.

        Args:
            model: The conversation.
            path: The file: absolute, or relative to the mindspace.
            confirmed: Whether the user has agreed to attach a large file.
        """
        try:
            attached = self._attachments.attach(model.context_id(), path, confirmed)

        except ValueError as e:
            self._queue({"type": "error", "message": str(e)})
            return

        if attached is not None:
            model.record_interaction(f"Human attached file to conversation: '{attached}'")

    def _editor_message(self, message_type: str, data: dict[str, Any]) -> None:
        """
        Act on what the window reports of an editor it shows: an edit, where its cursor is, or a request to save.

        Args:
            message_type: What the window reports.
            data: The message.
        """
        context_id = data.get("context_id")
        view = self._views.get(context_id) if isinstance(context_id, str) else None
        if not isinstance(view, RemoteEditorView):
            self._queue({"type": "error", "message": "Editor messages need an editor the window is showing"})
            return

        if message_type == "editor_save":
            problem = view.save()
            if problem is not None:
                self._queue({"type": "error", "message": problem})

            return

        if message_type == "editor_save_as":
            path = data.get("path")
            if not isinstance(path, str) or not path.strip():
                self._queue({"type": "error", "message": "Save As needs a file name"})
                return

            try:
                problem = self._save_editor_as(str(context_id), view, path.strip(), data.get("confirmed") is True)

            except MindspaceError as e:
                problem = str(e)

            if problem is not None:
                self._queue({"type": "error", "message": problem})

            return

        if message_type == "editor_cursor":
            cursor = data.get("cursor")
            if isinstance(cursor, dict):
                view.report_cursor(cursor)

            return

        version, start, end, text = data.get("version"), data.get("start"), data.get("end"), data.get("text")
        if not (
            isinstance(version, int) and isinstance(start, int) and isinstance(end, int) and isinstance(text, str)
        ):
            self._queue({"type": "error", "message": "An editor edit needs a version, a range and its text"})
            return

        view.edit(version, start, end, text)

    def _terminal_message(self, message_type: str, data: dict[str, Any]) -> None:
        """
        Pass what the user does in a terminal the window shows to it: a key, a paste, or a new size.

        Args:
            message_type: What the user did.
            data: The message.
        """
        context_id = data.get("context_id")
        view = self._views.get(context_id) if isinstance(context_id, str) else None
        if not isinstance(view, RemoteTerminalView):
            self._queue({"type": "error", "message": "Terminal messages need a terminal the window is showing"})
            return

        if message_type == "terminal_key":
            key, ctrl, alt, shift = data.get("key"), data.get("ctrl"), data.get("alt"), data.get("shift")
            if isinstance(key, str) and isinstance(ctrl, bool) and isinstance(alt, bool) and isinstance(shift, bool):
                view.key(key, ctrl, alt, shift)
                return

        elif message_type == "terminal_paste":
            text = data.get("text")
            if isinstance(text, str):
                view.paste(text)
                return

        else:
            rows, cols = data.get("rows"), data.get("cols")
            if _is_terminal_size(rows) and _is_terminal_size(cols):
                view.resize(rows, cols)
                return

        self._queue({"type": "error", "message": f"A {message_type} message is missing what it needs"})

    def _editor_indent(self) -> str:
        """Return what the Tab key inserts in an editor, as the mindspace's settings say."""
        settings = self._mindspace.settings()
        if settings is None or settings.use_soft_tabs:
            return " " * (settings.tab_size if settings is not None else 4)

        return "\t"

    def _set_conversation_settings(self, model: ConversationContext, value: Any, apply_to_all: bool) -> None:
        """
        Change a conversation's settings to those the user chose, or make them every open conversation's.

        Settings applied to all are also saved as the mindspace's default, as the
        Qt desktop's settings dialog does.

        Args:
            model: The conversation the settings were chosen in.
            value: The settings as the window sent them.
            apply_to_all: Whether to apply them to every open conversation and the default.
        """
        settings = settings_from_window(value, AIManager().get_backends())
        if settings is None:
            self._queue({"type": "error", "message": "Those settings are not ones this conversation can use"})
            return

        if apply_to_all:
            self._mindspace.apply_ai_settings_to_all(settings)

        else:
            model.update_conversation_settings(settings)

    def _resend_conversation(self, context_id: str) -> None:
        """Send the window a conversation whole again, if it shows it, once messages are taken from it."""
        view = self._views.get(context_id)
        if isinstance(view, RemoteConversationView):
            view.send_conversation()

    async def _retry(self, context_id: str, model: ConversationContext) -> None:
        """Try a conversation's failed turn again, and show the window the conversation without the failed attempt."""
        if not await model.retry():
            return

        view = self._views.get(context_id)
        if isinstance(view, RemoteConversationView):
            view.send_conversation()

    def _run(self, action: Coroutine[Any, Any, None]) -> None:
        """Run an action the user asked for, keeping it alive until it finishes."""
        task = asyncio.create_task(action)
        self._actions.add(task)
        task.add_done_callback(self._actions.discard)

    def _open_link(self, context_id: str, url: str) -> None:
        """
        Follow a link the user clicked in a preview or a conversation.

        A preview's link to a path is shown in a preview.  A web link, from
        either, is opened in the system's browser.

        Args:
            context_id: The preview or conversation the link is in.
            url: The link's target.
        """
        if self._registry.get_model(context_id, ConversationContext) is not None:
            self._open_web_link(url)
            return

        model = self._registry.get_model(context_id, PreviewContext)
        if model is None:
            self._queue({"type": "error", "message": "Links can only be followed from a preview or a conversation"})
            return

        try:
            if not follow_preview_link(model, url, self._registry, context_id):
                self._open_web_link(url)

        except PreviewIOError as e:
            self._queue({"type": "error", "message": str(e)})

    def _open_web_link(self, url: str) -> None:
        """
        Open a web link in the system's browser.

        A link with no scheme is taken to be a web address, as the Qt desktop
        takes it.  Only http and https links are opened: any other scheme could
        start whatever program the system has registered for it.

        The browser is the one on the machine the server runs on, which is
        always the window's while the server listens only on the loopback
        interface.

        Args:
            url: The link's target.
        """
        if "://" not in url and ":" not in url.split("/", 1)[0]:
            url = "https://" + url

        parts = urlsplit(url)
        if parts.scheme.lower() not in ("http", "https") or not parts.netloc:
            self._queue({"type": "error", "message": f"Only web links can be opened: {url}"})
            return

        self._run(asyncio.to_thread(self._open_in_browser, url))

    @staticmethod
    def _open_in_browser(url: str) -> None:
        """Open a URL in the system's browser, without waiting for it."""
        webbrowser.open(url)

    def _read_image(self, query: dict[str, list[str]]) -> tuple[bytes, str]:
        """
        Read an image file in the mindspace for a preview to show.

        Only images inside the mindspace are served, never anything under
        .humbug, by the same rule the AI's tools are held to.

        Args:
            query: The request's query, naming the image's path.

        Returns:
            The image's bytes and content type.

        Raises:
            HandshakeRejected: The path is not an image the window may show, or
                cannot be read.
        """
        paths = query.get("path", [])
        if len(paths) != 1:
            raise HandshakeRejected(400, "Bad Request")

        try:
            path, _ = self._mindspace.resolve_tool_path(paths[0])

        except MindspaceError as e:
            raise HandshakeRejected(403, "Forbidden") from e

        if os.path.splitext(path)[1].lower() not in IMAGE_EXTENSIONS:
            raise HandshakeRejected(403, "Forbidden")

        try:
            if os.path.getsize(path) > MAX_IMAGE_SIZE:
                raise HandshakeRejected(413, "Content Too Large")

            with open(path, "rb") as f:
                body = f.read()

        except OSError as e:
            raise HandshakeRejected(404, "Not Found") from e

        return body, mimetypes.guess_type(path)[0] or "application/octet-stream"

    def _mindspace_message(self, message_type: str, data: dict[str, Any]) -> None:
        """
        List, browse for, open or close mindspaces, as the user asked.

        Args:
            message_type: What the user asked for.
            data: The message.
        """
        if message_type == "list_mindspaces":
            self._queue({"type": "mindspaces", "recent": self._host.recent_mindspaces()})
            return

        if message_type == "close_mindspace":
            self._switch_mindspace(None, False)
            return

        path = data.get("path")
        if not isinstance(path, str):
            self._queue({"type": "error", "message": f"A {message_type} message needs a path"})
            return

        if message_type == "browse_folders":
            try:
                self._queue({"type": "folders_browsed", **browse_folders(path, self._host.is_mindspace)})

            except (OSError, ValueError) as e:
                self._queue({"type": "error", "message": f"Cannot show the folders in {path}: {e}"})

            return

        create = data.get("create")
        self._switch_mindspace(path, create is True)

    def _switch_mindspace(self, path: str | None, create: bool) -> None:
        """
        Close the open mindspace, if one is, and open another, if one is named.

        Nothing is closed while a tab would lose unsaved changes or stop a
        responding conversation.  A folder that is not a mindspace is made one only
        when the window says so: otherwise the window is sent `not_a_mindspace`,
        to ask the user.  If the new mindspace cannot be opened, the one that was
        open is opened again.

        Args:
            path: The mindspace to open, or None to close the open one.
            create: Whether to make the folder a mindspace if it is not one.
        """
        previous = self._mindspace.mindspace_path() if self._mindspace.has_mindspace() else None
        target = None if path is None else os.path.normpath(os.path.abspath(os.path.expanduser(path)))
        if target is not None:
            if previous is not None and os.path.realpath(target) == os.path.realpath(previous):
                return

            if not os.path.isdir(target):
                self._queue({"type": "error", "message": f"There is no folder at {target}"})
                return

            if not self._host.is_mindspace(target) and not create:
                self._queue({"type": "not_a_mindspace", "path": target})
                return

        blocking = self._tabs.blocking_titles()
        if blocking:
            self._queue({
                "type": "error",
                "message": "Save or close these tabs first: " + ", ".join(blocking),
            })
            return

        panel = self._panel
        if previous is not None:
            current = self.current_by_column()
            self._show([])
            self._shown_ids = []
            self._watch_folders([])
            self._show_panel(None)
            self._arrivals = {}
            self._host.close_mindspace(current)

        if target is not None:
            try:
                if not self._host.is_mindspace(target):
                    self._host.create_mindspace(target)

                self._host.open_mindspace(target)

            except MindspaceError as e:
                self._queue({"type": "error", "message": cannot_open_message(target, e)})
                if previous is not None:
                    self._reopen(previous)

        if self._mindspace.has_mindspace():
            self._show_panel(panel)

        self._follow_git()
        self._queue_layout()

    def _reopen(self, path: str) -> None:
        """Open again the mindspace that was open before a switch that failed."""
        try:
            self._host.open_mindspace(path)

        except MindspaceError as e:
            self._logger.error("Could not reopen the mindspace at %s: %s", path, str(e))

    def _follow_git(self) -> None:
        """Follow the open mindspace's repository for the status bar, or none with no mindspace open."""
        self._git_summary.follow(self._mindspace.mindspace_path() if self._mindspace.has_mindspace() else "")

    def _show_panel(self, name: str | None) -> None:
        """
        Make the panel the window shows the one the server keeps current.

        With no mindspace open, no panel is kept current, but the window's
        choice is remembered for when one opens.
        """
        if self._panel is not None and self._mindspace.has_mindspace():
            self._panels[self._panel].stop()

        self._panel = name
        if name is not None and self._mindspace.has_mindspace():
            self._panels[name].start()

    def _tour_done(self, status: Any) -> None:
        """Record that the user finished or skipped the tour where the Qt desktop records it, so neither shows it again."""
        if status not in ("completed", "skipped"):
            self._queue({"type": "error", "message": f"A tour ends completed or skipped, not {status!r}"})
            return

        try:
            self._host.update_user_settings(
                onboarding_tour_status=OnboardingTourStatus[status.upper()], onboarding_tour_version=TOUR_VERSION
            )

        except UserError as e:
            self._queue({"type": "error", "message": f"The tour could not be marked as seen: {e}"})

    def _set_theme(self, theme: Any) -> None:
        """Change the user's theme, as chosen from the window's View menu."""
        if not isinstance(theme, str) or theme not in ColorTheme.__members__:
            self._queue({"type": "error", "message": f"There is no {theme!r} theme"})
            return

        try:
            self._host.update_user_settings(theme=ColorTheme[theme])

        except UserError as e:
            self._queue({"type": "error", "message": f"The theme was not changed: {e}"})

    def _set_colours(self, data: dict[str, Any]) -> None:
        """Change the theme, the custom theme's colours and the saved colour themes, as the colour picker chose."""
        try:
            self._host.update_user_settings(**colours_from_window(data.get("colours")))

        except (ValueError, UserError) as e:
            self._queue({"type": "error", "message": f"The colours were not saved: {e}"})
            return

        self._queue({"type": "user_settings", "settings": settings_for_window(self._host.user_settings())})

    def _user_settings_message(self, message_type: str, data: dict[str, Any]) -> None:
        """Send the user's settings, or change them as the window asks and send them again."""
        if message_type == "set_user_settings":
            try:
                self._host.update_user_settings(**changes_from_window(self._host.user_settings(), data.get("settings")))

            except (ValueError, UserError) as e:
                self._queue({"type": "error", "message": f"The settings were not saved: {e}"})
                return

        self._queue({"type": "user_settings", "settings": settings_for_window(self._host.user_settings())})

    def _report(self, message_type: str, data: dict[str, Any]) -> None:
        """
        Send a page of the mindspace's interaction log, or the tokens its conversations have used.

        "get_log" sends the newest entries, or those before the sequence
        number given as `before`; "get_usage" sends the usage, and
        "reset_usage" forgets it first, as the Qt desktop's Token Usage does.
        """
        if not self._mindspace.has_mindspace():
            self._queue({"type": "error", "message": "No mindspace is open"})
            return

        mindspace = self._mindspace
        if message_type == "get_log":
            before = data.get("before")
            if before is not None and (not isinstance(before, int) or isinstance(before, bool) or before < 1):
                self._queue({"type": "error", "message": "A log page starts before a sequence number"})
                return

            self._queue({"type": "log", "before": before, **log_page(mindspace, before)})
            return

        if message_type == "reset_usage":
            mindspace.reset_usage()

        self._queue({"type": "usage", **usage_report(mindspace)})

    def _open_in_new_window(self, path: Any) -> None:
        """
        Start another Humbug window with a mindspace open, as the Qt desktop's Open in New Window does.

        The new window refuses the mindspace if this one, or any other, has it open.

        Args:
            path: The mindspace's folder, which may start with ~ for the home folder.
        """
        folder = os.path.expanduser(path) if isinstance(path, str) else ""
        if not os.path.isabs(folder) or not os.path.isdir(folder):
            self._queue({"type": "error", "message": "A new window opens a folder, given as an absolute path"})
            return

        try:
            # The environment is inherited as it is: the new window reads the
            # user's settings from their file, and needs nothing added.
            subprocess.Popen(  # pylint: disable=consider-using-with
                [sys.executable, "-m", "ui", folder],
                close_fds=True,
                start_new_session=True,
            )

        except OSError as e:
            self._queue({"type": "error", "message": f"A new window could not be started: {e}"})

    def _backend_action(self, data: dict[str, Any]) -> None:
        """
        Do what the AI Backends page asked of a backend, telling the window how it went.

        "test" tests the connection, "update_models" adds the models the
        backend lists, "fetched_models" lists those added, "remove_model"
        removes one, and "pull" has a local Ollama pull one.  The window is sent
        `backend_status` messages: "working" while a slow action runs, then
        "success" or "error" with the message to show, and with each the
        backend's fetched models.

        Args:
            data: The message, with the action, the backend, and the key, URL or model it needs.
        """
        action, backend = data.get("action"), data.get("backend")
        api_key, url, model = data.get("api_key", ""), data.get("url", ""), data.get("model", "")
        if (
            action not in ("test", "update_models", "fetched_models", "remove_model", "pull")
            or not isinstance(backend, str)
            or not all(isinstance(value, str) for value in (api_key, url, model))
        ):
            self._queue({"type": "error", "message": "A backend_action message needs a known action and a backend"})
            return

        def status(state: str, message: str) -> None:
            self._queue({
                "type": "backend_status",
                "backend": backend,
                "action": action,
                "state": state,
                "message": message,
                "models": self._backend_actions.fetched_models(backend),
            })

        if action in ("fetched_models", "remove_model"):
            try:
                if action == "remove_model":
                    self._backend_actions.remove_model(backend, model)

                status("success", "")

            except ValueError as e:
                status("error", str(e))

            return

        async def run() -> None:
            try:
                if action == "test":
                    status("success", await self._backend_actions.test_connection(backend, api_key, url))

                elif action == "update_models":
                    status("success", await self._backend_actions.update_models(backend, api_key, url))

                else:
                    status("success", await self._backend_actions.pull_model(url, model, lambda text: status("working", text)))

            except ValueError as e:
                status("error", str(e))

        status("working", {"test": "Testing connection…", "pull": f"Pulling {model}…"}.get(action, "Fetching…"))
        self._run(run())

    def _mindspace_settings_message(self, message_type: str, data: dict[str, Any]) -> None:
        """Send the open mindspace's settings, or change them as the window asks and send them again."""
        settings = self._mindspace.settings() if self._mindspace.has_mindspace() else None
        if settings is None:
            self._queue({"type": "error", "message": "No mindspace is open"})
            return

        backends = AIManager().get_backends()
        if message_type == "set_mindspace_settings":
            try:
                settings = mindspace_settings_from_window(settings, data.get("settings"), backends, AIToolManager())
                self._mindspace.update_settings(settings)
                # Prompt markers are among the settings, and the layout says whether they are shown.
                self._queue_layout()

            except (ValueError, MindspaceError) as e:
                self._queue({"type": "error", "message": f"The mindspace settings were not saved: {e}"})
                return

        self._queue({
            "type": "mindspace_settings",
            "settings": mindspace_settings_for_window(settings, backends, AIToolManager()),
        })

    def _conversation_file_action(self, data: dict[str, Any]) -> None:
        """Pin, rename, duplicate, delete or add to conversations, as the user asked from the Conversations panel."""
        action, path = data.get("action"), data.get("path")
        if not isinstance(action, str) or not isinstance(path, str):
            self._queue({"type": "error", "message": "A conversation_file_action message needs an action and a path"})
            return

        if not self._mindspace.has_mindspace():
            self._queue({"type": "error", "message": "No mindspace is open"})
            return

        try:
            self._conversation_actions.act(action, path, data)

        except (MindspaceError, ValueError) as e:
            self._queue({"type": "error", "message": str(e)})
            return

        self._conversation_panel.resend()

    def _file_action(self, data: dict[str, Any]) -> None:
        """Make, rename, duplicate or delete a file or folder, as the user asked from the Files panel."""
        action, path = data.get("action"), data.get("path")
        if not isinstance(action, str) or not isinstance(path, str):
            self._queue({"type": "error", "message": "A file_action message needs an action and a path"})
            return

        if not self._mindspace.has_mindspace():
            self._queue({"type": "error", "message": "No mindspace is open"})
            return

        try:
            self._file_actions.act(action, path, data)

        except (MindspaceError, OSError, ValueError) as e:
            self._queue({"type": "error", "message": str(e)})
            return

        # The folders are sent at once, rather than when the file watcher next looks.
        for folder in list(self._folders):
            self._send_folder(folder)

    def _quick_switcher_message(self, message_type: str, data: dict[str, Any]) -> None:
        """Offer the Quick Switcher's entries for a query, or open the one the user picked."""
        if not self._mindspace.has_mindspace():
            self._queue({"type": "error", "message": "No mindspace is open"})
            return

        if message_type == "quick_switcher_pick":
            entry_id = data.get("id")
            if not isinstance(entry_id, str):
                self._queue({"type": "error", "message": "A quick_switcher_pick message needs an id"})
                return

            try:
                self._quick_switch.pick(entry_id, data.get("as_diff") is True)

            except (MindspaceError, ValueError) as e:
                self._queue({"type": "error", "message": str(e)})

            return

        query, commands, goto_line, fresh = data.get("query"), data.get("commands"), data.get("goto_line"), data.get("fresh")
        files_only = data.get("files_only")
        flags = (goto_line, fresh, files_only)
        if (
            not isinstance(query, str)
            or not all(isinstance(flag, bool) for flag in flags)
            or not isinstance(commands, list)
            or not all(
                isinstance(command, dict) and all(isinstance(command.get(key), str) for key in ("id", "title", "shortcut"))
                for command in commands
            )
        ):
            self._queue({"type": "error", "message": "A quick_switcher message needs a query, commands and flags"})
            return

        self._quick_switch.query(query, commands, goto_line is True, fresh is True, files_only is True)

    def _journal_action(self, data: dict[str, Any]) -> None:
        """Act on a journal entry, as the user asked from the Journal panel."""
        action, sequence = data.get("action"), data.get("sequence")
        if not isinstance(action, str) or not isinstance(sequence, int) or isinstance(sequence, bool):
            self._queue({"type": "error", "message": "A journal_action message needs an action and a sequence"})
            return

        try:
            self._journal_panel.act(action, sequence, data.get("confirmed") is True)

        except (MindspaceError, ValueError) as e:
            self._queue({"type": "error", "message": str(e)})

    def _trash_action(self, data: dict[str, Any]) -> None:
        """Open, restore or destroy something in the trash, or empty it, as the user asked from the Trash panel."""
        action, name = data.get("action"), data.get("name", "")
        if not isinstance(action, str) or not isinstance(name, str):
            self._queue({"type": "error", "message": "A trash_action message needs an action and a name"})
            return

        if not self._mindspace.has_mindspace():
            self._queue({"type": "error", "message": "No mindspace is open"})
            return

        try:
            self._trash_panel.act(action, name, data.get("ephemeral") is True, data.get("confirmed") is True)

        except (MindspaceError, OSError, ValueError) as e:
            self._queue({"type": "error", "message": str(e)})

    def _search(self, data: dict[str, Any]) -> None:
        """
        Search the mindspace, off the event loop's thread, and send what was found.

        Each search carries the window's number for it, so the window can ignore
        the results of a search it has since replaced.
        """
        request_id, query = data.get("request_id"), data.get("query")
        options = {name: data.get(name) is True for name in SEARCH_OPTIONS}
        if not isinstance(request_id, int) or not isinstance(query, str):
            self._queue({"type": "error", "message": "A search message needs a request ID and a query"})
            return

        if not self._mindspace.has_mindspace():
            self._queue({"type": "error", "message": "No mindspace is open"})
            return

        problem = pattern_problem(query, options["regexp"])
        if problem is not None:
            self._queue({"type": "search_results", "request_id": request_id, "results": [], "truncated": False,
                         "problem": problem})
            return

        mindspace_path = self._mindspace.mindspace_path()
        conversations_dir = self._mindspace.conversations_dir()
        self._run(self._send_search(request_id, mindspace_path, conversations_dir, query, options))

    async def _send_search(
        self,
        request_id: int,
        mindspace_path: str,
        conversations_dir: str,
        query: str,
        options: dict[str, bool],
    ) -> None:
        """Run a search on the executor and send what it found."""
        found = await asyncio.to_thread(search_mindspace, mindspace_path, conversations_dir, query, options)
        self._queue({"type": "search_results", "request_id": request_id, **found, "problem": None})

    def _open_search_result(self, data: dict[str, Any]) -> bool:
        """
        Open a search result's file or conversation, and move to the match once the window shows it.

        Returns:
            False if the message is missing what it needs.
        """
        kind, path, ephemeral = data.get("kind"), data.get("path"), data.get("ephemeral")
        line, message_id = data.get("line"), data.get("message_id")
        if not isinstance(path, str) or not isinstance(ephemeral, bool):
            return False

        if kind == "conversation":
            context_id = self._tabs.open_conversation(path, ephemeral)
            conversation = self._registry.get_model(context_id, ConversationContext)
            if isinstance(message_id, str) and conversation is not None:
                self._when_shown(context_id, lambda: conversation.scroll_to_message(message_id=message_id))

            return True

        if kind != "file":
            return False

        context_id = self._tabs.open_path(path, None, ephemeral)
        editor = self._registry.get_model(context_id, EditorContext)
        query = data.get("query")
        options = {name: data.get(name) is True for name in SEARCH_OPTIONS}
        if isinstance(line, int) and not isinstance(line, bool) and editor is not None:
            self._when_shown(
                context_id,
                lambda: self._show_match(context_id, editor, line, query if isinstance(query, str) else "", options),
            )

        return True

    def _show_match(self, context_id: str, editor: EditorContext, line: int, query: str, options: dict[str, bool]) -> None:
        """
        Move an editor to a search match's line and select the match, unless the file no longer has it.

        The match is looked for again in the line as it is now, since the file
        may have changed since it was searched.
        """
        try:
            text = editor.document().get_line(line)
            span = match_span(text, query, options)
            editor.goto_line(line, 1 if span is None else span[0])

        except ValueError:
            # The file has changed since it was searched, and is shorter now.
            return

        if span is not None:
            self._queue({
                "type": "editor_select", "context_id": context_id, "line": line, "column": span[0], "length": span[1],
            })

    def _when_shown(self, context_id: str, arrive: Callable[[], object]) -> None:
        """Move within a tab now if the window shows it, or as soon as it does."""
        if context_id in self._views:
            arrive()
            return

        self._arrivals[context_id] = arrive

    def _tab_message(self, message_type: str, data: dict[str, Any]) -> None:
        """
        Open, focus, keep, move or close a tab, as the user asked.

        Args:
            message_type: What the user asked for.
            data: The message.
        """
        try:
            if message_type == "open_path":
                path, kind, ephemeral = data.get("path"), data.get("context_type"), data.get("ephemeral")
                if isinstance(path, str) and kind in ("editor", "preview", "conversation", None) and isinstance(ephemeral, bool):
                    self._tabs.open_path(path, kind, ephemeral)
                    return

            elif message_type in ("open_conversation", "open_diff"):
                path, ephemeral = data.get("path"), data.get("ephemeral")
                kind = data.get("context_type", "conversation")
                if isinstance(path, str) and isinstance(ephemeral, bool) and isinstance(kind, str):
                    if message_type == "open_conversation":
                        self._tabs.open_conversation(path, ephemeral, kind)

                    else:
                        self._tabs.open_diff(path, ephemeral)

                    return

            elif message_type == "open_search_result":
                if self._open_search_result(data):
                    return

            elif message_type == "new_tab":
                kind = data.get("context_type")
                if kind == "conversation":
                    self._tabs.new_conversation()
                    return

                if kind == "terminal":
                    self._tabs.new_terminal()
                    return

                if kind == "editor":
                    self._tabs.new_editor()
                    return

            else:
                context_id = data.get("context_id")
                if isinstance(context_id, str) and self._registry.get(context_id) is not None:
                    self._act_on_tab(message_type, context_id, data)
                    return

        except (MindspaceError, ValueError) as e:
            self._queue({"type": "error", "message": str(e)})
            return

        self._queue({"type": "error", "message": f"A {message_type} message is missing what it needs"})

    def _act_on_tab(self, message_type: str, context_id: str, data: dict[str, Any]) -> None:
        """Focus, keep, move or close an open tab."""
        if message_type == "focus_tab":
            self._tabs.focus(context_id)

        elif message_type == "keep_tab":
            self._tabs.keep(context_id)

        elif message_type == "arrange_tab":
            action = data.get("action")
            if not isinstance(action, str):
                raise ValueError("An arrange_tab message needs an action")

            self._tabs.arrange(context_id, action)

        elif message_type == "move_tab":
            column = data.get("column")
            position = data.get("position")
            if not isinstance(column, int) or isinstance(column, bool):
                raise ValueError("A move_tab message needs a column")

            if position is not None and (not isinstance(position, int) or isinstance(position, bool)):
                raise ValueError("A move_tab message's position must be a number")

            self._tabs.move(context_id, column, position)

        else:
            confirmed = data.get("confirmed")
            self._close_tab(context_id, confirmed if isinstance(confirmed, str) else None)

    def _close_tab(self, context_id: str, confirmed: str | None) -> None:
        """
        Close a tab, asking the window to confirm first if it would lose unsaved changes or stop a turn.

        The window is sent `confirm_close` with the reason, and asks again with
        the user's answer: "save" or "discard" for unsaved changes, "close" for
        a conversation that is responding.  A save that fails leaves the tab open.

        Args:
            context_id: The tab to close.
            confirmed: The user's answer, or None if they have not been asked.
        """
        info = self._registry.get(context_id)
        if info is None:
            return

        editor = self._registry.get_model(context_id, EditorContext)
        conversation = self._registry.get_model(context_id, ConversationContext)
        if editor is not None and info.is_modified:
            if confirmed not in ("save", "discard"):
                self._queue({"type": "confirm_close", "context_id": context_id, "reason": "unsaved", "title": info.title})
                return

            if confirmed == "save":
                problem = self._save_editor(context_id, editor)
                if problem is not None:
                    self._queue({"type": "error", "message": problem})
                    return

        if conversation is not None and conversation.is_busy():
            if confirmed != "close":
                self._queue({"type": "confirm_close", "context_id": context_id, "reason": "busy", "title": info.title})
                return

            conversation.cancel()

        self._registry.close(context_id)

    def _quit_message(self, choice: Any) -> None:
        """
        Quit, asking the window to confirm first if that would lose unsaved changes or stop a turn.

        The window is sent `confirm_quit` naming the editors with unsaved
        changes and the conversations that are responding, and asks again with
        the user's answer: "save" saves every editor with unsaved changes,
        "discard" leaves them unsaved; either stops the conversations that are
        responding.  A save that fails stops the quit.

        Args:
            choice: The user's answer, or None if they have not been asked.
        """
        unsaved, responding = [], []
        for info in self._registry.list_all():
            conversation = self._registry.get_model(info.context_id, ConversationContext)
            if self._registry.get_model(info.context_id, EditorContext) is not None and info.is_modified:
                unsaved.append(info.title)

            elif conversation is not None and conversation.is_busy():
                responding.append(info.title)

        if (unsaved or responding) and choice not in ("save", "discard"):
            self._queue({"type": "confirm_quit", "unsaved": unsaved, "responding": responding})
            return

        for info in self._registry.list_all():
            editor = self._registry.get_model(info.context_id, EditorContext)
            if choice == "save" and editor is not None and info.is_modified:
                problem = self._save_editor(info.context_id, editor)
                if problem is not None:
                    self._queue({"type": "error", "message": f"Humbug did not quit. {problem}"})
                    return

        for info in self._registry.list_all():
            conversation = self._registry.get_model(info.context_id, ConversationContext)
            if conversation is not None and conversation.is_busy():
                conversation.cancel()

        self._quit.set()

    def _save_editor_as(self, context_id: str, view: RemoteEditorView, path: str, confirmed: bool) -> str | None:
        """
        Save an editor as the user to another file in the mindspace, which the tab then shows.

        Replacing a file that is already there is confirmed by the window first
        (`save_as_confirm`).

        Args:
            context_id: The editor's context.
            view: The editor, as the window shows it.
            path: The file, relative to the mindspace.
            confirmed: Whether the user has agreed to replace a file already there.

        Returns:
            Why it could not be saved, or None if it was, or if the window has been asked to confirm.

        Raises:
            MindspaceError: If the path is outside the mindspace or inside .humbug.
        """
        editor = self._registry.get_model(context_id, EditorContext)
        if editor is None:
            return "That editor is no longer open"

        absolute, _relative = self._mindspace.resolve_tool_path(os.path.join(self._mindspace.mindspace_path(), path))
        if os.path.isdir(absolute):
            return f"{path} is a folder"

        if not os.path.isdir(os.path.dirname(absolute)):
            return f"There is no folder {os.path.dirname(path) or '.'} to save {os.path.basename(path)} in"

        previous = editor.document().path()
        if os.path.lexists(absolute) and absolute != previous and not confirmed:
            self._queue({"type": "save_as_confirm", "context_id": context_id, "path": path})
            return None

        editor.document().set_path(absolute)
        problem = view.save()
        if problem is not None:
            editor.document().set_path(previous)
            return problem

        self._registry.update(context_id, path=absolute, title=os.path.basename(absolute))
        self._mindspace.add_interaction(MindspaceLogLevel.INFO, f"Human saved file as: '{absolute}'")
        return None

    def _save_editor(self, context_id: str, editor: EditorContext) -> str | None:
        """Save an editor as the user, returning why it could not be saved, or None."""
        view = self._views.get(context_id)
        if isinstance(view, RemoteEditorView):
            return view.save()

        if not editor.document().path():
            return "This window cannot save a file that has no name yet"

        try:
            editor.write_to_file(JournalActor.HUMAN, "")

        except (OSError, ValueError) as e:
            return f"Could not save {editor.document().path()}: {e}"

        return None

    def _watch_folders(self, paths: list[str]) -> None:
        """
        Make the folders the Files panel shows exactly those the window named, sending each one's entries.

        A folder is sent again whenever its entries change.

        Args:
            paths: The folders, relative to the mindspace; "" is the mindspace itself.
        """
        wanted = set(paths)
        for path in [path for path in self._folders if path not in wanted]:
            absolute, callback = self._folders.pop(path)
            self._file_watcher.unwatch_file(absolute, callback)

        for path in paths:
            if path in self._folders:
                continue

            try:
                absolute, _relative = self._mindspace.resolve_tool_path(
                    os.path.join(self._mindspace.mindspace_path(), path)
                )

            except MindspaceError as e:
                self._queue({"type": "error", "message": str(e)})
                continue

            callback = self._folder_changed(path)
            self._file_watcher.watch_file(absolute, callback)
            self._folders[path] = (absolute, callback)
            self._send_folder(path)

    def _folder_changed(self, path: str) -> Callable[[str], None]:
        """Return what sends a folder again when the file watcher reports it changed."""
        return lambda _changed: self._send_folder(path)

    def _send_folder(self, path: str) -> None:
        """Send a folder's entries, or that it is gone."""
        try:
            listing = list_folder(self._mindspace, path, self._host.user_settings().file_sort_order)

        except (MindspaceError, OSError):
            self._queue({"type": "folder", "path": path, "entries": [], "missing": True})
            return

        self._queue({"type": "folder", **listing, "missing": False})

    def _show(self, context_ids: list[str]) -> None:
        """
        Make the shown contexts exactly those the client named.

        A context the client stops showing loses its view, and a newly shown one
        gains one.  A context of a type the window cannot show is ignored.

        Args:
            context_ids: The contexts the client is showing.
        """
        wanted = set(context_ids)
        for context_id in [context_id for context_id in self._views if context_id not in wanted]:
            self._views.pop(context_id).hide()

        for context_id in context_ids:
            if context_id in self._views:
                continue

            view = self._create_view(context_id)
            if view is not None:
                self._views[context_id] = view
                view.show()
                arrive = self._arrivals.pop(context_id, None)
                if arrive is not None:
                    arrive()

    def _create_view(self, context_id: str) -> RemoteView | None:
        """Return a view of a context, or None if the window cannot show it."""
        info = self._registry.get(context_id)
        if info is None:
            return None

        diff = self._registry.get_model(context_id, DiffContext)
        if diff is not None:
            # A diff opened from the journal names its file relative to the mindspace; one from version control, absolutely.
            path = os.path.join(self._mindspace.mindspace_path(), info.path)
            return RemoteDiffView(context_id, path, diff, self._mindspace, self._file_watcher, self._queue)

        preview = self._registry.get_model(context_id, PreviewContext)
        if preview is not None:
            return RemotePreviewView(context_id, preview, self._file_watcher, self._queue)

        editor = self._registry.get_model(context_id, EditorContext)
        if editor is not None:
            return RemoteEditorView(
                context_id, editor, self._registry, self._file_watcher, self._editor_indent(), self._queue
            )

        terminal = self._registry.get_model(context_id, TerminalContext)
        if terminal is not None:
            return RemoteTerminalView(context_id, terminal, self._queue)

        conversation = self._registry.get_model(context_id, ConversationContext)
        if conversation is not None:
            return RemoteConversationView(context_id, conversation, self._queue)

        return None

    def _on_context_closed(self, context_id: str) -> None:
        """Drop the view of a context that has closed, and any move waiting for it to be shown."""
        self._arrivals.pop(context_id, None)
        view = self._views.pop(context_id, None)
        if view is not None:
            view.hide()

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

    def _prompt_markers_visible(self) -> bool:
        """Return whether the open mindspace shows a conversation's prompts as markers beside it."""
        settings = self._mindspace.settings() if self._mindspace.has_mindspace() else None
        return settings is not None and settings.prompt_markers_visible

    def _set_prompt_markers(self, visible: Any) -> None:
        """Show or hide every conversation's prompt markers, keeping the choice in the mindspace's settings."""
        settings = self._mindspace.settings() if self._mindspace.has_mindspace() else None
        if settings is None or not isinstance(visible, bool):
            self._queue({"type": "error", "message": "Prompt markers need an open mindspace, and whether to show them"})
            return

        try:
            self._mindspace.update_settings(dataclasses.replace(settings, prompt_markers_visible=visible))

        except MindspaceError as e:
            self._queue({"type": "error", "message": f"The mindspace settings were not saved: {e}"})
            return

        self._queue_layout()

    def _layout(self) -> dict[str, Any]:
        """
        Return the open contexts and how they are arranged.

        Each context also names the file it is of as the Files panel names it,
        relative to the mindspace, and a conversation names its file as the
        Conversations panel does, so each panel can mark the focused tab's.  A
        conversation says whether it is responding or waiting for an approval,
        which the window's title bar counts.

        Returns:
            The contexts in column and position order, the focused context, the
            number of columns, the context visible in each column, whether
            conversations show their prompt markers, and Humbug's version, which
            the window's About Humbug shows.
        """
        contexts = sorted(self._registry.list_all(), key=lambda info: (info.column, info.position))
        return {
            "contexts": [
                {
                    "context_id": info.context_id,
                    "context_type": info.context_type,
                    "path": info.path,
                    "file": mindspace_file(self._mindspace, info.path),
                    "conversation": (
                        conversation_file(self._mindspace, info.path) if info.context_type == "conversation" else ""
                    ),
                    "title": info.title,
                    "is_modified": info.is_modified,
                    "is_ephemeral": info.is_ephemeral,
                    "activity": self._activity_of(info.context_id),
                    "read_only": info.read_only,
                    "column": info.column,
                    "position": info.position,
                }
                for info in contexts
            ],
            "mindspace": self._mindspace.mindspace_path() if self._mindspace.has_mindspace() else "",
            "theme": window_theme(self._host.user_settings().theme, self._host.user_settings().custom_colors),
            "palette": {"theme": self._host.user_settings().theme.name, "custom": self._host.user_settings().custom_colors},
            "font_size": self._host.user_settings().font_size,
            "font_ligatures": self._host.user_settings().font_ligatures,
            "language": self._host.user_settings().language.name,
            "prompt_markers": self._prompt_markers_visible(),
            "tour_due": self._host.user_settings().onboarding_tour_version < TOUR_VERSION,
            "version": CURRENT_VERSION,
            "focused_id": self._registry.current_context_id(),
            "num_columns": self._registry.num_columns(),
            "current_by_column": {
                str(column): context_id for column, context_id in self.current_by_column().items()
            },
        }

    def _activity_of(self, context_id: str) -> str:
        """Return what a conversation is doing, or "" for any other context or an idle conversation."""
        model = self._registry.get_model(context_id, ConversationContext)
        return conversation_activity(model) if model is not None else ""

    @staticmethod
    async def _close_writer(writer: asyncio.StreamWriter) -> None:
        """Close a connection, ignoring a peer that has already gone."""
        writer.close()
        try:
            await writer.wait_closed()

        except ConnectionError:
            pass


def cannot_open_message(path: str, error: MindspaceError) -> str:
    """
    Return what to tell the user when a mindspace cannot be opened.

    A mindspace open in another window is the usual reason, and its error holds
    only the path, so it is said in words, as the Qt desktop says it.
    """
    if isinstance(error, MindspaceAlreadyOpenError):
        name = os.path.basename(os.path.normpath(path)) or path
        return f"{name} is already open in another Humbug window, so it cannot be opened here.  Close it there first."

    return f"Cannot open the mindspace at {path}: {error}"
