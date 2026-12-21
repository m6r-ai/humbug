"""Shared fixtures for desktop (Qt) widget tests.

These tests exercise the presentational overlay widgets offscreen.  The
QT_QPA_PLATFORM variable must be set before the QApplication is created.
"""
# pylint: disable=redefined-outer-name

import gc
import os
import sys
import time

import pytest

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

# pylint: disable=wrong-import-position
from dataclasses import dataclass

from PySide6.QtCore import QEvent, QPoint, QPointF, Qt, qInstallMessageHandler
from PySide6.QtGui import QColor, QMouseEvent, QPixmap
from PySide6.QtWidgets import QApplication, QWidget

from context.context_info import ContextInfo
from ai_transcript_conversation import AITranscriptConversation
from context_model_setup import conversation_interaction_log, register_model_factories
from conversation_context.conversation_context import ConversationContext
from editor_context.editor_context import EditorContext, create_editor_context

from desktop.mindspace.mindspace_manager import MindspaceManager
from desktop.tab_manager.tab_overview import TabOverviewEntry
from desktop.user.user_manager import UserManager


@pytest.fixture(scope="module", autouse=True)
def collect_widget_garbage():
    """
    Collect unreachable widgets when a module's tests have finished.

    A widget wrapper left in a reference cycle is destroyed only when the garbage
    collector reaches it, and destroying it destroys the C++ object it wraps.  If
    that is left to chance it happens at an arbitrary point during a later test,
    sometimes while Qt is midway through an operation the destruction disturbs, and
    the result is a segfault blamed on a test that had nothing to do with it.

    Collecting between modules puts that work at a point where no Qt operation is
    in progress.  It is deliberately not done after every test: a full collection
    traverses the whole heap, and most tests here leave nothing behind.
    """
    yield
    gc.collect()


_IGNORED_QT_MESSAGES = frozenset({
    "This plugin does not support propagateSizeHints()",
})


def _report_qt_message(_mode, _context, message: str) -> None:
    """Report Qt messages to stderr, dropping the ones the offscreen platform cannot honour."""
    if message in _IGNORED_QT_MESSAGES:
        return

    print(message, file=sys.stderr)


qInstallMessageHandler(_report_qt_message)


@dataclass
class MindspaceSandbox:
    """A real mindspace opened in an isolated HOME, for widget tests."""

    manager: MindspaceManager
    path: str
    conversations_dir: str


@pytest.fixture
def mindspace_sandbox(qapp, tmp_path, monkeypatch):
    """
    Open a real mindspace in a sandboxed HOME and yield it.

    The mindspace is created and opened, which takes the exclusive claim that
    marks it as in use.  Releasing that claim on teardown is the point of this
    fixture: a claim left open leaks a file handle, which pytest reports as an
    error because warnings are configured as errors.  Centralising the setup and
    teardown here keeps every test that needs a mindspace from having to get it
    right individually.
    """
    home_dir = tmp_path / "home"
    home_dir.mkdir()
    monkeypatch.setenv("HOME", str(home_dir))

    MindspaceManager._instance = None  # pylint: disable=protected-access
    UserManager._instance = None  # pylint: disable=protected-access

    manager = MindspaceManager()
    path = str(tmp_path / "mindspace")
    manager.create_mindspace(path, [])
    manager.open_mindspace(path)

    # Contexts get their models from the registry, as the application arranges at startup.
    register_model_factories(manager.mindspace(), lambda: None)

    yield MindspaceSandbox(
        manager=manager,
        path=path,
        conversations_dir=manager.mindspace().conversations_dir(),
    )

    manager.close_mindspace()
    MindspaceManager._instance = None  # pylint: disable=protected-access
    UserManager._instance = None  # pylint: disable=protected-access


@pytest.fixture(scope="session")
def qapp():
    """Session-wide QApplication running on the offscreen platform."""
    app = QApplication.instance() or QApplication([])
    yield app


@pytest.fixture
def host(qapp):
    """A parent widget sized like a tab area."""
    widget = QWidget()
    widget.resize(1200, 800)
    yield widget
    widget.deleteLater()
    qapp.processEvents()


@pytest.fixture
def make_entries():
    """Factory for lists of TabOverviewEntry display records."""
    def _make(count: int = 6, current: int = 2, width: int = 800, height: int = 600, dpr: float = 1.0):
        pixmap = QPixmap(width, height)
        pixmap.setDevicePixelRatio(dpr)
        pixmap.fill(QColor("red"))
        return [
            TabOverviewEntry(
                tab_id=f"t{i}",
                icon_name="editor",
                title=f"Tab {i}",
                thumbnail=pixmap,
                is_current=(i == current),
            )
            for i in range(count)
        ]

    return _make


@pytest.fixture
def mouse(qapp):
    """Send a synthetic mouse event to a widget."""
    def _send(widget, event_type: QEvent.Type, pos: QPoint, button=Qt.MouseButton.LeftButton):
        buttons = button if event_type != QEvent.Type.MouseButtonRelease else Qt.MouseButton.NoButton
        event = QMouseEvent(
            event_type,
            QPointF(pos),
            QPointF(pos),
            QPointF(pos),
            button,
            buttons,
            Qt.KeyboardModifier.NoModifier,
        )
        qapp.sendEvent(widget, event)

    return _send


@pytest.fixture
def settle(qapp):
    """Process events for long enough that in-flight animations finish."""
    def _settle(ms: int = 450):
        deadline = time.time() + ms / 1000
        while time.time() < deadline:
            qapp.processEvents()
            time.sleep(0.01)

    return _settle


def make_editor_context(
    path: str = "", content: str | None = None, read_only: bool = False, context_id: str = "t1"
) -> EditorContext:
    """
    Build an editor context as the registry would when the context opens.

    Args:
        path: The file the editor shows, or empty for an untitled file.
        content: Text the editor shows instead of reading the file, or None.
        read_only: True for a view of content that must not be written back.
        context_id: The context's identifier.

    Returns:
        The editor context, writing through the desktop mindspace's journal.
    """
    info = ContextInfo(
        context_id=context_id, context_type="editor", path=path, title="", is_modified=False, read_only=read_only,
    )
    parameters = {} if content is None else {"content": content}
    return create_editor_context(info, parameters, MindspaceManager().mindspace())


def make_conversation_context(transcript: AITranscriptConversation, context_id: str = "c1") -> ConversationContext:
    """
    Build a conversation context for a transcript, as the registry would when the context opens.

    Args:
        transcript: The conversation the context holds.
        context_id: The context's identifier.

    Returns:
        The conversation context, recording its activity in the desktop mindspace's interaction log.
    """
    return ConversationContext(context_id, transcript, conversation_interaction_log(MindspaceManager().mindspace()))
