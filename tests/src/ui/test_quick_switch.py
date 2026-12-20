"""Tests for the window's Quick Switcher: what it offers for a query, and opening what is picked."""

import asyncio
import json
import os

import pytest

from conversation_context.conversation_context import create_conversation_context
from editor_context.editor_context import EditorContext, create_editor_context
from mindspace.mindspace import Mindspace
from ui.quick_switch import QuickSwitch
from ui.ui_tabs import UITabs


@pytest.fixture
def mindspace(tmp_path):
    """An open mindspace with two files and a conversation, its editors and conversations built by their factories."""
    model = Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)
    path = os.path.realpath(str(tmp_path / "ms"))
    model.create_mindspace(path, [])
    model.open_mindspace(path)
    registry = model.contexts()
    registry.register_model_factory("editor", lambda info, parameters: create_editor_context(info, parameters, model))
    registry.register_model_factory(
        "conversation",
        lambda info, parameters: create_conversation_context(info, parameters, None, lambda _c, _t, _e: None),
    )
    os.makedirs(os.path.join(path, "src"))
    with open(os.path.join(path, "src", "main.py"), "w", encoding="utf-8") as f:
        f.write("one\ntwo\nthree\n")

    with open(os.path.join(path, "notes.md"), "w", encoding="utf-8") as f:
        f.write("notes\n")

    conversation = os.path.join(model.conversations_dir(), "plan.conv")
    with open(conversation, "w", encoding="utf-8") as f:
        json.dump({"metadata": {}, "conversation": []}, f)

    yield model

    model.close_mindspace()


class _Window:
    """Runs the switcher as the server does, recording what it sends and when a tab is shown."""

    def __init__(self, mindspace: Mindspace) -> None:
        self.sent: list[dict] = []
        self.arrivals: list[tuple[str, object]] = []
        self.switch = QuickSwitch(
            mindspace, UITabs(mindspace), lambda cid, arrive: self.arrivals.append((cid, arrive)), self.sent.append
        )

    def ask(
        self, query: str, commands: list[dict] | None = None, goto_line: bool = False, files_only: bool = False
    ) -> list[dict]:
        self.switch.query(query, commands or [], goto_line, True, files_only)
        return self.sent[-1]["entries"]


def _run(action) -> None:
    async def run():
        action()

    asyncio.run(run())


def test_every_file_and_conversation_is_offered_with_the_prefix_hint(mindspace):
    """With nothing typed, the mindspace's files and conversations are offered, and the prefixes explained."""
    window = _Window(mindspace)
    titles = {entry["title"] for entry in window.ask("")}

    assert {"main.py", "notes.md", "plan"} <= titles
    assert window.sent[-1]["notice"].startswith("> commands")


def test_a_query_ranks_names_first_and_a_prefix_narrows_it(mindspace):
    """Typing ranks by name; '@' lists conversations, '>' commands, and ':<line>' a line where there is an editor."""
    window = _Window(mindspace)
    commands = [{"id": "save", "title": "Save", "shortcut": "⌘S"}]

    assert window.ask("main")[0]["title"] == "main.py"
    assert [entry["title"] for entry in window.ask("@")] == ["plan"]
    assert window.ask(">sav", commands) == [{"id": "command:save", "kind": "command", "title": "Save", "subtitle": "⌘S"}]
    assert window.ask(":3", goto_line=True)[0]["id"] == "goto:3"
    assert window.ask(":3") == []


def test_picking_a_file_opens_it_and_an_open_one_is_offered_as_its_tab(mindspace):
    """A file picked opens in an editor; asked again, it is offered as the tab that shows it."""
    window = _Window(mindspace)
    entry = window.ask("notes")[0]

    _run(lambda: window.switch.pick(entry["id"], False))
    [info] = mindspace.contexts().list_all()
    assert info.path == os.path.join(mindspace.mindspace_path(), "notes.md")
    assert window.ask("notes")[0]["id"] == f"tab:{info.context_id}"


def test_picking_a_conversation_opens_it(mindspace):
    """A conversation picked opens in a conversation tab."""
    window = _Window(mindspace)
    entry = window.ask("@plan")[0]

    _run(lambda: window.switch.pick(entry["id"], False))
    assert [info.context_type for info in mindspace.contexts().list_all()] == ["conversation"]


def test_a_file_at_a_line_opens_there_once_shown_clamped_to_the_last_line(mindspace):
    """'<file>:<line>' opens the file and goes to the line once shown, or to the last line if it is past the end."""
    window = _Window(mindspace)
    entry = window.ask("main:99")[0]

    _run(lambda: window.switch.pick(entry["id"], False))
    [(context_id, arrive)] = window.arrivals
    editor = mindspace.contexts().get_model(context_id, EditorContext)
    moves: list[int] = []
    editor.goto_line = lambda line, column=1: moves.append(line)
    arrive()
    assert moves == [3]


def test_only_what_was_last_offered_can_be_picked(mindspace):
    """An entry the switcher did not offer is refused, so the window cannot open anything else through it."""
    window = _Window(mindspace)
    window.ask("notes")

    with pytest.raises(ValueError, match="no longer offered"):
        window.switch.pick(f"file:{os.path.join(mindspace.mindspace_path(), 'src', 'main.py')}", False)

    with pytest.raises(ValueError):
        window.switch.pick("file:/etc/passwd", False)


def test_choosing_a_file_offers_only_files_and_can_open_a_diff(mindspace):
    """Choosing a file to open offers no conversations or commands, and one picked as a diff opens in a diff."""
    window = _Window(mindspace)
    commands = [{"id": "save", "title": "Save", "shortcut": "⌘S"}]

    assert "plan" not in {entry["title"] for entry in window.ask("", commands, files_only=True)}
    assert window.ask(">", commands, files_only=True) == []
    entry = window.ask("notes", files_only=True)[0]
    _run(lambda: window.switch.pick(entry["id"], True))
    assert [info.context_type for info in mindspace.contexts().list_all()] == ["diff"]


def test_a_conversation_cannot_be_opened_as_a_diff(mindspace):
    """Only a file has a diff."""
    window = _Window(mindspace)
    entry = window.ask("@plan")[0]

    with pytest.raises(ValueError, match="Only a file"):
        window.switch.pick(entry["id"], True)
