"""Tests for how the window's tabs are opened, placed, moved and closed."""

import asyncio
import os

import pytest

from editor_context.editor_context import create_editor_context
from mindspace.mindspace import Mindspace
from mindspace.mindspace_error import MindspaceError
from ui.ui_tabs import UITabs


@pytest.fixture
def mindspace(tmp_path):
    """A mindspace with a few files, open."""
    model = Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)
    path = os.path.realpath(str(tmp_path / "ms"))
    model.create_mindspace(path, [])
    model.open_mindspace(path)
    os.makedirs(os.path.join(path, "docs"))
    for name in ("a.py", "b.py", "docs/c.md", "logo.png"):
        with open(os.path.join(path, name), "w", encoding="utf-8") as f:
            f.write("x\n")

    yield model

    model.close_mindspace()


def _with_tabs(mindspace: Mindspace, action):
    """Run an action with the tab rules kept, letting deferred changes happen, and return its result."""
    async def run():
        tabs = UITabs(mindspace)
        tabs.start()
        try:
            result = action(tabs)
            await asyncio.sleep(0)
            return result

        finally:
            tabs.stop()

    return asyncio.run(run())


def _columns(mindspace: Mindspace) -> list[list[str]]:
    """Return each column's tab titles, in order."""
    registry = mindspace.contexts()
    return [[info.title for info in registry.column_members(column)] for column in range(registry.num_columns())]


class TestOpening:
    """Opening files and new tabs."""

    def test_a_file_opens_in_an_editor_and_is_focused(self, mindspace):
        """A text file opens in an editor, as a permanent tab, and becomes the focused tab."""
        context_id = _with_tabs(mindspace, lambda tabs: tabs.open_path("a.py", None, False))
        info = mindspace.contexts().get(context_id)

        assert (info.context_type, info.title, info.is_ephemeral) == ("editor", "a.py", False)
        assert info.path == os.path.join(mindspace.mindspace_path(), "a.py")
        assert mindspace.contexts().current_context_id() == context_id

    def test_images_and_folders_open_in_a_preview(self, mindspace):
        """An image or a folder opens in a preview, as the Files panel opens them."""
        image, folder = _with_tabs(
            mindspace, lambda tabs: (tabs.open_path("logo.png", None, False), tabs.open_path("docs", None, False))
        )

        assert mindspace.contexts().get(image).context_type == "preview"
        assert mindspace.contexts().get(folder).context_type == "preview"

    def test_a_file_already_open_is_brought_forward(self, mindspace):
        """Opening a file that has a tab focuses that tab, and opening it to keep makes it permanent."""
        first, second = _with_tabs(
            mindspace, lambda tabs: (tabs.open_path("a.py", None, True), tabs.open_path("a.py", None, False))
        )

        assert first == second
        assert mindspace.contexts().get(first).is_ephemeral is False
        assert len(mindspace.contexts()) == 1

    @pytest.mark.parametrize("path, kind", [
        ("missing.py", None), ("docs", "editor"), ("a.py", "terminal"), ("../outside.py", None), (".humbug", None),
        ("a.py", "conversation"), ("docs", "conversation"),
    ])
    def test_paths_that_cannot_be_opened_are_refused(self, mindspace, path, kind):
        """A missing path, a folder in an editor, an unknown kind, a file that is not a conversation as one, or a path outside the mindspace is refused."""
        with pytest.raises((MindspaceError, ValueError)):
            _with_tabs(mindspace, lambda tabs: tabs.open_path(path, kind, False))

        assert len(mindspace.contexts()) == 0

    def test_a_conversation_file_in_the_mindspace_opens_as_a_conversation(self, mindspace):
        """A .conv file among the mindspace's files can be opened as the conversation it holds."""
        with open(os.path.join(mindspace.mindspace_path(), "saved.conv"), "w", encoding="utf-8") as f:
            f.write("{}")

        context_id = _with_tabs(mindspace, lambda tabs: tabs.open_path("saved.conv", "conversation", False))

        assert mindspace.contexts().get(context_id).context_type == "conversation"

    def test_new_conversations_and_terminals_open_in_the_focused_column(self, mindspace):
        """A new tab opens in the column of the focused tab."""
        def act(tabs):
            tabs.open_path("a.py", None, False)
            tabs.move(tabs.open_path("b.py", None, False), 1)
            return tabs.new_conversation(), tabs.new_terminal()

        conversation, terminal = _with_tabs(mindspace, act)
        registry = mindspace.contexts()

        assert registry.get(conversation).column == 1
        assert registry.get(conversation).path.startswith(mindspace.conversations_dir())
        assert (registry.get(terminal).column, registry.get(terminal).title) == (1, "Terminal")
        assert "User created new conversation" in mindspace.interactions().newest(1)[0].content


class TestEphemeralTabs:
    """Tabs that stay only until another opens."""

    def test_an_ephemeral_tab_is_replaced_by_the_next_tab_in_its_column(self, mindspace):
        """Opening a tab closes the ephemeral tab in its column."""
        _with_tabs(mindspace, lambda tabs: (tabs.open_path("a.py", None, True), tabs.open_path("b.py", None, True)))

        assert _columns(mindspace) == [["b.py"]]

    def test_a_kept_or_changed_tab_stays(self, mindspace):
        """A tab the user kept, or whose content changed, is not replaced."""
        def act(tabs):
            kept = tabs.open_path("a.py", None, True)
            tabs.keep(kept)
            changed = tabs.open_path("b.py", None, True)
            mindspace.contexts().update(changed, is_modified=True)
            tabs.open_path("docs/c.md", None, True)

        _with_tabs(mindspace, act)

        assert _columns(mindspace) == [["a.py", "b.py", "c.md"]]


class TestPlacement:
    """Where tabs go, and the columns they leave."""

    def test_a_tab_another_opens_goes_beside_it_without_focus(self, mindspace):
        """A tab opened for another context goes in the next column, and focus stays where it was."""
        def act(tabs):
            requester = tabs.open_path("a.py", None, False)
            opened = mindspace.contexts().open("preview", title="p", requester_id=requester)
            return requester, opened

        requester, opened = _with_tabs(mindspace, act)
        registry = mindspace.contexts()

        assert registry.get(opened).column == 1
        assert registry.current_context_id() == requester

    def test_a_tab_opened_from_the_last_column_goes_back_when_there_is_no_room(self, mindspace):
        """With every column in use, a tab opened from the last column goes in the one before it."""
        def act(tabs):
            ids = [mindspace.contexts().open("editor", title=str(column), column=column) for column in range(6)]
            return mindspace.contexts().open("preview", title="p", requester_id=ids[5])

        opened = _with_tabs(mindspace, act)

        assert mindspace.contexts().get(opened).column == 4

    def test_moving_a_tab_keeps_it_and_can_make_a_column(self, mindspace):
        """A moved tab is permanent and focused, and moving to just past the last column makes one."""
        def act(tabs):
            tabs.open_path("b.py", None, False)
            moved = tabs.open_path("a.py", None, True)
            tabs.move(moved, 1)
            return moved

        moved = _with_tabs(mindspace, act)
        info = mindspace.contexts().get(moved)

        assert (info.column, info.is_ephemeral) == (1, False)
        assert mindspace.contexts().current_context_id() == moved

    def test_a_dragged_tab_goes_where_it_was_dropped_in_another_column(self, mindspace):
        """A tab moved to a place among another column's tabs is put there."""
        def act(tabs):
            tabs.open_path("a.py", None, False)
            tabs.open_path("b.py", None, False)
            moved = tabs.open_path("logo.png", None, False)
            tabs.move(moved, 1)
            tabs.move(moved, 0, 1)

        _with_tabs(mindspace, act)

        assert _columns(mindspace) == [["a.py", "logo.png", "b.py"]]

    @pytest.mark.parametrize("position, expected", [
        (0, ["c.md", "a.py", "b.py"]),
        (1, ["a.py", "c.md", "b.py"]),
        (3, ["a.py", "b.py", "c.md"]),
    ])
    def test_a_dragged_tab_goes_where_it_was_dropped_in_its_own_column(self, mindspace, position, expected):
        """A tab dropped among its own column's tabs moves there, the place counted as the tabs were before."""
        def act(tabs):
            tabs.open_path("a.py", None, False)
            tabs.open_path("b.py", None, False)
            moved = tabs.open_path("docs/c.md", "editor", False)
            tabs.move(moved, 0, position)

        _with_tabs(mindspace, act)

        assert _columns(mindspace) == [expected]

    def test_a_tab_cannot_be_moved_past_a_new_column(self, mindspace):
        """A move to a column beyond the next new one is refused."""
        with pytest.raises(ValueError):
            _with_tabs(mindspace, lambda tabs: tabs.move(tabs.open_path("a.py", None, False), 2))

    def test_moving_a_columns_only_tab_to_a_new_column_leaves_one_column(self, mindspace):
        """A column's only tab moved to a new column leaves its column empty, which is removed."""
        _with_tabs(mindspace, lambda tabs: tabs.move(tabs.open_path("a.py", None, False), 1))

        assert _columns(mindspace) == [["a.py"]]

    def test_an_emptied_column_is_removed(self, mindspace):
        """When a column's last tab closes or moves away, the columns after it move up."""
        def act(tabs):
            for column in range(3):
                mindspace.contexts().open("editor", title=str(column), column=column)

            mindspace.contexts().close(mindspace.contexts().column_members(1)[0].context_id)

        _with_tabs(mindspace, act)

        assert _columns(mindspace) == [["0"], ["2"]]


class TestArranging:
    """Rearranging tabs and columns from the View menu."""

    @pytest.mark.parametrize("action, expected", [
        ("move_left", [["a", "c", "b"]]),
        ("move_right", [["a", "b", "c"]]),
        ("move_start", [["c", "a", "b"]]),
        ("move_end", [["a", "b", "c"]]),
        ("split_left", [["c"], ["a", "b"]]),
        ("split_right", [["a", "b"], ["c"]]),
    ])
    def test_a_tab_is_moved_within_or_out_of_its_column(self, mindspace, action, expected):
        """A tab moves within its column, or to a new column beside it, keeping the focus."""
        def act(tabs):
            ids = {title: mindspace.contexts().open("editor", title=title, column=0) for title in ("a", "b", "c")}
            tabs.arrange(ids["c"], action)
            return ids["c"]

        moved = _with_tabs(mindspace, act)

        assert _columns(mindspace) == expected
        assert mindspace.contexts().current_context_id() == moved

    @pytest.mark.parametrize("action, expected", [
        ("merge_left", [["a", "b"]]),
        ("swap_left", [["b"], ["a"]]),
    ])
    def test_a_column_is_merged_into_or_swapped_with_its_neighbour(self, mindspace, action, expected):
        """A column's tabs join the neighbouring column, or the two columns change places."""
        def act(tabs):
            mindspace.contexts().open("editor", title="a", column=0)
            tabs.arrange(mindspace.contexts().open("editor", title="b", column=1), action)

        _with_tabs(mindspace, act)

        assert _columns(mindspace) == expected

    def test_a_column_merged_right_joins_the_column_to_its_right(self, mindspace):
        """Merging a column right leaves one column holding the tabs of both."""
        def act(tabs):
            mindspace.contexts().open("editor", title="b", column=1)
            tabs.arrange(mindspace.contexts().open("editor", title="a", column=0), "merge_right")

        _with_tabs(mindspace, act)

        assert sorted(_columns(mindspace)[0]) == ["a", "b"]
        assert len(_columns(mindspace)) == 1

    @pytest.mark.parametrize("action, reason", [
        ("split_right", "one tab cannot be split"),
        ("merge_right", "no column to the right"),
        ("swap_left", "no column to the left"),
        ("fold", "Unknown arrangement"),
    ])
    def test_an_arrangement_that_cannot_be_done_is_refused(self, mindspace, action, reason):
        """A column of one tab is not split, and there must be a neighbour to merge or swap with."""
        with pytest.raises(ValueError, match=reason):
            _with_tabs(mindspace, lambda tabs: tabs.arrange(mindspace.contexts().open("editor", title="a", column=0), action))

    def test_an_arranged_tab_is_kept(self, mindspace):
        """An ephemeral tab that is rearranged stays open when another opens in its column."""
        def act(tabs):
            mindspace.contexts().open("editor", title="a", column=0)
            kept = tabs.open_path("b.py", None, True)
            tabs.arrange(kept, "move_start")
            return kept

        kept = _with_tabs(mindspace, act)

        assert mindspace.contexts().get(kept).is_ephemeral is False


class TestOpeningFromPanels:
    """Opening conversations, diffs and recorded versions."""

    def test_a_conversation_opens_by_its_path_in_the_conversations_folder(self, mindspace):
        """A conversation named relative to the conversations folder opens in a conversation tab."""
        os.makedirs(os.path.join(mindspace.conversations_dir(), "work"))
        path = os.path.join(mindspace.conversations_dir(), "work", "c.conv")
        with open(path, "w", encoding="utf-8") as f:
            f.write("{}")

        context_id = _with_tabs(mindspace, lambda tabs: tabs.open_conversation("work/c.conv", False))
        info = mindspace.contexts().get(context_id)

        assert (info.context_type, info.title, info.path) == ("conversation", "c.conv", os.path.realpath(path))

    @pytest.mark.parametrize("kind", ["editor", "preview"])
    def test_a_conversation_file_opens_in_an_editor_or_a_preview(self, mindspace, kind):
        """A conversation's file can be opened in an editor or a preview, as the Qt desktop's panel allows."""
        os.makedirs(mindspace.conversations_dir(), exist_ok=True)
        path = os.path.join(mindspace.conversations_dir(), "c.conv")
        with open(path, "w", encoding="utf-8") as f:
            f.write("{}")

        context_id = _with_tabs(mindspace, lambda tabs: tabs.open_conversation("c.conv", False, kind))
        info = mindspace.contexts().get(context_id)

        assert (info.context_type, info.path) == (kind, os.path.realpath(path))

    def test_a_conversation_file_opens_in_no_other_kind_of_tab(self, mindspace):
        """A conversation's file is not opened in a terminal or anything else but a conversation, editor or preview."""
        os.makedirs(mindspace.conversations_dir(), exist_ok=True)
        with open(os.path.join(mindspace.conversations_dir(), "c.conv"), "w", encoding="utf-8") as f:
            f.write("{}")

        with pytest.raises(ValueError):
            _with_tabs(mindspace, lambda tabs: tabs.open_conversation("c.conv", False, "terminal"))

    @pytest.mark.parametrize("path", ["../../a.py", "missing.conv", "notes.txt"])
    def test_only_conversations_in_the_conversations_folder_open(self, mindspace, path):
        """A path outside the conversations folder, missing, or not a conversation is refused."""
        os.makedirs(mindspace.conversations_dir(), exist_ok=True)
        with open(os.path.join(mindspace.conversations_dir(), "notes.txt"), "w", encoding="utf-8") as f:
            f.write("x")

        with pytest.raises(ValueError):
            _with_tabs(mindspace, lambda tabs: tabs.open_conversation(path, False))

    def test_a_diff_opens_even_for_a_deleted_file_and_is_logged(self, mindspace):
        """A diff opens for a file that no longer exists, and opening it is logged."""
        context_id = _with_tabs(mindspace, lambda tabs: tabs.open_diff("gone.py", True))

        assert mindspace.contexts().get(context_id).context_type == "diff"
        assert "User opened diff" in mindspace.interactions().newest(1)[0].content

    def test_a_recorded_version_opens_read_only_and_is_reused(self, mindspace):
        """A recorded version opens in a read-only editor, and the same version again brings it forward."""
        mindspace.contexts().register_model_factory(
            "editor", lambda info, parameters: create_editor_context(info, parameters, mindspace)
        )
        first, second = _with_tabs(mindspace, lambda tabs: (
            tabs.open_text_version("a.py", "old\n", True), tabs.open_text_version("a.py", "old\n", True),
        ))
        info = mindspace.contexts().get(first)

        assert first == second
        assert (info.context_type, info.read_only) == ("editor", True)


class TestFollowingFiles:
    """Tabs following files that are renamed or deleted."""

    def test_tabs_follow_a_renamed_folder(self, mindspace):
        """Tabs of files inside a renamed folder take their new paths."""
        root = mindspace.mindspace_path()
        context_id = mindspace.contexts().open("editor", path=os.path.join(root, "docs", "c.md"), title="c.md")
        _with_tabs(mindspace, lambda tabs: tabs.follow_rename(os.path.join(root, "docs"), os.path.join(root, "notes")))

        assert mindspace.contexts().get(context_id).path == os.path.join(root, "notes", "c.md")

    def test_tabs_of_a_deleted_file_close(self, mindspace):
        """Every tab showing a deleted file closes, and the closing is logged."""
        path = os.path.join(mindspace.mindspace_path(), "a.py")
        mindspace.contexts().open("editor", path=path, title="a.py")
        _with_tabs(mindspace, lambda tabs: tabs.close_for_path(path))

        assert len(mindspace.contexts()) == 0
        assert "closed editor tab" in mindspace.interactions().newest(1)[0].content
