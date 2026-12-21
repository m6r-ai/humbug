"""Tests for attaching files to a conversation's next prompt from the window."""

import os

import pytest

from mindspace.mindspace import Mindspace
from ui.attachments import LARGE_ATTACHMENT_BYTES, Attachments, read_attachment


@pytest.fixture
def mindspace(tmp_path):
    """An open mindspace."""
    model = Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)
    path = os.path.realpath(str(tmp_path / "ms"))
    model.create_mindspace(path, [])
    model.open_mindspace(path)
    yield model

    model.close_mindspace()


def _write(folder: str, name: str, content: str | bytes) -> str:
    path = os.path.join(folder, name)
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "wb") as f:
        f.write(content.encode("utf-8") if isinstance(content, str) else content)

    return path


def test_a_text_file_is_attached_as_its_text_and_listed_for_the_window(mindspace):
    """Attaching a file reads its text, and the window is told the name and size of what is attached."""
    _write(mindspace.mindspace_path(), "src/app.py", "x = 1\n")
    sent: list[dict] = []
    attachments = Attachments(mindspace, sent.append)

    attached = attachments.attach("c1", "src/app.py", False)

    assert attached == os.path.join(mindspace.mindspace_path(), "src", "app.py")
    assert sent[-1]["type"] == "attachments"
    assert [(item["name"], item["size"]) for item in sent[-1]["attachments"]] == [("app.py", 6)]
    assert attachments.take("c1") == [("app.py", "x = 1\n")]


def test_taking_the_attachments_empties_the_next_prompt(mindspace):
    """Once a prompt takes its attachments, the next prompt has none, and the window is told."""
    _write(mindspace.mindspace_path(), "a.txt", "a")
    sent: list[dict] = []
    attachments = Attachments(mindspace, sent.append)
    attachments.attach("c1", "a.txt", False)

    attachments.take("c1")

    assert attachments.has("c1") is False
    assert sent[-1] == {"type": "attachments", "context_id": "c1", "attachments": []}


def test_an_attachment_can_be_removed(mindspace):
    """A file taken off the next prompt is no longer attached."""
    _write(mindspace.mindspace_path(), "a.txt", "a")
    _write(mindspace.mindspace_path(), "b.txt", "b")
    sent: list[dict] = []
    attachments = Attachments(mindspace, sent.append)
    attachments.attach("c1", "a.txt", False)
    attachments.attach("c1", "b.txt", False)

    attachments.remove("c1", sent[-1]["attachments"][0]["id"])

    assert attachments.take("c1") == [("b.txt", "b")]


def test_a_file_outside_the_mindspace_can_be_attached_by_its_absolute_path(mindspace, tmp_path):
    """A file the user chose anywhere on the machine is attached, as in the Qt desktop."""
    outside = _write(str(tmp_path), "elsewhere/notes.md", "# Notes")
    attachments = Attachments(mindspace, lambda message: None)

    attachments.attach("c1", outside, False)

    assert attachments.take("c1") == [("notes.md", "# Notes")]


def test_a_large_file_is_attached_only_once_the_window_confirms(mindspace):
    """A file over the limit is not read until the user agrees, and the window is asked."""
    _write(mindspace.mindspace_path(), "big.log", "x" * (LARGE_ATTACHMENT_BYTES + 1))
    sent: list[dict] = []
    attachments = Attachments(mindspace, sent.append)

    assert attachments.attach("c1", "big.log", False) is None
    assert sent == [{"type": "attachment_confirm", "context_id": "c1", "path": "big.log", "name": "big.log", "size_kb": 100}]
    assert attachments.has("c1") is False

    attachments.attach("c1", "big.log", True)
    assert attachments.has("c1") is True


def test_humbugs_own_files_are_never_attached(mindspace):
    """A file under .humbug holds Humbug's state, not the AI's to read, and is refused."""
    _write(mindspace.mindspace_path(), ".humbug/secret.json", "{}")
    attachments = Attachments(mindspace, lambda message: None)

    with pytest.raises(ValueError):
        attachments.attach("c1", ".humbug/secret.json", False)


def test_a_folder_is_not_attached(mindspace):
    """Only a file has content to attach."""
    os.makedirs(os.path.join(mindspace.mindspace_path(), "src"))
    attachments = Attachments(mindspace, lambda message: None)

    with pytest.raises(ValueError):
        attachments.attach("c1", "src", False)


def test_a_pdf_that_cannot_be_read_is_refused_with_a_reason(tmp_path):
    """A document whose text cannot be found says so rather than attaching nothing."""
    broken = _write(str(tmp_path), "broken.pdf", b"not a pdf")

    with pytest.raises(ValueError, match="broken.pdf"):
        read_attachment(broken)
