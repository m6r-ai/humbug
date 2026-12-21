import os
import uuid
from collections.abc import Callable
from typing import Any

from docx import DocxError, extract_text as extract_docx_text
from mindspace.mindspace import Mindspace
from pdf import PDFError, extract_text as extract_pdf_text, parse as parse_pdf


LARGE_ATTACHMENT_BYTES = 100 * 1024


def read_attachment(path: str) -> str:
    """
    Return the text a file is attached to a prompt as, as the Qt desktop reads it.

    A PDF or a Word document is attached as the text in it; any other file as
    its text, with what cannot be read as UTF-8 replaced.

    Args:
        path: The file's absolute path.

    Returns:
        The file's text.

    Raises:
        ValueError: If the file cannot be read, or its text cannot be found.
    """
    name = os.path.basename(path)
    try:
        if path.lower().endswith(".pdf"):
            with open(path, "rb") as f:
                return str(extract_pdf_text(parse_pdf(f.read())))

        if path.lower().endswith(".docx"):
            with open(path, "rb") as f:
                return str(extract_docx_text(f.read()))

        with open(path, encoding="utf-8", errors="replace") as f:
            return f.read()

    except (OSError, PDFError, DocxError) as e:
        raise ValueError(f"Could not attach {name}: {e}") from e


class Attachments:
    """
    The files attached to each conversation's next prompt, until it is sent.

    A file is read when it is attached, so the prompt carries the file as it was
    then.  One larger than the Qt desktop's limit is attached only after the
    window has confirmed it.  A file under a `.humbug` folder is never attached,
    since it holds Humbug's own state, which is not the AI's to read.
    """

    def __init__(self, mindspace: Mindspace, send: Callable[[dict[str, Any]], None]) -> None:
        """
        Prepare to hold attachments.

        Args:
            mindspace: The open mindspace, against which a relative path is resolved.
            send: Sends a message to the window.
        """
        self._mindspace = mindspace
        self._send = send
        self._pending: dict[str, list[tuple[str, str, str]]] = {}

    def attach(self, context_id: str, path: str, confirmed: bool) -> str | None:
        """
        Attach a file to a conversation's next prompt, or ask the window to confirm a large one.

        Args:
            context_id: The conversation.
            path: The file: absolute, or relative to the mindspace with "/" between names.
            confirmed: Whether the user has agreed to attach a large file.

        Returns:
            The file's path, once it is attached; None if the window was asked to confirm it.

        Raises:
            ValueError: If the path is not a file that can be attached.
        """
        absolute = os.path.realpath(
            path if os.path.isabs(path) else os.path.join(self._mindspace.mindspace_path(), *path.split("/"))
        )
        if not os.path.isfile(absolute):
            raise ValueError(f"{os.path.basename(path) or path} is not a file")

        if self._mindspace.is_humbug_path(absolute):
            raise ValueError("Humbug's own files cannot be attached")

        name = os.path.basename(absolute)
        size = os.path.getsize(absolute)
        if size > LARGE_ATTACHMENT_BYTES and not confirmed:
            self._send({
                "type": "attachment_confirm", "context_id": context_id, "path": path, "name": name, "size_kb": size // 1024,
            })
            return None

        content = read_attachment(absolute)
        self._pending.setdefault(context_id, []).append((uuid.uuid4().hex, name, content))
        self._send_list(context_id)
        return absolute

    def remove(self, context_id: str, attachment_id: str) -> None:
        """Take an attachment off a conversation's next prompt."""
        self._pending[context_id] = [item for item in self._pending.get(context_id, []) if item[0] != attachment_id]
        self._send_list(context_id)

    def load(self, context_id: str, files: list[tuple[str, str]]) -> None:
        """Attach to a conversation's next prompt the files of a prompt being edited, in place of what was attached."""
        self._pending[context_id] = [(uuid.uuid4().hex, name, content) for name, content in files]
        self._send_list(context_id)

    def has(self, context_id: str) -> bool:
        """Return whether a conversation's next prompt has anything attached."""
        return bool(self._pending.get(context_id))

    def take(self, context_id: str) -> list[tuple[str, str]]:
        """Return the name and text of each file attached to a conversation's next prompt, which no longer has them."""
        taken = self._pending.pop(context_id, [])
        if taken:
            self._send_list(context_id)

        return [(name, content) for _id, name, content in taken]

    def _send_list(self, context_id: str) -> None:
        """Tell the window what is attached to a conversation's next prompt."""
        self._send({
            "type": "attachments",
            "context_id": context_id,
            "attachments": [
                {"id": attachment_id, "name": name, "size": len(content.encode("utf-8"))}
                for attachment_id, name, content in self._pending.get(context_id, [])
            ],
        })
