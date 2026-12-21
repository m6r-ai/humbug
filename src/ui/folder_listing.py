import os
from typing import Any

from mindspace.mindspace import Mindspace
from mindspace.mindspace_error import MindspaceError
from user.user_file_sort_order import UserFileSortOrder


def list_folder(mindspace: Mindspace, path: str, sort_order: UserFileSortOrder) -> dict[str, Any]:
    """
    Return what a folder of the mindspace holds, as the Files panel shows it.

    Hidden files are listed, as they are in the Qt desktop; the .humbug folder
    never is.  Entries are sorted by name, ignoring case, with folders first
    unless the user chose plain alphabetical order.

    Args:
        mindspace: The open mindspace.
        path: The folder, relative to the mindspace; "" for the mindspace itself.
        sort_order: How the user chose to sort files.

    Returns:
        The folder's mindspace-relative path, and its entries' names and whether each is a folder.

    Raises:
        MindspaceError: If the path is outside the mindspace or inside .humbug.
        OSError: If the folder cannot be read.
    """
    absolute, relative = mindspace.resolve_tool_path(os.path.join(mindspace.mindspace_path(), path))
    if relative == os.curdir:
        relative = ""

    entries: list[tuple[str, bool]] = []
    with os.scandir(absolute) as scan:
        for entry in scan:
            if not relative and entry.name == Mindspace.MINDSPACE_DIR:
                continue

            entries.append((entry.name, entry.is_dir()))

    if sort_order == UserFileSortOrder.ALPHABETICAL:
        entries.sort(key=lambda entry: entry[0].lower())

    else:
        entries.sort(key=lambda entry: (not entry[1], entry[0].lower()))

    return {
        "path": relative.replace(os.sep, "/"),
        "entries": [{"name": name, "is_dir": is_dir} for name, is_dir in entries],
    }


def mindspace_file(mindspace: Mindspace, path: str) -> str:
    """
    Return a tab's path as the Files panel names it, so the panel can mark it.

    The path is resolved as a folder's is listed, so a file reached through a
    link is named as the tree shows it.

    Args:
        mindspace: The open mindspace.
        path: The tab's path: absolute, or relative to the mindspace.

    Returns:
        The path relative to the mindspace, with "/" between its parts, or "" if
        there is none, it is the mindspace itself, or it is outside the
        mindspace or inside .humbug.
    """
    if not path or not mindspace.has_mindspace():
        return ""

    try:
        _absolute, relative = mindspace.resolve_tool_path(os.path.join(mindspace.mindspace_path(), path))

    except MindspaceError:
        return ""

    return "" if relative == os.curdir else relative.replace(os.sep, "/")
