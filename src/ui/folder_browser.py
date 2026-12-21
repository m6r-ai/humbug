import os
from collections.abc import Callable
from typing import Any


def browse_folders(path: str, is_mindspace: Callable[[str], bool]) -> dict[str, Any]:
    """
    Return the folders inside a folder, for the user to find a mindspace in.

    Only folders are listed, never files, and hidden folders are left out, as a
    folder chooser leaves them out.  Each says whether it is a mindspace.

    Args:
        path: An absolute folder, or "" for the user's home folder.
        is_mindspace: Says whether a folder is a mindspace.

    Returns:
        The folder, its parent (None at the top of the file system), whether it
        is itself a mindspace, and its folders sorted by name, ignoring case.

    Raises:
        ValueError: If the path is not absolute.
        OSError: If the folder cannot be read.
    """
    folder = os.path.expanduser("~") if path == "" else path
    if not os.path.isabs(folder):
        raise ValueError(f"{path} is not a full path")

    folder = os.path.normpath(folder)
    entries = []
    with os.scandir(folder) as scan:
        for entry in scan:
            if entry.name.startswith(".") or not entry.is_dir():
                continue

            entries.append({"name": entry.name, "is_mindspace": is_mindspace(entry.path)})

    entries.sort(key=lambda entry: str(entry["name"]).lower())
    parent = os.path.dirname(folder)
    return {
        "path": folder,
        "parent": parent if parent != folder else None,
        "is_mindspace": is_mindspace(folder),
        "entries": entries,
    }
