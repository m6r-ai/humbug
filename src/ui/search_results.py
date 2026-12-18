import os
import re
from typing import Any

from mindspace.mindspace_content_type import MindspaceContentType
from mindspace.mindspace_search_engine import MindspaceSearchEngine, MindspaceSearchMatch


def pattern_problem(query: str, regexp: bool) -> str | None:
    """Return why a regular expression cannot be searched for, or None if it can, or is not one."""
    if not regexp:
        return None

    try:
        re.compile(query.strip())

    except re.error as e:
        return f"That is not a regular expression Humbug understands: {e}"

    return None


def match_span(text: str, query: str, options: dict[str, bool]) -> tuple[int, int] | None:
    """
    Return where a search matches in a line, as the search engine matches it, so the match can be shown.

    Args:
        text: The line.
        query: What was searched for.
        options: case_sensitive, whole_word and regexp.

    Returns:
        The first match's column, counted from 1, and its length, or None if the line no longer matches.
    """
    query = query.strip()
    if not query or pattern_problem(query, options.get("regexp", False)) is not None:
        return None

    if options.get("regexp", False):
        pattern_text = query

    elif options.get("whole_word", False):
        pattern_text = rf"\b{re.escape(query)}\b"

    else:
        pattern_text = re.escape(query)

    found = re.search(pattern_text, text, 0 if options.get("case_sensitive", False) else re.IGNORECASE)
    if found is None or found.end() == found.start():
        return None

    return found.start() + 1, found.end() - found.start()


def group_matches(matches: list[MindspaceSearchMatch], conversations_dir: str) -> list[dict[str, Any]]:
    """
    Group search matches by the file they are in, in the order the files were found, dropping repeats.

    A conversation's path is given relative to the conversations folder, as the
    Conversations panel names it; any other file's is relative to the mindspace.

    Args:
        matches: What the search found.
        conversations_dir: The mindspace's conversations folder.

    Returns:
        One group per file: its kind, path and matches.
    """
    groups: dict[str, dict[str, Any]] = {}
    seen: set[tuple[str, int | None, str, bool]] = set()
    for match in matches:
        key = (match.path, match.line_number, match.line_text, match.is_path_match)
        if key in seen:
            continue

        seen.add(key)
        group = groups.get(match.path)
        if group is None:
            is_conversation = match.content_type == MindspaceContentType.CONVERSATIONS
            path = os.path.relpath(match.path, conversations_dir) if is_conversation else match.relative_path
            group = {
                "kind": "conversation" if is_conversation else "file",
                "path": path.replace(os.sep, "/"),
                "label": match.relative_path.replace(os.sep, "/"),
                "matches": [],
            }
            groups[match.path] = group

        group["matches"].append({
            "line": match.line_number,
            "text": match.line_text,
            "is_path_match": match.is_path_match,
            "message_id": match.message_id,
        })

    return list(groups.values())


def search_mindspace(
    mindspace_path: str,
    conversations_dir: str,
    query: str,
    options: dict[str, bool],
) -> dict[str, Any]:
    """
    Search a mindspace's file names and contents, returning what was found grouped by file.

    Args:
        mindspace_path: The mindspace.
        conversations_dir: Its conversations folder.
        query: What to look for.
        options: case_sensitive, whole_word, regexp and include_hidden.

    Returns:
        The groups of matches, and whether the search stopped at its limit.
    """
    matches = MindspaceSearchEngine().search(mindspace_path, query, **options)
    return {
        "results": group_matches(matches, conversations_dir),
        "truncated": len(matches) >= MindspaceSearchEngine.MAX_MATCHES,
    }
