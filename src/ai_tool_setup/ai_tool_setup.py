import os
from collections.abc import Callable
from pathlib import Path

from ai_tool import AIToolManager
from clock_ai_tool.clock_ai_tool import ClockAITool
from conversation_ai_tool.conversation_ai_tool import ConversationAITool
from delegate_ai_tool import DelegateAITool
from document_converter_ai_tool.document_converter_ai_tool import DocumentConverterAITool
from editor_ai_tool.editor_ai_tool import EditorAITool
from filesystem_ai_tool.filesystem_access_settings import FilesystemAccessSettings
from filesystem_ai_tool.filesystem_ai_tool import FileSystemAITool
from git_ai_tool.git_ai_tool import GitAITool
from help_ai_tool.help_ai_tool import HelpAITool
from http_ai_tool.http_access_settings import HttpAccessSettings
from http_ai_tool.http_ai_tool import HttpAITool
from menai_ai_tool.menai_ai_tool import MenaiAITool
from mindspace.mindspace import Mindspace
from mindspace.mindspace_error import MindspaceError, MindspaceHumbugPathError
from preview_ai_tool.preview_ai_tool import PreviewAITool
from system_ai_tool.system_ai_tool import SystemAITool
from terminal_ai_tool.terminal_ai_tool import TerminalAITool
from user.user_settings import UserSettings


def register_ai_tools(mindspace: Mindspace, get_user_settings: Callable[[], UserSettings]) -> None:
    """
    Register every AI tool Humbug offers with the tool manager.

    This is the one definition of the tool set, so that every front-end offers the
    same tools under the same access rules.

    Args:
        mindspace: The mindspace model the tools act on.
        get_user_settings: Returns the current user settings, read each time a tool
            needs its access lists so that a settings change applies immediately.
    """
    ai_tool_manager = AIToolManager()

    def resolve_path(path: str) -> tuple[Path, str]:
        return _resolve_mindspace_path(mindspace, path)

    def get_filesystem_access_settings() -> FilesystemAccessSettings:
        return _filesystem_access_settings(mindspace, get_user_settings())

    def get_http_access_settings() -> HttpAccessSettings:
        return _http_access_settings(get_user_settings())

    # Store Menai tool instance so we can update its module path when mindspace changes
    menai_tool = MenaiAITool()
    menai_tool.set_mindspace(mindspace)
    ai_tool_manager.register_tool(ClockAITool(), "Clock: gets the current time and date")
    ai_tool_manager.register_tool(
        ConversationAITool(mindspace), "Conversation: operations for interacting with conversation tabs"
    )
    ai_tool_manager.register_tool(
        DelegateAITool(mindspace), "Delegate: delegates tasks to specialized AI instances"
    )
    ai_tool_manager.register_tool(
        DocumentConverterAITool(resolve_path, mindspace),
        "DocumentConverter: converts documents between supported formats in the current mindspace"
    )
    ai_tool_manager.register_tool(
        EditorAITool(mindspace), "Editor: operations for interacting with editor tabs"
    )
    ai_tool_manager.register_tool(
        FileSystemAITool(
            resolve_path,
            get_filesystem_access_settings,
            mindspace
        ),
        "FileSystem: handles file operations in the current mindspace"
    )
    ai_tool_manager.register_tool(
        GitAITool(mindspace),
        "Git: version control operations for git repositories in the current mindspace"
    )
    ai_tool_manager.register_tool(
        HelpAITool(ai_tool_manager), "Help: provides detailed documentation for AI tools and operations"
    )
    ai_tool_manager.register_tool(
        HttpAITool(mindspace, get_http_access_settings),
        "HTTP: fetch URLs, make POST requests, and download files"
    )
    ai_tool_manager.register_tool(
        menai_tool, "Menai: evaluates expressions using Menai Language syntax"
    )
    ai_tool_manager.register_tool(
        PreviewAITool(mindspace), "Preview: operations for interacting with preview tabs"
    )
    ai_tool_manager.register_tool(
        SystemAITool(mindspace),
        "System: manages UI tab lifecycle operations (create, open, close, organize tabs)"
    )
    ai_tool_manager.register_tool(
        TerminalAITool(mindspace), "Terminal: operations for interacting with terminal tabs"
    )


def _resolve_mindspace_path(mindspace: Mindspace, path: str) -> tuple[Path, str]:
    """Resolve a path to an absolute filesystem path and a mindspace-relative path."""
    if not mindspace.has_mindspace():
        raise ValueError("No mindspace open")

    # If the path is absolute and already resolves within the mindspace, use it directly.
    # Otherwise, if it starts with a separator, treat it as mindspace-root-relative by
    # stripping the leading separator before joining to the mindspace root.
    if os.path.isabs(path):
        abs_path = os.path.abspath(path)

    elif path.startswith(os.sep):
        abs_path = mindspace.get_absolute_path(path[1:])

    else:
        abs_path = mindspace.get_absolute_path(path)

    resolved_path = Path(abs_path).resolve()

    # Verify the resolved path is within the mindspace and outside .humbug/.
    # This is the single tool-facing path rule; see Mindspace.resolve_tool_path.
    try:
        _, relative_path = mindspace.resolve_tool_path(str(resolved_path))

    except MindspaceHumbugPathError:
        # A .humbug/ path is always forbidden and must never be treated as a
        # candidate for external access.  Let it propagate unchanged.
        raise

    except MindspaceError as e:
        raise ValueError(str(e)) from e

    return resolved_path, relative_path


def _filesystem_access_settings(mindspace: Mindspace, user_settings: UserSettings) -> FilesystemAccessSettings:
    """Get filesystem access settings from user settings."""
    # The mindspace's own .humbug/ directory is always denied, in addition to the
    # user-configured denylist.  This is defence in depth: resolve_tool_path already
    # rejects .humbug/ paths, but including it here guarantees a hard denial rather
    # than an approval prompt even if a path reaches the denylist check by another route.
    denylist = list(user_settings.external_file_denylist)
    if mindspace.has_mindspace():
        humbug_dir = os.path.join(
            mindspace.mindspace_path(), Mindspace.MINDSPACE_DIR
        )
        denylist.append(os.path.join(humbug_dir, "**"))

    return FilesystemAccessSettings(
        allow_external_access=user_settings.allow_external_file_access,
        external_allowlist=user_settings.external_file_allowlist,
        external_denylist=denylist
    )


def _http_access_settings(user_settings: UserSettings) -> HttpAccessSettings:
    """Get HTTP access settings from user settings."""
    return HttpAccessSettings(
        allow_external_http_access=user_settings.allow_external_http_access,
        external_http_allowlist=user_settings.external_http_allowlist,
        external_http_denylist=user_settings.external_http_denylist
    )
