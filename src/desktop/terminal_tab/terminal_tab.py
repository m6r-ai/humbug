"""Terminal tab implementation."""

import os
import sys
import logging
from typing import Any

from PySide6.QtWidgets import QHBoxLayout, QVBoxLayout, QWidget
from PySide6.QtCore import Qt, QRegularExpression

from context.context_registry import ContextRegistry
from mindspace.mindspace_settings import MindspaceSettings
from terminal_context.terminal_context import TerminalContext

from desktop.language.language_manager import LanguageManager
from desktop.mindspace.mindspace_manager import MindspaceManager
from desktop.status_message import StatusMessage
from desktop.style_manager import StyleManager
from desktop.color_role import ColorRole
from desktop.widgets import FindWidget
from desktop.tab import TabBase
from desktop.terminal_tab.terminal_widget import TerminalWidget


class TerminalTab(TabBase):
    """Tab containing a terminal emulator."""

    def __init__(
        self,
        tab_id: str,
        terminal_context: TerminalContext,
        parent: QWidget | None = None,
    ) -> None:
        """
        Initialize terminal tab.

        Args:
            tab_id: Unique identifier for this tab, or a UUID will be generated if not provided.
            terminal_context: The context model this tab shows, which owns the
                terminal's process and emulator state
            parent: Optional parent widget
        """
        super().__init__(tab_id, parent)
        self._logger = logging.getLogger("TerminalTab")
        self._terminal_context = terminal_context
        self._command = terminal_context.command()
        self._mindspace_manager = MindspaceManager()

        settings = self._mindspace_manager.settings()
        assert settings is not None, "Settings should be available in TerminalTab"
        minimum_width = None
        if settings.terminal_fixed_width_enabled:
            minimum_width = settings.terminal_fixed_width

        # Create layout
        layout = QVBoxLayout(self)
        layout.setContentsMargins(0, 0, 0, 0)
        layout.setSpacing(0)

        # Add find widget at top (initially hidden)
        self._find_widget = FindWidget()
        self._find_widget.hide()
        self._find_widget.closed.connect(self._close_find)
        self._find_widget.search_changed.connect(self._on_search_changed)
        self._find_widget.find_next.connect(lambda: self._find_next(True))
        self._find_widget.find_previous.connect(lambda: self._find_next(False))
        layout.addWidget(self._find_widget)

        # Create terminal widget showing the model's emulator state
        self._terminal_widget = TerminalWidget(terminal_context.terminal_state(), minimum_width, self)

        # Wrap terminal widget in a centring container so the scrollbar sits
        # adjacent to the content rather than at the far right of the column.
        terminal_container = QWidget()
        terminal_container.setObjectName("TerminalContainer")
        terminal_container_layout = QHBoxLayout(terminal_container)
        terminal_container_layout.setContentsMargins(0, 0, 0, 0)
        terminal_container_layout.setSpacing(0)
        terminal_container_layout.setAlignment(Qt.AlignmentFlag.AlignHCenter)
        terminal_container_layout.addWidget(self._terminal_widget)
        layout.addWidget(terminal_container)

        # Connect signals
        self._terminal_widget.data_ready.connect(self._on_data_ready)

        self._language_manager = LanguageManager()

        self._prev_rows = 0
        self._prev_cols = 0
        self._win_padding_lines = 0

        # Initialize window size handling
        self._terminal_widget.size_changed.connect(self._on_terminal_size_changed)

        self.apply_style()

        # Connect only once the widgets the handler depends on exist, so a
        # partially constructed tab can never receive the signal.
        self._language_manager.language_changed.connect(self._on_language_changed)

    def tool_name(self) -> str:
        """Return the tool name for this tab type."""
        return "terminal"

    def tab_title_from_path(self) -> str:
        """Return a display title derived from the command, or 'Terminal'."""
        if self._command:
            return os.path.basename(self._command)

        return "Terminal"

    def on_path_renamed(self, new_path: str) -> None:
        """Terminal tabs have no meaningful path; ignore renames."""

    def attach_context_models(self, registry: ContextRegistry) -> None:
        """Attach this tab as the view of its TerminalContext."""
        self._terminal_context.attach_view(self)

    def detach_context_models(self, registry: ContextRegistry) -> None:
        """Stop being the view of this tab's TerminalContext."""
        self._terminal_context.detach_view(self)

    def terminal_output(self) -> None:
        """Show output the terminal's process has just written."""
        self._terminal_widget.show_output()
        self.set_updated(True)

    def process_started(self) -> None:
        """Show the name of the process that has just started."""
        self.update_status()

    def set_active(self, widget: QWidget, active: bool) -> None:
        """
        Set the active state of the tab.

        Args:
            widget: Widget that is being activated/deactivated
            active: True if the tab is now active, False otherwise
        """
        if active:
            self.activated.emit()

    def activate(self) -> None:
        """Activate the tab."""
        self._terminal_widget.setFocus()

    def _on_language_changed(self) -> None:
        """Update language-specific elements when language changes."""
        # Update find widget text if visible
        if not self._find_widget.isHidden():
            current, total, truncated = self._terminal_widget.get_match_status()
            self._find_widget.set_match_status(current, total, truncated)

        # Update status bar
        self.update_status()

    def _on_terminal_size_changed(self) -> None:
        """Handle terminal window resize events."""
        rows, cols = self._terminal_widget.get_terminal_size()
        if rows != self._prev_rows or cols != self._prev_cols:
            # On Windows we have to fight ConPTY because it thinks it owns the whole
            # terminal output.  This approach isn't perfect but it gets us functional
            # scrollbacks that work well in most scenarios.
            if sys.platform == 'win32':
                if 0 < self._prev_rows < rows:
                    delta = rows - self._prev_rows
                    if self._terminal_widget.has_scrollback():
                        self._terminal_widget.append_lines_to_visible(delta)
                        self._win_padding_lines += delta

                elif rows < self._prev_rows:
                    to_remove = min(self._win_padding_lines, self._prev_rows - rows)
                    if to_remove > 0:
                        self._terminal_widget.remove_lines_from_visible(to_remove)
                        self._win_padding_lines -= to_remove

            self._prev_rows = rows
            self._prev_cols = cols
            self._terminal_context.update_window_size(rows, cols)

        self.update_status()

    def _on_data_ready(self, data: bytes) -> None:
        """
        Handle input the user has typed, passing it to the terminal process.

        Args:
            data: The input to write to the PTY.
        """
        self._terminal_context.write_input(data)

    def capture_view_state(self) -> dict:
        """
        Capture this terminal tab's view state for session persistence.

        A terminal's state is its running process and scrollback, neither of
        which is persisted across sessions, so there is no view state to save.
        """
        return {}

    def restore_view_state(self, state: dict) -> None:
        """Restore this terminal tab's view state after session restore."""

    def capture_migration_state(self) -> dict:
        """
        Capture the state needed to rebuild this terminal tab in another column.

        The terminal's process and emulator state belong to its model, which the
        replacement attaches to, so they keep running through the move.
        """
        metadata: dict[str, Any] = {}
        metadata['find_widget'] = self._find_widget.create_state_metadata()

        return {
            "tab_id": self._tab_id,
            "terminal_context": self._terminal_context,
            "metadata": metadata,
        }

    @classmethod
    def rebuild_from_migration_state(cls, state: dict, parent: QWidget) -> 'TerminalTab':
        """
        Create a replacement terminal tab carrying state from a column move.

        The replacement shows the same model as the tab it replaces, so the
        process and its output carry on without interruption.
        """
        metadata = state["metadata"]
        tab = cls(state["tab_id"], state["terminal_context"], parent)

        if 'find_widget' in metadata:
            tab._find_widget.restore_from_metadata(metadata['find_widget'])

        return tab

    def set_path(self, path: str) -> None:
        """
        Set the path associated with this tab.

        Args:
            path: Path to associate with this tab
        """
        # Do nothing for terminal tabs

    def can_close_tab(self) -> bool:
        """Check if terminal can be closed."""
        return True

    def close_tab(self) -> None:
        """Close the terminal tab; the process ends when its context closes."""

    def can_save(self) -> bool:
        """Check if terminal can be saved."""
        return False

    def save(self) -> bool:
        """Save terminal (not supported)."""
        return True

    def can_save_as(self) -> bool:
        """Check if terminal can be saved as (not supported)."""
        return False

    def save_as(self) -> bool:
        """Save terminal as (not supported)."""
        return True

    def can_undo(self) -> bool:
        """Check if terminal can undo (not supported)."""
        return False

    def undo(self) -> None:
        """Undo terminal operation (not supported)."""

    def can_redo(self) -> bool:
        """Check if terminal can redo (not supported)."""
        return False

    def redo(self) -> None:
        """Redo terminal operation (not supported)."""

    def can_cut(self) -> bool:
        """Check if terminal can cut (not supported)."""
        return False

    def cut(self) -> None:
        """Cut terminal selection (not supported)."""

    def can_copy(self) -> bool:
        """Check if terminal can copy."""
        return self._terminal_widget.has_selection()

    def copy(self) -> None:
        """Copy terminal selection."""
        self._terminal_widget.copy()

    def can_paste(self) -> bool:
        """Check if terminal can paste."""
        return True

    def paste(self) -> None:
        """Paste into terminal."""
        self._terminal_widget.paste()

    def show_find(self) -> None:
        """Show the find widget."""
        # Get the selected text if any
        if self._terminal_widget.has_selection():
            text = self._terminal_widget.get_selected_text()
            # Only use selection if it's on a single line
            if '\n' not in text:
                self._find_widget.set_search_text(text)

            else:
                self._find_widget.set_search_text("")

        self._find_widget.show()
        self._find_widget.setFocus()

    def can_submit(self) -> bool:
        """Check if terminal can submit (not supported)."""
        return False

    def submit(self) -> None:
        """Submit terminal input (not supported)."""

    def update_status(self) -> None:
        """Update status bar."""
        name = self._terminal_context.process_name()
        rows, columns = self._terminal_widget.get_terminal_size()
        message = StatusMessage(
            self._language_manager.strings().terminal_status.format(
                name=name,
                columns=columns,
                rows=rows
            )
        )
        self.status_message.emit(message)

    def preferred_width(self) -> int | None:
        """Return the preferred column width based on the fixed terminal grid width, if set."""
        return self._terminal_widget.preferred_pixel_width()

    def _close_find(self) -> None:
        """Close the find widget and clear search state."""
        self._find_widget.hide()
        self._terminal_widget.clear_highlights()

    def _find_next(self, forward: bool = True) -> None:
        """Find next/previous match."""
        text, case_sensitive, regexp = self._find_widget.current_search_request()
        if regexp:
            if text and not QRegularExpression(text).isValid():
                self._find_widget.set_invalid_regexp()
                return

        self._terminal_widget.find_text(text, forward, case_sensitive, regexp)
        current, total, truncated = self._terminal_widget.get_match_status()
        self._find_widget.set_match_status(current, total, truncated)

    def _on_search_changed(self) -> None:
        """Handle search text or mode changes - update matches without navigating."""
        text, case_sensitive, regexp = self._find_widget.current_search_request()
        if regexp:
            if text and not QRegularExpression(text).isValid():
                self._find_widget.set_invalid_regexp()
                return

        self._terminal_widget.find_text(text, True, case_sensitive, regexp)
        current, total, truncated = self._terminal_widget.get_match_status()
        self._find_widget.set_match_status(current, total, truncated)

    def apply_mindspace_settings(self, settings: MindspaceSettings) -> None:
        """Apply updated mindspace settings, reacting to terminal width changes."""
        new_width = settings.terminal_fixed_width if settings.terminal_fixed_width_enabled else None
        old_width = self._terminal_widget.preferred_pixel_width()
        self._terminal_widget.set_fixed_width(new_width)
        new_pixel_width = self._terminal_widget.preferred_pixel_width()

        if new_pixel_width == old_width:
            return

        self._update_terminal_max_width()
        self.preferred_width_changed.emit()

    def _update_terminal_max_width(self) -> None:
        """Constrain the terminal widget to its preferred pixel width, or remove the constraint."""
        pixel_width = self._terminal_widget.preferred_pixel_width()
        if pixel_width is not None:
            self._terminal_widget.setMaximumWidth(pixel_width + 1)

        else:
            self._terminal_widget.setMaximumWidth(16777215)  # QWIDGETSIZE_MAX

    def apply_style(self) -> None:
        """Apply current style settings to the tab's content widgets."""
        super().apply_style()
        self._find_widget.apply_style()
        self._terminal_widget.apply_style()

        self._update_terminal_max_width()

        new_stylesheet = self._build_stylesheet()
        if new_stylesheet != self.styleSheet():
            self.setStyleSheet(new_stylesheet)

    def _build_stylesheet(self) -> str:
        """Build the stylesheet for this tab."""
        style_manager = StyleManager()
        return f"""
            #TerminalWidget {{
                background-color: {style_manager.get_color_str(ColorRole.TAB_BACKGROUND_ACTIVE)};
                border: none;
            }}
            #TerminalWidget::viewport {{
                background-color: {style_manager.get_color_str(ColorRole.TAB_BACKGROUND_ACTIVE)};
                border: none;
            }}
            #TerminalWidget::corner {{
                background-color: {style_manager.get_color_str(ColorRole.SCROLLBAR_BACKGROUND)};
            }}

            {style_manager.get_scrollbar_stylesheet("#TerminalWidget QScrollBar")}
        """
