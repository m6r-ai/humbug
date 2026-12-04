from collections.abc import Callable
import logging
import math
from typing import cast

from PySide6.QtWidgets import QAbstractItemView, QWidget, QVBoxLayout, QHBoxLayout, QStackedWidget, QApplication
from PySide6.QtCore import Signal, QTimer, QPoint
from PySide6.QtGui import QPixmap, QResizeEvent

from context.context_info import ContextInfo
from context.context_registry import ContextEvent, ContextRegistry

from desktop.drop_payload import DropPayload
from desktop.language.language_manager import LanguageManager
from desktop.file_utils import is_binary_image_file
from desktop.mindspace.mindspace_manager import MindspaceManager
from desktop.status_message import StatusMessage
from desktop.style_manager import StyleManager
from desktop.tab.tab_base import TabBase
from desktop.tab_manager.column_splitter import ColumnSplitter
from desktop.tab_manager.column_widths import fit_column_widths
from desktop.tab_manager.column_widget import ColumnWidget
from desktop.tab_manager.spacer_drop_widget import SpacerDropWidget
from desktop.tab_manager.tab_bar import TabBar
from desktop.tab_manager.tab_carousel import TabCarouselWidget
from desktop.tab_manager.tab_manager_error import TabManagerError
from desktop.tab_manager.tab_overview import TabOverviewEntry, TabOverviewWidget
from desktop.tab_manager.tab_style import build_tab_manager_stylesheet, build_tab_bar_stylesheet
from desktop.tab_manager.welcome_widget import WelcomeWidget
from desktop.user.user_settings import UserSettings

ContextFactory = Callable[[ContextInfo, ContextRegistry, QWidget], "TabBase | None"]


# Supplies extra (label, action) entries for a tab's context menu.
TabMenuProvider = Callable[[TabBase], list[tuple[str, Callable[[], None]]]]
BackgroundOpenProvider = Callable[[ContextInfo, str], bool]


class TabManager(QWidget):
    """Manages multiple tabs across multiple columns."""

    status_message = Signal(StatusMessage)
    tab_changed = Signal()
    tab_closed = Signal(str)
    user_settings_requested = Signal()

    def __init__(
        self,
        open_path: Callable[[DropPayload], str | None],
        parent: QWidget | None = None
    ) -> None:
        """Initialize the tab manager."""
        super().__init__(parent)

        self._mindspace_manager = MindspaceManager()
        self._language_manager = LanguageManager()
        self._logger = logging.getLogger("TabManager")

        # Subscribe to mindspace open/close so we can wire registry callbacks
        self._mindspace_manager.settings_changed.connect(self._on_mindspace_settings_changed)
        self._registry_subscribed = False
        self._restoring = False

        self.setObjectName("TabManager")

        self._open_path = open_path

        # Track MRU order for each column
        self._column_mru_order: dict[ColumnWidget, list[str]] = {}

        # Create main layout
        main_layout = QVBoxLayout(self)
        main_layout.setContentsMargins(0, 0, 0, 0)
        main_layout.setSpacing(0)

        # Create stack widget for tab container and welcome message
        self._stack = QStackedWidget()
        main_layout.addWidget(self._stack)

        # Create welcome widget
        self._welcome_widget = WelcomeWidget()
        self._welcome_widget.payload_dropped.connect(self._on_welcome_widget_payload_dropped)
        self._welcome_widget.user_settings_requested.connect(self.user_settings_requested.emit)
        self._stack.addWidget(self._welcome_widget)

        # Create widget to hold columns
        self._columns_widget = QWidget()

        # Create splitter for columns before the layout so we can add it immediately
        self._column_splitter = ColumnSplitter()
        self._column_splitter.setHandleWidth(1)

        # Wrap splitter in an HBox with fixed spacers either side for centring
        self._columns_layout = QHBoxLayout(self._columns_widget)
        self._columns_layout.setContentsMargins(0, 0, 0, 0)
        self._columns_layout.setSpacing(0)
        self._left_spacer = SpacerDropWidget(line_on_right=True)
        self._left_spacer.setFixedWidth(0)
        self._right_spacer = SpacerDropWidget(line_on_right=False)
        self._right_spacer.setFixedWidth(0)
        self._left_spacer.payload_dropped.connect(self._on_left_spacer_payload_dropped)
        self._right_spacer.payload_dropped.connect(self._on_right_spacer_payload_dropped)
        self._left_spacer.tab_dropped.connect(self._on_left_spacer_tab_dropped)
        self._right_spacer.tab_dropped.connect(self._on_right_spacer_tab_dropped)
        self._columns_layout.addWidget(self._left_spacer)
        self._columns_layout.addWidget(self._column_splitter)
        self._columns_layout.addWidget(self._right_spacer)
        self._stack.addWidget(self._columns_widget)

        # Connect to the splitter's moved signal
        self._column_splitter.splitterMoved.connect(self._on_column_splitter_splitter_moved)
        self._column_splitter.user_resize_started.connect(self._on_column_resize_started)
        self._column_splitter.user_resize_finished.connect(self._on_column_resize_finished)

        # Track whether the user has manually resized columns so we can preserve their widths.
        self._user_column_widths: list[int] | None = None

        self._style_manager = StyleManager()

        # Create initial column
        self._tab_columns: list[ColumnWidget] = []
        self._create_column(0)

        # Track active column
        self._active_column = self._tab_columns[0]

        # Activation timer used to ensure tabs are activated correctly.  We only allow
        # one activation at a time so we don't get races when we open a new tab but
        # return back to the original.
        self._activation_timer = QTimer(self)
        self._activation_timer.setSingleShot(True)
        self._activation_timer.timeout.connect(self._activate_current_tab)
        self._activation_timer.setInterval(1)

        # True while the manager is making a tab current itself.  Qt reports that as
        # currentChanged exactly as it reports the user selecting a tab, so the handler
        # has to be told which it is: only a user selection may decide focus.
        self._selecting_tab = False

        # Deferral timer. Parented to self so it is torn down with the manager and can
        # never fire after the widgets it touches are deleted.
        self._thumbnail_refresh_timer = QTimer(self)
        self._thumbnail_refresh_timer.setSingleShot(True)
        self._thumbnail_refresh_timer.timeout.connect(self._refresh_current_tab_thumbnails)

        # Column sizes are recomputed once the event loop has settled, so the change
        # that made them stale is complete before they are measured.  One timer serves
        # every request, so changes made in the same turn cost one layout pass.
        self._layout_pass_timer = QTimer(self)
        self._layout_pass_timer.setSingleShot(True)
        self._layout_pass_timer.timeout.connect(self.show_all_columns)

        # Set initial state
        self._stack.setCurrentWidget(self._welcome_widget)

        # Track tabs
        self._tabs: dict[str, TabBase] = {}

        self._context_factories: dict[str, ContextFactory] = {}
        self._tab_menu_providers: list[TabMenuProvider] = []
        self._background_open_providers: list[BackgroundOpenProvider] = []
        self._current_status_tab: TabBase | None = None

        # Lazily-created overlays: grid overview and carousel ("recents screens")
        self._tab_overview: TabOverviewWidget | None = None
        self._tab_carousel: TabCarouselWidget | None = None

    def register_context_factory(self, tool_name: str, factory: ContextFactory) -> None:
        """
        Register a context factory for live context-open events.

        Args:
            tool_name: The tool name string (e.g. 'editor', 'conversation').
            factory: Callable(info, registry, parent) -> TabBase | None.
        """
        self._context_factories[tool_name] = factory

    def add_tab_menu_provider(self, provider: "TabMenuProvider") -> None:
        """
        Add extra entries to the context menu of tab labels.

        Args:
            provider: Callable(tab) returning (label, action) pairs to append to that
                tab's menu; an empty list adds nothing.
        """
        self._tab_menu_providers.append(provider)

    def add_background_open_provider(self, provider: "BackgroundOpenProvider") -> None:
        """
        Let a feature open some tabs in the background.

        A tab opened in the background is added to the active column without
        becoming its current tab and without taking focus, so work that runs on
        its own does not pull the user away from what they are looking at.

        Args:
            provider: Callable(context info, requester ID) returning True if that
                context's tab should open in the background.
        """
        self._background_open_providers.append(provider)

    def _opens_in_background(self, info: ContextInfo, requester_id: str) -> bool:
        """Return True if any provider asks for a context's tab to open in the background."""
        for provider in self._background_open_providers:
            try:
                if provider(info, requester_id):
                    return True

            except Exception:
                self._logger.exception("Background open provider failed for context %s", info.context_id)

        return False

    def _get_tab_info(self, tab: TabBase) -> dict[str, str | int | bool]:
        """
        Get detailed information about a specific tab.

        Args:
            tab: The tab we want information about

        Returns:
            Dictionary containing tab information:
            - tab_id: Unique identifier for the tab
            - title: Display title of the tab
            - type: Type of tab (conversation, editor, preview, etc.)
            - path: File path (if applicable, relative to mindspace)
            - column_index: Index of the column containing the tab
            - is_active: Whether this tab is currently active in its column
            - is_active_column: Whether this tab's column is the active column
            - is_modified: Whether the tab has unsaved changes
            - is_ephemeral: Whether the tab is temporary
        """
        tab_id = tab.tab_id()
        tab_index, tab_bar = self._find_tab_bar_and_index(tab)

        # Get relative path if available
        path = tab.path()
        relative_path = ""
        if path:
            relative_path = self._mindspace_manager.get_relative_path(path)

        # Find the column containing this tab
        column_index = -1
        for index, column in enumerate(self._tab_columns):
            if column.indexOf(tab) != -1:
                column_index = index
                break

        return {
            "tab_id": tab_id,
            "title": tab_bar.get_tab_text(tab_index) if tab_bar and tab_index != -1 else "",
            "type": tab.tool_name(),
            "path": relative_path,
            "column_index": column_index,
            "is_modified": tab.is_modified(),
            "is_ephemeral": tab.is_ephemeral()
        }

    def get_tab_info_by_id(self, tab_id: str) -> dict[str, str | int | bool] | None:
        """
        Get information about a specific tab or the current tab.

        Args:
            tab_id: ID of the tab to get information for. If None, uses the current tab.

        Returns:
            Dictionary containing tab information or None if tab not found
        """
        tab = self._tabs.get(tab_id)
        if not tab:
            return None

        return self._get_tab_info(tab)

    def get_tab_by_id(self, tab_id: str) -> TabBase | None:
        """
        Get a tab by its ID.

        Args:
            tab_id: ID of the tab to retrieve

        Returns:
            The TabBase instance for the specified tab ID or None if not found
        """
        tab = self._tabs.get(tab_id)
        if not tab:
            return None

        return tab

    def get_all_tabs(self) -> list[TabBase]:
        """Return all currently open tabs."""
        return list(self._tabs.values())

    def list_all_tabs(self) -> list[dict[str, str | int | bool]]:
        """
        Get information about all currently open tabs across all columns.

        Returns:
            List of dictionaries containing tab information
        """
        tab_info = []

        for column in self._tab_columns:
            for tab_index in range(column.count()):
                tab = cast(TabBase, column.widget(tab_index))
                tab_info.append(self._get_tab_info(tab))

        return tab_info

    def move_tab_to_column(self, tab_id: str, target_column_index: int) -> None:
        """
        Move a tab to a specific column by index.

        Args:
            tab_id: ID of the tab to move
            target_column_index: Index of the target column (0-based)

        Raises:
            TabManagerError: If target_column_index is invalid or tab_id doesn't exist
        """
        tab = self._tabs.get(tab_id)
        if not tab:
            raise TabManagerError(f"Tab with ID '{tab_id}' not found")

        source_column = self._find_column_for_tab(tab)
        if source_column is None:
            raise TabManagerError(f"Could not find column for tab '{tab_id}'")

        if target_column_index < 0:
            raise TabManagerError(f"Target column index must be non-negative, got {target_column_index}")

        if target_column_index >= 6:
            raise TabManagerError(f"Target column index must be less than 6, got {target_column_index}")

        if target_column_index >= len(self._tab_columns):
            self._create_column(len(self._tab_columns))
            target_column_index = len(self._tab_columns) - 1

        target_column = self._tab_columns[target_column_index]

        if source_column == target_column:
            return

        self._move_tab_between_columns(tab, source_column, target_column)

        self._active_column = target_column
        self.show_all_columns()
        self._update_tabs()

    def _update_mru_order(self, tab: TabBase, column: ColumnWidget, most_recent: bool = True) -> None:
        """
        Update the MRU order when a tab is activated or added.

        Args:
            tab: The tab that was activated or added
            column: The column containing the tab
            most_recent: False for a tab added behind the current one, which has not
                been used yet and so is the least recently used
        """
        tab_id = tab.tab_id()
        mru_list = self._column_mru_order[column]

        if tab_id in mru_list:
            mru_list.remove(tab_id)

        if most_recent:
            mru_list.insert(0, tab_id)

        else:
            mru_list.append(tab_id)

    def _get_next_mru_tab(self, column: ColumnWidget, excluding_tab_id: str | None = None) -> TabBase | None:
        """
        Get the next most recently used tab in a column.

        Args:
            column: The column to search in
            excluding_tab_id: Tab ID to exclude from selection

        Returns:
            The next MRU tab or None if no suitable tab found
        """
        mru_list = self._column_mru_order[column]

        for tab_id in mru_list:
            if excluding_tab_id and tab_id == excluding_tab_id:
                continue

            if tab_id in self._tabs:
                tab = self._tabs[tab_id]
                if self._find_column_for_tab(tab) == column:
                    return tab

        return None

    def _close_ephemeral_tab_in_column(self, column: ColumnWidget, new_tab: TabBase) -> None:
        """Close any ephemeral tab in the specified column, except for the new one."""
        for i in range(column.count()):
            tab = cast(TabBase, column.widget(i))
            if tab.tab_id() == new_tab.tab_id():
                continue

            if tab.is_ephemeral():
                self.close_tab_by_id(tab.tab_id(), force_close=True)
                break

    def _on_tab_label_close_clicked(self, tab_id: str) -> None:
        """
        Handle close button click on a tab label.

        Args:
            tab_id: ID of the tab to close
        """
        self.close_tab_by_id(tab_id)
        self.tab_closed.emit(tab_id)

    def _on_tab_label_double_clicked(self, tab_id: str) -> None:
        """
        Handle double-click on a tab label, making ephemeral tabs persistent.

        Args:
            tab_id: ID of the tab that was double-clicked
        """
        tab = self._tabs.get(tab_id)
        if tab is None:
            return

        if tab.is_ephemeral():
            self._make_tab_permanent(tab, sync_registry=True)

    def _on_tab_label_context_menu(self, tab_id: str, global_pos: QPoint) -> None:
        """
        Show the context menu for a tab label.

        Args:
            tab_id: ID of the tab that was right-clicked
            global_pos: Global position at which to show the menu
        """
        tab = self._tabs.get(tab_id)
        if tab is None:
            return

        column = self._find_column_for_tab(tab)
        if column is None:
            return

        tab_index = column.indexOf(tab)
        tab_count = column.count()

        strings = self._language_manager.strings()
        menu = self._style_manager.create_menu(self)

        # In right-to-left layouts the visual order is mirrored, so "left"
        # corresponds to higher tab indexes and "right" to lower ones.  This
        # flag names that mirroring rather than a direction: it is True when
        # visual left coincides with a lower tab index or column index.
        visual_left_is_lower_index = self._language_manager.left_to_right()
        has_tabs_before = tab_index > 0
        has_tabs_after = tab_index < tab_count - 1

        close_left_action = menu.addAction(strings.close_tabs_to_left)
        close_left_action.setEnabled(
            has_tabs_before if visual_left_is_lower_index else has_tabs_after
        )

        close_right_action = menu.addAction(strings.close_tabs_to_right)
        close_right_action.setEnabled(
            has_tabs_after if visual_left_is_lower_index else has_tabs_before
        )

        close_others_action = menu.addAction(strings.close_other_tabs)
        close_others_action.setEnabled(tab_count > 1)

        close_column_action = menu.addAction(strings.close_column)
        close_column_action.setEnabled(True)

        menu.addSeparator()

        move_to_left_column_action = menu.addAction(strings.move_tab_to_left_column)
        move_to_left_column_action.setEnabled(
            self._can_move_tab_to_adjacent_column(tab, move_left=visual_left_is_lower_index)
        )

        move_to_right_column_action = menu.addAction(strings.move_tab_to_right_column)
        move_to_right_column_action.setEnabled(
            self._can_move_tab_to_adjacent_column(tab, move_left=not visual_left_is_lower_index)
        )

        move_to_new_column_action = menu.addAction(strings.move_tab_to_new_column)
        move_to_new_column_action.setEnabled(
            self._can_move_tab_to_new_column(column)
        )

        menu.addSeparator()

        move_left_action = menu.addAction(strings.move_tab_left)
        move_left_action.setEnabled(
            self._can_move_tab_within_column(tab, towards_start=visual_left_is_lower_index)
        )

        move_right_action = menu.addAction(strings.move_tab_right)
        move_right_action.setEnabled(
            self._can_move_tab_within_column(tab, towards_start=not visual_left_is_lower_index)
        )

        move_to_start_action = menu.addAction(strings.move_tab_to_start)
        move_to_start_action.setEnabled(self._can_move_tab_within_column(tab, towards_start=True))

        move_to_end_action = menu.addAction(strings.move_tab_to_end)
        move_to_end_action.setEnabled(self._can_move_tab_within_column(tab, towards_start=False))

        extra_actions = {}
        for provider in self._tab_menu_providers:
            entries = provider(tab)
            if entries:
                menu.addSeparator()

            for label, callback in entries:
                extra_actions[menu.addAction(label)] = callback

        action = menu.exec_(global_pos)
        if action is None:
            return

        if action in extra_actions:
            extra_actions[action]()
            return

        close_before_action = close_left_action if visual_left_is_lower_index else close_right_action
        close_after_action = close_right_action if visual_left_is_lower_index else close_left_action
        move_before_action = move_left_action if visual_left_is_lower_index else move_right_action
        move_after_action = move_right_action if visual_left_is_lower_index else move_left_action
        move_to_previous_column_action = (
            move_to_left_column_action if visual_left_is_lower_index else move_to_right_column_action
        )
        move_to_next_column_action = (
            move_to_right_column_action if visual_left_is_lower_index else move_to_left_column_action
        )

        if action == close_before_action:
            self._close_tabs_in_column(column, list(range(0, tab_index)))

        elif action == close_after_action:
            self._close_tabs_in_column(column, list(range(tab_index + 1, tab_count)))

        elif action == close_others_action:
            self._close_tabs_in_column(column, [i for i in range(tab_count) if i != tab_index])

        elif action == close_column_action:
            self._close_tabs_in_column(column, list(range(tab_count)))

        elif action == move_to_previous_column_action:
            self.move_tab_to_adjacent_column(tab_id, True)

        elif action == move_to_next_column_action:
            self.move_tab_to_adjacent_column(tab_id, False)

        elif action == move_to_new_column_action:
            # split_column(True) keeps the tab at its current index and pushes
            # its neighbours right, so it opens the new column to the visual
            # left.  The new column should open to the visual right, which is
            # the inverse of the mirroring flag.
            self.move_tab_to_new_column(tab_id, not visual_left_is_lower_index)

        elif action == move_before_action:
            self.move_tab_within_column(tab_id, True)

        elif action == move_after_action:
            self.move_tab_within_column(tab_id, False)

        elif action == move_to_start_action:
            self.move_tab_to_column_end(tab_id, True)

        elif action == move_to_end_action:
            self.move_tab_to_column_end(tab_id, False)

    def _close_tabs_in_column(self, column: ColumnWidget, indexes: list[int]) -> None:
        """
        Close the tabs at the given indexes within a column.

        Args:
            column: Column containing the tabs
            indexes: Tab indexes to close, relative to the column's current layout
        """
        tab_ids = [cast(TabBase, column.widget(i)).tab_id() for i in indexes]
        for close_id in tab_ids:
            self.close_tab_by_id(close_id)
            if close_id not in self._tabs:
                self.tab_closed.emit(close_id)

    def _on_tab_updated_state_changed(self, _tab_id: str, _is_updated: bool) -> None:
        """
        Update a tab's updated state.

        Args:
            tab_id: ID of the tab to update
            is_updated: Whether the tab has updated content
        """
        self._update_tabs(change_focus=False)

    def _on_tab_file_state_changed(self, tab_id: str, file_exists: bool) -> None:
        """
        Update a tab's file state.

        Args:
            tab_id: ID of the tab to update
            file_exists: Whether the tab's file exists
        """
        tab = self._tabs.get(tab_id)
        if tab:
            tab_index, tab_bar = self._find_tab_bar_and_index(tab)
            if tab_bar and tab_index != -1:
                tab_bar.set_tab_file_missing(tab_index, not file_exists)

    def _remove_tab_from_column(
        self,
        tab: TabBase,
        column: ColumnWidget,
        close_context: bool = True,
    ) -> None:
        """
        Remove a tab from a column and clean up associated data.

        Closing the context is optional because a tab that is being moved to
        another column leaves this column without leaving the workspace.  The
        context must survive such a move: it owns the tab's model, content
        state and view state, all of which a close would discard.

        Args:
            tab: Tab to remove
            column: Column containing the tab
            close_context: Whether to close the tab's context in the registry
        """
        tab_id = tab.tab_id()

        # Remove from MRU order
        mru_list = self._column_mru_order[column]
        if tab_id in mru_list:
            mru_list.remove(tab_id)

        del self._tabs[tab_id]
        if close_context:
            self._mindspace_manager.mindspace().contexts().close(tab_id)

        index = column.indexOf(tab)
        tab_bar = column.tabBar()
        if isinstance(tab_bar, TabBar):
            tab_bar.remove_tab_data(tab_id)

        column.removeTab(index)
        tab.deleteLater()
        self._schedule_layout_pass()

    def _on_mindspace_settings_changed(self) -> None:
        """Wire or unwire registry callbacks when a mindspace opens or closes."""
        if self._mindspace_manager.has_mindspace():
            self._subscribe_to_registry()
            self._apply_mindspace_settings_to_tabs()

        else:
            self._unsubscribe_from_registry()

    def _apply_mindspace_settings_to_tabs(self) -> None:
        """Forward updated mindspace settings to all open tabs."""
        settings = self._mindspace_manager.settings()
        if settings is None:
            return

        for tab in self._tabs.values():
            tab.apply_mindspace_settings(settings)

    def _subscribe_to_registry(self) -> None:
        """Register TabManager as a subscriber to the active ContextRegistry."""
        if self._registry_subscribed:
            return

        registry = self._mindspace_manager.mindspace().contexts()
        registry.register_callback(ContextEvent.OPENED, self._on_context_opened)
        registry.register_callback(ContextEvent.CLOSED, self._on_context_closed)
        registry.register_callback(ContextEvent.UPDATED, self._on_context_updated)
        registry.register_callback(ContextEvent.MOVED, self._on_context_moved)
        registry.register_callback(ContextEvent.REORDERED, self._on_context_reordered)
        registry.register_callback(ContextEvent.FOCUSED, self._on_context_focused)
        registry.register_callback(ContextEvent.COLUMN_SPLIT, self._on_column_split)
        registry.register_callback(ContextEvent.COLUMN_MERGE, self._on_column_merge)
        registry.register_callback(ContextEvent.COLUMN_SWAP, self._on_column_swap)
        self._registry_subscribed = True

    def _unsubscribe_from_registry(self) -> None:
        """Unregister TabManager from the ContextRegistry."""
        if not self._registry_subscribed:
            return

        if self._mindspace_manager.has_mindspace():
            registry = self._mindspace_manager.mindspace().contexts()
            registry.unregister_callback(ContextEvent.OPENED, self._on_context_opened)
            registry.unregister_callback(ContextEvent.CLOSED, self._on_context_closed)
            registry.unregister_callback(ContextEvent.UPDATED, self._on_context_updated)
            registry.unregister_callback(ContextEvent.MOVED, self._on_context_moved)
            registry.unregister_callback(ContextEvent.REORDERED, self._on_context_reordered)
            registry.unregister_callback(ContextEvent.FOCUSED, self._on_context_focused)
            registry.unregister_callback(ContextEvent.COLUMN_SPLIT, self._on_column_split)
            registry.unregister_callback(ContextEvent.COLUMN_MERGE, self._on_column_merge)
            registry.unregister_callback(ContextEvent.COLUMN_SWAP, self._on_column_swap)

        self._registry_subscribed = False

    def _on_context_opened(self, info: ContextInfo, is_ephemeral: bool, requester_id: str = "") -> None:
        """
        React to a context being opened in the registry.

        If the tab_id is already tracked (e.g. session restore called _add_tab
        before calling registry.open), we skip tab creation to avoid duplicates.
        We do still register context models for tabs created via the restore path.
        """
        context_id = info.context_id

        if context_id in self._tabs:
            # Tab already exists (session restore path) — just ensure context
            # models are registered for this tab.
            existing_tab = self._tabs[context_id]
            self._apply_context_models(existing_tab)
            return

        registry = self._mindspace_manager.mindspace().contexts()
        try:
            factory = self._context_factories.get(info.context_type)
            if factory is None:
                self._logger.warning("No context factory registered for type '%s'", info.context_type)
                return

            new_tab = factory(info, registry, self)

        except Exception:
            self._logger.exception(
                "Failed to create tab for context %s (%s)", context_id, info.context_type
            )
            return

        if new_tab is None:
            return

        new_tab.set_ephemeral(is_ephemeral)
        title = new_tab.tab_title_from_path() or info.title
        column = None
        if self._restoring and 0 <= info.column < len(self._tab_columns):
            column = self._tab_columns[info.column]

        if column is None and self._tabs and self._opens_in_background(info, requester_id):
            self._add_background_tab(new_tab, title)

        else:
            self._add_tab(new_tab, title, requester_id, column=column)

        self._apply_context_models(new_tab)

        if self._restoring:
            self._apply_frontend_state(new_tab, registry)

    def _apply_frontend_state(self, tab: TabBase, registry: ContextRegistry) -> None:
        """
        Apply a restored tab's saved view state.

        Args:
            tab: The tab that was just created during a restore.
            registry: The registry holding the saved frontend state.
        """
        state = registry.get_frontend_state(tab.tab_id())
        if state:
            tab.restore_view_state(state)

    def _apply_context_models(self, tab: TabBase) -> None:
        """Register context models for a tab by delegating to the tab itself."""
        if not self._mindspace_manager.has_mindspace():
            return

        tab.register_context_models(self._mindspace_manager.mindspace().contexts())

    def _on_context_closed(self, context_id: str) -> None:
        """React to a context being closed in the registry — close the Qt tab."""
        if context_id in self._tabs:
            self.close_tab_by_id(context_id, force_close=True)

    def _on_context_updated(self, info: ContextInfo) -> None:
        """
        React to a context being updated in the registry.

        Syncs the Qt tab's ephemeral state when the registry's
        is_ephemeral field changes (e.g. via make_permanent), and
        forwards path changes (e.g. file rename) to the tab.
        """
        tab = self._tabs.get(info.context_id)
        if tab is None:
            return

        if tab.is_ephemeral() != info.is_ephemeral:
            self._make_tab_permanent(tab)

        if tab.path() != info.path:
            tab.on_path_renamed(info.path)

    def _on_context_focused(self, context_id: str) -> None:
        """React to a context focus request — bring the Qt tab to front."""
        tab = self._tabs.get(context_id)
        if tab is not None:
            self._set_current_tab(tab, False)

    def _on_context_moved(self, context_id: str, column: int) -> None:
        """
        React to a context move request from the registry.

        Moves the Qt widget to the target column.  If the target column does
        not yet exist, it is created.  This is the handler for AI-initiated
        moves; user-initiated moves go directly through _move_tab_between_columns
        and then update the registry via _add_tab_to_column.
        """
        tab = self._tabs.get(context_id)
        if tab is None:
            return

        source_column = self._find_column_for_tab(tab)
        if source_column is None:
            return

        while column >= len(self._tab_columns):
            self._create_column(len(self._tab_columns))

        target_column = self._tab_columns[column]
        if source_column == target_column:
            return

        self._move_tab_between_columns(tab, source_column, target_column)

    def _on_context_reordered(self, context_id: str, position: int) -> None:
        """
        React to a context being reordered within its column by the registry.

        The registry owns tab order, so every reorder - whether it came from a
        menu, a keyboard shortcut or a tool - arrives here and is mirrored into
        the column's tab bar.
        """
        tab = self._tabs.get(context_id)
        if tab is None:
            return

        column = self._find_column_for_tab(tab)
        if column is None:
            return

        current_index = column.indexOf(tab)
        if current_index == -1 or not 0 <= position < column.count():
            return

        if current_index == position:
            return

        column.tabBar().moveTab(current_index, position)
        self._update_tabs()

    def _on_column_split(self, context_id: str, split_left: bool) -> None:
        """
        React to a column split request from the registry.

        Creates a new column beside the context's current column and moves the
        context into it.  The registry has already updated column assignments;
        this handler performs the corresponding Qt layout.
        """
        tab = self._tabs.get(context_id)
        if tab is None:
            return

        source_column = self._find_column_for_tab(tab)
        if source_column is None:
            return

        if len(self._tab_columns) >= ContextRegistry.MAX_COLUMNS:
            return

        if source_column.count() <= 1:
            return

        current_column_number = self._tab_columns.index(source_column)
        target_column_number = current_column_number + (0 if split_left else 1)
        target_column = self._create_column(target_column_number)

        self._move_tab_between_columns(tab, source_column, target_column)
        self.show_all_columns()
        self._active_column = target_column
        self._update_tabs()

    def _on_column_merge(self, column: int, merge_left: bool) -> None:
        """
        React to a column merge request from the registry.

        Moves all tabs from the merged column into the adjacent column and
        removes the now-empty column. The registry has already updated column
        assignments; this method performs the corresponding Qt layout.
        """
        if len(self._tab_columns) <= 1:
            return

        if not 0 <= column < len(self._tab_columns):
            return

        current_column = self._tab_columns[column]
        target_column_number = column + (-1 if merge_left else 1)
        if not 0 <= target_column_number < len(self._tab_columns):
            return

        target_column = self._tab_columns[target_column_number]
        while current_column.count() > 0:
            tab = cast(TabBase, current_column.widget(0))
            self._move_tab_between_columns(
                tab, current_column, target_column, remove_if_empty=False
            )

        self._active_column = target_column
        column_number = self._tab_columns.index(current_column)
        self._remove_column_and_resize(column_number, current_column)
        self._update_tabs()

    def _on_column_swap(self, column: int, swap_left: bool) -> None:
        """
        React to a column swap request from the registry.

        Swaps the two adjacent column widgets in the splitter. The registry has
        already updated column assignments; this method performs the
        corresponding Qt layout.
        """
        if len(self._tab_columns) <= 1:
            return

        if not 0 <= column < len(self._tab_columns):
            return

        target_column_number = column + (-1 if swap_left else 1)
        if not 0 <= target_column_number < len(self._tab_columns):
            return

        source_column = self._tab_columns[column]
        target_column = self._tab_columns[target_column_number]

        temp_source = QWidget()
        temp_target = QWidget()

        index_source = self._column_splitter.indexOf(source_column)
        index_target = self._column_splitter.indexOf(target_column)

        self._column_splitter.replaceWidget(index_source, temp_source)
        self._column_splitter.replaceWidget(index_target, temp_target)
        self._column_splitter.replaceWidget(index_source, target_column)
        self._column_splitter.replaceWidget(index_target, source_column)

        self._tab_columns[column], self._tab_columns[target_column_number] = (
            self._tab_columns[target_column_number], self._tab_columns[column]
        )

        if self._user_column_widths is not None and len(self._user_column_widths) == len(self._tab_columns):
            self._user_column_widths[column], self._user_column_widths[target_column_number] = (
                self._user_column_widths[target_column_number], self._user_column_widths[column]
            )

        temp_source.deleteLater()
        temp_target.deleteLater()

        self._update_tabs()

    def _add_background_tab(self, tab: TabBase, title: str) -> None:
        """
        Add a tab to the active column behind the current tab, without changing focus.

        Args:
            tab: Tab widget to add
            title: Initial title for the tab
        """
        self._add_tab_to_column(tab, title, self._active_column, restore_focus=False, make_current=False)
        self._refresh_tab_overlays()

    def _add_tab_to_column(
        self, tab: TabBase, title: str, column: ColumnWidget, restore_focus: bool,
        make_current: bool = True,
    ) -> None:
        """
        Add a tab to a column and set up associated data.

        Args:
            tab: Tab widget to add
            title: Initial title for the tab
            column: Target column
            restore_focus: Whether focus should be restored to the widget that had
                focus before the tab was added.  This is True for non-user-initiated
                opens (AI or another context) so the user's focus is not stolen.
            make_current: Whether the tab becomes the column's current tab.  False
                adds it behind the current tab, for tabs opened in the background.
        """
        tool_tip = tab.path()
        if tool_tip:
            tool_tip = self._mindspace_manager.get_relative_path(tool_tip)

        if tab.is_read_only():
            marker = self._language_manager.strings().editor_read_only_marker.strip()
            tool_tip = f"{tool_tip}\n{marker}" if tool_tip else marker

        tab_id = tab.tab_id()
        tab.activated.connect(lambda: self._on_tab_activated(tab))
        tab.updated_state_changed.connect(self._on_tab_updated_state_changed)
        tab.modified_state_changed.connect(self._on_tab_modified_state_changed)
        tab.file_state_changed.connect(self._on_tab_file_state_changed)
        tab.tab_label_changed.connect(self._on_tab_label_changed)
        tab.close_requested.connect(lambda: self.close_tab_by_id(tab_id, force_close=True))
        tab.preferred_width_changed.connect(self._on_tab_preferred_width_changed)

        self._tabs[tab_id] = tab

        # Capture focus before the tab is added, because adding it makes it current and
        # Qt moves focus as it does so.
        focus_widget = QApplication.focusWidget()

        # If focus is on a transient delegate editor (e.g. the sidebar inline rename
        # editor), walk up to the persistent QAbstractItemView ancestor.  The editor
        # widget is destroyed by Qt when editing ends, so returning focus to it would
        # crash with "Internal C++ object already deleted".
        if focus_widget is not None:
            view = focus_widget.parent()
            while view is not None and not isinstance(view, QAbstractItemView):
                view = view.parent()

            if view is not None:
                focus_widget = view

        # Adding the tab and making it current are the manager's own decision, so the
        # currentChanged they emit must not be read as the user selecting a tab.
        self._selecting_tab = True
        try:
            index = column.addTab(tab, "")
            tab_bar = column.tabBar()
            assert isinstance(tab_bar, TabBar)
            tab_bar.add_tab_data(
                index, tab_id, tab.tab_icon(), title, tool_tip,
                is_ephemeral=tab.is_ephemeral(),
                is_file_missing=tab.is_path_missing(),
            )

            if make_current:
                column.setCurrentWidget(tab)

        finally:
            self._selecting_tab = False

        self._update_tabs(change_focus=False)

        # A tab added to an empty column becomes current even when opened in the background.
        self._update_mru_order(tab, column, most_recent=column.currentWidget() is tab)
        self._schedule_layout_pass()

        # Keep the registry's column and position state in sync with the Qt layout.
        # Position must be written too: a tab arriving from another column still
        # carries the position it held there, which would collide with a tab
        # already at that position in this column.
        if self._mindspace_manager.has_mindspace():
            column_index = self._tab_columns.index(column)
            self._mindspace_manager.mindspace().contexts().update(
                tab_id, column=column_index, position=index
            )

        # Focus is decided here, once, and never revisited: nothing schedules a later
        # focus change, so whatever the user does after this returns stands.  A
        # non-user-initiated open that displaced focus from outside the target column
        # puts it back; an open in the column the user was already in leaves focus on
        # the new tab.
        if restore_focus and focus_widget is not None and not column.isAncestorOf(focus_widget):
            focus_widget.setFocus()

    def _move_tab_between_columns(
        self,
        tab: TabBase,
        source_column: ColumnWidget,
        target_column: ColumnWidget,
        remove_if_empty: bool = True
    ) -> None:
        """
        Move a tab from one column to another.

        The tab's widget is destroyed and rebuilt in the target column, because
        a Qt widget cannot belong to two columns at once, so the live state that
        cannot be serialised is carried across by the migration state.  The
        context, by contrast, is not destroyed: it is left open and re-pointed at
        the target column, so its content state and view state survive the move.
        The rebuilt tab then registers a fresh model for the same context.

        Args:
            tab: Tab to move
            source_column: Source column
            target_column: Target column
            remove_if_empty: Whether to remove the source column if it becomes empty
        """
        migration_state = tab.capture_migration_state()

        tab_id = tab.tab_id()
        src_index, src_tab_bar = self._find_tab_bar_and_index(tab)
        tab_title = src_tab_bar.get_tab_text(src_index) if src_tab_bar and src_index != -1 else ""

        source_mru = self._column_mru_order[source_column]
        if tab_id in source_mru:
            source_mru.remove(tab_id)

        tab.stop_file_watching()

        self._remove_tab_from_column(tab, source_column, close_context=False)

        new_tab = tab.rebuild_from_migration_state(migration_state, self)

        # Moving a tab is a deliberate user action, so it is no longer ephemeral
        new_tab.set_ephemeral(False)

        self._add_tab_to_column(new_tab, tab_title, target_column, restore_focus=False)
        self._apply_context_models(new_tab)

        if remove_if_empty and source_column.count() == 0 and len(self._tab_columns) > 1:
            source_column_index = self._tab_columns.index(source_column)
            self._remove_column_and_resize(source_column_index, source_column)

    def _on_welcome_widget_payload_dropped(self, payload: DropPayload) -> None:
        """
        Handle a drop when only the welcome widget is visible.

        Args:
            payload: What was dropped.
        """
        if not self._tab_columns:
            self._create_column(0)

        self._active_column = self._tab_columns[0]

        existing = self._find_existing_tab(payload)
        context_id = existing.tab_id() if existing else self._open_path(payload)
        if context_id is not None:
            self._stack.setCurrentWidget(self._columns_widget)

    def _on_left_spacer_payload_dropped(self, payload: DropPayload) -> None:
        """
        Handle a drop onto the left spacer, opening it in a new leftmost column.

        Args:
            payload: What was dropped.
        """
        new_column = self._create_column(0)
        self._active_column = new_column
        self._stack.setCurrentWidget(self._columns_widget)

        existing = self._find_existing_tab(payload)
        if existing is not None:
            source_column = self._find_column_for_tab(existing)
            if source_column and source_column != new_column:
                self._move_tab_between_columns(existing, source_column, new_column)

            self._update_tabs()

        else:
            context_id = self._open_path(payload)
            if context_id is not None:
                self._update_tabs()

            elif new_column.count() == 0 and len(self._tab_columns) > 1:
                self._remove_column_and_resize(0, new_column)

    def _on_right_spacer_payload_dropped(self, payload: DropPayload) -> None:
        """
        Handle a drop onto the right spacer, opening it in a new rightmost column.

        Args:
            payload: What was dropped.
        """
        new_index = len(self._tab_columns)
        new_column = self._create_column(new_index)
        self._active_column = new_column
        self._stack.setCurrentWidget(self._columns_widget)

        existing = self._find_existing_tab(payload)
        if existing is not None:
            source_column = self._find_column_for_tab(existing)
            if source_column and source_column != new_column:
                self._move_tab_between_columns(existing, source_column, new_column)

            self._update_tabs()

        else:
            context_id = self._open_path(payload)
            if context_id is not None:
                self._update_tabs()

            elif new_column.count() == 0 and len(self._tab_columns) > 1:
                self._remove_column_and_resize(new_index, new_column)

    def _on_left_spacer_tab_dropped(self, tab_id: str) -> None:
        """Handle a tab dropped onto the left spacer, moving it to a new leftmost column."""
        tab = self._tabs.get(tab_id)
        if not tab:
            return

        source_column = self._find_column_for_tab(tab)
        if source_column is None:
            return

        new_column = self._create_column(0)
        self._active_column = new_column

        self._move_tab_between_columns(tab, source_column, new_column)

        self.show_all_columns()
        self._update_tabs()

    def _on_right_spacer_tab_dropped(self, tab_id: str) -> None:
        """Handle a tab dropped onto the right spacer, moving it to a new rightmost column."""
        tab = self._tabs.get(tab_id)
        if not tab:
            return

        source_column = self._find_column_for_tab(tab)
        if source_column is None:
            return

        new_index = len(self._tab_columns)
        new_column = self._create_column(new_index)
        self._active_column = new_column

        self._move_tab_between_columns(tab, source_column, new_column)

        self.show_all_columns()
        self._update_tabs()

    def _on_column_resize_started(self) -> None:
        """Record current column sizes when the user begins dragging a splitter handle."""
        self._user_column_widths = self._column_splitter.sizes()

    def _on_column_resize_finished(self) -> None:
        """Store the user's customised column widths after dragging ends."""
        # A merge during the drag clears _user_column_widths to signal that
        # show_all_columns should reset to preferred widths.  Don't override
        # that if it happened.
        if self._user_column_widths is not None:
            self._user_column_widths = self._column_splitter.sizes()

    def _on_column_splitter_splitter_moved(self, _pos: int, _index: int) -> None:
        """Handle splitter movement and potential column merging."""
        sizes = self._column_splitter.sizes()
        min_width = 200  # Minimum width before merging

        # Find any columns that are too small
        for i, size in enumerate(sizes):
            if size < min_width:
                # Determine which column to merge with
                merge_target = i - 1 if i > 0 else i + 1
                if 0 <= merge_target < len(self._tab_columns):
                    source_column = self._tab_columns[i]
                    target_column = self._tab_columns[merge_target]

                    # If the source column was active, make the target column active
                    if self._active_column == source_column:
                        self._active_column = target_column

                    while source_column.count() > 0:
                        tab = cast(TabBase, source_column.widget(0))
                        self._move_tab_between_columns(tab, source_column, target_column, remove_if_empty=False)

                    # The merge destroys the splitter handle the user was dragging,
                    # so mouseReleaseEvent will never fire.  Reset the flag now so
                    # show_all_columns can run and recompute preferred widths.
                    self._column_splitter.set_user_resizing(False)

                    self._remove_column_and_resize(i, source_column)
                    self._update_tabs()
                    break

    def _on_column_widget_tab_dropped(self, tab_id: str, target_column: ColumnWidget, target_index: int) -> None:
        """
        Handle a tab being dropped into a new position.

        Args:
            tab_id: ID of the tab being moved
            target_column: Column where the tab was dropped
            target_index: Target position in the column
        """
        tab = self._tabs.get(tab_id)
        if not tab:
            return

        source_column = self._find_column_for_tab(tab)
        if source_column is None:
            return

        source_index = source_column.indexOf(tab)

        if source_column == target_column:
            # Simple reorder within the same column — no teardown needed
            adjusted_index = target_index if source_index > target_index else target_index - 1
            if adjusted_index != source_index:
                target_column.tabBar().moveTab(source_index, adjusted_index)

        else:
            self._move_tab_between_columns(tab, source_column, target_column)
            new_tab = self._tabs.get(tab_id)
            current_index = target_column.indexOf(new_tab) if new_tab else -1
            if current_index not in (-1, target_index):
                target_column.tabBar().moveTab(current_index, target_index)

        self._active_column = target_column
        self._sync_registry_layout()
        self._update_tabs()

    def _on_column_widget_payload_dropped(
        self,
        payload: DropPayload,
        target_column: ColumnWidget,
        target_index: int
    ) -> None:
        """
        Handle a drop into a column.

        Args:
            payload: What was dropped
            target_column: Column where the file was dropped
            target_index: Target position in the column
        """
        self._active_column = target_column

        target_column_index = self._tab_columns.index(target_column)
        existing = self._find_existing_tab(payload)
        context_id = existing.tab_id() if existing else self._open_path(payload)
        if context_id is None:
            return

        if existing is not None:
            source_column = self._find_column_for_tab(existing)
            if source_column and source_column != target_column:
                self._move_tab_between_columns(existing, source_column, target_column)

        self.reposition_tab(context_id, target_column_index, target_index)
        self._update_tabs()

    def reposition_tab(self, tab_id: str, column_index: int, target_index: int) -> None:
        """
        Reposition a tab to a specific index within a specific column.

        Args:
            tab_id: ID of the tab to reposition.
            column_index: Index of the column containing the tab.
            target_index: Target position within the column's tab bar.
        """
        if column_index < 0 or column_index >= len(self._tab_columns):
            return

        column = self._tab_columns[column_index]
        tab = self._tabs.get(tab_id)
        if tab is None:
            return

        current_index = column.indexOf(tab)
        if current_index not in (-1, target_index):
            column.tabBar().moveTab(current_index, target_index)

        self._sync_registry_layout()

    def toggle_tab_overview(self) -> None:
        """Show the tab overview, or cycle its selection if it is already visible."""
        if self._tab_overview is not None and self._tab_overview.isVisible():
            self._tab_overview.cycle_selection()
            return

        self.show_tab_overview()

    def show_tab_overview(self) -> None:
        """Show an overview of all open tabs as a grid of thumbnail cards."""
        entries = self._build_overview_entries()
        if not entries:
            return

        self._hide_tab_carousel()

        if self._tab_overview is None:
            self._tab_overview = TabOverviewWidget(self)
            self._tab_overview.tab_activated.connect(self._on_overview_tab_activated)
            self._tab_overview.tab_close_requested.connect(self._on_overview_tab_close_requested)
            self._tab_overview.dismissed.connect(self._hide_tab_overview)

        self._tab_overview.set_entries(entries)
        self._tab_overview.setGeometry(self.rect())
        self._tab_overview.show()
        self._tab_overview.raise_()
        self._tab_overview.setFocus()

    def _hide_tab_overview(self) -> None:
        """Hide the tab overview overlay and return focus to the current tab."""
        if self._tab_overview is None or not self._tab_overview.isVisible():
            return

        self._tab_overview.hide()
        self._activation_timer.start()

    def toggle_tab_carousel(self) -> None:
        """Show the tab carousel, or advance it if it is already visible."""
        if self._tab_carousel is not None and self._tab_carousel.isVisible():
            self._tab_carousel.select_next()
            return

        self.show_tab_carousel()

    def show_tab_carousel(self) -> None:
        """Show a carousel of all open tabs, centred on the current tab."""
        entries = self._build_overview_entries()
        if not entries:
            return

        self._hide_tab_overview()

        if self._tab_carousel is None:
            self._tab_carousel = TabCarouselWidget(self)
            self._tab_carousel.tab_activated.connect(self._on_carousel_tab_activated)
            self._tab_carousel.tab_close_requested.connect(self._on_carousel_tab_close_requested)
            self._tab_carousel.dismissed.connect(self._hide_tab_carousel)

        self._tab_carousel.set_entries(entries)
        self._tab_carousel.setGeometry(self.rect())
        self._tab_carousel.show()
        self._tab_carousel.raise_()
        self._tab_carousel.setFocus()

    def _hide_tab_carousel(self) -> None:
        """Hide the tab carousel overlay and return focus to the current tab."""
        if self._tab_carousel is None or not self._tab_carousel.isVisible():
            return

        self._tab_carousel.hide()
        self._activation_timer.start()

    def _hide_tab_overlays(self) -> None:
        """Hide both the overview and carousel overlays."""
        self._hide_tab_overview()
        self._hide_tab_carousel()

    def _refresh_tab_overlays(self) -> None:
        """Refresh the overlay views so a newly added tab appears as a card."""
        if self._tab_overview is not None and self._tab_overview.isVisible():
            self._tab_overview.set_entries(self._build_overview_entries())

        elif self._tab_carousel is not None and self._tab_carousel.isVisible():
            self._tab_carousel.set_entries(self._build_overview_entries())

    def _on_carousel_tab_activated(self, tab_id: str) -> None:
        """Switch to the tab whose carousel card was clicked or chosen."""
        self._hide_tab_carousel()
        tab = self._tabs.get(tab_id)
        if tab is not None:
            self._set_current_tab(tab, False)

    def _on_carousel_tab_close_requested(self, tab_id: str) -> None:
        """Close the tab whose carousel close button was clicked."""
        self.close_tab_by_id(tab_id)
        if tab_id not in self._tabs:
            self.tab_closed.emit(tab_id)

    def _build_overview_entries(self) -> list[TabOverviewEntry]:
        """Build display records for every open tab, in column then tab order."""
        entries: list[TabOverviewEntry] = []
        for column in self._tab_columns:
            is_active_column = column == self._active_column
            tab_bar = column.tabBar()
            original_current = column.currentWidget()

            for i in range(column.count()):
                tab = cast(TabBase, column.widget(i))
                title = tab_bar.get_tab_text(i) if isinstance(tab_bar, TabBar) else ""
                is_current = is_active_column and column.currentWidget() is tab
                if tab.thumbnail() is None:
                    column.setCurrentWidget(tab)
                    tab.capture_thumbnail()

                thumbnail = tab.grab() if is_current else tab.thumbnail()
                entries.append(TabOverviewEntry(
                    tab_id=tab.tab_id(),
                    icon_name=tab.tab_icon(),
                    title=title,
                    thumbnail=thumbnail or QPixmap(),
                    is_current=is_current,
                ))

            if column.currentWidget() is not original_current:
                column.setCurrentWidget(original_current)

        return entries

    def _on_overview_tab_activated(self, tab_id: str) -> None:
        """Switch to the tab whose overview card was clicked."""
        self._hide_tab_overview()
        tab = self._tabs.get(tab_id)
        if tab is not None:
            self._set_current_tab(tab, False)

    def _on_overview_tab_close_requested(self, tab_id: str) -> None:
        """Close the tab whose overview card was swiped away."""
        self.close_tab_by_id(tab_id)
        if tab_id not in self._tabs:
            self.tab_closed.emit(tab_id)
            return

        # The close was vetoed (e.g. the user cancelled a save prompt)
        if self._tab_overview is not None:
            self._tab_overview.restore_card(tab_id)

    def _update_tab_bar_for_label_change(self, tab: TabBase) -> None:
        """
        Efficiently update the tab bar after a label text change.

        Args:
            tab: The tab whose label changed
        """
        column = self._find_column_for_tab(tab)
        if column is None:
            return

        tab_bar = cast(TabBar, column.tabBar())
        tab_bar.updateGeometry()

    def _create_column(self, index: int) -> ColumnWidget:
        """Create a new tab column."""
        column_widget = ColumnWidget()
        column_widget.setMinimumWidth(200)
        column_widget.currentChanged.connect(self._on_column_widget_current_changed)
        column_widget.column_activated.connect(self._on_column_widget_column_activated)
        column_widget.tab_dropped.connect(self._on_column_widget_tab_dropped)
        column_widget.payload_dropped.connect(self._on_column_widget_payload_dropped)

        self._column_splitter.insertWidget(index, column_widget)
        self._tab_columns.insert(index, column_widget)

        # Column layout changed; discard user-customised widths.
        self._user_column_widths = None

        self._column_mru_order[column_widget] = []

        tab_bar = column_widget.tabBar()
        if tab_bar:
            tab_bar.setStyleSheet(build_tab_bar_stylesheet(self._style_manager))

        tab_bar = column_widget.tabBar()
        if isinstance(tab_bar, TabBar):
            tab_bar.close_clicked.connect(self._on_tab_label_close_clicked)
            tab_bar.double_clicked.connect(self._on_tab_label_double_clicked)
            tab_bar.context_menu_requested.connect(self._on_tab_label_context_menu)

        self._sync_registry_layout()
        self.show_all_columns()
        return column_widget

    def _remove_column_and_resize(self, column_number: int, column: ColumnWidget) -> None:
        """
        Remove a column and resize the remaining columns.

        Args:
            column_number: Index of the column to remove
            column: Column widget to remove
        """
        if column in self._column_mru_order:
            del self._column_mru_order[column]

        if self._active_column == column and len(self._tab_columns) > 1:
            new_active_index = column_number - 1 if column_number > 0 else 1
            self._active_column = self._tab_columns[new_active_index]

        # Column layout changed; discard user-customised widths.
        self._user_column_widths = None

        del self._tab_columns[column_number]
        column.deleteLater()

        self._sync_registry_layout()

        # Defer resizing to allow the column to be removed first.
        self._schedule_layout_pass()

    def _sync_registry_layout(self) -> None:
        """
        Reconcile the registry's column and position values with the Qt layout.

        Creating or removing a column shifts the indices of columns to the
        right, and dragging a tab reorders a tab bar directly, either of which
        can leave the registry stale.  This method re-reads each tab's actual Qt
        column and index and updates the registry so it stays the source of
        truth for the session that gets saved.
        """
        if not self._mindspace_manager.has_mindspace():
            return

        contexts = self._mindspace_manager.mindspace().contexts()
        for column_index, column in enumerate(self._tab_columns):
            for position in range(column.count()):
                tab = cast(TabBase, column.widget(position))
                info = contexts.get(tab.tab_id())
                if info is None:
                    continue

                if info.column != column_index or info.position != position:
                    contexts.update(tab.tab_id(), column=column_index, position=position)

    def _update_tabs(self, change_focus: bool=True) -> None:
        """ Update the state of all tabs and their labels. """
        for tab in self._tabs.values():
            column = self._find_column_for_tab(tab)
            if column is None:
                continue

            column_index = column.currentIndex()
            is_current = column_index != -1 and tab == column.widget(column_index)
            is_active_column = column == self._active_column
            is_updated = tab.is_updated()
            has_seen_latest_update = tab.has_seen_latest_update()

            # If tab becomes current, clear its updated state
            if is_current and is_updated and has_seen_latest_update:
                tab.set_updated(False)
                is_updated = False

            tab_index = column.indexOf(tab)
            if tab_index != -1 and isinstance(column.tabBar(), TabBar):
                tab_bar = cast(TabBar, column.tabBar())
                tab_bar.set_tab_state(tab_index, is_current, is_updated, is_active_column)

        for column in self._tab_columns:
            if isinstance(column.tabBar(), TabBar):
                column.tabBar().update()

        # Disconnect any existing connections to avoid duplicates
        try:
            if self._current_status_tab is not None:
                self._current_status_tab.status_message.disconnect()
                self._current_status_tab = None

        except RuntimeError:
            pass  # No existing connections

        # Connect the current tab to the status message signal
        current_tab = self.get_current_tab()
        if not current_tab:
            return

        current_tab.status_message.connect(self.status_message)
        self._current_status_tab = current_tab
        current_tab.update_status()

        if change_focus:
            current_tab.setFocus()

            # Ensure the new tab is activated, but we have to give a slight delay to allow for
            # all signals to process correctly
            if self._activation_timer.isActive():
                self._activation_timer.stop()

            self._activation_timer.start()

        self.tab_changed.emit()

    def _activate_current_tab(self) -> None:
        """Activate the current tab."""
        current_tab = self.get_current_tab()
        if not current_tab:
            return

        current_tab.activate()
        current_tab.capture_thumbnail()

    def _refresh_current_tab_thumbnails(self) -> None:
        """Invalidate all cached thumbnails after a resize so the next overview rebuild re-grabs them all."""
        for tab in self._tabs.values():
            tab.invalidate_thumbnail()

    def _on_column_widget_current_changed(self, _index: int) -> None:
        """
        Handle tab selection changes.

        The manager changes a column's current widget itself when it opens, moves or
        restores a tab, and Qt reports that through the same signal.  Those changes
        carry no intent about focus: an AI-initiated open in another column must not
        take focus, and a restore must not let each tab it rebuilds overwrite the
        focused context it is restoring.  Only a change the user made is acted on.

        Args:
            index: Index of the newly selected tab
        """
        if self._selecting_tab:
            return

        # Find which column triggered the change
        sender = self.sender()
        column = cast(ColumnWidget, sender)
        self._active_column = column

        # Update MRU order for the newly selected tab.  Also check if we need to update focus.
        # We don't want to change focus if the current tab is ephemeral.
        current_tab = self.get_current_tab()
        update_focus = True
        if current_tab:
            # Keep the registry's focus state in sync with the Qt selection
            if self._mindspace_manager.has_mindspace():
                self._mindspace_manager.mindspace().contexts().focus(current_tab.tab_id())

            self._update_mru_order(current_tab, column)
            update_focus = not current_tab.is_ephemeral()

        self._update_tabs(change_focus=update_focus)

    def _on_tab_activated(self, tab: TabBase) -> None:
        """
        Handle tab activation from widget focus.

        Args:
            tab: The tab that was activated
        """
        column = self._find_column_for_tab(tab)
        if column is None:
            return

        if column == self._active_column:
            return

        self._active_column = column
        self._update_mru_order(tab, column)
        self._update_tabs()

    def _on_column_widget_column_activated(self, column: ColumnWidget) -> None:
        """Handle column activation."""
        if column not in self._tab_columns:
            return

        if column == self._active_column:
            return

        # A column becoming active via a focus event must not steal focus or
        # re-drive tab activation.  Restarting the activation timer here would
        # race with the activation already scheduled for a tab that is being
        # opened, and could activate the wrong column's current tab.  Only the
        # active-column styling needs to change.
        self._active_column = column
        self._update_tabs(change_focus=False)

    def _get_target_column_for_new_tab(self, requester_id: str = "") -> ColumnWidget:
        """
        Determine which column should receive a new tab.

        If a requester_id is provided, place the new tab in a column adjacent
        to the requester rather than in the same column.

        Returns:
            The column widget where the new tab should be added
        """
        if not requester_id:
            return self._active_column

        requester_tab = self._tabs.get(requester_id)
        requester_column = self._find_column_for_tab(requester_tab) if requester_tab else None
        current_column_number = self._tab_columns.index(requester_column) if \
            requester_column else self._tab_columns.index(self._active_column)

        num_columns = len(self._tab_columns)
        if current_column_number == (num_columns - 1) and num_columns < 6:
            new_column = self._create_column(num_columns)
            self.show_all_columns()
            return new_column

        if current_column_number < num_columns - 1:
            return self._tab_columns[current_column_number + 1]

        return self._tab_columns[current_column_number - 1]

    def _add_tab(
        self, tab: TabBase, title: str, requester_id: str = "",
        column: ColumnWidget | None = None,
    ) -> None:
        """
        Add a new tab to the manager.

        Args:
            tab: The tab widget to add
            title: Initial title for the tab
            requester_id: ID of the context requesting this open.  When
                          non-empty (AI-initiated or opened from another tab),
                          the new tab is placed in a column adjacent to the
                          requester and focus is not stolen from the user.
                          When empty (user-initiated), the new tab is placed
                          in the active column and receives focus.
            column: Explicit target column.  When provided it overrides the
                    placement heuristic, which is used when restoring a saved
                    layout.
        """
        if len(self._tabs) == 0:
            # If no tabs exist, we need to switch to the columns widget
            self._stack.setCurrentWidget(self._columns_widget)

        prior_active_column = self._active_column
        target_column = column if column is not None else self._get_target_column_for_new_tab(requester_id)

        self._add_tab_to_column(tab, title, target_column, restore_focus=bool(requester_id))

        # A user-initiated open makes the new tab the context the user is looking at.  A
        # tab opened for another context leaves that alone, however it was placed, and a
        # restore defers to the focus the saved state names rather than the last tab it
        # happened to rebuild.
        if not requester_id and not self._restoring and self._mindspace_manager.has_mindspace():
            self._mindspace_manager.mindspace().contexts().focus(tab.tab_id())

        # If the new tab landed in a column that wasn't already active, restore the previously
        # active column so that opening a tab doesn't implicitly steal column activation
        if target_column != prior_active_column:
            if requester_id:
                self._active_column = prior_active_column
                self._update_tabs(change_focus=False)

            else:
                self._active_column = target_column
                self._update_tabs(change_focus=True)

        elif not requester_id:
            self._update_tabs(change_focus=True)

        # Refresh the overlay views so the new tab appears as a card
        self._refresh_tab_overlays()

        # Close any ephemeral tab in target column because we've just added a new one
        self._close_ephemeral_tab_in_column(target_column, tab)

    def close_tab_by_id(self, tab_id: str, force_close: bool=False) -> None:
        """
        Close a tab by its ID.

        Args:
            tab_id: ID of the tab to close
            force_close: Whether to force close without checks
        """
        tab = self._tabs.get(tab_id)
        if not tab:
            return

        if not force_close and not tab.can_close_tab():
            return

        tab.close_tab()

        column = self._find_column_for_tab(tab)
        if column is None:
            return

        # Before removing, select the next MRU tab if this was the active tab
        was_current = column.currentWidget() == tab
        next_tab = None

        if was_current and column.count() > 1:
            next_tab = self._get_next_mru_tab(column, excluding_tab_id=tab_id)
            if next_tab:
                column.setCurrentWidget(next_tab)

        self._remove_tab_from_column(tab, column)

        # Keep the overlay views in sync if they're showing
        if self._tab_overview is not None and self._tab_overview.isVisible():
            self._tab_overview.remove_card(tab_id)
            if self._tab_overview.card_count() == 0:
                self._hide_tab_overview()

        if self._tab_carousel is not None and self._tab_carousel.isVisible():
            self._tab_carousel.remove_entry(tab_id)
            if self._tab_carousel.entry_count() == 0:
                self._hide_tab_carousel()

        # If we closed the last tab in the column, close the column unless it's the last column
        if column.count() == 0:
            if len(self._tab_columns) > 1:
                column_number = self._tab_columns.index(column)
                self._remove_column_and_resize(column_number, column)

            # The tab is only scheduled for deletion, so the manager must let go of its
            # own references to it now.  Otherwise it holds a wrapper whose C++ object Qt
            # has deleted, and clearing that wrapper later crashes.
            self._update_tabs()

        # If no tabs remain clean up the display
        if not self._tabs:
            self.status_message.emit(StatusMessage(""))
            self._stack.setCurrentWidget(self._welcome_widget)

    def _find_column_for_tab(self, tab: TabBase) -> ColumnWidget | None:
        """Find which column contains the given tab."""
        for column in self._tab_columns:
            if column.indexOf(tab) != -1:
                return column

        return None

    def _find_tab_bar_and_index(self, tab: TabBase) -> tuple[int, TabBar | None]:
        """
        Find the TabBar and index for the given tab.

        Returns:
            Tuple of (index, TabBar) or (-1, None) if not found.
        """
        column = self._find_column_for_tab(tab)
        if column is None:
            return -1, None

        tab_bar = column.tabBar()
        if not isinstance(tab_bar, TabBar):
            return -1, None

        return column.indexOf(tab), tab_bar

    def get_current_tab(self) -> TabBase | None:
        """
        Get the currently active tab.

        Returns:
            The current tab or None if no tabs exist
        """
        widget = self._active_column.currentWidget()
        return cast(TabBase, widget) if widget else None

    def _set_current_tab(self, tab: TabBase, ephemeral: bool) -> None:
        """
        Set the current active tab.

        Args:
            tab: The tab to make current
            ephemeral: Whether the tab is ephemeral (temporary)
        """
        column = self._find_column_for_tab(tab)
        if column is None:
            return

        # We need to set the current widget for the column to the tab, but we don't want this to
        # change the focus widget when we do.
        focus_widget = QApplication.focusWidget()
        column.setCurrentWidget(tab)
        if focus_widget is not None:
            focus_widget.setFocus()

        self._active_column = column
        self._update_mru_order(tab, column)
        self._update_tabs(not ephemeral)

    def _make_tab_permanent(self, tab: TabBase, sync_registry: bool = False) -> None:
        """
        Convert an ephemeral tab to permanent.

        Args:
            tab: The tab to make permanent.
            sync_registry: Whether to push the change to the context registry.
                This is False when the call originates from the registry itself
                (via _on_context_updated), to avoid echoing the update back.
        """
        tab.set_ephemeral(False)
        tab_index, tab_bar = self._find_tab_bar_and_index(tab)
        if tab_bar and tab_index != -1:
            tab_bar.set_tab_ephemeral(tab_index, False)

        if sync_registry and self._mindspace_manager.has_mindspace():
            self._mindspace_manager.mindspace().contexts().update(
                tab.tab_id(), is_ephemeral=False
            )

    def _move_tab_to_active_column(self, tab: TabBase) -> None:
        """
        Move a tab to the active column if it is not already there.

        If the move leaves the source column empty it is removed.

        Args:
            tab: The tab to move
        """
        source_column = self._find_column_for_tab(tab)
        if source_column is None or source_column == self._active_column:
            return

        self._move_tab_between_columns(tab, source_column, self._active_column)

    def _on_tab_modified_state_changed(self, tab_id: str, modified: bool) -> None:
        """
        Update a tab's modified state.

        Args:
            tab_id: ID of the tab to update
            modified: Whether the tab is modified
        """
        tab = self._tabs.get(tab_id)
        if not tab:
            return

        if modified:
            self._make_tab_permanent(tab, sync_registry=True)

        tab.on_modified_changed(modified)

        if self._mindspace_manager.has_mindspace():
            self._mindspace_manager.mindspace().contexts().update(tab_id, is_modified=modified)

    def _on_tab_label_changed(self, tab_id: str, new_title: str) -> None:
        """Update the tab bar label when a tab signals its title has changed."""
        tab = self._tabs.get(tab_id)
        if not tab:
            return

        tab_index, tab_bar = self._find_tab_bar_and_index(tab)
        if tab_bar and tab_index != -1:
            tab_bar.set_tab_text(tab_index, new_title)

        self._update_tab_bar_for_label_change(tab)

    def _on_tab_preferred_width_changed(self) -> None:
        """Recompute column sizes when a tab's preferred width may have changed."""
        # Defer so that multiple width changes in the same event-loop tick coalesce
        # into a single layout pass.
        self._schedule_layout_pass()

    def current_tab_path(self) -> str:
        """
        Get the path of the currently active tab.

        Returns:
            The path of the current tab, or an empty string if no tab is active
        """
        current_tab = self.get_current_tab()
        if not current_tab:
            return ""

        return current_tab.path()

    def can_split_column(self) -> bool:
        """Can the current column be split in two?"""
        if len(self._tab_columns) >= 6:
            return False

        current_column_number = self._get_current_column()
        current_column = self._tab_columns[current_column_number]
        return current_column.count() > 1

    def can_merge_column(self, merge_left: bool) -> bool:
        """Can the current column be merged?"""
        if len(self._tab_columns) <= 1:
            return False

        current_column_number = self._get_current_column()
        if (merge_left and current_column_number == 0) or (not merge_left and current_column_number == len(self._tab_columns) -1):
            return False

        return True

    def can_swap_column(self, swap_left: bool) -> bool:
        """
        Check if the current column can be swapped with the column to its left or right.

        Args:
            swap_left: If True, try to swap with the column to the left.
                    If False, try to swap with the column to the right.

        Returns:
            bool: True if the column can be swapped, False otherwise
        """
        if len(self._tab_columns) <= 1:
            return False

        current_column_number = self._get_current_column()

        if swap_left and current_column_number == 0:
            return False

        if not swap_left and current_column_number == len(self._tab_columns) - 1:
            return False

        return True

    def can_move_tab_to_column(self, move_left: bool) -> bool:
        """
        Check if the current tab can be moved to the column beside it.

        Args:
            move_left: If True, check the column to the left, otherwise the right.

        Returns:
            bool: True if there is a column in that direction, or one can be created
        """
        tab = self.get_current_tab()
        if tab is None:
            return False

        return self._can_move_tab_to_adjacent_column(tab, move_left)

    def move_tab_to_adjacent_column(self, tab_id: str, move_left: bool) -> None:
        """
        Move a tab into the column beside the one holding it.

        Args:
            tab_id:    ID of the tab to move.
            move_left: If True, move to the column on the left, otherwise the right.
        """
        tab = self._tabs.get(tab_id)
        if tab is None:
            return

        column = self._find_column_for_tab(tab)
        if column is None:
            return

        column_number = self._tab_columns.index(column)
        target_column_number = column_number + (-1 if move_left else 1)
        if not 0 <= target_column_number < len(self._tab_columns):
            if self._can_move_tab_to_new_column(column):
                self.move_tab_to_new_column(tab_id, split_left=move_left)

            return

        self.move_tab_to_column(tab_id, target_column_number)

    def can_move_tab_within_column(self, towards_start: bool) -> bool:
        """
        Check if the current tab can be moved within its own column.

        Args:
            towards_start: If True, check towards the first tab, otherwise the last.

        Returns:
            bool: True if the tab is not already at that end of its column
        """
        tab = self.get_current_tab()
        if tab is None:
            return False

        return self._can_move_tab_within_column(tab, towards_start)

    def move_tab_within_column(self, tab_id: str, towards_start: bool) -> None:
        """
        Move a tab one place along its own column.

        Args:
            tab_id:        ID of the tab to move.
            towards_start: If True, move towards the first tab, otherwise the last.
        """
        placement = self._tab_placement(tab_id)
        if placement is None:
            return

        index, _count = placement
        self._reorder_tab(tab_id, index - 1 if towards_start else index + 1)

    def move_tab_to_column_end(self, tab_id: str, towards_start: bool) -> None:
        """
        Move a tab to the first or last place in its own column.

        Args:
            tab_id:        ID of the tab to move.
            towards_start: If True, move to the first place, otherwise the last.
        """
        placement = self._tab_placement(tab_id)
        if placement is None:
            return

        _index, count = placement
        self._reorder_tab(tab_id, 0 if towards_start else count - 1)

    def move_tab_to_new_column(self, tab_id: str, split_left: bool) -> None:
        """
        Move a tab into a newly created column beside its current one.

        Args:
            tab_id:     ID of the tab to move.
            split_left: If True, the new column is created on the left.
        """
        if not self._mindspace_manager.has_mindspace():
            return

        tab = self._tabs.get(tab_id)
        if tab is None:
            return

        column = self._find_column_for_tab(tab)
        if column is None or not self._can_move_tab_to_new_column(column):
            return

        self._mindspace_manager.mindspace().contexts().split_column(tab_id, split_left)

    def _can_move_tab_to_adjacent_column(self, tab: TabBase, move_left: bool) -> bool:
        """Return whether tab can move into an adjacent or newly split column."""
        column = self._find_column_for_tab(tab)
        if column is None:
            return False

        column_number = self._tab_columns.index(column)
        target_column_number = column_number + (-1 if move_left else 1)
        if 0 <= target_column_number < len(self._tab_columns):
            return True

        return self._can_move_tab_to_new_column(column)

    def _can_move_tab_to_new_column(self, column: ColumnWidget) -> bool:
        """Return whether a column can spare a tab for a newly created adjacent column."""
        return (
            self._mindspace_manager.has_mindspace()
            and column.count() > 1
            and len(self._tab_columns) < ContextRegistry.MAX_COLUMNS
        )

    def _can_move_tab_within_column(self, tab: TabBase, towards_start: bool) -> bool:
        """Return whether tab can move one place within its current column."""
        placement = self._tab_placement(tab.tab_id())
        if placement is None:
            return False

        index, count = placement
        return index > 0 if towards_start else index < count - 1

    def _tab_placement(self, tab_id: str) -> tuple[int, int] | None:
        """
        Locate a tab within its column.

        Args:
            tab_id: ID of the tab to locate.

        Returns:
            The tab's index within its column and the number of tabs in that
            column, or None if the tab is not in a column.
        """
        tab = self._tabs.get(tab_id)
        if tab is None:
            return None

        column = self._find_column_for_tab(tab)
        if column is None:
            return None

        return column.indexOf(tab), column.count()

    def _reorder_tab(self, tab_id: str, position: int) -> None:
        """
        Ask the registry to move a tab to a position within its column.

        The registry owns tab order, so the Qt tab bar is not touched here: it is
        updated when the resulting REORDERED event arrives.  This keeps the saved
        session in step with what the user sees.

        Args:
            tab_id:   ID of the tab to move.
            position: Target position within the tab's column.
        """
        if not self._mindspace_manager.has_mindspace():
            return

        contexts = self._mindspace_manager.mindspace().contexts()
        info = contexts.get(tab_id)
        if info is None:
            return

        if not 0 <= position < len(contexts.column_members(info.column)):
            return

        contexts.reorder(tab_id, position)

    def _get_current_column(self) -> int:
        """Get index of currently active column."""
        return self._tab_columns.index(self._active_column)

    def find_tab_by_id(self, tab_id: str) -> TabBase | None:
        """
        Find a tab by its ID.

        Args:
            tab_id: The ID of the tab to search for

        Returns:
            The TabBase instance if found, None otherwise
        """
        return self._tabs.get(tab_id)

    def _find_tab_by_path(self, tool_name: str, path: str) -> TabBase | None:
        """
        Find an open tab by tool name and path.

        Args:
            tool_name: The tool name to match (e.g. 'editor', 'conversation').
            path: The path to search for.

        Returns:
            The matching tab if found, None otherwise.
        """
        for tab in self._tabs.values():
            if tab.tool_name() == tool_name and tab.path() == path:
                return tab

        return None

    def _find_existing_tab(self, payload: DropPayload) -> TabBase | None:
        """
        Find an already-open tab matching a dropped payload.

        Handles the payload's source type to tool name mapping and any path
        transformation needed (e.g. relative→absolute for conversations), then
        delegates to _find_tab_by_path.  Does not open, focus, or modify anything.

        A drop that names a recorded change has no tab to find here: matching by
        path would find the file as it is now, which is not the version the change
        produced.  The open that follows resolves what is already showing that
        version.

        Args:
            payload: What was dropped.

        Returns:
            The matching TabBase if found, None otherwise.
        """
        if payload.journal_sequence is not None:
            return None

        source_type = payload.source_type
        if source_type == "conversations":
            return self._find_tab_by_path(
                "conversation", self._mindspace_manager.get_absolute_path(payload.path)
            )

        if source_type == "vcs":
            return self._find_tab_by_path("diff", payload.path)

        if source_type == "preview":
            return self._find_tab_by_path("preview", payload.path)

        if is_binary_image_file(payload.path):
            return self._find_tab_by_path("preview", payload.path)

        return self._find_tab_by_path("editor", payload.path)


    def current_tab_by_column(self) -> dict[int, str]:
        """
        Return the context id currently visible in each column.

        Returns:
            Mapping of column index to the tab id shown in that column.
        """
        current: dict[int, str] = {}
        for index, column in enumerate(self._tab_columns):
            widget = column.currentWidget()
            if isinstance(widget, TabBase):
                current[index] = widget.tab_id()

        return current

    def restore_from_registry(self, saved_state: dict) -> None:
        """
        Restore the saved workspace by replaying it through the registry.

        The registry is the source of truth for layout, so restoring means
        asking it to rebuild its state and letting the resulting OPENED events
        create the tabs.  While restoring, each tab is placed in its saved
        column rather than by the usual placement heuristic.

        Args:
            saved_state: Dictionary produced by ContextRegistry.save_state.
        """
        if not self._mindspace_manager.has_mindspace():
            return

        registry = self._mindspace_manager.mindspace().contexts()

        num_columns = max(1, int(saved_state.get("num_columns", 1)))
        for index in range(len(self._tab_columns), num_columns):
            self._create_column(index)

        self._restoring = True
        try:
            registry.restore_state(saved_state)

        finally:
            self._restoring = False

        # The registry's focused context is whatever the saved state restored, because
        # _restore_current_tabs only changes which tab is visible and never decides
        # focus.  Reading it here, once, is what the active column is chosen from.
        focused_id = registry.current_context_id()

        # Restore which tab is visible in each column.  This must happen after
        # every tab exists.
        self._restore_current_tabs(registry.get_current_by_column())

        # Set the active column from the context that was focused when the session was
        # saved, and focus its tab.  This is the single focus decision a restore makes.
        focused_tab = self._tabs.get(focused_id) if focused_id else None
        focused_column = self._find_column_for_tab(focused_tab) if focused_tab else None
        self._active_column = focused_column if focused_column is not None else self._tab_columns[0]

        self.show_all_columns()
        self._update_tabs()

    def _restore_current_tabs(self, current_by_column: dict[int, str]) -> None:
        """
        Make the saved tab visible in each column.

        Args:
            current_by_column: Mapping of column index to the tab id that was
                visible in that column when the session was saved.
        """
        for column_index, tab_id in current_by_column.items():
            if not 0 <= column_index < len(self._tab_columns):
                continue

            tab = self._tabs.get(tab_id)
            if tab is None:
                continue

            column = self._tab_columns[column_index]
            if column.indexOf(tab) != -1:
                self._selecting_tab = True
                try:
                    column.setCurrentWidget(tab)

                finally:
                    self._selecting_tab = False

                self._update_mru_order(tab, column)

    def apply_style(self) -> None:
        """Apply style changes from StyleManager."""
        new_stylesheet = build_tab_manager_stylesheet(self._style_manager)
        if new_stylesheet != self.styleSheet():
            self.setStyleSheet(new_stylesheet)

        self._welcome_widget.apply_style()

        for column in self._tab_columns:
            tab_bar = column.tabBar()
            if tab_bar:
                assert isinstance(tab_bar, TabBar)
                tab_bar.handle_style_changed()
                new_tab_bar_stylesheet = build_tab_bar_stylesheet(self._style_manager)
                if new_tab_bar_stylesheet != tab_bar.styleSheet():
                    tab_bar.setStyleSheet(new_tab_bar_stylesheet)

        for tab in self._tabs.values():
            tab.apply_style()

        # Update columns after all other styling has been applied
        self.show_all_columns()

        # Thumbnails and metrics are stale after a style change, so close the overlays
        self._hide_tab_overlays()

    def update_welcome_widget(self, user_settings: UserSettings) -> None:
        """
        Update the welcome widget with current user settings.

        Args:
            user_settings: Current user settings
        """
        self._welcome_widget.set_user_settings(user_settings)

    def close_all_tabs(self) -> bool:
        """
        Close all open tabs.

        Returns:
            True if all tabs were closed successfully, False otherwise.
        """
        all_tabs = list(self._tabs.values())
        for tab in all_tabs:
            if tab.is_modified() and not tab.can_close_tab():
                return False

            self.close_tab_by_id(tab.tab_id(), force_close=True)

        return True

    def can_show_all_columns(self) -> bool:
        """Check if all columns can be shown."""
        return len(self._tab_columns) != 0

    def resizeEvent(self, event: QResizeEvent) -> None:  # type: ignore[override]
        """Reapply column sizing and margins when the widget is resized."""
        super().resizeEvent(event)

        # Don't fight the user while they are dragging a splitter handle.
        if self._column_splitter.user_resizing():
            return

        if self._tab_columns:
            self.show_all_columns()

        self._thumbnail_refresh_timer.start(0)

        if self._tab_overview is not None and self._tab_overview.isVisible():
            self.show_tab_overview()

        elif self._tab_carousel is not None and self._tab_carousel.isVisible():
            self.show_tab_carousel()

    def _schedule_layout_pass(self) -> None:
        """
        Recompute the column sizes once the current turn has finished.

        A tab or column that has just been added or removed has not been laid out
        yet, so its size would be measured from stale geometry.  Requests made in
        the same turn share one pass.
        """
        self._layout_pass_timer.start(0)

    def show_all_columns(self, reset_layout: bool = False) -> None:
        """
        Show all columns, sizing each to its preferred width where possible.

        Each column is sized to its preferred width. Tabs that return None from preferred_width()
        are treated as having the zoom-scaled default preferred width. If the total of all column
        widths is less than the available width, symmetric spacers centre the content.  When it
        is more, columns shrink in proportion, but none below the minimum width its tabs ask for:
        the other columns give up the space first.

        When reset_layout is True, any user-customised column widths are discarded so
        that columns return to their preferred sizes.  Widths the user chose are honoured as
        they are, without the tabs' minimums.
        """
        # Don't reset sizes while the user is actively dragging a handle.
        if self._column_splitter.user_resizing():
            return

        if len(self._tab_columns) == 0:
            return

        # Discard user-customised widths when an explicit reset is requested.
        if reset_layout:
            self._user_column_widths = None

        min_col_width = 200
        style_manager = self._style_manager
        default_col_width = style_manager.scaled_tab_width()
        available = self.width()
        num_columns = len(self._tab_columns)

        # If the user has manually resized columns, honour their widths instead of
        # resetting to preferred sizes.  Scale proportionally when the available
        # width has changed (e.g. window resize) so the relative proportions persist.
        if self._user_column_widths is not None and len(self._user_column_widths) == num_columns:
            user_widths = self._user_column_widths
            user_total = sum(user_widths)
            handle_total = self._column_splitter.handleWidth() * (num_columns - 1)
            target_total = available - handle_total
            if user_total > 0 and target_total > 0:
                scale = target_total / user_total
                sizes = [max(min_col_width, math.ceil(w * scale)) for w in user_widths]
                self._left_spacer.setFixedWidth(0)
                self._right_spacer.setFixedWidth(0)
                self._column_splitter.setSizes(sizes)
                self._columns_layout.invalidate()
                return

        # Compute each column's preferred width. Tabs returning None use the default.
        # A column's minimum is the largest any of its tabs asks for.
        col_preferred: list[int] = []
        col_minimum: list[int] = []
        for column in self._tab_columns:
            pref: int | None = None
            minimum = min_col_width
            for i in range(column.count()):
                tab = cast(TabBase, column.widget(i))
                tab_pref = tab.preferred_width()
                if tab_pref is not None:
                    pref = tab_pref if pref is None else max(pref, tab_pref)

                minimum = max(minimum, tab.minimum_width() or 0)

            col_preferred.append(pref if pref is not None else default_col_width)
            col_minimum.append(minimum)

        wanted = [max(m, p) for m, p in zip(col_minimum, col_preferred)]
        handle_total = self._column_splitter.handleWidth() * (len(self._tab_columns) - 1)
        total_preferred = sum(wanted) + handle_total

        if total_preferred <= available:
            # Enough room: give each column its preferred width and centre with spacers.
            sizes = wanted
            slack = available - total_preferred
            self._left_spacer.setFixedWidth(math.ceil(slack / 2))
            self._right_spacer.setFixedWidth(slack // 2)

        else:
            # Not enough room: scale proportionally, no spacers.
            sizes = fit_column_widths(wanted, col_minimum, min_col_width, available - handle_total)
            self._left_spacer.setFixedWidth(0)
            self._right_spacer.setFixedWidth(0)

        self._column_splitter.setSizes(sizes)
        self._columns_layout.invalidate()
