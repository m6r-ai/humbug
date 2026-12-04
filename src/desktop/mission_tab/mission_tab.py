"""Mission Control tab."""

import asyncio
import dataclasses
from collections.abc import Callable, Coroutine
from datetime import datetime, timezone
import logging
import os
import re
import zlib
from typing import Any

from PySide6.QtCore import QTimer, Signal
from PySide6.QtWidgets import QFileDialog, QInputDialog, QVBoxLayout, QWidget

from ai import AIConversationSettings

from desktop.attachment_reader import choose_attachment, read_attachment
from desktop.conversation_tab.conversation_settings_dialog import ConversationSettingsDialog
from desktop.language.language_manager import LanguageManager
from desktop.language.language_strings import LanguageStrings
from desktop.message_box import MessageBox, MessageBoxButton, MessageBoxType
from desktop.mindspace.mindspace_manager import MindspaceManager
from desktop.mission_tab.mission_actions import delete_mission, run_mission_again
from desktop.mission_tab.mission_display import (
    MissionActivityView, MissionAgentView, MissionChatView, MissionCheckView, MissionDecisionView,
    MissionDiffLineKind, MissionDiffLineView, MissionDiffView, MissionFileView, MissionGlanceView, MissionHeaderView,
    MissionPhaseView, MissionResultView, MissionRobotLook, MissionStatTarget, MissionStatView, MissionStepState,
    MissionStepView, MissionTone, MissionView, token_count
)
from desktop.mission_tab.mission_report import report_as_pdf, report_as_word, report_files, save_report
from desktop.mission_tab.mission_service_holder import MissionServiceHolder
from desktop.mission_tab.mission_widget import MissionWidget
from desktop.status_message import StatusMessage
from desktop.style_manager import StyleManager
from desktop.user.user_manager import UserError, UserManager
from desktop.tab import TabBase
from diff_context.diff_context import JournalDiffTarget
from mindspace.mindspace_settings import MindspaceSettings
from mission import (
    AutoApproveLevel, Mission, MissionActivity, MissionActivityKind, MissionAgent, MissionAgentState, MissionDecision,
    MissionError, MissionExchange, MissionMode, MissionPhase, MissionService, MissionSnapshot, MissionSpeaker,
    MissionStatus, MissionTask, MissionTaskStatus
)
from mission.mission_snapshot import (
    MissionFileChange, MissionFileChangeKind, MissionFileChangeState, MissionFileDiffLineKind, MissionStuckReason
)


_STATUS_TONES = {
    MissionStatus.PLANNING: MissionTone.INFO,
    MissionStatus.RUNNING: MissionTone.ACCENT,
    MissionStatus.NEEDS_YOU: MissionTone.WARNING,
    MissionStatus.IDLE: MissionTone.NEUTRAL,
    MissionStatus.COMPLETED: MissionTone.SUCCESS,
    MissionStatus.STOPPED: MissionTone.DANGER,
    MissionStatus.INTERRUPTED: MissionTone.WARNING,
    MissionStatus.PAUSED: MissionTone.WARNING,
    MissionStatus.REPLIED: MissionTone.SUCCESS,
    MissionStatus.FAILED: MissionTone.DANGER,
    MissionStatus.RECOVERING: MissionTone.WARNING,
    MissionStatus.STUCK: MissionTone.WARNING,
    MissionStatus.PLAN_READY: MissionTone.WARNING,
    MissionStatus.OUT_OF_TOKENS: MissionTone.WARNING,
}

_TASK_STATES = {
    MissionTaskStatus.PENDING: (MissionStepState.PENDING, MissionTone.NEUTRAL),
    MissionTaskStatus.IN_PROGRESS: (MissionStepState.ACTIVE, MissionTone.ACCENT),
    MissionTaskStatus.COMPLETED: (MissionStepState.DONE, MissionTone.SUCCESS),
    MissionTaskStatus.BLOCKED: (MissionStepState.BLOCKED, MissionTone.DANGER),
    MissionTaskStatus.STOPPED: (MissionStepState.STOPPED, MissionTone.NEUTRAL),
}

_ACTIVITY_STYLES = {
    MissionActivityKind.MISSION_STARTED: ("★", MissionTone.ACCENT),
    MissionActivityKind.PLAN_UPDATED: ("≡", MissionTone.ACCENT),
    MissionActivityKind.AGENT_JOINED: ("◆", MissionTone.INFO),
    MissionActivityKind.TURN_STARTED: ("▶", MissionTone.INFO),
    MissionActivityKind.TURN_FINISHED: ("✓", MissionTone.SUCCESS),
    MissionActivityKind.TOOL_USED: ("›", MissionTone.NEUTRAL),
    MissionActivityKind.APPROVAL_REQUESTED: ("!", MissionTone.WARNING),
    MissionActivityKind.APPROVED: ("✓", MissionTone.SUCCESS),
    MissionActivityKind.REJECTED: ("✕", MissionTone.DANGER),
    MissionActivityKind.GUIDANCE_SENT: ("✎", MissionTone.ACCENT),
    MissionActivityKind.USER_MESSAGE: ("✎", MissionTone.ACCENT),
    MissionActivityKind.MISSION_STOPPED: ("■", MissionTone.DANGER),
    MissionActivityKind.AUTO_CONTINUED: ("↻", MissionTone.ACCENT),
    MissionActivityKind.AUTO_PAUSED: ("‖", MissionTone.WARNING),
    MissionActivityKind.RESUMED: ("↻", MissionTone.SUCCESS),
    MissionActivityKind.RETRIED: ("↻", MissionTone.INFO),
    MissionActivityKind.PAUSED: ("‖", MissionTone.WARNING),
    MissionActivityKind.UNPAUSED: ("▶", MissionTone.ACCENT),
    MissionActivityKind.TASK_STOPPED: ("■", MissionTone.DANGER),
    MissionActivityKind.MODE_CHANGED: ("⇄", MissionTone.INFO),
    MissionActivityKind.AUTO_APPROVED: ("✓", MissionTone.ACCENT),
    MissionActivityKind.REVERSIBLE_APPROVED: ("↺", MissionTone.SUCCESS),
    MissionActivityKind.EVERYTHING_APPROVED: ("✓", MissionTone.ACCENT),
    MissionActivityKind.REVIEW_DEFERRED: ("?", MissionTone.WARNING),
    MissionActivityKind.PLAN_ARCHIVED: ("▣", MissionTone.INFO),
    MissionActivityKind.ERROR: ("!", MissionTone.DANGER),
    MissionActivityKind.RECOVERY_SCHEDULED: ("↻", MissionTone.WARNING),
    MissionActivityKind.AUTO_RETRIED: ("↻", MissionTone.INFO),
    MissionActivityKind.RECOVERY_GAVE_UP: ("!", MissionTone.DANGER),
    MissionActivityKind.LOOP_DETECTED: ("∞", MissionTone.WARNING),
    MissionActivityKind.PLAN_APPROVED: ("▶", MissionTone.SUCCESS),
    MissionActivityKind.FILES_UNDONE: ("↺", MissionTone.INFO),
    MissionActivityKind.CHECKS_PASSED: ("✓", MissionTone.SUCCESS),
    MissionActivityKind.CHECKS_FAILED: ("✗", MissionTone.DANGER),
    MissionActivityKind.CHECKS_REQUESTED: ("↻", MissionTone.INFO),
    MissionActivityKind.TOKEN_LIMIT_REACHED: ("◔", MissionTone.WARNING),
    MissionActivityKind.TOKEN_LIMIT_CHANGED: ("◔", MissionTone.INFO),
    MissionActivityKind.FILE_LOCKED: ("⊘", MissionTone.WARNING),
    MissionActivityKind.FILE_UNLOCKED: ("✓", MissionTone.SUCCESS),
}

# Colour of the current stage of the journey, where it differs from the status colour.
_STAGE_TONES = {
    MissionStatus.PLANNING: MissionTone.ACCENT,
    MissionStatus.RUNNING: MissionTone.ACCENT,
    MissionStatus.IDLE: MissionTone.WARNING,
    MissionStatus.INTERRUPTED: MissionTone.WARNING,
    MissionStatus.PAUSED: MissionTone.WARNING,
    MissionStatus.STOPPED: MissionTone.DANGER,
    MissionStatus.COMPLETED: MissionTone.SUCCESS,
    MissionStatus.REPLIED: MissionTone.SUCCESS,
    MissionStatus.FAILED: MissionTone.DANGER,
    MissionStatus.RECOVERING: MissionTone.WARNING,
    MissionStatus.STUCK: MissionTone.WARNING,
    MissionStatus.PLAN_READY: MissionTone.WARNING,
    MissionStatus.OUT_OF_TOKENS: MissionTone.WARNING,
}


def mission_status_text(status: MissionStatus) -> str:
    """Return the label for a mission status, in the user's language."""
    strings = LanguageManager().strings()
    return {
        MissionStatus.PLANNING: strings.mission_status_planning,
        MissionStatus.RUNNING: strings.mission_status_running,
        MissionStatus.NEEDS_YOU: strings.mission_status_needs_you,
        MissionStatus.IDLE: strings.mission_status_idle,
        MissionStatus.COMPLETED: strings.mission_status_completed,
        MissionStatus.STOPPED: strings.mission_status_stopped,
        MissionStatus.INTERRUPTED: strings.mission_status_interrupted,
        MissionStatus.PAUSED: strings.mission_status_paused,
        MissionStatus.REPLIED: strings.mission_status_replied,
        MissionStatus.FAILED: strings.mission_status_failed,
        MissionStatus.RECOVERING: strings.mission_status_recovering,
        MissionStatus.STUCK: strings.mission_status_stuck,
        MissionStatus.PLAN_READY: strings.mission_status_plan_ready,
        MissionStatus.OUT_OF_TOKENS: strings.mission_status_out_of_tokens,
    }[status]


def mission_status_tone(status: MissionStatus) -> MissionTone:
    """Return the colour family a mission status is shown in."""
    return _STATUS_TONES[status]


def _stage(status: MissionStatus, has_plan: bool) -> int:
    """
    Return how far along its journey a mission is.

    The stages are: the user asked, the AI planned, the AI team worked, and the job is done.
    A question the lead answered needed no plan, so it is done as soon as it is answered.
    """
    if status in (MissionStatus.COMPLETED, MissionStatus.REPLIED):
        return 3

    if status == MissionStatus.PLANNING or not has_plan:
        return 1

    return 2


# Friendly names given to a mission's agents, so they read as a team rather than as file names.
_AGENT_NAMES = (
    "Atlas", "Nova", "Orion", "Lyra", "Vega", "Juno", "Sol", "Echo", "Iris", "Kai",
    "Rhea", "Zeno", "Mira", "Theo", "Cleo", "Ravi", "Luna", "Felix", "Ada", "Milo",
)

_AGENT_ACTIVITY = {
    MissionAgentState.THINKING: "thinking",
    MissionAgentState.WORKING: "working",
    MissionAgentState.WAITING_FOR_APPROVAL: "waiting",
    MissionAgentState.IDLE: "idle",
    MissionAgentState.ERROR: "error",
}


def agent_names(mission_id: str, agents: list[MissionAgent]) -> dict[str, str]:
    """
    Give each of a mission's agents a short, stable name.

    The lead's name comes from the mission and each delegate's from its
    conversation, so an agent keeps its name between refreshes and restarts.
    No two agents of a mission share a name.

    Args:
        mission_id: The mission
        agents: Its agents, lead first

    Returns:
        Names keyed by agent context
    """
    names: dict[str, str] = {}
    used: set[str] = set()
    for agent in agents:
        seed = mission_id if agent.is_lead else agent.title
        start = zlib.crc32(seed.encode("utf-8")) % len(_AGENT_NAMES)
        name = next(
            (candidate for step in range(len(_AGENT_NAMES))
             if (candidate := _AGENT_NAMES[(start + step) % len(_AGENT_NAMES)]) not in used),
            f"Agent {len(names) + 1}"
        )
        used.add(name)
        names[agent.context_id] = name

    return names


# Service changes arrive in bursts while conversations stream, so redraws are coalesced.
_REFRESH_DELAY_MS = 120

# How often the time a working mission has been at it is brought up to date.
_CLOCK_MS = 30000


_SPEECH_REQUEST_LENGTH = 90


def _tool_kind(tool_name: str, target: str) -> tuple[str, str]:
    """
    Return what kind of thing a tool call does, and what to name in saying so.

    The kind is one of reading, writing, deleting, files, editing, delegating, terminal, web and
    tool; what is named is a file's name, a command, or for a tool of no known kind its own name.
    """
    tool, _dot, operation = tool_name.partition(".")
    # A file path reads better as just the file's name.
    short = (os.path.basename(target.rstrip("/\\")) or target) if tool in ("filesystem", "editor") else target
    if tool == "filesystem":
        if not short:
            return "files", ""

        if operation.startswith(("read", "list", "search", "get", "find")):
            return "reading", short

        if operation.startswith(("write", "append", "apply", "create")):
            return "writing", short

        if operation.startswith(("delete", "remove")):
            return "deleting", short

        return "files", ""

    if tool == "editor" and short:
        return "editing", short

    if tool == "delegate_ai":
        return "delegating", ""

    if tool == "terminal" and target:
        return "terminal", target

    if tool in ("http", "preview"):
        return "web", ""

    return "tool", tool_name


def _first_line(text: str) -> str:
    """Return the first non-empty line of text, shortened to fit a speech bubble."""
    line = next((part.strip() for part in text.splitlines() if part.strip()), "")
    return line if len(line) <= _SPEECH_REQUEST_LENGTH else f"{line[:_SPEECH_REQUEST_LENGTH - 1].rstrip()}…"


def _duration_text(seconds: float) -> str:
    """Format a length of time compactly, such as "45s", "2m 30s" or "1h 5m"."""
    total = max(0, round(seconds))
    hours, rest = divmod(total, 3600)
    minutes, secs = divmod(rest, 60)
    if hours:
        return f"{hours}h {minutes}m" if minutes else f"{hours}h"

    if minutes:
        return f"{minutes}m {secs}s" if secs else f"{minutes}m"

    return f"{secs}s"


def _local_time(moment: datetime, with_seconds: bool) -> str:
    """Format a timestamp in local time."""
    return moment.astimezone().strftime("%H:%M:%S" if with_seconds else "%H:%M")


class MissionTab(TabBase):
    """
    Tab hosting Mission Control: missions, their agents and the decision inbox.

    This tab mediates between the presentational MissionWidget and the backend
    MissionService, turning service snapshots into display records and the
    user's actions into service calls.  The service belongs to the mindspace,
    not the tab, so it keeps following missions while the tab is closed.
    """

    # Emitted with the absolute path of the selected mission's lead conversation, or "" when
    # no mission is selected, so the conversation can be highlighted in the sidebar.
    lead_conversation_changed = Signal(str)
    # Each mission has a tab of its own, so another mission is opened rather than shown here.
    mission_open_requested = Signal(str)
    new_mission_tab_requested = Signal()

    def __init__(self, tab_id: str, parent: QWidget | None = None, selected_mission_id: str = "") -> None:
        super().__init__(tab_id, parent)
        self._logger = logging.getLogger("MissionTab")
        self._style_manager = StyleManager()
        self._language_manager = LanguageManager()
        self._mindspace_manager = MindspaceManager()
        self._service: MissionService | None = None
        self._selected_mission_id: str | None = selected_mission_id or None
        self._title = ""
        self._tasks: set[asyncio.Task] = set()
        self._agent_display_names: dict[str, str] = {}
        self._lead_conversation_path = ""
        self._new_mission_auto_approve = AutoApproveLevel.OFF
        self._new_mission_review_plan = False
        # AI settings the user chose for the next mission's lead, if they chose any.
        self._new_mission_settings: AIConversationSettings | None = None
        self._settings_dialog: ConversationSettingsDialog | None = None
        # Missions shown here while still going, whose completion the user can watch and so see celebrated.
        self._seen_unfinished: set[str] = set()

        layout = QVBoxLayout(self)
        layout.setContentsMargins(0, 0, 0, 0)
        layout.setSpacing(0)
        self._widget = MissionWidget(self)
        layout.addWidget(self._widget)

        self._refresh_timer = QTimer(self)
        self._refresh_timer.setSingleShot(True)
        self._refresh_timer.setInterval(_REFRESH_DELAY_MS)
        self._refresh_timer.timeout.connect(self._refresh)
        # While the mission on screen is working, how long it has been at it is kept up to date.
        self._clock_timer = QTimer(self)
        self._clock_timer.setInterval(_CLOCK_MS)
        self._clock_timer.timeout.connect(self._refresh)

        self._widget.mission_selected.connect(self.mission_open_requested)
        self._widget.new_mission_requested.connect(self.new_mission_tab_requested)
        self._widget.submit_requested.connect(self._on_submit_requested)
        self._widget.next_step_selected.connect(self._on_next_step_selected)
        self._widget.checks_rerun_requested.connect(self._on_checks_rerun_requested)
        self._widget.attach_requested.connect(self._on_attach_requested)
        self._widget.settings_requested.connect(self._on_settings_requested)
        self._widget.switch_to_classic_requested.connect(self._on_switch_to_classic_requested)
        self._widget.switch_to_autonomous_requested.connect(self._on_switch_to_autonomous_requested)
        self._widget.task_stop_requested.connect(self._on_task_stop_requested)
        self._widget.auto_approve_selected.connect(self._on_auto_approve_selected)
        self._widget.new_mission_auto_approve_selected.connect(self._on_new_mission_auto_approve_selected)
        self._widget.new_mission_review_plan_toggled.connect(self._on_new_mission_review_plan_toggled)
        self._widget.new_mission_level_remembered.connect(self._on_new_mission_level_remembered)
        self._widget.start_work_requested.connect(self._on_start_work_requested)
        self._widget.plan_rearranged.connect(self._on_plan_rearranged)
        self._widget.lead_look_selected.connect(self._on_lead_look_selected)
        self._widget.file_open_requested.connect(self._on_file_open_requested)
        self._widget.file_undo_requested.connect(self._on_file_undo_requested)
        self._widget.file_review_requested.connect(self._on_file_review_requested)
        self._widget.file_diff_requested.connect(self._on_file_diff_requested)
        self._widget.report_export_requested.connect(self._on_report_export_requested)
        self._widget.report_pdf_requested.connect(self._on_report_pdf_requested)
        self._widget.resume_requested.connect(self._on_resume_requested)
        self._widget.retry_requested.connect(self._on_retry_requested)
        self._widget.auto_resume_toggled.connect(self._on_auto_resume_toggled)
        self._widget.reduce_motion_toggled.connect(self._on_reduce_motion_toggled)
        self._widget.stop_requested.connect(self._on_stop_requested)
        self._widget.pause_requested.connect(self._on_pause_requested)
        self._widget.unpause_requested.connect(self._on_unpause_requested)
        self._widget.token_limit_removed.connect(self._on_token_limit_removed)
        self._widget.token_limit_extended.connect(self._on_token_limit_extended)
        self._widget.carry_on_requested.connect(self._on_carry_on_requested)
        self._widget.remove_requested.connect(self._on_remove_requested)
        self._widget.template_save_requested.connect(self._save_template)
        self._widget.template_delete_requested.connect(self._delete_template)
        self._widget.mission_rerun_requested.connect(self._on_rerun_requested)
        self._widget.guide_dismissed.connect(self._on_guide_dismissed)
        self._widget.set_guide_visible(not UserManager().settings().mission_guide_dismissed)
        self._widget.set_lead_look(UserManager().settings().mission_lead_look)
        self._widget.conversation_requested.connect(self._on_conversation_requested)
        self._widget.decision_approved.connect(lambda d: self._answer(lambda s: s.approve(d)))
        self._widget.wait_finish_requested.connect(self._on_wait_finish_requested)
        self._widget.decision_unsure.connect(lambda d: self._answer(lambda s: s.unsure(d)))
        self._widget.decision_rejected.connect(lambda d: self._answer(lambda s: s.reject(d)))

        self._style_manager.style_changed.connect(self.apply_style)
        self._language_manager.language_changed.connect(self._on_language_changed)

        # The tab is created while the context registry is announcing it, and starting the
        # service subscribes to that registry, so the service is attached once that is over.
        self._attach_timer = QTimer(self)
        self._attach_timer.setSingleShot(True)
        self._attach_timer.timeout.connect(self.attach_service)
        self._attach_timer.start(0)

        self.apply_style()

    def attach_service(self) -> None:
        """Start following the mindspace's missions, if this tab is not already."""
        if self._service is not None or not self._mindspace_manager.has_mindspace():
            return

        self._service = MissionServiceHolder().service_for(self._mindspace_manager.mindspace())
        self._service.add_listener(self._on_service_changed)
        self._start_new_missions_at_default()
        self._refresh()

    def _on_service_changed(self) -> None:
        """Schedule a redraw after the service reports a change."""
        try:
            self._refresh_timer.start()

        except RuntimeError:
            # This tab's widgets have been destroyed (for example, it was rebuilt in
            # another column), so it no longer needs to hear about changes.
            if self._service is not None:
                self._service.remove_listener(self._on_service_changed)

    def _on_language_changed(self) -> None:
        """Apply a new language, and its direction: arrows, icons and spacing differ from right to left."""
        self._widget.retranslate()
        self._widget.apply_style()
        self._refresh()

    def _strings(self) -> LanguageStrings:
        """Return the strings for the current language."""
        return self._language_manager.strings()

    def _status_text(self, status: MissionStatus) -> str:
        """Return the label for a mission status."""
        return mission_status_text(status)

    def _task_text(self, status: MissionTaskStatus) -> str:
        """Return the label for a task status."""
        strings = self._strings()
        return {
            MissionTaskStatus.PENDING: strings.mission_task_pending,
            MissionTaskStatus.IN_PROGRESS: strings.mission_task_in_progress,
            MissionTaskStatus.COMPLETED: strings.mission_task_completed,
            MissionTaskStatus.BLOCKED: strings.mission_task_blocked,
            MissionTaskStatus.STOPPED: strings.mission_task_stopped,
        }[status]

    def _agent_view(
        self,
        agent: MissionAgent,
        autonomous: bool,
        name: str,
        task_title: str,
        speech: str = "",
        decision: MissionDecision | None = None,
        reconnecting: bool = False,
        asks_to_start: bool = False,
        look: MissionRobotLook = MissionRobotLook.CLASSIC
    ) -> MissionAgentView:
        """
        Turn an agent into its display record, named and described by the task it is doing.

        reconnecting says the mission will retry the request that failed, so a failed agent is
        shown as reconnecting rather than as stopped.  asks_to_start says the agent is the lead
        asking whether to carry out the plan it drafted, so its bubble offers Yes and No.
        """
        strings = self._strings()
        states = {
            MissionAgentState.THINKING: (strings.mission_agent_thinking, MissionTone.ACCENT, True),
            MissionAgentState.WORKING: (strings.mission_agent_working.format(agent.tool_name), MissionTone.INFO, True),
            MissionAgentState.WAITING_FOR_APPROVAL: (strings.mission_agent_waiting, MissionTone.WARNING, False),
            MissionAgentState.IDLE: (strings.mission_agent_idle, MissionTone.NEUTRAL, False),
            MissionAgentState.ERROR: (
                (strings.mission_status_recovering, MissionTone.WARNING, False) if reconnecting
                else (strings.mission_agent_error, MissionTone.DANGER, False)
            ),
        }
        text, tone, busy = states[agent.state]
        return MissionAgentView(
            context_id=agent.context_id,
            title=agent.title,
            role_text=(
                strings.mission_agent_lead if agent.is_lead else task_title or strings.mission_agent_delegate
            ),
            is_lead=agent.is_lead,
            state_text=text,
            tone=tone,
            busy=busy,
            # An autonomous mission's lead has no tab to bring forward.
            clickable=not (agent.is_lead and autonomous),
            name=name,
            parent_id=agent.parent_id,
            activity=_AGENT_ACTIVITY[agent.state],
            speech=speech,
            decision_id=decision.decision_id if decision is not None else "",
            decision_destructive=decision.destructive if decision is not None else False,
            wait_seconds=agent.wait_seconds,
            wait_started=agent.wait_started_at.timestamp() if agent.wait_started_at is not None else 0.0,
            model_text=agent.model,
            asks_to_start=asks_to_start,
            look=look,
        )

    @staticmethod
    def _robot_look(is_lead: bool, name: str) -> MissionRobotLook:
        """
        Return how an agent's robot looks.

        The lead looks as the user chose.  Helpers are a mix of both looks, each always looking
        the same, decided by its name.
        """
        if is_lead:
            return MissionRobotLook(UserManager().settings().mission_lead_look)

        return MissionRobotLook.ROUNDED if zlib.crc32(name.encode("utf-8")) % 2 else MissionRobotLook.CLASSIC

    def _on_lead_look_selected(self, look: str) -> None:
        """Keep how the user wants mission leads to look, and show it."""
        try:
            UserManager().update_settings_fields(mission_lead_look=look)

        except UserError as e:
            self._show_error(str(e))
            return

        self._widget.set_lead_look(look)
        self._refresh()

    def _tool_speech(self, tool_name: str, target: str, done: bool = False) -> str:
        """
        Say, in the agent's words, what it is doing with a tool, or what it has just done with one.

        done selects the words for a tool the agent has finished with and is now thinking about.
        """
        strings = self._strings()
        say = {
            "reading": strings.mission_say_after_reading if done else strings.mission_say_reading,
            "writing": strings.mission_say_after_writing if done else strings.mission_say_writing,
            "deleting": strings.mission_say_after_deleting if done else strings.mission_say_deleting,
            "files": strings.mission_say_after_files if done else strings.mission_say_files,
            "editing": strings.mission_say_after_editing if done else strings.mission_say_editing,
            "delegating": strings.mission_say_after_delegating if done else strings.mission_say_delegating,
            "terminal": strings.mission_say_after_terminal if done else strings.mission_say_terminal,
            "web": strings.mission_say_after_web if done else strings.mission_say_web,
            "tool": strings.mission_say_after_tool if done else strings.mission_say_tool,
        }
        kind, shown = _tool_kind(tool_name, target)
        return say[kind] if kind in ("files", "delegating", "web") else say[kind].format(shown)

    def _tool_action(self, agent: str, tool_name: str, target: str) -> str:
        """Say, for the activity feed, what an agent did with a tool."""
        strings = self._strings()
        kind, shown = _tool_kind(tool_name, target)
        return {
            "reading": strings.mission_activity_tool_read,
            "writing": strings.mission_activity_tool_wrote,
            "deleting": strings.mission_activity_tool_deleted,
            "files": strings.mission_activity_tool_files,
            "editing": strings.mission_activity_tool_edited,
            "delegating": strings.mission_activity_tool_delegated,
            "terminal": strings.mission_activity_tool_ran,
            "web": strings.mission_activity_tool_web,
            "tool": strings.mission_activity_tool_used,
        }[kind].format(agent, shown)

    def _progress_speech(self, agent: MissionAgent) -> str:
        """Say what the agent has just done and how far it has got, while it works out its next step."""
        strings = self._strings()
        latest = self._tool_speech(agent.last_tool_name, agent.last_tool_target, done=True)
        if agent.actions == 1:
            return strings.mission_say_progress_one.format(latest)

        return strings.mission_say_progress.format(latest, agent.actions)

    def _agent_speech(
        self,
        agent: MissionAgent,
        name: str,
        task_title: str,
        snapshot: MissionSnapshot,
        decision: MissionDecision | None,
        helpers: list[str]
    ) -> str:
        """
        Say, in the agent's own words, what it is doing for the user.

        helpers names the agents this one delegated to that are still at work.
        """
        strings = self._strings()
        mission = snapshot.mission
        if agent.wait_started_at is not None:
            return strings.mission_say_sleeping.format(_duration_text(agent.wait_seconds))

        if agent.state == MissionAgentState.WAITING_FOR_APPROVAL:
            # The bubble says what is wanted in a line; the Decision Inbox shows the full request.
            request = _first_line(decision.reason or decision.tool_name) if decision is not None else ""
            if decision is not None and decision.reviewing:
                return strings.mission_say_reviewing.format(request)

            return strings.mission_say_approval.format(request) if request else strings.mission_agent_waiting

        if agent.state == MissionAgentState.IDLE and helpers:
            # It ended its turn with helpers at work in the background, and their reports will wake it.
            return strings.mission_say_waiting_helpers.format(", ".join(helpers))

        if agent.state == MissionAgentState.WORKING:
            if agent.tool_name.startswith("delegate_ai") and helpers:
                # A delegation lasts until the helper reports back, so say who it is waiting for.
                return strings.mission_say_waiting_helpers.format(", ".join(helpers))

            return self._tool_speech(agent.tool_name, agent.tool_target)

        if agent.state == MissionAgentState.ERROR:
            return strings.mission_say_reconnecting if snapshot.status == MissionStatus.RECOVERING else strings.mission_say_error

        if agent.state == MissionAgentState.THINKING:
            # Once the agent has done something, it says what that was and how far it has got,
            # so its introduction is only heard before its first step.
            if agent.actions and agent.last_tool_name:
                return self._progress_speech(agent)

            if not agent.is_lead:
                return strings.mission_say_task.format(task_title) if task_title else strings.mission_say_hello.format(name)

            current = next((t.title for t in mission.tasks if t.status == MissionTaskStatus.IN_PROGRESS), "")
            if current:
                return strings.mission_say_task.format(current)

            return strings.mission_say_thinking if mission.tasks else strings.mission_say_planning.format(name)

        # An idle helper has finished its part and has nothing to say.
        if not agent.is_lead:
            return ""

        idle_speech = {
            MissionStatus.COMPLETED: strings.mission_say_done,
            MissionStatus.STOPPED: strings.mission_say_stopped,
            MissionStatus.INTERRUPTED: strings.mission_say_interrupted,
            MissionStatus.PAUSED: (
                strings.mission_say_paused_edited if mission.plan_edited() else strings.mission_say_paused
            ),
            MissionStatus.NEEDS_YOU: strings.mission_say_helper_waiting,
            MissionStatus.REPLIED: strings.mission_say_replied,
            MissionStatus.FAILED: strings.mission_say_error,
            MissionStatus.RECOVERING: strings.mission_say_reconnecting,
            MissionStatus.STUCK: strings.mission_say_stuck,
            MissionStatus.OUT_OF_TOKENS: strings.mission_say_out_of_tokens,
            MissionStatus.PLAN_READY: (
                strings.mission_say_plan_edited if mission.plan_edited() else strings.mission_say_plan_ready
            ),
        }
        if snapshot.status in idle_speech:
            return idle_speech[snapshot.status]

        return strings.mission_say_reply if snapshot.lead_message else strings.mission_say_ready

    def _activity_views(self, entries: list[MissionActivity]) -> list[MissionActivityView]:
        """
        Turn the activity feed into its display records, newest first.

        The same thing happening several times in a row, such as an agent reading the same file
        again, is shown once with how many times it happened, at the time it last happened.
        """
        views: list[MissionActivityView] = []
        repeats: list[int] = []
        previous: MissionActivity | None = None
        for entry in entries:
            if previous is not None and (entry.kind, entry.subject, entry.detail, entry.more) == (
                previous.kind, previous.subject, previous.detail, previous.more
            ):
                repeats[-1] += 1
                continue

            views.append(self._activity_view(entry))
            repeats.append(1)
            previous = entry

        return [
            dataclasses.replace(view, text=f"{view.text}  ×{count}") if count > 1 else view
            for view, count in zip(views, repeats)
        ]

    def _activity_view(self, entry: MissionActivity) -> MissionActivityView:
        """Turn an activity entry into its display record, calling agents by their names."""
        strings = self._strings()
        subject = self._agent_display_names.get(entry.subject, entry.subject)
        # A token limit's entry carries the limit; "0" means it was taken away.
        limit = token_count(int(entry.detail)) if entry.detail.isdigit() and entry.detail != "0" else ""
        texts = {
            MissionActivityKind.MISSION_STARTED: (
                strings.mission_activity_started_prompt.format(entry.detail) if entry.detail
                else strings.mission_activity_started
            ),
            MissionActivityKind.PLAN_UPDATED: strings.mission_activity_plan_updated,
            MissionActivityKind.AGENT_JOINED: strings.mission_activity_agent_joined.format(subject),
            MissionActivityKind.TURN_STARTED: strings.mission_activity_turn_started.format(subject),
            MissionActivityKind.TURN_FINISHED: strings.mission_activity_turn_finished.format(subject),
            MissionActivityKind.TOOL_USED: self._tool_action(subject, entry.detail, entry.more),
            MissionActivityKind.APPROVAL_REQUESTED: strings.mission_activity_approval_requested.format(
                subject, entry.detail
            ),
            MissionActivityKind.APPROVED: strings.mission_activity_approved.format(entry.detail),
            MissionActivityKind.REJECTED: strings.mission_activity_rejected.format(entry.detail),
            MissionActivityKind.GUIDANCE_SENT: (
                strings.mission_activity_guidance_prompt.format(entry.detail) if entry.detail
                else strings.mission_activity_guidance
            ),
            MissionActivityKind.USER_MESSAGE: strings.mission_activity_user_message.format(subject, entry.detail),
            MissionActivityKind.MISSION_STOPPED: strings.mission_activity_stopped,
            MissionActivityKind.AUTO_CONTINUED: strings.mission_activity_auto_continued,
            MissionActivityKind.AUTO_PAUSED: strings.mission_activity_auto_paused.format(entry.detail),
            MissionActivityKind.RESUMED: strings.mission_activity_resumed,
            MissionActivityKind.RETRIED: strings.mission_activity_retried,
            MissionActivityKind.PAUSED: strings.mission_activity_paused,
            MissionActivityKind.UNPAUSED: strings.mission_activity_unpaused,
            MissionActivityKind.TASK_STOPPED: strings.mission_activity_task_stopped.format(subject),
            MissionActivityKind.AUTO_APPROVED: strings.mission_activity_auto_approved.format(entry.detail),
            MissionActivityKind.REVERSIBLE_APPROVED: strings.mission_activity_reversible_approved.format(entry.detail),
            MissionActivityKind.EVERYTHING_APPROVED: strings.mission_activity_everything_approved.format(entry.detail),
            MissionActivityKind.REVIEW_DEFERRED: strings.mission_activity_review_deferred.format(entry.detail),
            MissionActivityKind.PLAN_ARCHIVED: strings.mission_activity_plan_archived,
            MissionActivityKind.MODE_CHANGED: (
                strings.mission_activity_mode_classic if entry.detail == MissionMode.CLASSIC.value
                else strings.mission_activity_mode_autonomous
            ),
            MissionActivityKind.ERROR: strings.mission_activity_error.format(subject),
            MissionActivityKind.RECOVERY_SCHEDULED: strings.mission_activity_recovery_scheduled.format(entry.detail),
            MissionActivityKind.AUTO_RETRIED: strings.mission_activity_auto_retried.format(entry.detail),
            MissionActivityKind.RECOVERY_GAVE_UP: strings.mission_activity_recovery_gave_up.format(entry.detail),
            MissionActivityKind.PLAN_APPROVED: (
                strings.mission_activity_plan_approved_edited if entry.detail == "edited"
                else strings.mission_activity_plan_approved
            ),
            MissionActivityKind.FILES_UNDONE: strings.mission_activity_files_undone.format(entry.detail),
            MissionActivityKind.CHECKS_PASSED: strings.mission_activity_checks_passed.format(entry.detail),
            MissionActivityKind.CHECKS_FAILED: strings.mission_activity_checks_failed.format(entry.detail),
            MissionActivityKind.CHECKS_REQUESTED: strings.mission_activity_checks_requested.format(entry.detail),
            MissionActivityKind.LOOP_DETECTED: strings.mission_activity_loop_detected.format(
                self._tool_action(subject, entry.detail, entry.more)
            ),
            MissionActivityKind.TOKEN_LIMIT_REACHED: strings.mission_activity_token_limit_reached.format(limit),
            MissionActivityKind.TOKEN_LIMIT_CHANGED: (
                strings.mission_activity_token_limit_raised.format(limit) if limit
                else strings.mission_activity_token_limit_removed
            ),
            MissionActivityKind.FILE_LOCKED: strings.mission_activity_file_locked.format(entry.detail, entry.more),
            MissionActivityKind.FILE_UNLOCKED: strings.mission_activity_file_unlocked.format(entry.detail),
        }
        glyph, tone = _ACTIVITY_STYLES[entry.kind]
        if glyph == "›" and not self._language_manager.left_to_right():
            # The arrow points the way the text reads.
            glyph = "‹"

        return MissionActivityView(
            glyph=glyph,
            text=texts[entry.kind],
            time_text=_local_time(entry.occurred_at, with_seconds=True),
            tone=tone,
            # Nothing to open when the line already shows everything.
            more=entry.more if entry.more and entry.more != entry.detail else "",
        )

    def _decision_view(self, decision: MissionDecision) -> MissionDecisionView:
        """Turn a decision into its display record."""
        strings = self._strings()
        mission = self._decision_mission(decision)
        return MissionDecisionView(
            decision_id=decision.decision_id,
            context_id=decision.context_id,
            tool_name=decision.tool_name,
            source_text=strings.mission_decision_from.format(
                self._agent_display_names.get(decision.conversation_title, decision.conversation_title)
            ),
            time_text=_local_time(decision.requested_at, with_seconds=False),
            reason=decision.reason,
            detail=decision.detail or "",
            destructive=decision.destructive,
            reviewing=decision.reviewing,
            review_note=decision.review_note,
            auto_note=self._auto_approve_note(decision, mission),
            target_text=strings.mission_decision_target.format(decision.target) if decision.target else "",
            undo_text=(
                "" if not decision.destructive
                else strings.mission_decision_undoable if decision.reversible
                else strings.mission_decision_not_undoable
            ),
            # A mission at Everything has handed its approvals over, so Mission Control never asks
            # the user to answer one of its requests.  A conversation tab still offers its own buttons.
            # A request held for a locked file is the exception: the user decides once it is free.
            answerable=(
                mission is None or mission.auto_approve != AutoApproveLevel.ALL
                or bool(decision.locked_by or decision.unlocked_path)
            ),
            lock_text=(
                strings.mission_decision_locked.format(decision.locked_path, decision.locked_by)
                if decision.locked_by
                else strings.mission_decision_unlocked.format(decision.unlocked_path) if decision.unlocked_path
                else ""
            ),
            locked=bool(decision.locked_by),
        )

    def _decision_mission(self, decision: MissionDecision) -> Mission | None:
        """Return the mission a decision belongs to, or None if it comes from outside any mission."""
        if self._service is None or decision.mission_id is None:
            return None

        return next((m for m in self._service.missions() if m.mission_id == decision.mission_id), None)

    def _auto_approve_note(self, decision: MissionDecision, mission: Mission | None) -> str:
        """Explain why a request of a mission with auto-approve turned on is still waiting."""
        if mission is None or mission.auto_approve == AutoApproveLevel.OFF:
            return ""

        strings = self._strings()
        if mission.mode == MissionMode.CLASSIC:
            return strings.mission_auto_approve_note_classic

        if mission.auto_approve == AutoApproveLevel.ALL and mission.paused:
            return strings.mission_auto_approve_note_everything_paused

        if mission.auto_approve == AutoApproveLevel.SAFE and decision.destructive:
            return strings.mission_auto_approve_note_destructive

        return ""

    def _mission_view(self, snapshot: MissionSnapshot) -> MissionView:
        """Turn a mission snapshot into its display record."""
        strings = self._strings()
        mission = snapshot.mission
        classic = mission.mode == MissionMode.CLASSIC
        tone = MissionTone.INFO if classic else _STATUS_TONES[snapshot.status]
        percent = round(mission.progress() * 100)
        in_progress = sum(1 for t in mission.tasks if t.status == MissionTaskStatus.IN_PROGRESS)
        busy_agents = sum(1 for a in snapshot.agents if a.state in (MissionAgentState.THINKING, MissionAgentState.WORKING))

        header = MissionHeaderView(
            title=mission.title,
            summary=mission.summary or mission.objective,
            status_text=strings.mission_mode_classic if classic else self._status_text(snapshot.status),
            tone=tone,
            progress=mission.progress(),
            progress_text=strings.mission_progress.format(percent),
            can_stop=snapshot.status in (
                MissionStatus.PLANNING, MissionStatus.RUNNING, MissionStatus.NEEDS_YOU, MissionStatus.INTERRUPTED,
                MissionStatus.PAUSED, MissionStatus.RECOVERING, MissionStatus.STUCK, MissionStatus.PLAN_READY,
                MissionStatus.OUT_OF_TOKENS
            ),
            can_resume=snapshot.status == MissionStatus.INTERRUPTED and not classic,
            is_classic=classic,
            live=not classic and snapshot.status in (MissionStatus.PLANNING, MissionStatus.RUNNING),
            auto_approve=mission.auto_approve.value,
            stage=_stage(snapshot.status, bool(mission.tasks)),
            stage_tone=_STAGE_TONES.get(snapshot.status, tone),
            lead_context_id=next(
                (agent.context_id for agent in snapshot.agents if agent.is_lead), ""
            ),
            can_retry=snapshot.status in (MissionStatus.FAILED, MissionStatus.RECOVERING) and not classic,
            can_pause=not classic and not mission.paused and snapshot.status in (
                MissionStatus.PLANNING, MissionStatus.RUNNING, MissionStatus.NEEDS_YOU, MissionStatus.IDLE,
                MissionStatus.RECOVERING
            ),
            # A mission paused because it looked stuck, or used its tokens, says so, and is carried on
            # in its own way rather than unpaused.
            paused=not classic and mission.paused and not mission.stopped and snapshot.status not in (
                MissionStatus.STUCK, MissionStatus.OUT_OF_TOKENS
            ),
            recovery_text="" if classic else self._recovery_text(snapshot),
            recovery_error=snapshot.recovery.error if snapshot.recovery is not None and not classic else "",
            plan_ready=not classic and snapshot.status == MissionStatus.PLAN_READY,
            failure_text=self._failure_text(snapshot.failure_code) if snapshot.status == MissionStatus.FAILED else "",
            failure_detail=snapshot.failure_message,
            stuck_text="" if classic else self._stuck_text(snapshot),
            token_limit_text=strings.mission_token_limit_notice.format(
                token_count(mission.tokens_used()), token_count(mission.token_budget)
            ) if snapshot.status == MissionStatus.OUT_OF_TOKENS else "",
            steps_text=(
                strings.mission_steps_count.format(mission.completed_count(), mission.planned_count())
                if mission.tasks and not classic else ""
            ),
            next_text="" if classic else self._next_text(snapshot),
            timing_text=self._timing_text(snapshot),
            tokens_text=self._tokens_text(mission),
            tokens_detail=strings.mission_tokens_detail.format(
                token_count(mission.input_tokens), token_count(mission.output_tokens)
            ) if mission.input_tokens or mission.output_tokens else "",
        )
        stats = [
            MissionStatView(str(len(mission.tasks)), strings.mission_plan_filter_all, MissionStatTarget.ALL_STEPS),
            MissionStatView(str(mission.completed_count()), strings.mission_stat_completed, MissionStatTarget.DONE_STEPS),
            MissionStatView(str(in_progress), strings.mission_stat_in_progress, MissionStatTarget.ACTIVE_STEPS),
        ]
        open_agents = {agent.title: agent.context_id for agent in snapshot.agents}
        names = agent_names(mission.mission_id, snapshot.agents)
        names_by_title = {agent.title: names[agent.context_id] for agent in snapshot.agents}
        task_titles = {
            os.path.splitext(os.path.basename(task.agent.strip()))[0]: task.title
            for task in mission.tasks if task.agent.strip()
        }

        steps = self._step_views(
            mission.tasks, names_by_title, open_agents, can_stop=not classic,
            arrangeable=snapshot.status in (MissionStatus.PLAN_READY, MissionStatus.PAUSED) and not classic,
            skipped=mission.skipped_tasks,
        )
        decisions_by_context = {decision.context_id: decision for decision in snapshot.decisions}
        history = [
            self._phase_view(phase, names_by_title, open_agents) for phase in reversed(mission.history)
        ]
        results = [
            self._result_view(number, phase)
            for number, phase in reversed(list(enumerate(mission.history, start=1)))
            if phase.request or phase.report
        ]

        agents = [
            self._agent_view(
                agent, not classic, names[agent.context_id], task_titles.get(agent.title, ""),
                self._agent_speech(
                    agent, names[agent.context_id], task_titles.get(agent.title, ""), snapshot,
                    decisions_by_context.get(agent.context_id),
                    [
                        names[helper.context_id] for helper in snapshot.agents
                        if helper.parent_id == agent.context_id and helper.state != MissionAgentState.IDLE
                    ]
                ),
                decisions_by_context.get(agent.context_id),
                reconnecting=agent.is_lead and snapshot.status == MissionStatus.RECOVERING,
                asks_to_start=agent.is_lead and snapshot.status == MissionStatus.PLAN_READY and not classic,
                look=self._robot_look(agent.is_lead, names[agent.context_id]),
            )
            for agent in snapshot.agents
        ]

        lead_view = next((agent for agent in agents if agent.is_lead), None)
        lead_name = lead_view.name if lead_view is not None else strings.mission_chat_lead
        conversation = [self._chat_view(entry, lead_name) for entry in snapshot.conversation]

        # Once the mission is done, the lead's report on it is shown as the final report.  A later reply
        # answers something the user asked after that, so it is shown on its own where they reply.
        completed = not classic and snapshot.status == MissionStatus.COMPLETED
        report_message = (mission.report or snapshot.lead_message) if completed else ""
        lead_message = "" if completed and snapshot.lead_message == report_message else snapshot.lead_message
        return MissionView(
            header=header,
            stats=stats,
            steps=steps,
            agents=agents,
            agents_badge=strings.mission_agents_active.format(busy_agents),
            activity=self._activity_views(snapshot.activity),
            lead_message=lead_message,
            lead_message_time=(
                _local_time(snapshot.lead_message_at, with_seconds=False) if snapshot.lead_message_at else ""
            ),
            awaiting_reply=bool(snapshot.lead_message) and snapshot.status == MissionStatus.IDLE,
            history=history,
            completed=completed,
            report_text=strings.mission_report_stats.format(
                mission.completed_count(), mission.planned_count(), len(snapshot.agents)
            ) + (f"  ·  {self._tokens_text(mission)}" if self._tokens_text(mission) else ""),
            results=results,
            report_message=report_message,
            next_steps=list(mission.next_steps) if completed else [],
            conversation=conversation,
            glance=None if classic else self._glance_view(snapshot, lead_view),
            working_on_text="" if classic else self._working_on_text(snapshot),
        )

    def _file_view(self, change: MissionFileChange) -> MissionFileView:
        """Turn a file the mission changed into its display record."""
        strings = self._strings()
        glyph, tone, kind_text = {
            MissionFileChangeKind.CREATED: ("+", MissionTone.SUCCESS, strings.mission_file_created),
            MissionFileChangeKind.MODIFIED: ("✎", MissionTone.ACCENT, strings.mission_file_modified),
            MissionFileChangeKind.DELETED: ("−", MissionTone.DANGER, strings.mission_file_deleted),
        }[change.kind]
        if change.changes > 1:
            kind_text = strings.mission_file_times.format(kind_text, change.changes)

        state_text = {
            MissionFileChangeState.CURRENT: "",
            MissionFileChangeState.UNDONE: strings.mission_file_undone,
            MissionFileChangeState.CHANGED_SINCE: strings.mission_file_changed_since,
        }[change.state]
        exists = self._service is not None and os.path.exists(
            os.path.join(self._service.mindspace_path(), change.path)
        )
        return MissionFileView(
            path=change.path,
            glyph=glyph,
            tone=tone,
            kind_text=kind_text,
            state_text=state_text,
            can_undo=change.state == MissionFileChangeState.CURRENT,
            can_open=exists,
            lines_added=change.lines_added,
            lines_removed=change.lines_removed,
            lines_text=(
                strings.mission_file_lines.format(change.lines_added, change.lines_removed)
                if change.lines_added is not None and change.lines_removed is not None else ""
            ),
            review_sequence=change.before_sequence,
        )

    def _check_views(self, mission: Mission) -> list[MissionCheckView]:
        """Turn a mission's done checks into their display records, each with its latest result."""
        strings = self._strings()
        views = []
        for index, check in enumerate(mission.done_checks):
            result = mission.check_results[index] if index < len(mission.check_results) else None
            if result is None:
                views.append(MissionCheckView(check, "○", MissionTone.NEUTRAL, strings.mission_check_pending))

            elif result.passed:
                views.append(MissionCheckView(
                    check, "✓", MissionTone.SUCCESS, strings.mission_check_passed, result.evidence
                ))

            else:
                views.append(MissionCheckView(
                    check, "✗", MissionTone.DANGER, strings.mission_check_failed, result.evidence
                ))

        return views

    def _checks_summary(self, mission: Mission) -> str:
        """Say how many of a mission's done checks passed, or return "" when it has none."""
        if not mission.done_checks:
            return ""

        passed = sum(1 for view in self._check_views(mission) if view.tone == MissionTone.SUCCESS)
        return self._strings().mission_checks_count.format(passed, len(mission.done_checks))

    def _files_summary(self, changes: list[MissionFileChange]) -> str:
        """Sum up what a mission did to the user's files: how many it created, changed and deleted, and by how much."""
        strings = self._strings()
        parts = []
        for kind, text in (
            (MissionFileChangeKind.CREATED, strings.mission_files_created),
            (MissionFileChangeKind.MODIFIED, strings.mission_files_changed),
            (MissionFileChangeKind.DELETED, strings.mission_files_deleted),
        ):
            count = sum(1 for change in changes if change.kind == kind)
            if count:
                parts.append(text.format(count))

        counted = [c for c in changes if c.lines_added is not None and c.lines_removed is not None]
        if counted:
            parts.append(strings.mission_files_lines.format(
                sum(c.lines_added or 0 for c in counted), sum(c.lines_removed or 0 for c in counted)
            ))

        return "  ·  ".join(parts)

    def _on_file_diff_requested(self, path: str) -> None:
        """Show what the selected mission did to a file, line by line."""
        if self._service is None or self._selected_mission_id is None:
            return

        strings = self._strings()
        diff = self._service.file_diff(self._selected_mission_id, path)
        if diff is None:
            self._widget.set_file_diff(path, MissionDiffView([], strings.mission_file_diff_unavailable))
            return

        kinds = {
            MissionFileDiffLineKind.ADDED: MissionDiffLineKind.ADDED,
            MissionFileDiffLineKind.REMOVED: MissionDiffLineKind.REMOVED,
            MissionFileDiffLineKind.CONTEXT: MissionDiffLineKind.CONTEXT,
            MissionFileDiffLineKind.GAP: MissionDiffLineKind.GAP,
        }
        lines = [
            MissionDiffLineView(
                kinds[line.kind],
                strings.mission_file_diff_gap.format(line.skipped) if line.kind == MissionFileDiffLineKind.GAP
                else line.text,
                str(line.old_number) if line.old_number is not None else "",
                str(line.new_number) if line.new_number is not None else "",
            )
            for line in diff.lines
        ]
        note = (
            strings.mission_file_diff_more.format(diff.more) if diff.more
            else "" if lines else strings.mission_file_diff_empty
        )
        self._widget.set_file_diff(path, MissionDiffView(lines, note))

    def _on_file_review_requested(self, path: str, sequence: int) -> None:
        """Compare a file the mission changed, as it was before the mission, with how it is now."""
        if self._service is None:
            return

        self._mindspace_manager.mindspace().contexts().open(
            context_type="diff",
            path=os.path.join(self._service.mindspace_path(), path),
            title=os.path.basename(path) or path,
            is_ephemeral=True,
            initial_model=JournalDiffTarget(sequence=sequence),
        )

    def _on_file_open_requested(self, path: str) -> None:
        """Open a file the mission changed in an editor tab."""
        if self._service is None:
            return

        self._mindspace_manager.mindspace().contexts().open(
            context_type="editor",
            path=os.path.join(self._service.mindspace_path(), path),
            title=os.path.basename(path) or path,
        )

    def _on_file_undo_requested(self, path: str) -> None:
        """Undo the selected mission's changes to one file, or to every file when path is "", after confirmation."""
        service = self._service
        mission_id = self._selected_mission_id
        if service is None or mission_id is None:
            return

        strings = self._strings()
        question = strings.mission_files_undo_confirm.format(path) if path else strings.mission_files_undo_all_confirm
        result = MessageBox.show_message(
            self, MessageBoxType.QUESTION, strings.mission_files_undo_title, question,
            [MessageBoxButton.YES, MessageBoxButton.NO], destructive=True
        )
        if result != MessageBoxButton.YES:
            return

        try:
            failures = service.undo_file_changes(mission_id, path or None)

        except MissionError as e:
            self._show_error(str(e))
            return

        if failures:
            self._show_error(strings.mission_files_undo_failed.format("\n".join(failures)))

    def _on_report_export_requested(self, report: str) -> None:
        """Ask where to keep the selected mission's report, and save it there as a Word document."""
        strings = self._strings()
        self._save_report_as(
            report, ".docx", strings.mission_report_save_word_title, strings.mission_report_word_filter, report_as_word
        )

    def _on_report_pdf_requested(self, report: str) -> None:
        """Ask where to keep the selected mission's report, and save it there as a PDF."""
        strings = self._strings()
        font = self._widget.font()
        self._save_report_as(
            report, ".pdf", strings.mission_report_save_pdf_title, strings.mission_report_pdf_filter,
            lambda text: report_as_pdf(text, font)
        )

    def _save_report_as(
        self, report: str, extension: str, title: str, file_filter: str, render: Callable[[str], bytes]
    ) -> None:
        """
        Ask where to keep the selected mission's report, named after the mission, and save it there.

        Args:
            report: The report, in Markdown
            extension: The file extension the document is suggested with
            title: The title of the dialog that asks where to save it
            file_filter: The kinds of file the dialog offers
            render: Turns the report into the document's content
        """
        if self._service is None or self._selected_mission_id is None or not report:
            return

        strings = self._strings()
        mission = next((m for m in self._service.missions() if m.mission_id == self._selected_mission_id), None)
        name = re.sub(r"[^\w\- ]+", "", mission.title if mission is not None else "").strip() or "Mission report"
        path, _filter = QFileDialog.getSaveFileName(
            self, title, os.path.join(self._service.mindspace_path(), f"{name}{extension}"), file_filter
        )
        if not path:
            return

        try:
            save_report(self._mindspace_manager.mindspace(), path, render(report))

        except OSError as e:
            self._show_error(strings.mission_report_save_failed.format(str(e)))

    def _failure_text(self, code: str) -> str:
        """
        Say, for the kind of error that failed a mission, what went wrong and what the user can do about it.

        AI services name their errors differently: some give an HTTP status, others a name such as
        "authentication_error", so both are recognised.  An error of no known kind gets the general notice.
        """
        strings = self._strings()
        code = code.casefold()
        status = int(code) if code.isdigit() else 0
        if status in (401, 403) or "auth" in code or "permission" in code:
            return strings.mission_failed_key

        if status == 404 or "not_found" in code:
            return strings.mission_failed_model

        if status in (400, 413, 422) or "invalid_request" in code or "context" in code:
            return strings.mission_failed_request

        if status == 429 or "rate" in code:
            return strings.mission_failed_rate

        if code == "network_error":
            return strings.mission_failed_network

        if status >= 500 or "server" in code or "overload" in code:
            return strings.mission_failed_server

        if code == "backend_error":
            return strings.mission_failed_backend

        if code == "cancelled":
            return strings.mission_failed_cut_short

        return ""

    def _tokens_text(self, mission: Mission) -> str:
        """Say how many tokens a mission has used, and in its current round, or return "" if none have been counted."""
        strings = self._strings()
        total = mission.tokens_used()
        if mission.token_budget:
            text = strings.mission_tokens_of.format(token_count(total), token_count(mission.token_budget))

        elif total:
            text = strings.mission_tokens.format(token_count(total))

        else:
            return ""

        # Once there are rounds to compare, what the current one has cost is worth knowing on its own.
        if mission.history:
            text += "  ·  " + strings.mission_tokens_round.format(token_count(mission.round_tokens_used()))

        return text

    def _timing_text(self, snapshot: MissionSnapshot) -> str:
        """Say how long a working mission has been at it, or, when it is not working, when it was started."""
        strings = self._strings()
        if snapshot.working_since is not None:
            elapsed = (datetime.now(timezone.utc) - snapshot.working_since).total_seconds()
            if elapsed < 60:
                return strings.mission_working_just_now

            return strings.mission_working_for.format(_duration_text(elapsed - elapsed % 60))

        try:
            started = datetime.fromisoformat(snapshot.mission.created_at)

        except ValueError:
            return ""

        local = started.astimezone()
        today = datetime.now(timezone.utc).astimezone().date()
        when = local.strftime("%H:%M") if local.date() == today else local.strftime("%d %b, %H:%M")
        return strings.mission_started_at.format(when)

    def _next_text(self, snapshot: MissionSnapshot) -> str:
        """Name the step a mission that is still going will do next, or say that its plan is done."""
        mission = snapshot.mission
        if snapshot.status in (MissionStatus.COMPLETED, MissionStatus.REPLIED, MissionStatus.STOPPED):
            return ""

        strings = self._strings()
        blocked = next((task.title for task in mission.tasks if task.status == MissionTaskStatus.BLOCKED), "")
        if blocked:
            return strings.mission_glance_blocked_step.format(blocked)

        upcoming = next(
            (task for task in mission.tasks if task.status == MissionTaskStatus.IN_PROGRESS),
            next((task for task in mission.tasks if task.status == MissionTaskStatus.PENDING), None)
        )
        return strings.mission_milestone_next.format(upcoming.title) if upcoming is not None else ""

    def _recovery_text(self, snapshot: MissionSnapshot) -> str:
        """Say when a mission whose lead lost the AI service will try again, or return "" if it will not."""
        recovery = snapshot.recovery
        if recovery is None or snapshot.status != MissionStatus.RECOVERING:
            return ""

        return self._strings().mission_recovery_notice.format(
            _local_time(recovery.retry_at, with_seconds=True), recovery.attempt, recovery.attempts
        )

    def _stuck_text(self, snapshot: MissionSnapshot) -> str:
        """Say why Mission Control stopped driving a mission that looked stuck, or return "" if it did not."""
        stuck = snapshot.stuck
        if stuck is None or snapshot.status != MissionStatus.STUCK:
            return ""

        strings = self._strings()
        if stuck.reason == MissionStuckReason.NO_PROGRESS:
            return strings.mission_stuck_no_progress.format(stuck.count)

        if stuck.reason == MissionStuckReason.CHECKS_FAILING:
            return strings.mission_stuck_checks.format(stuck.count)

        name = self._agent_display_names.get(stuck.agent_title, stuck.agent_title)
        return strings.mission_stuck_repeating.format(self._tool_action(name, stuck.tool_name, stuck.tool_target), stuck.count)

    def _with_celebration(self, service: MissionService, snapshot: MissionSnapshot, view: MissionView) -> MissionView:
        """
        Celebrate a mission's completion once, and only when the user watched it finish.

        A mission opened after it finished is not celebrated, nor is one celebrated before, so the
        confetti is never seen again when the mission is opened or a follow-up is answered.
        """
        mission_id = snapshot.mission.mission_id
        if not view.completed:
            self._seen_unfinished.add(mission_id)
            return view

        if mission_id not in self._seen_unfinished or snapshot.mission.celebrated or not self._widget.isVisible():
            return view

        self._seen_unfinished.discard(mission_id)
        service.mark_celebrated(mission_id)
        return dataclasses.replace(view, celebrate=True)

    def _milestone_text(self, snapshot: MissionSnapshot) -> str:
        """
        Say how far a mission that is still going has got, and what comes next.

        A finished step is reported as a step done, never as the mission done: only a mission with
        nothing left to do is shown as completed.
        """
        mission = snapshot.mission
        if snapshot.status in (MissionStatus.COMPLETED, MissionStatus.REPLIED, MissionStatus.STOPPED):
            return ""

        strings = self._strings()
        tasks = mission.tasks
        done = [task for task in tasks if task.status == MissionTaskStatus.COMPLETED]
        upcoming = next(
            (task for task in tasks if task.status == MissionTaskStatus.IN_PROGRESS),
            next((task for task in tasks if task.status == MissionTaskStatus.PENDING), None)
        )
        if done:
            text = strings.mission_milestone_step.format(len(done), len(tasks), done[-1].title)

        elif mission.history:
            text = strings.mission_milestone_round.format(mission.history[-1].title)

        else:
            return ""

        if upcoming is not None:
            return f"{text}  ·  {strings.mission_milestone_next.format(upcoming.title)}"

        # Every task is done, and the lead is working out what comes next: what the user has just
        # asked for, what is left of a goal the finished plan did not meet, or a done check that failed.
        if mission.follow_up:
            planning = strings.mission_milestone_follow_up

        elif mission.goal_met and not mission.checks_passed():
            planning = strings.mission_milestone_checks

        else:
            planning = strings.mission_milestone_planning

        return f"{text}  ·  {planning}"

    def _glance_view(self, snapshot: MissionSnapshot, lead: MissionAgentView | None) -> MissionGlanceView:
        """
        Sum the mission up beside its title.

        That is what the user asked for in this round, what the mission is doing now, in the
        lead's words, and how far it has got.
        """
        # An interrupted, paused or failed mission has a notice saying so, with what to do about it,
        # and the lead would only repeat it.
        noticed = snapshot.status in (
            MissionStatus.INTERRUPTED, MissionStatus.PAUSED, MissionStatus.FAILED, MissionStatus.RECOVERING,
            MissionStatus.STUCK, MissionStatus.OUT_OF_TOKENS
        )
        now_text = f"{lead.name}: {lead.speech}" if lead is not None and lead.speech and not noticed else ""
        mission = snapshot.mission
        progress = self._milestone_text(snapshot)
        if not progress:
            # Steps finish in plan order, so the last completed one in the plan is the latest; before
            # any step of this plan is done, the plan finished before it is.
            done = [task.title for task in mission.tasks if task.status == MissionTaskStatus.COMPLETED]
            last_done = done[-1] if done else mission.history[-1].title if mission.history else ""
            progress = self._strings().mission_milestone_round.format(last_done) if last_done else ""

        blocked_step = next((t.title for t in mission.tasks if t.status == MissionTaskStatus.BLOCKED), "")
        if blocked_step:
            blocked = self._strings().mission_glance_blocked_step.format(blocked_step)
            progress = f"{progress}  ·  {blocked}" if progress else blocked

        # A follow-up the lead has not yet answered with new work is the latest thing asked for.
        asked = (mission.follow_up or mission.request or mission.objective).strip()
        return MissionGlanceView(
            asked_text=_first_line(asked),
            asked_detail=asked,
            now_text=now_text,
            now_tone=(
                MissionTone.SUCCESS if snapshot.status in (MissionStatus.COMPLETED, MissionStatus.REPLIED)
                else MissionTone.ACCENT
            ),
            progress_text=progress,
        )

    def _working_on_text(self, snapshot: MissionSnapshot) -> str:
        """
        Say that the lead is working on the user's latest message, or return "" if it is not.

        That is so from the moment the user sends a message, such as a follow-up to a finished
        mission, until the lead replies to it, unless the lead's turn failed or the mission was
        stopped or interrupted, when the mission says so instead.
        """
        lead = next((agent for agent in snapshot.agents if agent.is_lead), None)
        if lead is None or lead.state == MissionAgentState.ERROR or snapshot.status in (
            MissionStatus.FAILED, MissionStatus.STOPPED, MissionStatus.INTERRUPTED
        ):
            return ""

        spoken = [entry for entry in snapshot.conversation if entry.speaker != MissionSpeaker.TOOL]
        if not spoken or spoken[-1].speaker != MissionSpeaker.USER or len(spoken) == 1:
            # The first message is the mission's objective, which the journey already shows being worked on.
            return ""

        return self._strings().mission_working_on_message.format(_first_line(spoken[-1].text))

    def _chat_view(self, entry: MissionExchange, lead_name: str) -> MissionChatView:
        """Turn an entry in the conversation with the lead into its display record."""
        strings = self._strings()
        kind, speaker = {
            MissionSpeaker.USER: ("user", strings.mission_chat_you),
            MissionSpeaker.LEAD: ("lead", lead_name),
            MissionSpeaker.TOOL: ("tool", ""),
        }[entry.speaker]
        time_text = _local_time(entry.at, with_seconds=False) if entry.at is not None else ""
        return MissionChatView(kind=kind, speaker=speaker, text=entry.text, time_text=time_text, model_text=entry.model)

    def _result_view(self, number: int, phase: MissionPhase) -> MissionResultView:
        """Turn a finished round kept in a mission's history into its display record."""
        strings = self._strings()
        done = sum(1 for task in phase.tasks if task.status == MissionTaskStatus.COMPLETED)
        try:
            time_text = datetime.fromisoformat(phase.finished_at).astimezone().strftime("%Y-%m-%d %H:%M")

        except ValueError:
            time_text = ""

        heading = "  ·  ".join(part for part in (
            strings.mission_result_number.format(number), time_text,
            strings.mission_phase_count.format(done, len(phase.tasks)),
        ) if part)
        return MissionResultView(
            key=f"{number}:{phase.finished_at}",
            heading=heading,
            request_text=strings.mission_result_asked.format(_first_line(phase.request)) if phase.request else "",
            report=phase.report,
            summary_text=self._round_summary(phase),
        )

    def _round_summary(self, phase: MissionPhase) -> str:
        """Say what an earlier round changed and the tokens it used, or return "" if it was not counted."""
        if not phase.tokens:
            return ""

        strings = self._strings()
        parts = [
            template.format(count) for template, count in (
                (strings.mission_files_created, phase.files_created),
                (strings.mission_files_changed, phase.files_changed),
                (strings.mission_files_deleted, phase.files_deleted),
            ) if count
        ]
        if phase.lines_added or phase.lines_removed:
            parts.append(strings.mission_files_lines.format(phase.lines_added, phase.lines_removed))

        parts.append(strings.mission_tokens.format(token_count(phase.tokens)))
        return "  ·  ".join(parts)

    def _step_views(
        self,
        tasks: list[MissionTask],
        names_by_title: dict[str, str],
        open_agents: dict[str, str],
        can_stop: bool,
        arrangeable: bool = False,
        skipped: list[str] | None = None
    ) -> list[MissionStepView]:
        """
        Turn a plan's tasks into step display records.

        arrangeable says the user can rearrange the plan, as they can while it waits for their approval
        or the mission is paused; even then only steps not yet started move or are skipped.  skipped
        names the steps they chose to leave out.
        """
        strings = self._strings()
        skipped = skipped or []
        steps: list[MissionStepView] = []
        for index, task in enumerate(tasks, start=1):
            state, step_tone = _TASK_STATES[task.status]
            is_skipped = task.task_id in skipped
            # The lead names a delegate by its session ID, a transcript path; tabs are titled by file name.
            agent_title = os.path.splitext(os.path.basename(task.agent.strip()))[0]
            steps.append(MissionStepView(
                task_id=task.task_id,
                number=str(index),
                title=task.title,
                detail=task.detail,
                state=state,
                status_text=strings.mission_step_skipped if is_skipped else self._task_text(task.status),
                tone=MissionTone.NEUTRAL if is_skipped else step_tone,
                progress=task.progress,
                evidence=task.evidence,
                agent_title=names_by_title.get(agent_title, agent_title),
                agent_context_id=open_agents.get(agent_title, ""),
                can_stop=(
                    can_stop and not arrangeable
                    and task.status not in (MissionTaskStatus.COMPLETED, MissionTaskStatus.STOPPED)
                ),
                arrangeable=arrangeable and (task.status == MissionTaskStatus.PENDING or is_skipped),
                skipped=is_skipped,
            ))

        return steps

    def _phase_view(
        self,
        phase: MissionPhase,
        names_by_title: dict[str, str],
        open_agents: dict[str, str]
    ) -> MissionPhaseView:
        """Turn a finished plan from a mission's history into its display record."""
        done = sum(1 for task in phase.tasks if task.status == MissionTaskStatus.COMPLETED)
        try:
            time_text = datetime.fromisoformat(phase.finished_at).astimezone().strftime("%Y-%m-%d %H:%M")

        except ValueError:
            time_text = ""

        return MissionPhaseView(
            title=phase.title,
            summary=phase.summary,
            time_text=time_text,
            count_text=self._strings().mission_phase_count.format(done, len(phase.tasks)),
            steps=self._step_views(phase.tasks, names_by_title, open_agents, can_stop=False),
        )

    def _refresh(self) -> None:
        """Redraw everything from the service's current state."""
        service = self._service
        if service is None:
            self._set_lead_conversation_path("")
            self._update_title(self._strings().mission_new)
            self._widget.set_has_missions(False)
            self._widget.set_mission(None)
            self._widget.set_decisions([])
            self._widget.set_waiting_elsewhere("", "")
            return

        missions = service.missions()
        known = {mission.mission_id for mission in missions}
        if self._selected_mission_id not in known:
            self._selected_mission_id = None

        self._set_lead_conversation_path(
            service.lead_conversation_path(self._selected_mission_id) if self._selected_mission_id else ""
        )
        shown = next((m for m in missions if m.mission_id == self._selected_mission_id), None)
        self._update_title(shown.title if shown is not None else self._strings().mission_new)

        decisions = service.decisions()
        waiting: dict[str, int] = {}
        for decision in decisions:
            if decision.mission_id is not None:
                waiting[decision.mission_id] = waiting.get(decision.mission_id, 0) + 1

        self._widget.set_has_missions(bool(missions))
        self._widget.set_auto_resume(service.resume_automatically())
        self._widget.set_templates(service.templates())
        self._widget.set_reduce_motion(service.reduce_motion())

        snapshot = service.snapshot(self._selected_mission_id) if self._selected_mission_id else None
        # Only the selected mission's activity and requests are shown, so only its agents need names;
        # describing every mission on each refresh would read every lead's whole conversation.
        self._agent_display_names = {}
        if snapshot is not None:
            names = agent_names(snapshot.mission.mission_id, snapshot.agents)
            for agent in snapshot.agents:
                self._agent_display_names[agent.title] = names[agent.context_id]

        working = snapshot is not None and snapshot.working_since is not None
        if working and not self._clock_timer.isActive():
            self._clock_timer.start()

        elif not working:
            self._clock_timer.stop()

        view = self._mission_view(snapshot) if snapshot is not None else None
        if snapshot is not None and view is not None:
            view = self._with_celebration(service, snapshot, view)
            changes = service.file_changes(snapshot.mission.mission_id)
            view = dataclasses.replace(
                view,
                files=[self._file_view(change) for change in changes],
                files_summary=self._files_summary(changes),
                checks=self._check_views(snapshot.mission),
                checks_summary=self._checks_summary(snapshot.mission),
                report_files=(
                    report_files(view.report_message, self._mindspace_manager.mindspace())
                    if view.report_message else []
                ),
            )

        self._widget.set_mission(view)
        # Each mission's inbox holds its own requests, and those from conversations outside any
        # mission; requests from other missions are pointed out instead.
        self._widget.set_decisions([
            self._decision_view(d) for d in decisions if d.mission_id in (self._selected_mission_id, None)
        ])
        elsewhere = [m for m in missions if m.mission_id in waiting and m.mission_id != self._selected_mission_id]
        if elsewhere:
            text = (
                self._strings().mission_waiting_elsewhere.format(elsewhere[0].title) if len(elsewhere) == 1
                else self._strings().mission_waiting_elsewhere_many.format(len(elsewhere))
            )
            self._widget.set_waiting_elsewhere(elsewhere[0].mission_id, text)

        else:
            self._widget.set_waiting_elsewhere("", "")

    def _run(self, coroutine: Coroutine[Any, Any, None]) -> None:
        """Run a coroutine on the event loop, keeping a reference until it finishes."""
        task = asyncio.get_event_loop().create_task(coroutine)
        self._tasks.add(task)
        task.add_done_callback(self._tasks.discard)

    def _show_error(self, message: str) -> None:
        """Tell the user an action failed."""
        try:
            MessageBox.show_message(self, MessageBoxType.CRITICAL, self._strings().mission_control, message)

        except RuntimeError:
            self._logger.warning("Mission Control error after its tab closed: %s", message)

    def _on_conversation_requested(self, context_id: str) -> None:
        """Show a conversation taking part in a mission beside Mission Control, which stays in view."""
        if self._service is not None:
            self._service.show_beside(context_id, self._tab_id)

    def _on_wait_finish_requested(self, context_id: str) -> None:
        """Cut short a wait an agent is in, so it carries on now."""
        service = self._service
        if service is None:
            return

        async def finish() -> None:
            await service.finish_wait(context_id)

        self._run(finish())

    def show_new_mission(self) -> None:
        """
        Show the new-mission welcome, ready for a request to be typed.

        This is what opening the new-mission screen does, from + or the menu, so the logo plays its
        arrival each time; switching back to a tab that already shows it does not come here.
        """
        self._selected_mission_id = None
        self._refresh()
        self._widget.play_intro()
        self._widget.focus_composer()

    def mission_id(self) -> str:
        """Return the mission this tab shows, or "" while it is the new-mission screen."""
        return self._selected_mission_id or ""

    def _on_submit_requested(self, text: str) -> None:
        """Start a mission, or guide the selected one."""
        if self._service is None:
            return

        attachments = self._widget.take_attachments()
        if self._selected_mission_id is None:
            self._run(self._create_mission(self._service, text, attachments))
            return

        self._run(self._send_guidance(self._service, self._selected_mission_id, text, attachments))

    def _on_next_step_selected(self, text: str) -> None:
        """Ask the selected mission's lead for the next step the user chose from its suggestions."""
        if self._service is None or self._selected_mission_id is None:
            return

        self._run(self._send_guidance(self._service, self._selected_mission_id, text, []))

    def _on_checks_rerun_requested(self) -> None:
        """Ask the selected mission's lead to run its done checks again."""
        if self._service is None or self._selected_mission_id is None:
            return

        self._run(self._run_checks_again(self._service, self._selected_mission_id))

    async def _run_checks_again(self, service: MissionService, mission_id: str) -> None:
        """Ask a mission's lead to run its done checks again, saying so if it cannot be reached."""
        try:
            await service.run_checks_again(mission_id, requester_id=self._tab_id)

        except MissionError as e:
            self._show_error(str(e))

    def _on_attach_requested(self) -> None:
        """Attach a file the user chooses to the next message, as a conversation tab does."""
        path = choose_attachment(self)
        if not path:
            return

        content = read_attachment(self, path)
        if content is not None:
            self._widget.add_attachment(os.path.basename(path), content)

    def _on_settings_requested(self) -> None:
        """
        Show the AI settings the composer's message will go with, as a conversation tab does.

        With a mission selected these are its lead's settings; otherwise they are the settings the
        next mission's lead starts with.
        """
        service = self._service
        if service is None:
            return

        if self._settings_dialog is not None and self._settings_dialog.isVisible():
            self._settings_dialog.raise_()
            self._settings_dialog.activateWindow()
            return

        mission_id = self._selected_mission_id
        settings = (
            service.lead_settings(mission_id) if mission_id is not None
            else self._new_mission_settings or service.default_settings()
        )
        if settings is None:
            return

        dialog = ConversationSettingsDialog(self)
        self._settings_dialog = dialog
        dialog.set_settings(settings)

        def _on_accepted() -> None:
            if mission_id is None:
                self._new_mission_settings = dialog.get_settings()
                return

            service.update_lead_settings(mission_id, dialog.get_settings())

        def _on_finished(_result: int) -> None:
            self._settings_dialog = None

        dialog.accepted.connect(_on_accepted)
        dialog.apply_to_all_requested.connect(self._on_apply_settings_to_all)
        dialog.finished.connect(_on_finished)
        dialog.show()
        dialog.raise_()
        dialog.activateWindow()

    def _on_apply_settings_to_all(self, new_settings: AIConversationSettings) -> None:
        """Apply settings to every conversation and make them the mindspace default, as a conversation tab does."""
        if self._mindspace_manager.has_mindspace():
            self._mindspace_manager.mindspace().apply_ai_settings_to_all(new_settings)

    async def _create_mission(
        self,
        service: MissionService,
        objective: str,
        attachments: list[tuple[str, str]]
    ) -> None:
        """Start a mission and show it."""
        try:
            mission = await service.create_mission(
                objective, self._new_mission_auto_approve, attachments, self._new_mission_settings,
                review_plan=self._new_mission_review_plan, done_checks=self._widget.done_checks(),
                token_budget=self._widget.token_budget()
            )

        except MissionError as e:
            self._restore_message(objective, attachments)
            self._show_error(self._strings().mission_error_start.format(str(e)))
            return

        self._selected_mission_id = mission.mission_id
        self._widget.clear_done_checks()
        # Each new mission starts from the level the user chose for every mission, Off unless they chose
        # one, as auto-approval is opt-in.
        self._start_new_missions_at_default()
        self._new_mission_settings = None
        self._on_service_changed()

    async def _send_guidance(
        self,
        service: MissionService,
        mission_id: str,
        text: str,
        attachments: list[tuple[str, str]]
    ) -> None:
        """Send the user's message to a mission's lead."""
        try:
            await service.send_guidance(mission_id, text, requester_id=self._tab_id, attachments=attachments)

        except MissionError as e:
            self._restore_message(text, attachments)
            self._show_error(self._strings().mission_error_send.format(str(e)))

    def _restore_message(self, text: str, attachments: list[tuple[str, str]]) -> None:
        """Put a message that could not be sent back in the composer, unless the tab has closed meanwhile."""
        try:
            self._widget.restore_message(text, attachments)

        except RuntimeError:
            self._logger.warning("Mission Control closed before an unsent message could be restored")

    def _answer(self, decide: Callable[[MissionService], Coroutine[Any, Any, bool]]) -> None:
        """Answer a decision and say so if it had already been answered."""
        service = self._service
        if service is None:
            return

        async def answer() -> None:
            if not await decide(service):
                try:
                    self.status_message.emit(StatusMessage(self._strings().mission_decision_stale, 4000))

                except RuntimeError:
                    pass

        self._run(answer())

    def _on_switch_to_classic_requested(self) -> None:
        """Show the selected mission's conversation as a tab, moving the mission to classic mode."""
        if self._service is not None and self._selected_mission_id is not None:
            self._service.open_lead(self._selected_mission_id, requester_id=self._tab_id)

    def _on_switch_to_autonomous_requested(self) -> None:
        """Hand the selected mission back to Mission Control."""
        if self._service is None or self._selected_mission_id is None:
            return

        try:
            self._service.switch_to_autonomous(self._selected_mission_id)

        except MissionError as e:
            self._show_error(self._strings().mission_error_switch.format(str(e)))

    def _on_auto_approve_selected(self, value: str) -> None:
        """Change the selected mission's auto-approve level, confirming before approving everything."""
        level = next((lvl for lvl in AutoApproveLevel if lvl.value == value), None)
        if self._service is None or self._selected_mission_id is None or level is None:
            self._refresh()
            return

        if not self._confirm_auto_approve(level):
            self._refresh()
            return

        try:
            self._service.set_auto_approve(self._selected_mission_id, level)

        except MissionError as e:
            self._show_error(str(e))

        self._refresh()

    def _on_new_mission_review_plan_toggled(self, review: bool) -> None:
        """Remember whether the next mission's plan is to be approved before its work starts."""
        self._new_mission_review_plan = review

    def _on_plan_rearranged(self, order: list[str], skipped: list[str]) -> None:
        """Keep the new order of the selected mission's plan, and the steps the user chose to skip."""
        if self._service is None or self._selected_mission_id is None:
            return

        try:
            self._service.edit_plan(self._selected_mission_id, order, skipped)

        except MissionError as e:
            self._show_error(str(e))

    def _on_start_work_requested(self) -> None:
        """Approve the selected mission's plan, so that its lead carries it out."""
        service = self._service
        mission_id = self._selected_mission_id
        if service is None or mission_id is None:
            return

        async def start() -> None:
            try:
                await service.approve_plan(mission_id)

            except MissionError as e:
                self._show_error(str(e))

        self._run(start())

    def _on_new_mission_auto_approve_selected(self, value: str) -> None:
        """Choose the auto-approve level the next mission starts with, confirming before approving everything."""
        level = next((lvl for lvl in AutoApproveLevel if lvl.value == value), None)
        if level is not None and self._confirm_auto_approve(level):
            self._new_mission_auto_approve = level

        service = self._service
        remembered = service is not None and service.default_auto_approve() == self._new_mission_auto_approve
        self._widget.set_new_mission_auto_approve(
            self._new_mission_auto_approve.value, remembered and self._new_mission_auto_approve != AutoApproveLevel.OFF
        )

    def _start_new_missions_at_default(self) -> None:
        """Set the next mission's auto-approve level to the one the user chose for every mission."""
        default = self._service.default_auto_approve() if self._service is not None else AutoApproveLevel.OFF
        self._new_mission_auto_approve = default
        self._widget.set_new_mission_auto_approve(default.value, default != AutoApproveLevel.OFF)

    def _on_new_mission_level_remembered(self, remember: bool) -> None:
        """Start every new mission at the chosen level, or go back to starting them at Off."""
        if self._service is None:
            return

        level = self._new_mission_auto_approve if remember else AutoApproveLevel.OFF
        try:
            self._service.set_default_auto_approve(level)

        except MissionError as e:
            self._show_error(str(e))

        self._widget.set_new_mission_auto_approve(
            self._new_mission_auto_approve.value,
            self._service.default_auto_approve() == self._new_mission_auto_approve and remember
        )

    def _confirm_auto_approve(self, level: AutoApproveLevel) -> bool:
        """Return whether the user wants this level, asking first if it approves everything."""
        if level != AutoApproveLevel.ALL:
            return True

        strings = self._strings()
        answer = MessageBox.show_message(
            self,
            MessageBoxType.WARNING,
            strings.mission_auto_approve_all_title,
            strings.mission_auto_approve_all_confirm,
            [MessageBoxButton.YES, MessageBoxButton.NO],
            destructive=True
        )
        return answer == MessageBoxButton.YES

    def _on_task_stop_requested(self, task_id: str) -> None:
        """Stop one task of the selected mission."""
        if self._service is None or self._selected_mission_id is None:
            return

        try:
            self._service.stop_task(self._selected_mission_id, task_id)

        except MissionError as e:
            self._show_error(self._strings().mission_error_stop_task.format(str(e)))

    def show_mission(self, mission_id: str) -> None:
        """
        Show a particular mission.

        Args:
            mission_id: Mission to show
        """
        self._selected_mission_id = mission_id
        self._refresh()

    def _on_resume_requested(self) -> None:
        """Carry on with the selected mission after Humbug was closed during it."""
        if self._service is not None and self._selected_mission_id is not None:
            self._run(self._resume_mission(self._service, self._selected_mission_id))

    async def _resume_mission(self, service: MissionService, mission_id: str) -> None:
        """Resume a mission, telling the user if that fails."""
        try:
            await service.resume_mission(mission_id, requester_id=self._tab_id)

        except MissionError as e:
            self._show_error(self._strings().mission_error_resume.format(str(e)))

    def _on_retry_requested(self) -> None:
        """Send the selected failed mission's last request to its lead again."""
        if self._service is not None and self._selected_mission_id is not None:
            self._run(self._retry_mission(self._service, self._selected_mission_id))

    async def _retry_mission(self, service: MissionService, mission_id: str) -> None:
        """Retry a failed mission, telling the user if that fails."""
        try:
            await service.retry_mission(mission_id)

        except MissionError as e:
            self._show_error(self._strings().mission_error_retry.format(str(e)))

    def _on_auto_resume_toggled(self, enabled: bool) -> None:
        """Save whether interrupted missions are resumed automatically."""
        if self._service is None:
            return

        try:
            self._service.set_resume_automatically(enabled)

        except MissionError as e:
            self._show_error(str(e))
            self._widget.set_auto_resume(self._service.resume_automatically())

    def _on_reduce_motion_toggled(self, reduced: bool) -> None:
        """Save whether Mission Control draws everything still."""
        if self._service is None:
            return

        try:
            self._service.set_reduce_motion(reduced)

        except MissionError as e:
            self._show_error(str(e))
            self._widget.set_reduce_motion(self._service.reduce_motion())

    def _on_stop_requested(self) -> None:
        """Stop the selected mission."""
        if self._service is not None and self._selected_mission_id is not None:
            self._service.stop_mission(self._selected_mission_id)

    def _on_pause_requested(self) -> None:
        """Pause the selected mission."""
        if self._service is not None and self._selected_mission_id is not None:
            try:
                self._service.pause_mission(self._selected_mission_id)

            except MissionError as e:
                self._show_error(str(e))

    def _on_carry_on_requested(self) -> None:
        """Let the selected mission, which looked stuck, carry on."""
        if self._service is not None and self._selected_mission_id is not None:
            try:
                self._service.carry_on(self._selected_mission_id)

            except MissionError as e:
                self._show_error(str(e))

    def _on_unpause_requested(self) -> None:
        """Let the selected paused mission carry on."""
        if self._service is not None and self._selected_mission_id is not None:
            try:
                self._service.unpause_mission(self._selected_mission_id)

            except MissionError as e:
                self._show_error(str(e))

    def _on_token_limit_removed(self) -> None:
        """Take away the selected mission's token limit, letting it carry on."""
        if self._service is not None and self._selected_mission_id is not None:
            try:
                self._service.remove_token_budget(self._selected_mission_id)

            except MissionError as e:
                self._show_error(str(e))

    def _on_token_limit_extended(self, extra: int) -> None:
        """Let the selected mission use more tokens, letting it carry on."""
        if self._service is not None and self._selected_mission_id is not None:
            try:
                self._service.extend_token_budget(self._selected_mission_id, extra)

            except MissionError as e:
                self._show_error(str(e))

    def _on_remove_requested(self) -> None:
        """Delete the selected mission after confirmation."""
        if self._service is not None and self._selected_mission_id is not None:
            delete_mission(self, self._service, self._selected_mission_id)

    def _on_guide_dismissed(self, dismissed: bool) -> None:
        """Put the guide to how Mission Control works away for good, or bring it back."""
        try:
            UserManager().update_settings_fields(mission_guide_dismissed=dismissed)

        except UserError as e:
            self._show_error(str(e))

        self._widget.set_guide_visible(not dismissed)

    def _on_rerun_requested(self, mission_id: str) -> None:
        """Start a new mission from an earlier one, and open it in a tab of its own."""
        service = self._service
        if service is None:
            return

        async def rerun() -> None:
            new_mission_id = await run_mission_again(self, service, mission_id or self._selected_mission_id or "")
            if new_mission_id:
                self.mission_open_requested.emit(new_mission_id)

        self._run(rerun())

    def _save_template(self, request: str) -> None:
        """Ask for a name for what the user typed, and keep it as a template."""
        if self._service is None or not request:
            return

        strings = self._strings()
        first_line = request.splitlines()[0][:60]
        name, accepted = QInputDialog.getText(
            self, strings.mission_template_name_title, strings.mission_template_name_prompt, text=first_line
        )
        if not accepted or not name.strip():
            return

        try:
            self._service.save_template(name, request)

        except MissionError as e:
            self._show_error(str(e))

    def _delete_template(self, name: str) -> None:
        """Delete a saved template."""
        if self._service is None:
            return

        try:
            self._service.delete_template(name)

        except MissionError as e:
            self._show_error(str(e))

    def tool_name(self) -> str:
        return "mission"

    def lead_conversation_path(self) -> str:
        """Return the absolute path of the selected mission's lead conversation, or "" if none is selected."""
        return self._lead_conversation_path

    def _set_lead_conversation_path(self, path: str) -> None:
        """Note which lead conversation the selected mission has, and say so when it changes."""
        if path == self._lead_conversation_path:
            return

        self._lead_conversation_path = path
        self.lead_conversation_changed.emit(path)

    def tab_title_from_path(self) -> str:
        return self._title or self._strings().mission_new

    def _update_title(self, title: str) -> None:
        """Name the tab after the mission it shows, or as a new mission."""
        if title != self._title:
            self._title = title
            self.tab_label_changed.emit(self._tab_id, title)

    def on_path_renamed(self, new_path: str) -> None:
        pass

    def set_active(self, widget: QWidget, active: bool) -> None:
        if active:
            self.activated.emit()

    def activate(self) -> None:
        self._refresh()

    def apply_mindspace_settings(self, settings: MindspaceSettings) -> None:
        """Redraw with the Mission Control settings, which can also be changed in the settings dialog."""
        self._on_service_changed()

    def set_path(self, path: str) -> None:
        pass

    def can_close_tab(self) -> bool:
        return True

    def close_tab(self) -> None:
        """Stop listening.  The service keeps following missions until the mindspace closes."""
        self._refresh_timer.stop()
        self._attach_timer.stop()
        if self._service is not None:
            self._service.remove_listener(self._on_service_changed)

    def can_save(self) -> bool:
        return False

    def save(self) -> bool:
        return True

    def can_save_as(self) -> bool:
        return False

    def save_as(self) -> bool:
        return True

    def can_undo(self) -> bool:
        return False

    def undo(self) -> None:
        pass

    def can_redo(self) -> bool:
        return False

    def redo(self) -> None:
        pass

    def can_cut(self) -> bool:
        return False

    def cut(self) -> None:
        pass

    def can_copy(self) -> bool:
        return False

    def copy(self) -> None:
        pass

    def can_paste(self) -> bool:
        return False

    def paste(self) -> None:
        pass

    def can_submit(self) -> bool:
        return self._widget.has_composer_text()

    def submit(self) -> None:
        self._widget.submit_composer()

    def show_find(self) -> None:
        pass

    def update_status(self) -> None:
        self.status_message.emit(StatusMessage(self._strings().mission_control))

    def apply_style(self) -> None:
        """Apply the current theme and zoom."""
        self._widget.apply_style()
        self._refresh()

        # The minimum width follows the zoom.
        self.preferred_width_changed.emit()

    def minimum_width(self) -> int | None:
        """Return the width at which the dashboard keeps its full layout, so other columns give way first."""
        return self._widget.full_layout_width()

    def capture_view_state(self) -> dict:
        """Capture which mission is shown, for session persistence."""
        return {"mission_id": self._selected_mission_id or ""}

    def restore_view_state(self, state: dict) -> None:
        """Show the mission that was shown when the session was saved."""
        mission_id = state.get("mission_id")
        if isinstance(mission_id, str) and mission_id:
            self._selected_mission_id = mission_id
            self._refresh()

    def capture_migration_state(self) -> dict:
        """Capture the state needed to rebuild this tab in another column."""
        state = self.capture_view_state()
        state["tab_id"] = self._tab_id
        return state

    @classmethod
    def rebuild_from_migration_state(cls, state: dict, parent: QWidget) -> "MissionTab":
        """Create a replacement tab carrying state from a column move."""
        return cls(state["tab_id"], parent, selected_mission_id=state.get("mission_id", ""))
