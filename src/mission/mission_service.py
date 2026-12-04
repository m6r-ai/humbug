"""Mission Control service: missions, their conversations, and pending decisions."""

import asyncio
from collections import deque
from collections.abc import Callable
from dataclasses import replace
from datetime import datetime, timedelta, timezone
import difflib
import logging
import os
from typing import Any
import uuid

from ai import (
    AIConversation, AIConversationEvent, AIConversationSettings, AIMessage, AIMessageSource
)
from ai_tool import AIToolApprovalKind, AIToolCall
from ai_transcript_conversation import AITranscriptConversation
from context.context_info import ContextInfo
from context.context_registry import ContextEvent
from conversation_context.conversation_context import ConversationContext
from mindspace.journal_entry import JournalEntry
from mindspace.mindspace import Mindspace
from mindspace.mindspace_error import MindspaceError
from mindspace.mindspace_conversation_log import tool_call_label
from mindspace.mindspace_log_level import MindspaceLogLevel
from mindspace.mindspace_settings import MindspaceSettings
from mission.mission import AutoApproveLevel, Mission, MissionMode, MissionPhase, MissionTaskStatus
from mission.mission_audit import MissionConversationAuditor
from mission.mission_tool_label import tool_call_target
from mission.mission_error import MissionError
from mission.mission_plan_parser import parse_mission_plan, strip_mission_plan
from mission.mission_prompt import build_lead_prompt, build_round_note
from mission.mission_approvals import MissionApprovals, MissionApprovalsHost
from mission.mission_reviewer import MissionApprovalReviewer
from mission.mission_snapshot import (
    MissionActivity, MissionActivityKind, MissionAgent, MissionAgentState, MissionDecision, MissionExchange,
    MissionFileChange, MissionFileChangeKind, MissionFileChangeState, MissionFileDiff, MissionFileDiffLine,
    MissionFileDiffLineKind, MissionRecovery, MissionSnapshot, MissionSpeaker, MissionStatus, MissionStuck,
    MissionStuckReason
)
from mission.mission_store import MissionStore
from mission.mission_watchdog import RepeatedActionCounter, is_transient_error


MISSIONS_DIR = "missions"

# Shown as the sender of the opening message in the lead conversation.
MISSION_REQUESTER = "Mission Control"


# A short pause before asking the lead to carry on lets its reply settle and gives the
# user a moment to step in.
AUTO_CONTINUE_DELAY_SECONDS = 1.5

# How many times the lead is asked to carry on without completing a step before
# Mission Control stops asking and leaves the mission waiting for the user.
MAX_CONTINUES_WITHOUT_PROGRESS = 3

# How many times the lead may report the goal met while a done check fails before Mission Control
# stops sending it back to work and waits for the user.
MAX_CHECK_ROUNDS = 3

# When a lead's turn fails for a reason that may pass, such as a lost connection, it is tried again
# after each of these waits in turn, each longer than the last, before the mission is left failed.
AUTO_RETRY_DELAYS_SECONDS = (15, 30, 60, 120, 300, 600)

# How many times in a row a conversation may make the same tool call and get the same result before
# Mission Control decides it is going round in circles.
MAX_REPEATED_ACTIONS = 4

# Files larger than this are not compared line by line when counting what a mission changed.
_MAX_COUNTED_BYTES = 1024 * 1024

# How many unchanged lines are shown either side of a change in a file's diff, and the most lines a diff shows.
_DIFF_CONTEXT_LINES = 3

# A mission in any other state is unfinished, and keeps the files it changed locked to it.
_FINISHED_STATUSES = (MissionStatus.COMPLETED, MissionStatus.REPLIED, MissionStatus.STOPPED, MissionStatus.FAILED)

# Arguments naming a file a change the journal records would write.
_CHANGE_PATH_ARGUMENTS = ("path", "file_path", "output_path", "destination")
_MAX_DIFF_LINES = 400

# Runs of unchanged lines between changes no longer than this are shown rather than folded away.
_MAX_UNFOLDED_GAP = 3

_NEXT_STEPS_REMINDER = (
    "When you report \"goal_met\": true, add to the plan block a `next_steps` list of two to four short requests, "
    "in the user's words, for what they could sensibly ask for next."
)

_CONTINUE_MESSAGE = (
    "Continue the mission: work on the next unfinished task. Make reasonable assumptions for details "
    "you can decide yourself, note them in the task's progress, and report the updated plan. Only stop "
    "and mark a task blocked if you truly need a decision or information that only the user can give. "
    + _NEXT_STEPS_REMINDER
)

_CONTINUE_TO_GOAL_MESSAGE = (
    "Every task in your plan is done, but you have not reported the user's goal as met. If the whole request "
    "is now achieved, check it and report the plan once more with \"goal_met\": true and a short summary. "
    "Otherwise plan the next part of the work as a new mission-plan block and carry on with it. "
    + _NEXT_STEPS_REMINDER
)

_CHECKS_FAILED_MESSAGE = (
    "You reported the goal met, but these done checks have not passed:\n\n{0}\n\nFix what makes them fail, "
    "then run every done check again and report the plan with the `checks` list. Keep `\"goal_met\"` false until "
    "every check passes."
)

_CHECKS_GUIDANCE_NOTE = (
    "(Mission Control: the user's done checks have not all passed yet. Use the message above to get them passing, "
    "then run every check again and report the plan with the `checks` list.)"
)

_RUN_CHECKS_MESSAGE = (
    "The user asks you to run every done check again now, because something may have changed since you last ran "
    "them. Run each one as before, then report the plan once more with the `checks` list. If any check fails, fix "
    "the work and run all the checks again, and keep `\"goal_met\"` false until every check passes."
)

_PLAN_APPROVED_MESSAGE = (
    "The user has approved your plan. Carry it out now, starting with the first unfinished task, and report the "
    "updated plan as you go."
)

_PAUSE_RESUMED_MESSAGE = (
    "The user paused this mission, which stopped what you and any helpers were doing part way, and has now "
    "continued it. Check what was actually finished: an action may not have completed, and a delegated task may not "
    "have reported back. Then carry on with the next unfinished task and report the updated plan."
)

_PLAN_CHANGED_MESSAGE = (
    "While the mission was paused, the user changed your plan. Carry on with the unfinished tasks in this order, "
    "keeping their ids, and do not do the ones marked skipped:\n\n{0}\n\nReport the plan in this order as you go. "
    "Leave the skipped tasks in it as they are: Mission Control shows them as skipped."
)

_PLAN_CHANGED_NOTE = (
    "(Mission Control: the user also changed your plan. Carry on with the unfinished tasks in this order, keeping "
    "their ids, and do not do the ones marked skipped:\n\n{0})"
)

_EDITED_PLAN_APPROVED_MESSAGE = (
    "The user changed your plan before approving it. Carry out the tasks in this order, keeping their ids, and do "
    "not do the ones marked skipped:\n\n{0}\n\nReport the plan in this order as you go. Leave the skipped tasks "
    "in it as they are: Mission Control shows them as skipped. If skipping a task means another has to change, say "
    "so in that task's progress."
)

_RESUME_WITHOUT_PLAN_MESSAGE = (
    "Humbug was closed while you were working on the user's latest request, before you had reported a plan for it. "
    "Review the conversation so far to see what you had done, then carry on with that request. If it is a big "
    "task, report a mission-plan block first and work through it; if it only needs an answer, give the answer."
)

_HELPERS_CUT_OFF_NOTE = (
    "\n\nThese delegated conversations were still working when Humbug closed and did not report back: {0}. "
    "Use the delegate tool's message operation to ask each where it got to, which resumes it, or check its work "
    "yourself."
)

_RESUME_MESSAGE = (
    "Humbug was closed while this mission was in progress, so the work stopped part way. Review the "
    "conversation so far and check what was actually completed: an action may not have finished, and a "
    "delegated task may not have reported back. Then continue with the next unfinished task and report "
    "the updated plan."
)

# Lead conversations of autonomous missions have no tab, so they are tracked under a key of their own.
_HEADLESS_PREFIX = "mission-lead:"

# Notes Mission Control adds to the user's messages start like this, so they can be left out when shown.
_NOTE_START = "\n\n(Mission Control:"

_FOLLOW_UP_NOTE = (
    "(Mission Control: the previous plan is finished. If the message above asks for more work, report a new "
    "mission-plan block for it and the finished plan will move to this mission's history. If it is a question or "
    "a remark, just answer it, without a plan block. " + _NEXT_STEPS_REMINDER + ")"
)

# The statuses in which a mission is at work, and so is said to have been working for a time.
_WORKING_STATUSES = (MissionStatus.PLANNING, MissionStatus.RUNNING, MissionStatus.NEEDS_YOU, MissionStatus.RECOVERING)

# How many of a mission's latest counted replies are remembered, to keep any from being counted twice.
_COUNTED_MESSAGES = 500

_MAX_ACTIVITY = 300
_SNAPSHOT_ACTIVITY = 40
# A title taken from the objective's first line is kept short; one the lead or the user chose may be longer.
_MAX_TITLE_LENGTH = 72
_MAX_CHOSEN_TITLE_LENGTH = 144


_MAX_TARGET_LENGTH = 80


_MAX_EXCERPT_LENGTH = 280
_MAX_MORE_LENGTH = 4000
_SEEN_MESSAGE_COUNT = 10


def _excerpt(text: str) -> str:
    """Return text on one line, shortened to fit an activity entry."""
    flat = " ".join(text.split())
    return flat if len(flat) <= _MAX_EXCERPT_LENGTH else f"{flat[:_MAX_EXCERPT_LENGTH - 1]}…"


def _more(text: str) -> str:
    """Return text for an opened activity entry, shortened only when very long."""
    text = text.strip()
    return text if len(text) <= _MAX_MORE_LENGTH else f"{text[:_MAX_MORE_LENGTH - 1]}…"


def _short_target(tool_call: AIToolCall) -> str:
    """Return what a tool call works on, such as a file, a URL or a command, on one short line."""
    flat = " ".join(tool_call_target(tool_call).split())
    return flat if len(flat) <= _MAX_TARGET_LENGTH else f"{flat[:_MAX_TARGET_LENGTH - 1]}…"


def _fit_title(title: str, limit: int) -> str:
    """Return a title shortened to a limit, ending with an ellipsis when it was cut."""
    if len(title) <= limit:
        return title

    return title[:limit - 1].rstrip() + "…"


def _initial_title(objective: str) -> str:
    """Return a provisional mission title taken from the objective's first line."""
    first_line = objective.strip().splitlines()[0].strip() if objective.strip() else ""
    return _fit_title(first_line, _MAX_TITLE_LENGTH)


class _TrackedConversation:
    """
    Observes one open conversation on behalf of the service.

    Holds the conversation's current activity and forwards the events the
    service cares about.  Callbacks only update state and return, so they
    never hold up the conversation that raised them.
    """

    def __init__(
        self,
        service: "MissionService",
        context_id: str,
        transcript: AITranscriptConversation
    ) -> None:
        self.context_id = context_id
        self.transcript = transcript
        self.conversation: AIConversation = transcript.inner_conversation()
        self.state = MissionAgentState.IDLE
        self.tool_name = ""
        self.tool_target = ""
        self.wait_seconds = 0.0
        self.wait_started_at: datetime | None = None
        # What the conversation did last, kept between steps so its progress can be told,
        # counted from its history so a conversation followed again carries on from where it was.
        self.actions = 0
        self.last_tool_name = ""
        self.last_tool_target = ""
        self.repeats = RepeatedActionCounter()
        for message in transcript.get_conversation_history().get_messages():
            if message.source == AIMessageSource.TOOL_CALL and message.tool_calls:
                self._note_tool_call(message.tool_calls[0])

        self._service = service
        self._callbacks: list[tuple[AIConversationEvent, Callable]] = [
            (AIConversationEvent.AI_CONNECTED, self._on_ai_connected),
            (AIConversationEvent.COMPLETED, self._on_completed),
            (AIConversationEvent.ERROR, self._on_error),
            (AIConversationEvent.MESSAGE_ADDED, self._on_message_added),
            (AIConversationEvent.MESSAGE_COMPLETED, self._on_message_completed),
            (AIConversationEvent.MESSAGE_ADDED_AND_COMPLETED, self._on_message_completed),
            (AIConversationEvent.TOOL_APPROVAL_REQUIRED, self._on_approval_required),
            (AIConversationEvent.TOOL_APPROVAL_AUTO_APPROVED, self._on_auto_approved),
            (AIConversationEvent.TOOL_INTERRUPTIBLE_WAIT_STARTED, self._on_wait_started),
            (AIConversationEvent.TOOL_INTERRUPTIBLE_WAIT_ENDED, self._on_wait_ended),
        ]
        for event, callback in self._callbacks:
            self.conversation.register_callback(event, callback)

        if self.conversation.is_streaming():
            self.state = MissionAgentState.THINKING

    def detach(self) -> None:
        """Stop observing the conversation."""
        for event, callback in self._callbacks:
            self.conversation.unregister_callback(event, callback)

    def current_state(self) -> MissionAgentState:
        """
        Return what the conversation is doing now.

        Once an approval is answered the tool runs, which can take a long time (a
        delegation lasts until the helper reports back), so the conversation is
        working rather than still waiting for the user.
        """
        if self.state == MissionAgentState.WAITING_FOR_APPROVAL and self.conversation.pending_tool_authorization() is None:
            return MissionAgentState.WORKING

        return self.state

    async def _on_ai_connected(self, *_args: Any) -> None:
        """Note that the conversation started a turn."""
        self.state = MissionAgentState.THINKING
        self.tool_name = ""
        self.tool_target = ""
        self._service.handle_turn_started(self)

    async def _on_completed(self, *_args: Any) -> None:
        """Note that the conversation finished its turn."""
        self.state = MissionAgentState.IDLE
        self.tool_name = ""
        self.tool_target = ""
        self._service.handle_turn_finished(self, failed=False)

    async def _on_error(self, retries_exhausted: bool, *_args: Any) -> None:
        """Note that the conversation's turn failed for good."""
        if not retries_exhausted:
            return

        self.state = MissionAgentState.ERROR
        self.tool_name = ""
        self.tool_target = ""
        self._service.handle_turn_finished(self, failed=True)

    async def _on_message_added(self, message: AIMessage) -> None:
        """Note which tool the conversation is using."""
        if message.source != AIMessageSource.TOOL_CALL or not message.tool_calls:
            return

        self.state = MissionAgentState.WORKING
        self.tool_name = tool_call_label(message.tool_calls[0])
        self.tool_target = _short_target(message.tool_calls[0])
        self._note_tool_call(message.tool_calls[0])
        self.repeats.note_calls(message.tool_calls)
        self._service.handle_tool_used(self, self.tool_name)

    def _note_tool_call(self, tool_call: AIToolCall) -> None:
        """Count a tool call and remember it as the latest thing the conversation did."""
        self.actions += 1
        self.last_tool_name = tool_call_label(tool_call)
        self.last_tool_target = _short_target(tool_call)

    def model_name(self) -> str:
        """Return the display name of the AI model the conversation uses."""
        settings = self.conversation.conversation_settings()
        if not settings.model:
            return ""

        return AIConversationSettings.get_display_name(settings.model, settings.provider)

    async def _on_wait_started(self, _message: AIMessage | None, duration: float, *_args: Any) -> None:
        """Note that a tool, such as the clock, started a wait the user can cut short."""
        self.wait_seconds = float(duration)
        self.wait_started_at = datetime.now(timezone.utc)
        self._service.handle_wait_changed(self)

    async def _on_wait_ended(self, *_args: Any) -> None:
        """Note that the wait finished or was cut short."""
        self.wait_seconds = 0.0
        self.wait_started_at = None
        self._service.handle_wait_changed(self)

    async def _on_message_completed(self, message: AIMessage) -> None:
        """Pass completed messages to the service."""
        self._service.handle_message_completed(self, message)

    async def _on_approval_required(
        self,
        message: AIMessage | None,
        tool_call: AIToolCall,
        reason: str,
        context: str | None,
        destructive: bool,
        kind: AIToolApprovalKind
    ) -> None:
        """Pass an approval request to the service."""
        self.state = MissionAgentState.WAITING_FOR_APPROVAL
        self._service.handle_approval_required(self, message, tool_call, reason, context, destructive, kind)

    async def _on_auto_approved(self, _message: AIMessage | None, reason: str, *_args: Any) -> None:
        """Pass on a request the conversation's standing approval for file changes resolved."""
        self._service.handle_standing_approval_used(self, reason)


class MissionService:
    """
    Backend for Mission Control.

    Missions are recorded per mindspace.  Each mission is led by an ordinary
    conversation that plans the work and delegates it with the existing
    delegate tool; this service never plans or dispatches work itself.  It
    tracks the conversations taking part, reads the plan the lead reports,
    and collects every pending tool approval in the mindspace so the user can
    answer them in one place.  Approvals are answered through the same
    methods a conversation tab uses, so there is only one approval path.

    Front ends subscribe with add_listener and read snapshots; they hold no
    mission state of their own.

    See ADR-0026.
    """

    def __init__(self, mindspace: Mindspace, reviewer: MissionApprovalReviewer | None = None) -> None:
        """
        Initialise the service for the open mindspace.

        Args:
            mindspace: The open mindspace
            reviewer: Reviews approval requests for missions that allow auto-approval
        """
        self._mindspace = mindspace
        self._mindspace_path = mindspace.mindspace_path()
        self._registry = mindspace.contexts()
        self._store = MissionStore(
            os.path.join(self._mindspace_path, Mindspace.MINDSPACE_DIR, MISSIONS_DIR)
        )
        self._logger = logging.getLogger("MissionService")
        self._missions: dict[str, Mission] = {}
        self._tracked: dict[str, _TrackedConversation] = {}
        self._members: dict[str, str] = {}
        self._expected_messages: dict[str, list[str]] = {}
        self._seen_user_messages: dict[str, list[str]] = {}
        self._activity: deque[MissionActivity] = deque(maxlen=_MAX_ACTIVITY)
        self._listeners: list[Callable[[], None]] = []
        self._sync_scheduled = False
        self._started = False
        self._continues_without_progress: dict[str, int] = {}
        self._completed_at_last_continue: dict[str, int] = {}
        self._scheduled_continues: dict[str, asyncio.TimerHandle] = {}
        self._background_tasks: dict[asyncio.Task, str | None] = {}
        self._interrupted: set[str] = set()
        self._recoveries: dict[str, MissionRecovery] = {}
        self._scheduled_recoveries: dict[str, asyncio.TimerHandle] = {}
        self._recovery_attempts: dict[str, int] = {}
        self._stuck: dict[str, MissionStuck] = {}
        # When each mission working now set to work, so the user can see how long it has been at it.
        self._working_since: dict[str, datetime] = {}
        # The messages whose tokens have been counted for their mission, so none is counted twice.
        self._counted_messages: dict[str, deque[str]] = {}
        # Each mission's file changes as last read from the journal, with what they were read at.
        self._file_changes: dict[str, tuple[tuple[int, int, int], list[MissionFileChange], dict[str, list[JournalEntry]]]] = {}
        self._auditors: dict[str, MissionConversationAuditor] = {}
        self._approvals = MissionApprovals(
            mindspace,
            reviewer if reviewer is not None else MissionApprovalReviewer(mindspace),
            MissionApprovalsHost(
                missions=self._missions,
                tracked=self._tracked,
                members=self._members,
                record=self._record,
                notify=self._notify,
                save=self._save,
                title_for=self._title_for,
                run_task=self._run_task,
                lead_for=self._lead_for,
                latest_lead_message=self._latest_lead_message,
                expect_message=self._expect_message,
                change_paths=self._change_paths,
                file_holder=self._file_holder,
                others_in_progress=self._others_in_progress,
            ),
        )

    def mindspace_path(self) -> str:
        """Return the path of the mindspace this service belongs to."""
        return self._mindspace_path

    def start(self) -> None:
        """Load missions and begin observing the mindspace's conversations."""
        if self._started:
            return

        self._started = True
        for mission in self._store.load_all():
            self._missions[mission.mission_id] = mission
            # A finished mission was still working if it was answering a follow-up, or planning the next
            # part of a goal its plan did not meet, when Humbug closed.
            if mission.active and not mission.stopped and (not mission.is_complete() or mission.follow_up):
                self._interrupted.add(mission.mission_id)

            if mission.auto_approve == AutoApproveLevel.ALL and (
                not mission.everything_confirmed_at or mission.mode != MissionMode.AUTONOMOUS or mission.stopped
            ):
                # Everything rests on a confirmation the user gave for an autonomous mission that
                # is still going; one that was not saved, or no longer applies, is never assumed.
                self._approvals.revoke_everything(mission, "no saved confirmation applies to it")

        self._registry.register_callback(ContextEvent.OPENED, self._on_context_opened)
        self._registry.register_callback(ContextEvent.CLOSED, self._on_context_closed)
        self._registry.register_callback(ContextEvent.UPDATED, self._on_context_updated)
        self._sync()

        if self.resume_automatically():
            # A paused mission waits for the user, even after Humbug restarts.
            for mission_id in sorted(self._interrupted):
                if not self._missions[mission_id].paused:
                    self._start_resume(mission_id)

    def stop(self) -> None:
        """
        Stop observing the mindspace.  Missions on disk are unaffected.

        Every lead Mission Control drives is stopped, along with any background
        work for a mission, so nothing keeps running against a mindspace that is
        no longer open.  A mission that was working stays marked active, so it is
        offered for resumption when the mindspace next opens.
        """
        if not self._started:
            return

        self._started = False
        self._registry.unregister_callback(ContextEvent.OPENED, self._on_context_opened)
        self._registry.unregister_callback(ContextEvent.CLOSED, self._on_context_closed)
        self._registry.unregister_callback(ContextEvent.UPDATED, self._on_context_updated)
        for task in list(self._background_tasks):
            task.cancel()

        for mission_id in list(self._auditors):
            self._shut_down_headless(mission_id)

        for tracked in self._tracked.values():
            tracked.detach()

        self._tracked.clear()
        self._approvals.clear()
        self._members.clear()
        for handle in [*self._scheduled_continues.values(), *self._scheduled_recoveries.values()]:
            handle.cancel()

        self._scheduled_continues.clear()
        self._scheduled_recoveries.clear()
        self._recoveries.clear()

    def add_listener(self, listener: Callable[[], None]) -> None:
        """
        Register a function called whenever mission state changes.

        Args:
            listener: Function taking no arguments
        """
        if listener not in self._listeners:
            self._listeners.append(listener)

    def remove_listener(self, listener: Callable[[], None]) -> None:
        """
        Unregister a listener added with add_listener.

        Args:
            listener: The listener to remove
        """
        if listener in self._listeners:
            self._listeners.remove(listener)

    def _notify(self) -> None:
        """Tell listeners that state changed, once requests for locked files are held or freed."""
        self._approvals.recheck_locks()
        for listener in list(self._listeners):
            try:
                listener()

            except Exception:
                self._logger.exception("Mission listener failed")

    def missions(self) -> list[Mission]:
        """Return all missions, newest first."""
        return sorted(self._missions.values(), key=lambda m: m.created_at, reverse=True)

    def snapshot(self, mission_id: str) -> MissionSnapshot | None:
        """
        Return the current view of a mission.

        Args:
            mission_id: Mission to describe

        Returns:
            The snapshot, or None if there is no such mission
        """
        mission = self._missions.get(mission_id)
        if mission is None:
            return None

        delegators = self._delegator_index(mission_id)
        agents = [
            MissionAgent(
                context_id=tracked.context_id,
                title=self._title_for(tracked.context_id),
                is_lead=self._is_lead(mission, tracked),
                state=tracked.current_state(),
                tool_name=tracked.tool_name,
                tool_target=tracked.tool_target,
                wait_seconds=tracked.wait_seconds,
                wait_started_at=tracked.wait_started_at,
                parent_id=self._delegator_of(tracked, delegators),
                model=tracked.model_name(),
                actions=tracked.actions,
                last_tool_name=tracked.last_tool_name,
                last_tool_target=tracked.last_tool_target,
            )
            for tracked in self._tracked.values()
            if self._members.get(tracked.context_id) == mission_id
        ]
        agents.sort(key=lambda agent: not agent.is_lead)

        activity = [entry for entry in reversed(self._activity) if entry.mission_id == mission_id]
        lead_message, lead_message_at = self._latest_lead_message(mission)
        decisions = self.decisions()
        status = self._status_for(mission, decisions)
        return MissionSnapshot(
            mission=self._shown_mission(mission, status),
            status=status,
            agents=agents,
            decisions=[d for d in decisions if d.mission_id == mission_id],
            activity=activity[:_SNAPSHOT_ACTIVITY],
            lead_message=lead_message,
            lead_message_at=lead_message_at,
            conversation=self._conversation(mission),
            recovery=self._recoveries.get(mission_id),
            stuck=self._stuck.get(mission_id),
            working_since=self._working_since.get(mission_id) if status in _WORKING_STATUSES else None,
            **self._failure(mission, status),
        )

    def _failure(self, mission: Mission, status: MissionStatus) -> dict[str, str]:
        """Return the kind of error that failed a mission's lead, and what the AI service said, if it failed."""
        tracked = self._lead_for(mission) if status == MissionStatus.FAILED else None
        if tracked is None:
            return {}

        messages = tracked.transcript.get_conversation_history().get_messages()
        error = messages[-1].error if messages and messages[-1].source == AIMessageSource.SYSTEM else None
        if not error:
            return {}

        return {"failure_code": str(error.get("code", "")), "failure_message": str(error.get("message", ""))}

    def _shown_mission(self, mission: Mission, status: MissionStatus) -> Mission:
        """
        Return a mission as its user should see it.

        Once the lead is planning new work after a finished plan, for a follow-up or for what is left
        of the goal, the finished plan is shown in history and the plan starts again from nothing.
        The record keeps the finished plan until the new one arrives, as a follow-up may only be a
        question, so this is a copy.
        """
        if status not in (
            MissionStatus.PLANNING, MissionStatus.NEEDS_YOU, MissionStatus.PAUSED, MissionStatus.INTERRUPTED,
            MissionStatus.STUCK, MissionStatus.OUT_OF_TOKENS
        ) or not mission.plan_finished() or (mission.is_complete() and not mission.follow_up):
            return mission

        # A plan reported done while a check fails is still the plan being worked on, not a finished round.
        if self._checks_failing(mission) and not mission.follow_up:
            return mission

        return replace(
            mission,
            tasks=[],
            stopped_tasks=[],
            history=[*mission.history, self._finished_phase(mission, mission.report, "")],
        )

    def _finished_phase(self, mission: Mission, report: str, finished_at: str) -> MissionPhase:
        """Return a mission's finished plan as a phase of its history."""
        # Records from before requests were kept only know the objective, which started the first plan.
        request = mission.request or (mission.objective if not mission.history else "")
        changes = self._read_file_changes(mission)[0] if mission.conversation_ids else []
        # A follow-up the lead has taken up started the next round, so what came after it is not this round's.
        tokens_to = mission.follow_up_tokens_from or mission.tokens_used()
        return MissionPhase(
            title=mission.title,
            summary=mission.summary,
            tasks=list(mission.tasks),
            finished_at=finished_at,
            request=request,
            report=report,
            tokens=max(0, tokens_to - mission.round_tokens_from),
            files_created=sum(1 for change in changes if change.kind == MissionFileChangeKind.CREATED),
            files_changed=sum(1 for change in changes if change.kind == MissionFileChangeKind.MODIFIED),
            files_deleted=sum(1 for change in changes if change.kind == MissionFileChangeKind.DELETED),
            lines_added=sum(change.lines_added or 0 for change in changes),
            lines_removed=sum(change.lines_removed or 0 for change in changes),
        )

    def _conversation(self, mission: Mission) -> list[MissionExchange]:
        """
        Return the conversation between the user and a mission's lead, as the user would read it.

        The lead's brief is shown as the request it carries, and the notes Mission Control
        adds to the user's messages, its requests to carry on and plan blocks are left out.
        """
        tracked = self._lead_for(mission)
        if tracked is None:
            return []

        entries: list[MissionExchange] = []
        briefed = False
        for message in tracked.transcript.get_conversation_history().get_messages():
            if message.source == AIMessageSource.USER:
                if message.user_name == MISSION_REQUESTER:
                    if not briefed:
                        briefed = True
                        entries.append(MissionExchange(MissionSpeaker.USER, mission.objective, message.timestamp))

                    continue

                # What the user wrote comes before the first of Mission Control's notes.
                head, note, _rest = message.content.partition(_NOTE_START)
                text = (head if note else message.content).strip()
                if text:
                    entries.append(MissionExchange(MissionSpeaker.USER, text, message.timestamp))

            elif message.source == AIMessageSource.AI and message.completed:
                text = strip_mission_plan(message.content).strip()
                if text:
                    # Each reply names the model that wrote it, which may differ from the one set now.
                    model = (
                        AIConversationSettings.get_display_name(message.model, message.provider or "")
                        if message.model else ""
                    )
                    entries.append(MissionExchange(MissionSpeaker.LEAD, text, message.timestamp, model))

            elif message.source == AIMessageSource.TOOL_CALL:
                for tool_call in message.tool_calls or []:
                    target = _short_target(tool_call)
                    label = tool_call_label(tool_call)
                    entries.append(MissionExchange(
                        MissionSpeaker.TOOL, f"{label} · {target}" if target else label, message.timestamp
                    ))

        return entries

    def _latest_lead_message(self, mission: Mission, excluding: str = "") -> tuple[str, datetime | None]:
        """
        Return the lead's latest completed reply, without its plan block.

        This is usually where the lead reports progress or asks the user a
        question, so a front end shows it next to the place the user replies.
        A reply that held nothing but a plan is skipped.

        Args:
            mission: Mission whose lead to read
            excluding: Content of a reply to pass over, such as one being handled now
        """
        tracked = self._lead_for(mission)
        if tracked is None:
            return "", None

        for message in reversed(tracked.transcript.get_conversation_history().get_messages()):
            if message.source != AIMessageSource.AI or not message.completed:
                continue

            if excluding and message.content == excluding:
                continue

            text = strip_mission_plan(message.content)
            if text:
                return text, message.timestamp

        return "", None

    def status(self, mission_id: str) -> MissionStatus | None:
        """
        Return the derived status of a mission.

        Args:
            mission_id: Mission to check

        Returns:
            The status, or None if there is no such mission
        """
        mission = self._missions.get(mission_id)
        return self._status_for(mission) if mission is not None else None

    def lead_conversation_path(self, mission_id: str) -> str:
        """
        Return the absolute path of a mission's lead conversation file.

        Args:
            mission_id: Mission to look up

        Returns:
            The path, or "" if there is no such mission
        """
        mission = self._missions.get(mission_id)
        return self._mindspace.get_absolute_path(mission.lead_path) if mission is not None else ""

    def decisions(self) -> list[MissionDecision]:
        """Return every decision waiting for the user in this mindspace, oldest first."""
        return self._approvals.decisions()

    async def create_mission(
        self,
        objective: str,
        auto_approve: AutoApproveLevel = AutoApproveLevel.OFF,
        attachments: list[tuple[str, str]] | None = None,
        settings: AIConversationSettings | None = None,
        review_plan: bool = False,
        done_checks: list[str] | None = None,
        token_budget: int = 0
    ) -> Mission:
        """
        Start an autonomous mission: record it, start its lead conversation and brief the lead.

        The lead conversation has no tab; the mission is followed in Mission
        Control until the user switches it to classic mode.  The auto-approve
        level is set before the lead is briefed, so it covers the lead's first request.

        Args:
            objective: What the user wants to achieve
            auto_approve: Which of the mission's requests may be approved without the user
            attachments: Files for the lead, as (filename, content) pairs
            settings: AI settings for the lead, instead of the mindspace's
            review_plan: Whether the user approves the lead's first plan before any of it is carried out
            done_checks: Checks that must pass before the mission counts as done, one each; blank ones are dropped
            token_budget: The most tokens the mission may use before it pauses for the user, or 0 for no limit

        Returns:
            The new mission

        Raises:
            MissionError: If the objective is empty or the mission cannot be started
        """
        objective = objective.strip()
        if not objective:
            raise MissionError("Describe what you want to achieve")

        conversation_settings = settings or self.default_settings()
        if conversation_settings is None:
            raise MissionError("No mindspace is open")

        try:
            conversations_rel = self._mindspace.conversations_rel_path()
            self._mindspace.ensure_mindspace_dir(conversations_rel)
            timestamp = datetime.now(timezone.utc)
            title = "Mission-" + timestamp.strftime("%Y-%m-%d-%H-%M-%S-%f")[:23]
            lead_rel_path = os.path.join(conversations_rel, f"{title}.conv")
            lead_path = self._mindspace.get_absolute_path(lead_rel_path)

            conversation = AIConversation()
            conversation.update_conversation_settings(conversation_settings)
            transcript = AITranscriptConversation(lead_path, conversation)

        except Exception as e:
            raise MissionError(f"Could not create the lead conversation: {e}") from e

        mission = Mission(
            mission_id=uuid.uuid4().hex,
            objective=objective,
            title=_initial_title(objective),
            lead_path=lead_rel_path,
            created_at=timestamp.isoformat(),
            active=True,
            request=objective,
            auto_approve=auto_approve,
            everything_confirmed_at=timestamp.isoformat() if auto_approve == AutoApproveLevel.ALL else "",
            # The lead's brief asks it to report when the goal is met, so that, not a finished plan, completes it.
            reports_goal=True,
            lead_settings=conversation_settings.to_dict(),
            review_plan=review_plan,
            done_checks=[check.strip() for check in done_checks or [] if check.strip()],
            token_budget=max(0, token_budget),
        )
        mission.journal_from = self._mindspace.file_journal().newest_sequence() + 1
        self._store.save(mission)
        self._missions[mission.mission_id] = mission
        self._working_since[mission.mission_id] = timestamp
        self._attach_headless(mission, transcript)

        self._record(
            MissionActivityKind.MISSION_STARTED, mission.title, _excerpt(objective), mission.mission_id, more=objective
        )
        self._mindspace.add_interaction(
            MindspaceLogLevel.INFO,
            f"Human started mission '{mission.title}'\nobjective: '{objective[:200]}'\n"
            f"auto-approve: {auto_approve.value}"
            + (f"\ndone checks: {len(mission.done_checks)}" if mission.done_checks else "")
            + (f"\ntoken limit: {mission.token_budget}" if mission.token_budget else ""),
            context=self._mindspace.conversation_log_context(conversation)
        )
        if auto_approve == AutoApproveLevel.ALL:
            self._approvals.log_everything_confirmed(mission)

        await transcript.submit_message(
            MISSION_REQUESTER, build_lead_prompt(objective, self._model_name(mission), review_plan, mission.done_checks),
            self._add_attachments(transcript, attachments)
        )
        self._notify()
        return mission

    async def send_guidance(
        self,
        mission_id: str,
        text: str,
        requester_id: str = "",
        attachments: list[tuple[str, str]] | None = None
    ) -> None:
        """
        Send the user's message to a mission's lead conversation.

        The lead conversation is opened if it is not already.  A stopped
        mission is resumed by sending it guidance.

        Args:
            mission_id: Mission to send to
            text: The user's message
            requester_id: Context sending the guidance, used to place the lead
                conversation if it has to be opened
            attachments: Files sent with the message, as (filename, content) pairs

        Raises:
            MissionError: If the mission or its lead conversation is unavailable
        """
        text = text.strip()
        user_text = text
        mission = self._missions.get(mission_id)
        if mission is None or not text:
            raise MissionError("There is no such mission")

        tracked = self._lead_for(mission)
        if tracked is None and mission.mode == MissionMode.CLASSIC:
            self.open_lead(mission_id, requester_id)
            self._sync()
            tracked = self._lead_for(mission)

        if tracked is None:
            raise MissionError("The mission's lead conversation could not be opened")

        mission.stopped = False
        self._set_active(mission, True)
        fresh_context = False
        if mission.plan_finished() and mission.goal_met and not mission.checks_passed():
            # The work is reported done but a check fails: the message is about getting it to pass.
            text = f"{text}\n\n{_CHECKS_GUIDANCE_NOTE}"

        elif mission.plan_finished():
            # The lead decides whether this asks for new work or is only a question.  The finished
            # plan stays current until a new plan arrives; the report on it is kept for then.
            if not mission.follow_up:
                mission.report = self._latest_lead_message(mission)[0]
                mission.follow_up_journal_from = self._mindspace.file_journal().newest_sequence() + 1
                mission.follow_up_tokens_from = mission.tokens_used()

            mission.follow_up = user_text
            # A suggestion the user has taken is no longer one to offer.
            if user_text in mission.next_steps:
                mission.next_steps.remove(user_text)

            self._save(mission)
            # A new round starts the lead's context afresh, carrying what the earlier rounds did, so
            # its conversation is not sent in full, ever larger, on every turn of a long mission.
            rounds = [*mission.history, self._finished_phase(mission, mission.report, "")]
            text = (
                f"{text}\n\n{build_round_note(mission.objective, rounds, self._model_name(mission), mission.done_checks)}"
                f"\n\n{_FOLLOW_UP_NOTE}"
            )
            fresh_context = True

        if mission.plan_edited() and not self._awaiting_plan_approval(mission):
            text = f"{text}\n\n{_PLAN_CHANGED_NOTE.format(self._take_plan_changes(mission))}"

        # The user has stepped in, so automatic continuing, retrying and checking start afresh.
        if mission.check_rounds:
            mission.check_rounds = 0
            self._save(mission)

        self._continues_without_progress.pop(mission_id, None)
        self._cancel_continue(mission_id)
        self._cancel_recovery(mission_id)
        self._stuck.pop(mission_id, None)
        self._record(MissionActivityKind.GUIDANCE_SENT, mission.title, _excerpt(user_text), mission_id, more=user_text)
        self._expect_message(tracked.context_id, text)
        self._mindspace.add_interaction(
            MindspaceLogLevel.INFO,
            f"Human sent guidance to mission '{mission.title}'",
            context=self._mindspace.conversation_log_context(tracked.conversation)
        )
        await tracked.transcript.submit_message(
            None, text, self._add_attachments(tracked.transcript, attachments), fresh_context=fresh_context
        )
        self._notify()

    def _model_name(self, mission: Mission) -> str:
        """Return the display name of the AI model a mission's lead runs on, or "" if it is not known."""
        settings = self.lead_settings(mission.mission_id)
        if settings is None or not settings.model:
            return ""

        return AIConversationSettings.get_display_name(settings.model, settings.provider)

    def _add_attachments(
        self,
        transcript: AITranscriptConversation,
        attachments: list[tuple[str, str]] | None
    ) -> list[str] | None:
        """Store files in a conversation, as a conversation tab does, returning their IDs for the message."""
        if not attachments:
            return None

        history = transcript.get_conversation_history()
        return [history.add_attachment(content, filename, "file") for filename, content in attachments]

    def default_settings(self) -> AIConversationSettings | None:
        """Return the AI settings a new mission's lead starts with, or None if no mindspace is open."""
        settings = self._mindspace.settings()
        if settings is None:
            return None

        return AIConversationSettings(
            model=settings.model,
            provider=settings.provider,
            temperature=settings.temperature,
            reasoning=settings.reasoning,
            reasoning_effort=settings.reasoning_effort,
        )

    def lead_settings(self, mission_id: str) -> AIConversationSettings | None:
        """Return the AI settings of a mission's lead, or None if its lead is unavailable."""
        mission = self._missions.get(mission_id)
        tracked = self._lead_for(mission) if mission is not None else None
        return tracked.conversation.conversation_settings() if tracked is not None else None

    def update_lead_settings(self, mission_id: str, settings: AIConversationSettings) -> None:
        """
        Change the AI settings of a mission's lead, as a conversation tab's settings do.

        Args:
            mission_id: Mission whose lead to change
            settings: The new settings
        """
        mission = self._missions.get(mission_id)
        tracked = self._lead_for(mission) if mission is not None else None
        if mission is None or tracked is None:
            return

        tracked.transcript.update_conversation_settings(settings)
        # Recorded with the mission, so the lead keeps these settings when it is next loaded.
        mission.lead_settings = settings.to_dict()
        self._save(mission)
        self._notify()

    def stop_mission(self, mission_id: str) -> None:
        """
        Stop every conversation taking part in a mission.

        Pending approvals for those conversations are rejected, as they are
        when a conversation is cancelled from its own tab.

        Args:
            mission_id: Mission to stop
        """
        mission = self._missions.get(mission_id)
        if mission is None:
            return

        mission.stopped = True
        if mission.paused:
            # Stopping ends the pause too: a stopped mission is started again by sending it a message.
            mission.paused = False
            self._save(mission)

        self._set_active(mission, False)
        self._interrupted.discard(mission_id)
        self._cancel_continue(mission_id)
        self._cancel_recovery(mission_id)
        self._stuck.pop(mission_id, None)
        for tracked in list(self._tracked.values()):
            if self._members.get(tracked.context_id) == mission_id:
                tracked.transcript.cancel_current_tasks()
                tracked.state = MissionAgentState.IDLE
                tracked.tool_name = ""
                tracked.tool_target = ""

        self._record(MissionActivityKind.MISSION_STOPPED, mission.title, "", mission_id)
        self._mindspace.add_interaction(MindspaceLogLevel.INFO, f"Human stopped mission '{mission.title}'")
        self._approvals.revoke_everything(mission, "the mission was stopped")
        self._notify()

    def remove_mission(self, mission_id: str) -> None:
        """
        Remove a mission from Mission Control.  Its conversations are kept.

        Args:
            mission_id: Mission to remove

        Raises:
            MissionError: If the record cannot be removed
        """
        mission = self._missions.get(mission_id)
        if mission is None:
            return

        self._store.delete(mission_id)
        self._file_changes.pop(mission_id, None)
        self._cancel_continue(mission_id)
        self._cancel_recovery(mission_id)
        self._stuck.pop(mission_id, None)
        for task, task_mission_id in list(self._background_tasks.items()):
            if task_mission_id == mission_id:
                task.cancel()

        self._interrupted.discard(mission_id)
        # Once its members are dropped nothing can find these conversations again, so any standing
        # approval the mission granted them is withdrawn now.  Everything is not revoked through
        # revoke_everything because that saves the record this has just deleted.
        self._approvals.withdraw_standing_approvals(mission_id)
        self._shut_down_headless(mission_id)
        del self._missions[mission_id]
        # Changed in place: the approvals share this dictionary.
        for context_id in [ctx for ctx, mid in self._members.items() if mid == mission_id]:
            del self._members[context_id]
            self._approvals.forget(context_id)

        self._mindspace.add_interaction(MindspaceLogLevel.INFO, f"Human removed mission '{mission.title}'")
        self._notify()

    async def run_again(self, mission_id: str) -> Mission:
        """
        Start a new mission from an earlier one: the same request, lead settings, choice to review the plan
        and done checks.

        Its auto-approve level carries over too, except approving everything, which rests on the
        user confirming it for each mission: such a mission is run again at the default level.

        Args:
            mission_id: The mission to run again

        Returns:
            The new mission

        Raises:
            MissionError: If there is no such mission, or the new one cannot be started
        """
        mission = self._missions.get(mission_id)
        if mission is None:
            raise MissionError("There is no such mission")

        level = mission.auto_approve if mission.auto_approve != AutoApproveLevel.ALL else self.default_auto_approve()
        return await self.create_mission(
            mission.objective, level, settings=self._saved_lead_settings(mission), review_plan=mission.review_plan,
            done_checks=mission.done_checks
        )

    def set_archived(self, mission_id: str, archived: bool) -> None:
        """
        Put a mission away out of the mission switcher, or bring it back.

        A mission that is working, or waiting for the user, is not archived: what needs the
        user is never put out of sight.

        Args:
            mission_id: The mission
            archived: True to archive it, False to bring it back

        Raises:
            MissionError: If there is no such mission, or it is working or waiting for the user
        """
        mission = self._missions.get(mission_id)
        if mission is None:
            raise MissionError("There is no such mission")

        if archived and self._status_for(mission) in (*_WORKING_STATUSES, MissionStatus.PLAN_READY):
            raise MissionError("A mission that is working or waiting for you cannot be archived")

        if mission.archived == archived:
            return

        mission.archived = archived
        self._save(mission)
        self._mindspace.add_interaction(
            MindspaceLogLevel.INFO, f"Human {'archived' if archived else 'unarchived'} mission '{mission.title}'"
        )
        self._notify()

    def rename_mission(self, mission_id: str, title: str) -> None:
        """
        Give a mission a name of the user's choosing.

        The name is kept from then on, even when the lead reports a plan with a
        title of its own.

        Args:
            mission_id: Mission to rename
            title: The new name

        Raises:
            MissionError: If there is no such mission or the name is empty
        """
        mission = self._missions.get(mission_id)
        title = _fit_title(" ".join(title.split()), _MAX_CHOSEN_TITLE_LENGTH)
        if mission is None:
            raise MissionError("There is no such mission")

        if not title:
            raise MissionError("A mission needs a name")

        if title == mission.title and mission.title_locked:
            return

        old_title = mission.title
        mission.title = title
        mission.title_locked = True
        self._save(mission)
        self._mindspace.add_interaction(MindspaceLogLevel.INFO, f"Human renamed mission '{old_title}' to '{mission.title}'")
        self._notify()

    def open_lead(self, mission_id: str, requester_id: str = "") -> str | None:
        """
        Show a mission's lead conversation as a tab, opening it if needed.

        For an autonomous mission this switches the mission to classic mode.

        Args:
            mission_id: Mission whose lead to show
            requester_id: Context asking, used to place the conversation beside it

        Returns:
            The context ID of the lead conversation, or None if it could not be opened
        """
        mission = self._missions.get(mission_id)
        if mission is None:
            return None

        if mission.mode == MissionMode.AUTONOMOUS:
            # A mission is followed in one place at a time, so showing its conversation
            # as a tab moves the mission to classic mode.
            return self.switch_to_classic(mission_id, requester_id)

        tracked = self._lead_for(mission)
        if tracked is not None:
            self._registry.focus(tracked.context_id)
            return tracked.context_id

        lead_path = self._mindspace.get_absolute_path(mission.lead_path)
        if not os.path.exists(lead_path):
            return None

        context_id = self._registry.open(
            context_type="conversation",
            path=lead_path,
            title=os.path.splitext(os.path.basename(lead_path))[0],
            requester_id=requester_id,
        )
        self._members[context_id] = mission_id
        return context_id

    def handle_wait_changed(self, _tracked: _TrackedConversation) -> None:
        """Refresh listeners when a conversation starts or finishes a wait."""
        self._notify()

    async def finish_wait(self, context_id: str) -> bool:
        """
        Cut short a wait a mission conversation is in, such as a clock sleep, so it carries on now.

        Args:
            context_id: Context of the waiting conversation

        Returns:
            True if a wait was cut short, False if the conversation was not waiting
        """
        tracked = self._tracked.get(context_id)
        if tracked is None or tracked.wait_started_at is None:
            return False

        self._mindspace.add_interaction(
            MindspaceLogLevel.INFO,
            "Human finished a tool wait early from Mission Control",
            context=self._mindspace.conversation_log_context(tracked.conversation)
        )
        await tracked.conversation.interrupt_pending_wait()
        return True

    def runs_in_background(self, info: ContextInfo, requester_id: str) -> bool:
        """
        Return True if a tab being opened is work for an autonomous mission.

        Such a tab is opened by the mission's lead or one of its helpers: a
        conversation it delegates to, or a terminal, editor or other tab it opens
        to do its work.  It should open without taking the user's focus or a
        column of its own, because the user follows the mission in Mission Control.

        Args:
            info: The context being opened
            requester_id: Context that asked for it to be opened, the conversation ID
                of a conversation with no tab that did, or ""
        """
        mission_id = self._mission_of_requester(requester_id)
        if mission_id is None and info.context_type == "conversation":
            transcript = self._transcript_for(info.context_id)
            parent = transcript.get_conversation_history().parent() if transcript is not None else None
            if parent is None:
                return False

            for context_id, tracked in self._tracked.items():
                owner = self._members.get(context_id)
                if owner is None:
                    continue

                messages = tracked.transcript.get_conversation_history().get_messages()
                if any(message.id == parent.message_id for message in messages):
                    mission_id = owner
                    break

        mission = self._missions.get(mission_id) if mission_id is not None else None
        return mission is not None and mission.mode == MissionMode.AUTONOMOUS

    def _mission_of_requester(self, requester_id: str) -> str | None:
        """
        Return the mission whose conversation asked for a tab to be opened, if any.

        Args:
            requester_id: Context that asked, the conversation ID of a conversation with no
                tab that asked, or ""
        """
        if not requester_id:
            return None

        mission_id = self._members.get(requester_id)
        if mission_id is not None:
            return mission_id

        for context_id, tracked in self._tracked.items():
            if tracked.conversation.conversation_id() == requester_id:
                return self._members.get(context_id)

        return None

    def show_beside(self, context_id: str, beside_id: str) -> None:
        """
        Bring a mission conversation forward in a column beside another context, so that one stays in view.

        Args:
            context_id: Context of the conversation to show
            beside_id: Context to keep in view, such as Mission Control
        """
        info = self._registry.get(context_id)
        beside = self._registry.get(beside_id)
        if info is None:
            return

        if beside is not None and info.column == beside.column:
            last = self._registry.MAX_COLUMNS - 1
            self._registry.move(context_id, beside.column + 1 if beside.column < last else beside.column - 1)

        self._registry.focus(context_id)

    async def approve(self, decision_id: str) -> bool:
        """
        Approve a pending decision.

        Args:
            decision_id: Decision to approve

        Returns:
            True if the request was approved, False if it was no longer pending
        """
        return await self._approvals.approve(decision_id)

    async def reject(self, decision_id: str) -> bool:
        """
        Reject a pending decision.

        Args:
            decision_id: Decision to reject

        Returns:
            True if the request was rejected, False if it was no longer pending
        """
        return await self._approvals.reject(decision_id)

    async def unsure(self, decision_id: str) -> bool:
        """
        Decline a pending decision and ask the conversation to discuss it.

        Args:
            decision_id: Decision the user is unsure about

        Returns:
            True if the request was declined, False if it was no longer pending
        """
        return await self._approvals.unsure(decision_id)

    def resume_automatically(self) -> bool:
        """Return whether interrupted missions are resumed when the mindspace opens."""
        settings = self._mindspace.settings()
        return settings is not None and settings.mission_resume_automatically

    def set_resume_automatically(self, enabled: bool) -> None:
        """
        Choose whether interrupted missions are resumed when the mindspace opens.

        The choice is a mindspace setting, so it is also shown in the settings dialog.

        Args:
            enabled: True to resume them automatically

        Raises:
            MissionError: If the setting cannot be saved
        """
        self._save_settings(replace(self._current_settings(), mission_resume_automatically=enabled))

    def reduce_motion(self) -> bool:
        """Return whether Mission Control should draw everything still."""
        settings = self._mindspace.settings()
        return settings is not None and settings.mission_reduce_motion

    def set_reduce_motion(self, reduced: bool) -> None:
        """
        Choose whether Mission Control draws everything still, for users who find motion uncomfortable.

        The choice is a mindspace setting, so it is also shown in the settings dialog.

        Args:
            reduced: True to reduce motion

        Raises:
            MissionError: If the setting cannot be saved
        """
        self._save_settings(replace(self._current_settings(), mission_reduce_motion=reduced))

    def default_auto_approve(self) -> AutoApproveLevel:
        """Return the auto-approve level new missions start at, which is never the level approving everything."""
        settings = self._mindspace.settings()
        level = settings.mission_default_auto_approve if settings is not None else "off"
        return AutoApproveLevel.SAFE if level == AutoApproveLevel.SAFE.value else AutoApproveLevel.OFF

    def set_default_auto_approve(self, level: AutoApproveLevel) -> None:
        """
        Choose the auto-approve level new missions start at.

        Approving everything rests on the user confirming it for each mission, so it is never a default.

        Args:
            level: Off or safe actions

        Raises:
            MissionError: If the level approves everything, or the setting cannot be saved
        """
        if level == AutoApproveLevel.ALL:
            raise MissionError("Approving everything is chosen for each mission, never for every mission")

        self._save_settings(replace(self._current_settings(), mission_default_auto_approve=level.value))

    def templates(self) -> list[tuple[str, str]]:
        """Return the requests the user saved to start missions from, as (name, request) pairs."""
        settings = self._mindspace.settings()
        return list(settings.mission_templates) if settings is not None else []

    def save_template(self, name: str, request: str) -> None:
        """
        Save a request under a name, to start missions from; a template of the same name is replaced.

        Args:
            name: What the user calls the template
            request: The request a mission started from it is given

        Raises:
            MissionError: If the name or the request is empty, or the template cannot be saved
        """
        name = " ".join(name.split())
        request = request.strip()
        if not name or not request:
            raise MissionError("A template needs a name and a request")

        kept = [(n, r) for n, r in self.templates() if n.casefold() != name.casefold()]
        self._save_settings(replace(self._current_settings(), mission_templates=[*kept, (name, request)]))

    def delete_template(self, name: str) -> None:
        """
        Delete a saved template.

        Args:
            name: The template's name

        Raises:
            MissionError: If the templates cannot be saved
        """
        kept = [(n, r) for n, r in self.templates() if n != name]
        self._save_settings(replace(self._current_settings(), mission_templates=kept))

    def _current_settings(self) -> MindspaceSettings:
        """
        Return the mindspace's settings, which hold Mission Control's settings.

        Raises:
            MissionError: If no mindspace is open
        """
        settings = self._mindspace.settings()
        if settings is None:
            raise MissionError("No mindspace is open")

        return settings

    def _save_settings(self, settings: MindspaceSettings) -> None:
        """
        Save changed Mission Control settings with the rest of the mindspace's settings.

        Raises:
            MissionError: If the settings cannot be saved
        """
        try:
            self._mindspace.update_settings(settings)

        except MindspaceError as e:
            raise MissionError(str(e)) from e

        self._notify()

    async def resume_mission(self, mission_id: str, requester_id: str = "") -> None:
        """
        Carry on with a mission that was interrupted when Humbug closed.

        The lead conversation is opened if needed and told what happened, so it
        checks what was actually finished before continuing.

        Args:
            mission_id: Mission to resume
            requester_id: Context asking, used to place the lead conversation if it has to be opened

        Raises:
            MissionError: If the mission or its lead conversation is unavailable
        """
        mission = self._missions.get(mission_id)
        if mission is None or mission_id not in self._interrupted:
            raise MissionError("This mission is not waiting to be resumed")

        # The lead's tab may have been restored since the last scan; finding it avoids opening a second one.
        self._sync()
        tracked = self._lead_for(mission)
        if tracked is None and mission.mode == MissionMode.CLASSIC:
            self.open_lead(mission_id, requester_id)
            self._sync()
            tracked = self._lead_for(mission)

        if tracked is None:
            raise MissionError("The mission's lead conversation could not be opened")

        self._interrupted.discard(mission_id)
        self._continues_without_progress.pop(mission_id, None)
        self._set_active(mission, True)
        self._record(MissionActivityKind.RESUMED, mission.title, "", mission_id)
        self._mindspace.add_interaction(
            MindspaceLogLevel.INFO,
            f"Mission '{mission.title}' resumed after Humbug was closed",
            context=self._mindspace.conversation_log_context(tracked.conversation)
        )
        # Without unfinished work in a plan there is no next task to continue with: the lead carries on
        # with the user's latest request instead, such as a follow-up to a finished plan.
        message = (
            _RESUME_MESSAGE if mission.tasks and not mission.plan_finished() and not mission.follow_up
            else _RESUME_WITHOUT_PLAN_MESSAGE
        )
        if mission.working_helpers:
            message += _HELPERS_CUT_OFF_NOTE.format(", ".join(mission.working_helpers))
            mission.working_helpers = []
            self._save(mission)

        await tracked.transcript.submit_message(MISSION_REQUESTER, message)
        self._notify()

    def mark_celebrated(self, mission_id: str) -> None:
        """
        Record that the user has been shown a mission's completion, so it is celebrated only once.

        Args:
            mission_id: Mission whose completion was shown
        """
        mission = self._missions.get(mission_id)
        if mission is None or mission.celebrated:
            return

        mission.celebrated = True
        self._save(mission)

    def pause_mission(self, mission_id: str) -> None:
        """
        Pause a mission so that nothing more happens in it without the user.

        Whatever the mission's conversations are doing now is stopped where it is, as
        stopping does, and a request they were waiting on is rejected.  Until the user
        continues, no request is approved automatically, whatever the auto-approve level,
        and the lead is not asked to continue.  Standing approvals for file changes are
        withdrawn, so the next change comes to the user too.

        Args:
            mission_id: Mission to pause

        Raises:
            MissionError: If there is no such mission
        """
        mission = self._missions.get(mission_id)
        if mission is None:
            raise MissionError("There is no such mission")

        if mission.paused:
            return

        self._hold(mission)
        self._record(MissionActivityKind.PAUSED, mission.title, "", mission_id)
        self._mindspace.add_interaction(MindspaceLogLevel.INFO, f"Human paused mission '{mission.title}'")
        for tracked in list(self._tracked.values()):
            if self._members.get(tracked.context_id) == mission_id:
                tracked.transcript.cancel_current_tasks()
                tracked.state = MissionAgentState.IDLE
                tracked.tool_name = ""
                tracked.tool_target = ""

        self._notify()

    def unpause_mission(self, mission_id: str) -> None:
        """
        Let a paused mission carry on.

        Requests that waited during the pause are considered again under the mission's
        auto-approve level, and the lead is asked to continue if it would have been.

        Args:
            mission_id: Mission to carry on with

        Raises:
            MissionError: If there is no such mission
        """
        mission = self._missions.get(mission_id)
        if mission is None:
            raise MissionError("There is no such mission")

        if not mission.paused:
            return

        if mission.over_budget():
            raise MissionError("The mission has used its token limit: raise the limit or remove it to carry on")

        mission.paused = False
        self._stuck.pop(mission_id, None)
        self._save(mission)
        self._record(MissionActivityKind.UNPAUSED, mission.title, "", mission_id)
        self._mindspace.add_interaction(MindspaceLogLevel.INFO, f"Human continued paused mission '{mission.title}'")

        # The user has stepped in, so automatic continuing starts afresh.
        self._continues_without_progress.pop(mission_id, None)
        self._approvals.review_waiting(mission_id)

        lead = self._lead_for(mission)
        if lead is not None and self._lead_cancelled(mission):
            # The pause stopped the lead part way, so it checks what was finished before it carries on.
            message = _PAUSE_RESUMED_MESSAGE
            if mission.plan_edited():
                message = f"{message}\n\n{_PLAN_CHANGED_NOTE.format(self._take_plan_changes(mission))}"

            self._interrupted.discard(mission_id)
            self._set_active(mission, True)
            self._run_task(lead.transcript.submit_message(MISSION_REQUESTER, message), mission_id)

        # Humbug closed while the mission was paused, part way through its work, so it is resumed.
        elif mission_id in self._interrupted:
            self._start_resume(mission_id)

        # A lead whose turn failed is retried, if that failure may pass, rather than asked to continue.
        elif lead is not None and self._lead_failed(mission):
            self._consider_recovery(mission, lead)

        else:
            self._consider_continuing(mission)
            if mission_id in self._scheduled_continues:
                self._set_active(mission, True)

        self._notify()

    async def run_checks_again(self, mission_id: str, requester_id: str = "") -> None:
        """
        Ask a mission's lead to run the user's done checks again, as after the user changed something themselves.

        The mission is set working again; a check that now fails is fixed as any failing check is.

        Args:
            mission_id: The mission
            requester_id: Context asking, used to place the lead conversation if it has to be opened

        Raises:
            MissionError: If there is no such mission, it has no done checks, or its lead is unavailable
        """
        mission = self._missions.get(mission_id)
        if mission is None or not mission.done_checks:
            raise MissionError("This mission has no done checks to run")

        tracked = self._lead_for(mission)
        if tracked is None and mission.mode == MissionMode.CLASSIC:
            self.open_lead(mission_id, requester_id)
            self._sync()
            tracked = self._lead_for(mission)

        if tracked is None:
            raise MissionError("The mission's lead conversation could not be opened")

        mission.stopped = False
        mission.check_rounds = 0
        self._save(mission)
        self._set_active(mission, True)
        self._cancel_continue(mission_id)
        self._stuck.pop(mission_id, None)
        self._record(MissionActivityKind.CHECKS_REQUESTED, mission.title, str(len(mission.done_checks)), mission_id)
        self._mindspace.add_interaction(
            MindspaceLogLevel.INFO,
            f"Human asked mission '{mission.title}' to run its done checks again",
            context=self._mindspace.conversation_log_context(tracked.conversation)
        )
        await tracked.transcript.submit_message(MISSION_REQUESTER, _RUN_CHECKS_MESSAGE)
        self._notify()

    def carry_on(self, mission_id: str) -> None:
        """
        Let a mission Mission Control stopped driving, because it looked stuck, carry on.

        A mission paused because a conversation repeated itself is unpaused; one left waiting
        because its continues finished no step is asked to continue again.

        Args:
            mission_id: Mission to carry on with

        Raises:
            MissionError: If there is no such mission
        """
        mission = self._missions.get(mission_id)
        if mission is None:
            raise MissionError("There is no such mission")

        if mission.paused:
            self.unpause_mission(mission_id)
            return

        stuck = self._stuck.pop(mission_id, None)
        if stuck is not None and stuck.reason == MissionStuckReason.CHECKS_FAILING:
            # The lead gets as many more tries at the checks as it had to begin with.
            mission.check_rounds = 0
            self._save(mission)

        self._continues_without_progress.pop(mission_id, None)
        self._record(MissionActivityKind.UNPAUSED, mission.title, "", mission_id)
        self._mindspace.add_interaction(MindspaceLogLevel.INFO, f"Human let stuck mission '{mission.title}' carry on")
        self._consider_continuing(mission)
        if mission_id in self._scheduled_continues:
            self._set_active(mission, True)

        self._notify()

    def _hold(self, mission: Mission) -> None:
        """
        Pause a mission: stop asking its lead to continue or retry, and withdraw its standing approvals.

        Whatever its conversations are doing is left alone; the caller records why.
        """
        mission.paused = True
        self._cancel_continue(mission.mission_id)
        self._cancel_recovery(mission.mission_id)
        self._approvals.withdraw_standing_approvals(mission.mission_id)
        self._save(mission)

    async def retry_mission(self, mission_id: str) -> None:
        """
        Send a failed mission's last request to its lead again.

        The error and any partial reply are removed from the lead's conversation, which
        then carries on from the message or tool result it was answering.

        Args:
            mission_id: Mission to retry

        Raises:
            MissionError: If the mission has not failed or its last request cannot be retried
        """
        mission = self._missions.get(mission_id)
        if mission is None or self._status_for(mission) not in (MissionStatus.FAILED, MissionStatus.RECOVERING):
            raise MissionError("This mission has not failed")

        tracked = self._lead_for(mission)
        if tracked is None:
            raise MissionError("The mission's lead conversation could not be opened")

        self._cancel_recovery(mission_id)
        if not await self._retry_lead(tracked):
            raise MissionError("The lead's last request cannot be retried; send it a message instead")

        self._continues_without_progress.pop(mission_id, None)
        self._set_active(mission, True)
        self._record(MissionActivityKind.RETRIED, mission.title, "", mission_id)
        self._mindspace.add_interaction(
            MindspaceLogLevel.INFO,
            f"Human retried the failed request of mission '{mission.title}'",
            context=self._mindspace.conversation_log_context(tracked.conversation)
        )
        self._notify()

    def _start_resume(self, mission_id: str) -> None:
        """Resume an interrupted mission in the background, logging rather than raising on failure."""
        async def resume() -> None:
            try:
                await self.resume_mission(mission_id)

            except MissionError as e:
                self._logger.warning("Could not resume mission '%s': %s", mission_id, e)

        self._run_task(resume(), mission_id)

    async def _retry_lead(self, tracked: _TrackedConversation) -> bool:
        """
        Send a lead's failed request again, returning False if it cannot be retried.

        The lead is working from the moment the request is sent, not only once the AI
        service answers, which may take a while when it is still hard to reach.
        """
        if not await tracked.transcript.retry_last_request():
            return False

        tracked.state = MissionAgentState.THINKING
        return True

    def _consider_recovery(self, mission: Mission, tracked: _TrackedConversation) -> bool:
        """
        Schedule an automatic retry of a lead turn that failed for a reason that may pass.

        Each retry waits longer than the last.  Once every retry has been used, the mission
        is left failed for the user, as it is straight away for an error that will not pass.

        Returns:
            True if a retry was scheduled
        """
        mission_id = mission.mission_id
        if (
            not self._started or mission.stopped or mission.paused or mission.mode == MissionMode.CLASSIC
            or mission_id in self._scheduled_recoveries
        ):
            return False

        messages = tracked.transcript.get_conversation_history().get_messages()
        if not messages or messages[-1].source != AIMessageSource.SYSTEM or not is_transient_error(messages[-1].error):
            return False

        attempt = self._recovery_attempts.get(mission_id, 0)
        attempts = len(AUTO_RETRY_DELAYS_SECONDS)
        if attempt >= attempts:
            if attempt == attempts:
                self._recovery_attempts[mission_id] = attempt + 1
                self._record(MissionActivityKind.RECOVERY_GAVE_UP, mission.title, str(attempts), mission_id)

            return False

        delay = AUTO_RETRY_DELAYS_SECONDS[attempt]
        error = messages[-1].content
        self._recovery_attempts[mission_id] = attempt + 1
        self._recoveries[mission_id] = MissionRecovery(
            attempt=attempt + 1,
            attempts=attempts,
            retry_at=datetime.now(timezone.utc) + timedelta(seconds=delay),
            error=error,
        )
        self._scheduled_recoveries[mission_id] = asyncio.get_running_loop().call_later(
            delay, self._start_recovery, mission_id
        )
        self._record(MissionActivityKind.RECOVERY_SCHEDULED, mission.title, str(delay), mission_id, more=error)
        return True

    def _cancel_recovery(self, mission_id: str) -> None:
        """Cancel an automatic retry that has not happened yet, so retrying starts afresh."""
        handle = self._scheduled_recoveries.pop(mission_id, None)
        if handle is not None:
            handle.cancel()

        self._recoveries.pop(mission_id, None)
        self._recovery_attempts.pop(mission_id, None)

    def _start_recovery(self, mission_id: str) -> None:
        """Run a scheduled automatic retry."""
        self._scheduled_recoveries.pop(mission_id, None)
        self._run_task(self._recover(mission_id), mission_id)

    async def _recover(self, mission_id: str) -> None:
        """Send a failed lead's request again, if the mission still wants that."""
        recovery = self._recoveries.pop(mission_id, None)
        mission = self._missions.get(mission_id)
        tracked = self._lead_for(mission) if mission is not None else None
        wanted = mission is not None and not mission.stopped and not mission.paused and self._lead_failed(mission)
        if recovery is None or mission is None or tracked is None or not wanted or not await self._retry_lead(tracked):
            self._notify()
            return

        self._set_active(mission, True)
        self._record(MissionActivityKind.AUTO_RETRIED, mission.title, str(recovery.attempt), mission_id)
        self._mindspace.add_interaction(
            MindspaceLogLevel.INFO,
            f"Mission Control retried the failed request of mission '{mission.title}' "
            f"(attempt {recovery.attempt} of {recovery.attempts})",
            context=self._mindspace.conversation_log_context(tracked.conversation)
        )
        self._notify()

    def _watch_for_repeats(self, tracked: _TrackedConversation, message: AIMessage) -> None:
        """
        Stop a conversation that keeps making the same tool call and getting the same result.

        It is going round in circles, so it is cancelled and its mission is paused, for the
        user to look at and either guide or let carry on.  Missions run from a tab are left
        to the user, who is watching them.
        """
        count = tracked.repeats.note_results(message.tool_results or [])
        mission_id = self._members.get(tracked.context_id)
        mission = self._missions.get(mission_id) if mission_id is not None else None
        if (
            count < MAX_REPEATED_ACTIONS or mission is None or mission.mode == MissionMode.CLASSIC
            or mission.stopped or mission.paused
        ):
            return

        tracked.repeats.reset()
        title = self._title_for(tracked.context_id)
        tool_name = tracked.last_tool_name
        target = tracked.last_tool_target
        self._stuck[mission.mission_id] = MissionStuck(
            reason=MissionStuckReason.REPEATING, count=count, agent_title=title, tool_name=tool_name,
            tool_target=target
        )
        tracked.transcript.cancel_current_tasks(notify=False)
        tracked.state = MissionAgentState.IDLE
        tracked.tool_name = ""
        tracked.tool_target = ""
        self._hold(mission)
        if self._is_lead(mission, tracked):
            self._set_active(mission, False)

        self._record(MissionActivityKind.LOOP_DETECTED, title, tool_name, mission.mission_id, more=target)
        repeated = f"{tool_name} {target}".strip()
        self._mindspace.add_interaction(
            MindspaceLogLevel.WARN,
            f"Mission Control paused mission '{mission.title}': {title} repeated '{repeated}' {count} times "
            "with the same result",
            context=self._mindspace.conversation_log_context(tracked.conversation)
        )

    def _set_active(self, mission: Mission, active: bool) -> None:
        """Record whether a mission is working, saving only when that changes."""
        if active:
            self._interrupted.discard(mission.mission_id)
            self._working_since.setdefault(mission.mission_id, datetime.now(timezone.utc))

        else:
            self._working_since.pop(mission.mission_id, None)

        if mission.active != active:
            mission.active = active
            self._save(mission)

    def handle_turn_started(self, tracked: _TrackedConversation) -> None:
        """Record that a conversation began a turn."""
        mission_id = self._members.get(tracked.context_id)
        if mission_id is not None:
            self._record(MissionActivityKind.TURN_STARTED, self._title_for(tracked.context_id), "", mission_id)
            mission = self._missions.get(mission_id)
            if mission is not None:
                self._set_active(mission, True)
                self._note_helper_working(mission, tracked, True)

        self._notify()

    def _note_helper_working(self, mission: Mission, tracked: _TrackedConversation, working: bool) -> None:
        """
        Keep with the mission which of its helpers are part way through a turn.

        A turn cut short by Humbug closing never finishes, so the helper stays listed, and the
        lead is told about it when the mission is resumed.
        """
        if self._is_lead(mission, tracked):
            return

        session = self._mindspace.get_mindspace_relative_path(tracked.transcript.path()) or tracked.transcript.path()
        if working == (session in mission.working_helpers):
            return

        if working:
            mission.working_helpers.append(session)

        else:
            mission.working_helpers.remove(session)

        self._save(mission)

    def handle_turn_finished(self, tracked: _TrackedConversation, failed: bool) -> None:
        """Record that a conversation finished a turn, successfully or not."""
        self._approvals.forget(tracked.context_id)
        mission_id = self._members.get(tracked.context_id)
        if mission_id is not None:
            mission = self._missions.get(mission_id)
            retrying = failed and mission is not None and self._is_lead(mission, tracked) and (
                self._consider_recovery(mission, tracked)
            )

            # A failure that is about to be retried is not reported as an error: the feed says it
            # will be tried again instead.  Neither is a turn the user's pause cut short.
            paused = failed and mission is not None and mission.paused
            if paused:
                tracked.state = MissionAgentState.IDLE

            if not retrying and not paused:
                kind = MissionActivityKind.ERROR if failed else MissionActivityKind.TURN_FINISHED
                self._record(kind, self._title_for(tracked.context_id), "", mission_id)

            if mission is not None:
                # A helper that failed has told its parent so; only one cut off part way has not.
                self._note_helper_working(mission, tracked, False)

            if not failed and mission is not None and self._is_lead(mission, tracked):
                # The AI service answered, so a later failure starts its automatic retries afresh.
                self._recovery_attempts.pop(mission_id, None)
                self._consider_continuing(mission)

                # Unless it is about to carry on, or its helpers are still at work and will wake it, the
                # mission is now waiting for the user.  A failed turn leaves the mission marked active:
                # that is also what happens when Humbug closes mid-turn, so the mission can be resumed later.
                if mission_id not in self._scheduled_continues and not self._members_working(mission):
                    self._set_active(mission, False)

        self._notify()

    def _can_continue(self, mission: Mission, decisions: list[MissionDecision] | None = None) -> bool:
        """
        Return True if the lead should be asked to carry on with a mission by itself.

        It is not asked when the mission is stopped or finished, when there is no
        plan (the lead answered rather than taking on work), when a step is
        blocked on the user, when an approval is waiting, or while any of the
        mission's conversations is still working.

        Args:
            mission: Mission to check
            decisions: Decisions already computed for this operation, or None to compute them
        """
        if not self._started or mission.stopped or not mission.tasks or mission.is_complete():
            return False

        if mission.mission_id in self._interrupted or mission.mode == MissionMode.CLASSIC or mission.paused:
            return False

        if self._awaiting_plan_approval(mission):
            return False

        if any(task.status == MissionTaskStatus.BLOCKED for task in mission.tasks):
            return False

        live = decisions if decisions is not None else self.decisions()
        if any(d.mission_id == mission.mission_id for d in live):
            return False

        lead = self._lead_for(mission)
        if lead is None:
            return False

        return not self._members_working(mission)

    def _members_working(self, mission: Mission) -> bool:
        """
        Return True if any of a mission's conversations is working or waiting for approval.

        A lead that has ended its turn while helpers it delegated to in the background are
        still at work is waiting for them: their reports wake it, so it is not asked to
        continue, and the mission is still working.
        """
        return any(
            tracked.current_state() in (
                MissionAgentState.THINKING, MissionAgentState.WORKING, MissionAgentState.WAITING_FOR_APPROVAL
            )
            for tracked in self._tracked.values()
            if self._members.get(tracked.context_id) == mission.mission_id
        )

    def _consider_continuing(self, mission: Mission) -> None:
        """Schedule an automatic continue after the lead's turn, unless the mission has stalled."""
        mission_id = mission.mission_id
        if mission_id in self._scheduled_continues or not self._can_continue(mission):
            return

        if self._checks_failing(mission):
            # The lead says it is done but a check fails: it is sent back to fix it, a few times at most.
            if mission.check_rounds >= MAX_CHECK_ROUNDS:
                if self._stuck.get(mission_id) is None:
                    self._stuck[mission_id] = MissionStuck(
                        reason=MissionStuckReason.CHECKS_FAILING, count=MAX_CHECK_ROUNDS
                    )
                    self._record(MissionActivityKind.AUTO_PAUSED, mission.title, "", mission_id)

                return

            self._scheduled_continues[mission_id] = asyncio.get_running_loop().call_later(
                AUTO_CONTINUE_DELAY_SECONDS, self._start_continue, mission_id
            )
            return

        completed = mission.completed_count()
        if completed > self._completed_at_last_continue.get(mission_id, -1):
            self._continues_without_progress[mission_id] = 0
            self._stuck.pop(mission_id, None)

        attempts = self._continues_without_progress.get(mission_id, 0)
        if attempts >= MAX_CONTINUES_WITHOUT_PROGRESS:
            if attempts == MAX_CONTINUES_WITHOUT_PROGRESS:
                self._continues_without_progress[mission_id] = attempts + 1
                self._stuck[mission_id] = MissionStuck(
                    reason=MissionStuckReason.NO_PROGRESS, count=MAX_CONTINUES_WITHOUT_PROGRESS
                )
                self._record(
                    MissionActivityKind.AUTO_PAUSED, mission.title, str(MAX_CONTINUES_WITHOUT_PROGRESS), mission_id
                )

            return

        self._scheduled_continues[mission_id] = asyncio.get_running_loop().call_later(
            AUTO_CONTINUE_DELAY_SECONDS, self._start_continue, mission_id
        )

    @staticmethod
    def _checks_failing(mission: Mission) -> bool:
        """Return True if the lead has reported a mission's work done while one of its done checks has not passed."""
        return bool(mission.done_checks) and mission.plan_finished() and mission.goal_met and not mission.checks_passed()

    @staticmethod
    def _failing_checks(mission: Mission) -> str:
        """List the done checks that have not passed, with what the lead last saw of each."""
        lines = []
        for index, check in enumerate(mission.done_checks):
            result = mission.check_results[index] if index < len(mission.check_results) else None
            if result is None:
                lines.append(f"- {check} (not reported)")

            elif not result.passed:
                lines.append(f"- {check}" + (f": {result.evidence}" if result.evidence else ""))

        return "\n".join(lines)

    def _cancel_continue(self, mission_id: str) -> None:
        """Cancel an automatic continue that has not happened yet."""
        handle = self._scheduled_continues.pop(mission_id, None)
        if handle is not None:
            handle.cancel()

    def _start_continue(self, mission_id: str) -> None:
        """Run a scheduled automatic continue."""
        self._scheduled_continues.pop(mission_id, None)
        self._run_task(self._continue_mission(mission_id), mission_id)

    async def _continue_mission(self, mission_id: str) -> None:
        """Ask a mission's lead to carry on, if that is still appropriate."""
        mission = self._missions.get(mission_id)
        if mission is None or not self._can_continue(mission):
            return

        lead = self._lead_for(mission)
        if lead is None:
            return

        checking = self._checks_failing(mission)
        if not checking:
            self._continues_without_progress[mission_id] = self._continues_without_progress.get(mission_id, 0) + 1
            self._completed_at_last_continue[mission_id] = mission.completed_count()

        self._record(MissionActivityKind.AUTO_CONTINUED, mission.title, "", mission_id)
        self._mindspace.add_interaction(
            MindspaceLogLevel.INFO,
            f"Mission Control asked the lead of mission '{mission.title}' to continue",
            context=self._mindspace.conversation_log_context(lead.conversation)
        )
        # A finished plan whose goal is not yet met needs its next part planned, not its next task done,
        # and one reported done while a check fails needs that check fixed.
        if mission.plan_edited():
            # The user changed the plan while the mission was paused, so the lead carries on from that.
            message = _PLAN_CHANGED_MESSAGE.format(self._take_plan_changes(mission))

        elif checking:
            message = _CHECKS_FAILED_MESSAGE.format(self._failing_checks(mission))

        else:
            message = _CONTINUE_TO_GOAL_MESSAGE if mission.plan_finished() else _CONTINUE_MESSAGE

        await lead.transcript.submit_message(MISSION_REQUESTER, message)
        self._notify()

    def handle_tool_used(self, tracked: _TrackedConversation, tool_name: str) -> None:
        """Record that a conversation called a tool."""
        mission_id = self._members.get(tracked.context_id)
        if mission_id is not None:
            self._record(
                MissionActivityKind.TOOL_USED, self._title_for(tracked.context_id), tool_name, mission_id,
                more=tracked.tool_target
            )

        self._notify()

    def _expect_message(self, context_id: str, text: str) -> None:
        """Note a message Mission Control is about to send for the user, so it is not recorded twice."""
        self._expected_messages.setdefault(context_id, []).append(text)

    def _record_user_message(self, tracked: _TrackedConversation, message: AIMessage) -> None:
        """Record a message the user typed into one of a mission's conversations."""
        mission_id = self._members.get(tracked.context_id)
        text = message.content.strip()
        if mission_id is None or not text or message.user_name or message.tool_results:
            return

        # A message typed while the AI is busy is queued, then sent again later, so each text is
        # recorded once.  Messages Mission Control sent for the user are already in the feed.
        seen = self._seen_user_messages.setdefault(tracked.context_id, [])
        if text in seen:
            return

        seen.append(text)
        del seen[:-_SEEN_MESSAGE_COUNT]
        expected = self._expected_messages.get(tracked.context_id, [])
        if message.content in expected:
            expected.remove(message.content)
            return

        self._record(
            MissionActivityKind.USER_MESSAGE, self._title_for(tracked.context_id), _excerpt(text), mission_id,
            more=text
        )

    def handle_message_completed(self, tracked: _TrackedConversation, message: AIMessage) -> None:
        """Clear answered decisions, note what the user typed and pick up plan updates from the lead."""
        if message.source in (AIMessageSource.USER, AIMessageSource.USER_QUEUED):
            self._record_user_message(tracked, message)

        if message.source == AIMessageSource.TOOL_RESULT and message.tool_results:
            self._watch_for_repeats(tracked, message)

        if message.usage is not None and message.completed:
            self._count_tokens(tracked, message)

        if self._approvals.clear_answered(tracked.context_id, message.id):
            if tracked.state == MissionAgentState.WAITING_FOR_APPROVAL:
                tracked.state = MissionAgentState.WORKING

        mission_id = self._members.get(tracked.context_id)
        if mission_id is not None and message.source == AIMessageSource.AI:
            mission = self._missions.get(mission_id)
            if mission is not None and self._is_lead(mission, tracked):
                self._apply_plan(mission, message.content, announce=True)

        self._notify()

    def _note_conversation(self, mission: Mission, tracked: _TrackedConversation) -> None:
        """Remember that a conversation took part in a mission, so its file changes count as the mission's."""
        conversation_id = tracked.conversation.conversation_id()
        if conversation_id and conversation_id not in mission.conversation_ids:
            mission.conversation_ids.append(conversation_id)
            self._save(mission)

    def _change_paths(self, tool_call: AIToolCall) -> tuple[str, ...]:
        """Return the files, relative to the mindspace, a tool call would change."""
        paths = []
        for name in _CHANGE_PATH_ARGUMENTS:
            value = tool_call.arguments.get(name)
            if not isinstance(value, str) or not value.strip():
                continue

            try:
                absolute = self._mindspace.get_absolute_path(value.strip())
                paths.append(os.path.normpath(self._mindspace.resolve_tool_path(absolute)[1]))

            except MindspaceError:
                continue

        return tuple(paths)

    def _file_holder(self, mission_id: str, paths: tuple[str, ...]) -> tuple[Mission, str] | None:
        """
        Return another unfinished mission one of these files is locked to, and the file.

        A mission holds a file it changed while the file is still as the mission left it,
        until the mission finishes, stops or fails.

        Args:
            mission_id: The mission asking to change the files
            paths: The files, relative to the mindspace
        """
        wanted = {os.path.normpath(path) for path in paths}
        for other in self._missions.values():
            if other.mission_id == mission_id or not other.conversation_ids:
                continue

            if self._status_for(other) in _FINISHED_STATUSES:
                continue

            for change in self._read_file_changes(other)[0]:
                if change.state == MissionFileChangeState.CURRENT and os.path.normpath(change.path) in wanted:
                    return other, change.path

        return None

    def _others_in_progress(self, mission_id: str) -> bool:
        """Return whether a mission other than this one is unfinished and has not been put away."""
        return any(
            other.mission_id != mission_id and not other.archived and self._status_for(other) not in _FINISHED_STATUSES
            for other in self._missions.values()
        )

    def file_changes(self, mission_id: str) -> list[MissionFileChange]:
        """
        Return the files a mission's conversations changed in its current round of work, newest first.

        A round starts with the mission and again each time a follow-up or the next part of the goal
        starts new work; earlier rounds' changes are not listed.

        Only changes made through Humbug's own tools are recorded, so a change a command run
        in the terminal made is not listed.  A file the mission wrote but left with the same
        lines it started with is not listed either, because there is nothing in it to review.

        Args:
            mission_id: The mission
        """
        mission = self._missions.get(mission_id)
        if mission is None or not mission.conversation_ids:
            return []

        return self._read_file_changes(mission)[0]

    def _read_file_changes(self, mission: Mission) -> tuple[list[MissionFileChange], dict[str, list[JournalEntry]]]:
        """Read a mission's file changes in its current round from the journal, unless nothing has changed since the last read."""
        journal = self._mindspace.file_journal()
        newest = journal.newest_sequence()
        start = max(mission.journal_from, mission.round_journal_from)
        key = (newest, start, len(mission.conversation_ids) + len(mission.undone_paths))
        cached = self._file_changes.get(mission.mission_id)
        if cached is not None and cached[0] == key:
            return cached[1], cached[2]

        if start:
            entries = journal.entries_from(start, max(0, newest - start + 1))

        else:
            entries = journal.entries_since(datetime.fromisoformat(mission.created_at))

        ids = set(mission.conversation_ids)
        mine: dict[str, list[JournalEntry]] = {}
        newest_entry: dict[str, JournalEntry] = {}
        for entry in entries:
            newest_entry[entry.path] = entry
            if entry.conversation in ids:
                mine.setdefault(entry.path, []).append(entry)

        changes = []
        for path, path_entries in mine.items():
            first, last = path_entries[0], path_entries[-1]
            if not first.existed_before:
                kind = MissionFileChangeKind.CREATED

            elif last.post_image_hash is None and not last.post_image_is_directory:
                kind = MissionFileChangeKind.DELETED

            else:
                kind = MissionFileChangeKind.MODIFIED

            changed_since = newest_entry[path] is not last
            if not changed_since and path in mission.undone_paths:
                # The mission has changed the file again since its earlier changes were undone.
                mission.undone_paths.remove(path)
                self._save(mission)

            if not changed_since:
                state = MissionFileChangeState.CURRENT

            elif path in mission.undone_paths:
                state = MissionFileChangeState.UNDONE

            else:
                state = MissionFileChangeState.CHANGED_SINCE

            if kind == MissionFileChangeKind.MODIFIED and first.pre_image_hash == last.post_image_hash:
                continue

            added, removed = self._line_counts(first, last, state == MissionFileChangeState.CURRENT)
            if kind == MissionFileChangeKind.MODIFIED and added == 0 and removed == 0:
                continue

            changes.append(MissionFileChange(
                path, kind, len(path_entries), state, last.timestamp, added, removed,
                first.sequence if first.pre_image_hash is not None else None,
            ))

        changes.sort(key=lambda change: change.changed_at, reverse=True)
        key = (newest, start, len(mission.conversation_ids) + len(mission.undone_paths))
        self._file_changes[mission.mission_id] = (key, changes, mine)
        return changes, mine

    def _line_counts(
        self, first: JournalEntry, last: JournalEntry, still_current: bool
    ) -> tuple[int | None, int | None]:
        """
        Count the lines a mission added to and removed from a file, from its first change to its last.

        Args:
            first: The mission's first change to the file
            last: The mission's last change to the file
            still_current: Whether the file is still as the mission left it

        Returns:
            The lines added and removed, or (None, None) when they cannot be counted
        """
        versions = self._mission_versions(first, last, still_current)
        if versions is None:
            return None, None

        old_lines, new_lines = versions
        added = removed = 0
        for line in difflib.unified_diff(old_lines, new_lines, lineterm="", n=0):
            if line.startswith("+") and not line.startswith("+++"):
                added += 1

            elif line.startswith("-") and not line.startswith("---"):
                removed += 1

        return added, removed

    def file_diff(self, mission_id: str, path: str) -> MissionFileDiff | None:
        """
        Return what a mission did to a file, line by line, the way a code review shows a change.

        Each change comes with a few unchanged lines around it, and the unchanged lines between
        changes are left out and counted.  The diff is between the file before the mission and
        the file as the mission left it, so it never shows someone else's later edits.

        Args:
            mission_id: The mission
            path: The file, relative to the mindspace

        Returns:
            The diff, or None when the mission did not change the file, or the file is not text,
            is too large, or its versions are no longer held
        """
        mission = self._missions.get(mission_id)
        if mission is None or not mission.conversation_ids:
            return None

        changes, entries = self._read_file_changes(mission)
        change = next((c for c in changes if c.path == path), None)
        if change is None:
            return None

        path_entries = entries[path]
        versions = self._mission_versions(
            path_entries[0], path_entries[-1], change.state == MissionFileChangeState.CURRENT
        )
        if versions is None:
            return None

        old_lines, new_lines = versions
        lines: list[MissionFileDiffLine] = []
        shown_to = 0

        def unchanged(old_end: int, new_end: int) -> None:
            """Show the unchanged lines up to a point, folded into a gap unless there are only a few."""
            skipped = old_end - shown_to
            if skipped > _MAX_UNFOLDED_GAP:
                lines.append(MissionFileDiffLine(MissionFileDiffLineKind.GAP, "", skipped=skipped))
                return

            for offset in range(skipped):
                lines.append(MissionFileDiffLine(
                    MissionFileDiffLineKind.CONTEXT, old_lines[shown_to + offset],
                    shown_to + offset + 1, new_end - skipped + offset + 1,
                ))

        matcher = difflib.SequenceMatcher(None, old_lines, new_lines, autojunk=False)
        for group in matcher.get_grouped_opcodes(_DIFF_CONTEXT_LINES):
            unchanged(group[0][1], group[0][3])

            for tag, old_start, old_end, new_start, new_end in group:
                if tag == "equal":
                    for offset in range(old_end - old_start):
                        lines.append(MissionFileDiffLine(
                            MissionFileDiffLineKind.CONTEXT, old_lines[old_start + offset],
                            old_start + offset + 1, new_start + offset + 1,
                        ))

                    continue

                for number in range(old_start, old_end):
                    lines.append(MissionFileDiffLine(
                        MissionFileDiffLineKind.REMOVED, old_lines[number], old_number=number + 1
                    ))

                for number in range(new_start, new_end):
                    lines.append(MissionFileDiffLine(
                        MissionFileDiffLineKind.ADDED, new_lines[number], new_number=number + 1
                    ))

            shown_to = group[-1][2]

        if lines and shown_to < len(old_lines):
            unchanged(len(old_lines), len(new_lines))

        return MissionFileDiff(lines[:_MAX_DIFF_LINES], max(0, len(lines) - _MAX_DIFF_LINES))

    def _mission_versions(
        self, first: JournalEntry, last: JournalEntry, still_current: bool
    ) -> tuple[list[str], list[str]] | None:
        """
        Return a file's lines before a mission changed it and as the mission left it.

        The file as it was before the mission is the version the journal holds.  The file as the
        mission left it is the journal's copy when it has one, or the file itself while nothing
        has changed it since, so someone else's later edits are never taken for the mission's.

        Args:
            first: The mission's first change to the file
            last: The mission's last change to the file
            still_current: Whether the file is still as the mission left it

        Returns:
            The lines before and after, or None when the file is not text, is too large to compare
            quickly, or its versions are no longer held
        """
        journal = self._mindspace.file_journal()
        try:
            before = journal.pre_image(first) if first.existed_before else b""
            after = journal.post_image(last) if last.post_image_hash is not None else b""
            if after is None and still_current:
                with open(os.path.join(self._mindspace.mindspace_path(), last.path), "rb") as handle:
                    after = handle.read(_MAX_COUNTED_BYTES + 1)

        except OSError:
            return None

        if before is None or after is None or b"\0" in before or b"\0" in after:
            return None

        if len(before) > _MAX_COUNTED_BYTES or len(after) > _MAX_COUNTED_BYTES:
            return None

        return before.decode("utf-8", errors="replace").splitlines(), after.decode("utf-8", errors="replace").splitlines()

    def undo_file_changes(self, mission_id: str, path: str | None = None) -> list[str]:
        """
        Put files back as they were before a mission changed them.

        Only files whose newest change is still the mission's are undone: a file something
        else has changed since is left alone, as the Journal panel would leave it.

        Args:
            mission_id: The mission
            path: The one file to put back, or None for every file the mission changed in its current round

        Returns:
            What could not be undone, one line for each file

        Raises:
            MissionError: If there is no such mission
        """
        mission = self._missions.get(mission_id)
        if mission is None:
            raise MissionError("There is no such mission")

        changes, entries = self._read_file_changes(mission)
        targets = [
            change.path for change in changes
            if change.state == MissionFileChangeState.CURRENT and (path is None or change.path == path)
        ]
        if not targets:
            return []

        result = self._mindspace.revert_journal_entries([entry for target in targets for entry in entries[target]])
        reverted = result.reverted_paths()
        mission.undone_paths.extend(p for p in reverted if p not in mission.undone_paths)
        self._save(mission)
        if reverted:
            self._record(MissionActivityKind.FILES_UNDONE, mission.title, str(len(reverted)), mission_id)
            self._mindspace.add_interaction(
                MindspaceLogLevel.INFO,
                f"Human undid mission '{mission.title}' changes to: {', '.join(reverted)}"
            )

        self._notify()
        return [
            f"{outcome.path}: {outcome.detail or outcome.status.value}" for outcome in result.failed_outcomes()
        ]

    def _count_tokens(self, tracked: _TrackedConversation, message: AIMessage) -> None:
        """Add the tokens a reply used to the mission whose conversation gave it."""
        mission_id = self._members.get(tracked.context_id)
        mission = self._missions.get(mission_id) if mission_id is not None else None
        usage = message.usage
        if mission is None or usage is None:
            return

        counted = self._counted_messages.setdefault(mission.mission_id, deque(maxlen=_COUNTED_MESSAGES))
        if message.id in counted:
            return

        counted.append(message.id)
        mission.input_tokens += max(0, usage.prompt_tokens)
        mission.output_tokens += max(0, usage.completion_tokens)
        self._save(mission)
        if (
            mission.over_budget() and mission.mode == MissionMode.AUTONOMOUS and not mission.paused
            and not mission.stopped
        ):
            self._pause_for_tokens(mission)

    def _pause_for_tokens(self, mission: Mission) -> None:
        """
        Pause a mission that has used the tokens the user allowed it, stopping its work where it is.

        It waits for the user to raise the limit or remove it; nothing more is spent until they do.
        """
        self._hold(mission)
        self._set_active(mission, False)
        for tracked in list(self._tracked.values()):
            if self._members.get(tracked.context_id) == mission.mission_id:
                tracked.transcript.cancel_current_tasks(notify=False)
                tracked.state = MissionAgentState.IDLE
                tracked.tool_name = ""
                tracked.tool_target = ""

        used = mission.tokens_used()
        self._record(MissionActivityKind.TOKEN_LIMIT_REACHED, mission.title, str(mission.token_budget), mission.mission_id)
        self._mindspace.add_interaction(
            MindspaceLogLevel.WARN,
            f"Mission Control paused mission '{mission.title}': it used {used} tokens of its "
            f"{mission.token_budget} token limit"
        )
        self._notify()

    def extend_token_budget(self, mission_id: str, extra: int) -> None:
        """
        Let a mission use more tokens, and carry it on if it was waiting for them.

        The extra tokens are counted from what the mission has used, if that is already past its limit.

        Args:
            mission_id: Mission to give more tokens to
            extra: How many more tokens it may use

        Raises:
            MissionError: If there is no such mission, or the extra is not a positive number of tokens
        """
        mission = self._missions.get(mission_id)
        if mission is None:
            raise MissionError("There is no such mission")

        if extra <= 0:
            raise MissionError("Enter how many more tokens the mission may use")

        mission.token_budget = max(mission.token_budget, mission.tokens_used()) + extra
        self._token_budget_changed(mission, f"Human raised the token limit of mission '{mission.title}' to "
                                            f"{mission.token_budget}")

    def remove_token_budget(self, mission_id: str) -> None:
        """
        Take away a mission's token limit, and carry it on if it was waiting because of it.

        Args:
            mission_id: Mission to remove the limit from

        Raises:
            MissionError: If there is no such mission
        """
        mission = self._missions.get(mission_id)
        if mission is None:
            raise MissionError("There is no such mission")

        mission.token_budget = 0
        self._token_budget_changed(mission, f"Human removed the token limit of mission '{mission.title}'")

    def _token_budget_changed(self, mission: Mission, log_text: str) -> None:
        """Record a change to a mission's token limit, and carry the mission on if the limit was all that held it."""
        self._save(mission)
        self._record(
            MissionActivityKind.TOKEN_LIMIT_CHANGED, mission.title, str(mission.token_budget), mission.mission_id
        )
        self._mindspace.add_interaction(MindspaceLogLevel.INFO, log_text)
        if mission.paused and not mission.stopped:
            self.unpause_mission(mission.mission_id)
            return

        self._notify()

    def handle_approval_required(
        self,
        tracked: _TrackedConversation,
        message: AIMessage | None,
        tool_call: AIToolCall,
        reason: str,
        context: str | None,
        destructive: bool,
        kind: AIToolApprovalKind
    ) -> None:
        """Add a conversation's approval request to the decision inbox, and have it reviewed if allowed."""
        self._approvals.handle_approval_required(tracked, message, tool_call, reason, context, destructive, kind)

    def set_auto_approve(self, mission_id: str, level: AutoApproveLevel) -> None:
        """
        Choose which of a mission's approval requests an AI reviewer may approve without the user.

        Requests already waiting are reviewed straight away under the new level.

        Args:
            mission_id: Mission to change
            level: The new level

        Raises:
            MissionError: If there is no such mission
        """
        mission = self._missions.get(mission_id)
        if mission is None:
            raise MissionError("There is no such mission")

        self._approvals.set_auto_approve(mission, level)

    def handle_standing_approval_used(self, tracked: _TrackedConversation, reason: str) -> None:
        """Note in the feed that a conversation's standing approval resolved a file change."""
        mission_id = self._members.get(tracked.context_id)
        if mission_id is None:
            return

        self._record(
            MissionActivityKind.REVERSIBLE_APPROVED, self._title_for(tracked.context_id),
            tracked.tool_name or _excerpt(reason), mission_id, more=reason
        )
        self._notify()

    def _on_context_opened(self, info: ContextInfo, _is_ephemeral: bool, requester_id: str) -> None:
        """Note conversations delegated from a mission conversation, then resynchronise."""
        if info.context_type != "conversation":
            return

        mission_id = self._mission_of_requester(requester_id)
        if mission_id is not None and info.context_id not in self._members:
            self._members[info.context_id] = mission_id
            self._record(MissionActivityKind.AGENT_JOINED, info.title, "", mission_id)

        self._schedule_sync()

    def _on_context_closed(self, _context_id: str) -> None:
        """Resynchronise after a context closes."""
        self._schedule_sync()

    def _on_context_updated(self, info: ContextInfo) -> None:
        """Refresh listeners when a conversation's title changes."""
        if info.context_id in self._tracked:
            self._notify()

    def _schedule_sync(self) -> None:
        """
        Resynchronise once the current registry change has finished.

        A conversation tab registers its model after the registry announces the
        context, so synchronising immediately could miss it.
        """
        if self._sync_scheduled:
            return

        self._sync_scheduled = True
        asyncio.get_running_loop().call_soon(self._run_scheduled_sync)

    def _run_scheduled_sync(self) -> None:
        """Run a scheduled resynchronisation."""
        self._sync_scheduled = False
        if self._started:
            self._sync()

    def _transcript_for(self, context_id: str) -> AITranscriptConversation | None:
        """Return the transcript behind a conversation context, if it has one yet."""
        context = self._registry.get_model(context_id, ConversationContext)
        if context is not None:
            return context.ai_transcript_conversation()

        return self._registry.get_model(context_id, AITranscriptConversation)

    def _sync(self) -> None:
        """Match tracked conversations to the conversations currently open."""
        open_transcripts: dict[str, AITranscriptConversation] = {}
        for info in self._registry.list_all():
            if info.context_type != "conversation":
                continue

            transcript = self._transcript_for(info.context_id)
            if transcript is not None:
                open_transcripts[info.context_id] = transcript

        for context_id in list(self._tracked):
            if context_id.startswith(_HEADLESS_PREFIX):
                continue

            transcript = open_transcripts.get(context_id)
            tracked = self._tracked[context_id]
            if transcript is None or transcript.inner_conversation() is not tracked.conversation:
                tracked.detach()
                del self._tracked[context_id]
                self._approvals.forget(context_id)
                if transcript is None:
                    self._members.pop(context_id, None)

        lead_paths = {
            os.path.normpath(self._mindspace.get_absolute_path(mission.lead_path)): mission.mission_id
            for mission in self._missions.values()
        }
        for context_id, transcript in open_transcripts.items():
            lead_mission_id = lead_paths.get(os.path.normpath(transcript.path()))
            if lead_mission_id is not None:
                lead_mission = self._missions[lead_mission_id]
                if lead_mission.mode == MissionMode.AUTONOMOUS:
                    # The user opened the conversation of an autonomous mission as a tab.
                    self._take_over_by_tab(lead_mission)

                if context_id not in self._members:
                    self._members[context_id] = lead_mission_id

                continue

        delegators: dict[str, str] = {}
        for context_id, owner_id in self._members.items():
            owner = self._tracked.get(context_id)
            if owner is None:
                continue

            for message in owner.transcript.get_conversation_history().get_messages():
                delegators[message.id] = owner_id

        for context_id, transcript in open_transcripts.items():
            if context_id in self._members:
                continue

            child_mission_id = self._mission_for_child(transcript, delegators)
            if child_mission_id is not None:
                self._members[context_id] = child_mission_id
                self._record(
                    MissionActivityKind.AGENT_JOINED, self._title_for(context_id), "", child_mission_id
                )

        for context_id, transcript in open_transcripts.items():
            if context_id in self._tracked:
                continue

            tracked = _TrackedConversation(self, context_id, transcript)
            self._tracked[context_id] = tracked
            request = tracked.conversation.pending_tool_authorization()
            if request is not None:
                tracked.state = MissionAgentState.WAITING_FOR_APPROVAL
                self._approvals.add_decision(
                    tracked, request.message, request.tool_call, request.reason,
                    request.context, request.destructive, request.kind
                )

        for tracked in self._tracked.values():
            mission_id = lead_paths.get(os.path.normpath(tracked.transcript.path()))
            mission = self._missions.get(mission_id) if mission_id is not None else None
            if mission is not None:
                self._refresh_plan_from_history(mission, tracked)

            member_of = self._missions.get(self._members.get(tracked.context_id, ""))
            if member_of is not None:
                self._note_conversation(member_of, tracked)

        self._notify()

    def _refresh_plan_from_history(self, mission: Mission, tracked: _TrackedConversation) -> None:
        """Pick up the latest plan the lead reported, including while it was not observed."""
        for message in reversed(tracked.transcript.get_conversation_history().get_messages()):
            if message.source != AIMessageSource.AI:
                continue

            if parse_mission_plan(message.content) is not None:
                self._apply_plan(mission, message.content, announce=False)
                return

    def _apply_plan(self, mission: Mission, text: str, announce: bool) -> None:
        """Update a mission from a plan block in the lead's message, if there is one."""
        plan = parse_mission_plan(text)
        if plan is None:
            return

        if mission.history and not mission.tasks and (
            [t.to_dict() for t in plan.tasks] == [t.to_dict() for t in mission.history[-1].tasks]
        ):
            # The lead repeated the plan that was just moved to history; it is not new work.
            return

        starts_new_work = any(
            task.status not in (MissionTaskStatus.COMPLETED, MissionTaskStatus.STOPPED)
            and task.task_id not in mission.stopped_tasks and task.task_id not in mission.skipped_tasks
            for task in plan.tasks
        )
        if mission.plan_finished() and starts_new_work:
            # New unfinished work after the plan was done, for a follow-up or the next part of the
            # same goal: the finished plan becomes history, with
            # the lead's report on it.  If the user followed up, that report was kept when they did and
            # their message is what the new plan answers; otherwise the lead started the work itself
            # and its report is the message before the new plan.
            report = mission.report or self._latest_lead_message(mission, excluding=text)[0]
            follow_up = mission.follow_up
            self._archive_plan(mission, report)
            mission.request = follow_up

        if mission.reviewed_order:
            position = {task.task_id: index for index, task in enumerate(mission.tasks)}
            if sorted(task.task_id for task in plan.tasks) == sorted(position):
                # The same steps the user rearranged, before the lead has been told: their order stands,
                # with whatever progress the lead reports.
                plan.tasks.sort(key=lambda task: position[task.task_id])

            else:
                # The lead has other steps now, so the user's changes to the old ones go.
                mission.skipped_tasks = list(mission.reviewed_skipped)
                mission.reviewed_order = []
                mission.reviewed_skipped = []

        for task in plan.tasks:
            if task.task_id in mission.stopped_tasks or task.task_id in mission.skipped_tasks:
                task.status = MissionTaskStatus.STOPPED

        new_tasks = [task.to_dict() for task in plan.tasks]
        old_tasks = [task.to_dict() for task in mission.tasks]
        # A name the user chose is kept; the lead's title only names missions the user has not renamed.
        title = mission.title if mission.title_locked else _fit_title(plan.title or mission.title, _MAX_CHOSEN_TITLE_LENGTH)
        summary = plan.summary or mission.summary
        checks = plan.checks if plan.checks is not None else mission.check_results
        next_steps = plan.next_steps if plan.next_steps is not None else mission.next_steps
        if (new_tasks, title, summary, plan.goal_met, checks, next_steps) == (
            old_tasks, mission.title, mission.summary, mission.goal_met, mission.check_results, mission.next_steps
        ):
            return

        mission.tasks = plan.tasks
        mission.goal_met = plan.goal_met
        mission.check_results = list(checks)
        mission.next_steps = list(next_steps)
        mission.title = title
        mission.summary = summary
        if announce and mission.done_checks and mission.goal_met and mission.plan_finished():
            # Each time the lead says the work is done, its checks either all passed or sent it back.
            if mission.checks_passed():
                self._record(
                    MissionActivityKind.CHECKS_PASSED, mission.title, str(len(mission.done_checks)), mission.mission_id
                )

            else:
                mission.check_rounds += 1
                failing = sum(
                    1 for index in range(len(mission.done_checks))
                    if index >= len(mission.check_results) or not mission.check_results[index].passed
                )
                self._record(MissionActivityKind.CHECKS_FAILED, mission.title, str(failing), mission.mission_id)

        self._save(mission)
        if announce:
            self._record(MissionActivityKind.PLAN_UPDATED, mission.title, "", mission.mission_id)

    def _archive_plan(self, mission: Mission, report: str) -> None:
        """
        Move a mission's finished plan into its history, so new work starts from an empty plan.

        Args:
            mission: Mission whose plan is finished
            report: The lead's final report on the plan, kept with it as an earlier result
        """
        if not mission.tasks:
            return

        mission.history.append(self._finished_phase(mission, report, datetime.now(timezone.utc).isoformat()))
        # The new round's file changes start where the user asked for it, or here when the lead went on by itself.
        mission.round_journal_from = (
            mission.follow_up_journal_from or self._mindspace.file_journal().newest_sequence() + 1
        )
        mission.follow_up_journal_from = 0
        mission.round_tokens_from = mission.follow_up_tokens_from or mission.tokens_used()
        mission.follow_up_tokens_from = 0
        mission.tasks = []
        mission.stopped_tasks = []
        mission.follow_up = ""
        mission.report = ""
        mission.check_results = []
        mission.check_rounds = 0
        mission.next_steps = []
        mission.skipped_tasks = []
        mission.reviewed_order = []
        self._continues_without_progress.pop(mission.mission_id, None)
        self._completed_at_last_continue.pop(mission.mission_id, None)
        self._save(mission)
        self._record(MissionActivityKind.PLAN_ARCHIVED, mission.title, "", mission.mission_id)

    def _save(self, mission: Mission) -> None:
        """Persist a mission, logging rather than raising if the write fails."""
        try:
            self._store.save(mission)

        except MissionError as e:
            self._logger.warning("Could not save mission '%s': %s", mission.mission_id, e)

    def _lead_for(self, mission: Mission) -> _TrackedConversation | None:
        """
        Return the tracked lead conversation of a mission.

        An autonomous mission's lead is loaded from its transcript the first time
        it is needed; a classic mission's lead is only available while its tab is open.
        """
        if mission.mode == MissionMode.AUTONOMOUS:
            tracked = self._tracked.get(_HEADLESS_PREFIX + mission.mission_id)
            if tracked is None and self._started:
                tracked = self._load_headless(mission)

            return tracked

        for context_id, tracked in self._tracked.items():
            if not context_id.startswith(_HEADLESS_PREFIX) and self._is_lead(mission, tracked):
                return tracked

        return None

    def _attach_headless(self, mission: Mission, transcript: AITranscriptConversation) -> _TrackedConversation:
        """Follow an autonomous mission's lead conversation, which has no tab."""
        key = _HEADLESS_PREFIX + mission.mission_id
        tracked = _TrackedConversation(self, key, transcript)
        self._tracked[key] = tracked
        self._members[key] = mission.mission_id
        self._note_conversation(mission, tracked)
        self._auditors[mission.mission_id] = MissionConversationAuditor(self._mindspace, transcript)
        return tracked

    def _load_headless(self, mission: Mission) -> _TrackedConversation | None:
        """Load an autonomous mission's lead conversation from its transcript."""
        lead_path = self._mindspace.get_absolute_path(mission.lead_path)
        settings = self._saved_lead_settings(mission) or self.default_settings()
        if not os.path.exists(lead_path) or settings is None:
            return None

        try:
            transcript = AITranscriptConversation(lead_path)
            history = transcript.read()

        except Exception as e:
            self._logger.warning("Could not load the lead conversation of mission '%s': %s", mission.mission_id, e)
            return None

        transcript.update_conversation_settings(settings)
        transcript.load_history(history)
        tracked = self._attach_headless(mission, transcript)
        self._refresh_plan_from_history(mission, tracked)
        return tracked

    def _saved_lead_settings(self, mission: Mission) -> AIConversationSettings | None:
        """Return the AI settings recorded for a mission's lead, or None if none were recorded or they are unreadable."""
        if not mission.lead_settings:
            return None

        try:
            return AIConversationSettings.from_dict(mission.lead_settings)

        except (KeyError, TypeError, ValueError) as e:
            self._logger.warning("Ignoring the saved lead settings of mission '%s': %s", mission.mission_id, e)
            return None

    def _detach_headless(self, mission_id: str) -> _TrackedConversation | None:
        """Stop following an autonomous mission's lead conversation, returning it if it was followed."""
        key = _HEADLESS_PREFIX + mission_id
        auditor = self._auditors.pop(mission_id, None)
        if auditor is not None:
            auditor.detach()

        tracked = self._tracked.pop(key, None)
        self._members.pop(key, None)
        self._approvals.forget(key)
        if tracked is None:
            return None

        tracked.detach()
        return tracked

    def _shut_down_headless(self, mission_id: str) -> None:
        """
        Stop an autonomous mission's lead conversation and let it go.

        Its reply and any tool call in progress are cancelled before its transcript
        is closed: a lead left running would carry on unseen, with nothing saving
        what it does and nobody to answer what it asks.
        """
        tracked = self._detach_headless(mission_id)
        if tracked is not None:
            tracked.transcript.cancel_current_tasks(notify=False)
            tracked.transcript.close()

    def _take_over_by_tab(self, mission: Mission) -> None:
        """
        Move an autonomous mission to classic mode because its conversation was opened as a tab.

        The tab has loaded the transcript itself, so the conversation Mission
        Control was driving is stopped and let go: two copies must never write
        the same transcript.  Everything is revoked first, as it is for any mission
        that leaves autonomous mode.
        """
        self._cancel_continue(mission.mission_id)
        self._approvals.revoke_everything(mission, "the mission's conversation was opened as a tab")
        self._shut_down_headless(mission.mission_id)
        mission.mode = MissionMode.CLASSIC
        self._save(mission)
        self._record(MissionActivityKind.MODE_CHANGED, mission.title, MissionMode.CLASSIC.value, mission.mission_id)

    def _delegator_index(self, mission_id: str) -> dict[str, str]:
        """
        Map every message id in a mission's conversations to the context that holds it.

        A delegated conversation records the message that delegated to it, so this
        index turns "which conversation sent this message" into one lookup instead
        of a scan of every conversation's history per agent.

        Args:
            mission_id: Mission whose conversations to index

        Returns:
            Message id to context id
        """
        index: dict[str, str] = {}
        for context_id, tracked in self._tracked.items():
            if self._members.get(context_id) != mission_id:
                continue

            for message in tracked.transcript.get_conversation_history().get_messages():
                index.setdefault(message.id, context_id)

        return index

    def _delegator_of(self, tracked: _TrackedConversation, delegators: dict[str, str]) -> str:
        """Return the context of the mission conversation that delegated to this one, if it is followed."""
        parent = tracked.transcript.get_conversation_history().parent()
        if parent is None:
            return ""

        context_id = delegators.get(parent.message_id, "")
        return context_id if context_id != tracked.context_id else ""

    def _mission_for_child(self, transcript: AITranscriptConversation, delegators: dict[str, str]) -> str | None:
        """
        Return the mission whose conversation delegated to this one, if any.

        Args:
            transcript: The delegated conversation
            delegators: Index of every tracked conversation's message ids to their mission ids
        """
        parent = transcript.get_conversation_history().parent()
        if parent is None:
            return None

        return delegators.get(parent.message_id)

    def mission_for_conversation(self, path: str) -> Mission | None:
        """
        Return the mission led by the conversation at a path, if any.

        Args:
            path: Absolute path of a conversation transcript
        """
        target = os.path.normpath(path)
        for mission in self._missions.values():
            if os.path.normpath(self._mindspace.get_absolute_path(mission.lead_path)) == target:
                return mission

        return None

    def switch_to_classic(self, mission_id: str, requester_id: str = "") -> str | None:
        """
        Follow a mission through its conversation tab instead of Mission Control.

        The running conversation is handed to the tab as it is, so nothing in
        progress is interrupted.  Mission Control stops carrying the mission on.

        Args:
            mission_id: Mission to switch
            requester_id: Context asking, used to place the tab beside it

        Returns:
            The context of the conversation tab, or None if it could not be opened
        """
        mission = self._missions.get(mission_id)
        if mission is None:
            return None

        lead_path = self._mindspace.get_absolute_path(mission.lead_path)
        if not os.path.exists(lead_path):
            return None

        self._cancel_continue(mission_id)
        self._cancel_recovery(mission_id)
        self._stuck.pop(mission_id, None)
        # Revoked before the conversation goes to its tab, so no standing approval goes with it.
        self._approvals.revoke_everything(mission, "the mission was switched to classic mode")
        tracked = self._detach_headless(mission_id)
        was_autonomous = mission.mode == MissionMode.AUTONOMOUS
        mission.mode = MissionMode.CLASSIC
        self._save(mission)

        context_id = self._registry.open(
            context_type="conversation",
            path=lead_path,
            title=os.path.splitext(os.path.basename(lead_path))[0],
            initial_model=tracked.transcript if tracked is not None else None,
            requester_id=requester_id,
        )
        self._members[context_id] = mission_id
        if was_autonomous:
            self._record(MissionActivityKind.MODE_CHANGED, mission.title, MissionMode.CLASSIC.value, mission_id)
            self._mindspace.add_interaction(
                MindspaceLogLevel.INFO, f"Human switched mission '{mission.title}' to classic mode"
            )

        self._sync()
        return context_id

    def switch_to_autonomous(self, mission_id: str) -> None:
        """
        Follow a mission in Mission Control instead of its conversation tab.

        The tab is closed and Mission Control carries the mission on.  A
        conversation in the middle of a reply is not switched, because closing
        its tab would cut the reply off.

        Args:
            mission_id: Mission to switch

        Raises:
            MissionError: If the mission does not exist or its conversation is busy
        """
        mission = self._missions.get(mission_id)
        if mission is None:
            raise MissionError("There is no such mission")

        if mission.mode == MissionMode.AUTONOMOUS:
            return

        tracked = self._lead_for(mission)
        if tracked is not None:
            if self._is_busy(tracked):
                raise MissionError("The conversation is busy. Wait for it to finish its reply, or stop it, then switch")

        mission.mode = MissionMode.AUTONOMOUS
        if tracked is not None:
            # The settings chosen in the tab go with the lead, which is about to be reloaded without it.
            mission.lead_settings = tracked.conversation.conversation_settings().to_dict()

        self._save(mission)
        if tracked is not None:
            self._registry.close(tracked.context_id)

        self._sync()
        self._load_headless(mission)
        self._record(MissionActivityKind.MODE_CHANGED, mission.title, MissionMode.AUTONOMOUS.value, mission_id)
        self._mindspace.add_interaction(
            MindspaceLogLevel.INFO, f"Human switched mission '{mission.title}' to autonomous mode"
        )
        self._consider_continuing(mission)
        self._notify()

    def stop_task(self, mission_id: str, task_id: str) -> None:
        """
        Stop one task of a mission.

        The task is marked stopped and stays stopped whatever the lead reports
        later.  The delegated conversation working on it, if it is open, is
        stopped, and the lead is told not to continue the task.  When the
        delegate cannot be found the activity feed says it may still be running.

        Args:
            mission_id: Mission the task belongs to
            task_id: Task to stop

        Raises:
            MissionError: If there is no such task
        """
        mission = self._missions.get(mission_id)
        task = next((t for t in mission.tasks if t.task_id == task_id), None) if mission is not None else None
        if mission is None or task is None:
            raise MissionError("There is no such task")

        if task.status == MissionTaskStatus.STOPPED:
            return

        task.status = MissionTaskStatus.STOPPED
        if task_id not in mission.stopped_tasks:
            mission.stopped_tasks.append(task_id)

        self._save(mission)

        agent = os.path.splitext(os.path.basename(task.agent.strip()))[0] if task.agent else ""
        stopped_delegate = not agent
        if agent:
            for context_id, tracked in self._tracked.items():
                if self._members.get(context_id) != mission_id or self._is_lead(mission, tracked):
                    continue

                if os.path.splitext(os.path.basename(tracked.transcript.path()))[0] == agent:
                    tracked.transcript.cancel_current_tasks()
                    stopped_delegate = True

        detail = task_id if stopped_delegate else f"{task_id} — its delegate could not be found, so it may still be running"
        self._record(MissionActivityKind.TASK_STOPPED, task.title, detail, mission_id)
        self._mindspace.add_interaction(
            MindspaceLogLevel.INFO, f"Human stopped task {task_id} '{task.title}' of mission '{mission.title}'"
        )

        lead = self._lead_for(mission)
        if lead is not None:
            message = (
                f"The user stopped task {task_id} (\"{task.title}\"). Do not do any more work on it and keep it "
                f"marked `stopped` in the plan. Carry on with the remaining tasks."
            )
            self._run_task(lead.transcript.submit_message(MISSION_REQUESTER, message), mission_id)

        self._notify()

    def working_missions(self) -> list[Mission]:
        """
        Return the autonomous missions whose lead is in the middle of a turn.

        Their leads have no tab, so nothing else asks the user before they are
        cut off: a front end asks this before it closes the mindspace.
        """
        working = []
        for mission in self._missions.values():
            tracked = self._tracked.get(_HEADLESS_PREFIX + mission.mission_id)
            if mission.mode == MissionMode.AUTONOMOUS and tracked is not None and self._is_busy(tracked):
                working.append(mission)

        return working

    def _is_busy(self, tracked: _TrackedConversation) -> bool:
        """Return True if a conversation is replying, using a tool or waiting for an approval."""
        return tracked.conversation.is_streaming() or tracked.state in (
            MissionAgentState.THINKING, MissionAgentState.WORKING, MissionAgentState.WAITING_FOR_APPROVAL
        ) or tracked.conversation.pending_tool_authorization() is not None

    def _run_task(self, coroutine: Any, mission_id: str | None = None) -> None:
        """
        Run a coroutine on the event loop, keeping a reference until it finishes.

        A failure is logged and, when the work belongs to a mission, recorded in
        the activity feed: a background task that raises would otherwise leave the
        mission in an unexplained state with nothing to show the user.

        Args:
            coroutine: The coroutine to run
            mission_id: Mission the work belongs to, if any
        """
        task = asyncio.get_running_loop().create_task(coroutine)
        self._background_tasks[task] = mission_id
        task.add_done_callback(lambda finished: self._task_finished(finished, mission_id))

    def _task_finished(self, task: asyncio.Task, mission_id: str | None) -> None:
        """Release a finished task and report a failure it did not handle itself."""
        self._background_tasks.pop(task, None)
        if task.cancelled():
            return

        error = task.exception()
        if error is None:
            return

        self._logger.error("Mission background task failed: %s", error, exc_info=error)
        mission = self._missions.get(mission_id or "")
        if mission is not None:
            self._record(MissionActivityKind.ERROR, mission.title, str(error), mission_id, more=str(error))
            self._notify()

    def _is_lead(self, mission: Mission, tracked: _TrackedConversation) -> bool:
        """Return True if a tracked conversation is the mission's lead."""
        lead_path = os.path.normpath(self._mindspace.get_absolute_path(mission.lead_path))
        return os.path.normpath(tracked.transcript.path()) == lead_path

    def _title_for(self, context_id: str) -> str:
        """Return the current title of a context, or of an autonomous mission's lead conversation."""
        if context_id.startswith(_HEADLESS_PREFIX):
            tracked = self._tracked.get(context_id)
            return os.path.splitext(os.path.basename(tracked.transcript.path()))[0] if tracked is not None else ""

        info = self._registry.get(context_id)
        return info.title if info is not None else ""

    def _status_for(self, mission: Mission, decisions: list[MissionDecision] | None = None) -> MissionStatus:
        """
        Derive a mission's overall status from its plan and conversations.

        Args:
            mission: Mission to derive the status of
            decisions: Decisions already computed for this operation, or None to compute them
        """
        if mission.stopped:
            return MissionStatus.STOPPED

        # A mission paused when Humbug closed is still paused: continuing it also resumes it.
        paused = mission.paused and mission.mode == MissionMode.AUTONOMOUS
        if mission.mission_id in self._interrupted and not paused:
            return MissionStatus.INTERRUPTED

        live = decisions if decisions is not None else self.decisions()
        if any(d.mission_id == mission.mission_id and not d.reviewing for d in live):
            return MissionStatus.NEEDS_YOU

        # Mission Control stopped driving a mission that was getting nowhere; it waits for the user.
        if mission.mission_id in self._stuck and mission.mode == MissionMode.AUTONOMOUS:
            return MissionStatus.STUCK

        if mission.paused and mission.mode == MissionMode.AUTONOMOUS:
            # Paused because it used the tokens it was allowed, it waits for a larger limit or none.
            return MissionStatus.OUT_OF_TOKENS if mission.over_budget() else MissionStatus.PAUSED

        # A request being reviewed or approved automatically leaves its conversation waiting for
        # approval, and a continue about to be sent leaves the lead idle for a moment: the mission is
        # still working through both, so neither may make it look finished or waiting for the user.
        if mission.mission_id in self._scheduled_continues or self._members_working(mission):
            return self._working_status(mission)

        # A turn the user's pause cut short is not a failure: once continued, the lead is picking it up.
        if mission.active and self._lead_cancelled(mission):
            return self._working_status(mission)

        # The lead's latest turn failing matters more than anything it finished before.
        if mission.mode == MissionMode.AUTONOMOUS and self._lead_failed(mission):
            return MissionStatus.RECOVERING if mission.mission_id in self._recoveries else MissionStatus.FAILED

        if mission.mode == MissionMode.AUTONOMOUS and self._awaiting_plan_approval(mission):
            return MissionStatus.PLAN_READY

        # A message the user sent is being worked on, even before the lead has started its reply, so
        # a finished plan does not make the mission look done while it is still answering the user.
        if mission.mode == MissionMode.AUTONOMOUS and self._awaiting_reply(mission):
            return self._working_status(mission)

        if mission.is_complete():
            return MissionStatus.COMPLETED

        # Without a plan, a reply from the lead answers the user rather than leaving work waiting.
        if not mission.tasks and mission.mode == MissionMode.AUTONOMOUS and self._latest_lead_message(mission)[0]:
            return MissionStatus.REPLIED

        return MissionStatus.IDLE

    def _awaiting_plan_approval(self, mission: Mission) -> bool:
        """Return True if the lead has reported the plan the user asked to approve, and the user has not yet."""
        return mission.review_plan and not mission.plan_approved and bool(mission.tasks)

    async def approve_plan(self, mission_id: str) -> None:
        """
        Let the lead carry out the plan the user asked to review first.

        Args:
            mission_id: Mission whose plan is approved

        Raises:
            MissionError: If the mission has no plan waiting for approval
        """
        mission = self._missions.get(mission_id)
        if mission is None or not self._awaiting_plan_approval(mission):
            raise MissionError("This mission has no plan waiting for approval")

        tracked = self._lead_for(mission)
        if tracked is None:
            raise MissionError("The mission's lead conversation could not be opened")

        edited = mission.plan_edited()
        changes = self._take_plan_changes(mission)
        message = _EDITED_PLAN_APPROVED_MESSAGE.format(changes) if edited else _PLAN_APPROVED_MESSAGE

        mission.plan_approved = True
        self._save(mission)
        self._set_active(mission, True)
        self._continues_without_progress.pop(mission_id, None)
        self._record(MissionActivityKind.PLAN_APPROVED, mission.title, "edited" if edited else "", mission_id)
        self._mindspace.add_interaction(
            MindspaceLogLevel.INFO,
            f"Human approved the plan of mission '{mission.title}'" + (" with changes" if edited else ""),
            context=self._mindspace.conversation_log_context(tracked.conversation)
        )
        await tracked.transcript.submit_message(MISSION_REQUESTER, message)
        self._notify()

    def edit_plan(self, mission_id: str, order: list[str], skipped: list[str]) -> None:
        """
        Rearrange a plan: put its steps in a new order, and skip some.

        This is possible while the plan waits for the user's approval, or while the mission is
        paused.  Only steps not yet started move or are skipped; a step that is under way or done
        keeps its place.  The lead is told what changed when the user approves the plan, resumes
        the mission or sends the lead a message.  Until then the lead's own plan, reported again
        with the same steps, keeps the user's order and skips; a plan from the lead with other
        steps replaces the changes.

        Args:
            mission_id: The mission
            order: Every step's id, in the order the user wants
            skipped: The ids of the steps to leave out

        Raises:
            MissionError: If the plan cannot be changed now, the order does not hold each step once,
                a step under way or done would move or be skipped, or every step would be skipped
        """
        mission = self._missions.get(mission_id)
        paused = mission is not None and mission.paused and mission.mode == MissionMode.AUTONOMOUS
        if mission is None or not (self._awaiting_plan_approval(mission) or paused) or not mission.tasks:
            raise MissionError("The plan can be changed only while it waits for your approval or the mission is paused")

        by_id = {task.task_id: task for task in mission.tasks}
        if sorted(order) != sorted(by_id) or len(set(order)) != len(order):
            raise MissionError("The new order must hold every step once")

        if not set(skipped) <= set(by_id):
            raise MissionError("There is no such step")

        if set(skipped) == set(by_id):
            raise MissionError("At least one step has to be kept")

        for index, task in enumerate(mission.tasks):
            if mission.step_movable(task):
                continue

            if order[index] != task.task_id or task.task_id in skipped:
                raise MissionError("Only steps that have not started can be moved or skipped")

        if not mission.reviewed_order:
            mission.reviewed_order = [task.task_id for task in mission.tasks]
            mission.reviewed_skipped = list(mission.skipped_tasks)

        previously_skipped = set(mission.skipped_tasks)
        mission.tasks = [by_id[task_id] for task_id in order]
        mission.skipped_tasks = [task_id for task_id in order if task_id in skipped]
        for task in mission.tasks:
            if task.task_id in mission.skipped_tasks:
                task.status = MissionTaskStatus.STOPPED

            elif task.task_id in previously_skipped:
                task.status = MissionTaskStatus.PENDING

        self._save(mission)
        self._notify()

    def _take_plan_changes(self, mission: Mission) -> str:
        """
        Return the plan as the user changed it, to tell the lead, and note that the lead now knows it.

        Each step is listed in order with its id, and marked when skipped.
        """
        listed = "\n".join(
            f"{index}. [{task.task_id}] {task.title}" + (" (skipped)" if task.task_id in mission.skipped_tasks else "")
            for index, task in enumerate(mission.tasks, start=1)
        )
        mission.reviewed_order = []
        mission.reviewed_skipped = []
        self._save(mission)
        return listed

    def _working_status(self, mission: Mission) -> MissionStatus:
        """
        Return the status of a mission that is working: running its plan, or planning.

        Until the lead has unfinished work in a plan it is planning: with no plan yet, while it works
        out a follow-up sent after its plan was finished, or while it plans the next part of a goal
        its finished plan did not meet.  Only the plan that completes the mission runs to its end,
        which includes getting its done checks to pass.
        """
        if not mission.tasks or mission.follow_up:
            return MissionStatus.PLANNING

        # Getting a failing done check to pass is carrying out the plan, not planning anew.
        if mission.plan_finished() and not mission.is_complete() and not self._checks_failing(mission):
            return MissionStatus.PLANNING

        return MissionStatus.RUNNING

    def _awaiting_reply(self, mission: Mission) -> bool:
        """Return True if the user's latest message to the lead has had no reply from it yet."""
        tracked = self._lead_for(mission)
        if tracked is None:
            return False

        for message in reversed(tracked.transcript.get_conversation_history().get_messages()):
            if message.source == AIMessageSource.AI and message.completed:
                return False

            if (
                message.source == AIMessageSource.USER and message.user_name != MISSION_REQUESTER
                and not message.tool_results and message.content.strip()
            ):
                return True

        return False

    def _lead_cancelled(self, mission: Mission) -> bool:
        """Return True if the lead's latest turn was cancelled part way, as pausing a mission does."""
        tracked = self._lead_for(mission)
        if tracked is None:
            return False

        messages = tracked.transcript.get_conversation_history().get_messages()
        return (
            bool(messages) and messages[-1].source == AIMessageSource.SYSTEM and bool(messages[-1].error)
            and str((messages[-1].error or {}).get("code", "")) == "cancelled"
        )

    def _lead_failed(self, mission: Mission) -> bool:
        """
        Return True if the lead's latest turn ended in an error it could not recover from.

        The error the conversation records is checked as well as the lead's state, so a
        failure is still known after Humbug restarts.
        """
        tracked = self._lead_for(mission)
        if tracked is None:
            return False

        if tracked.current_state() == MissionAgentState.ERROR:
            return True

        messages = tracked.transcript.get_conversation_history().get_messages()
        return bool(messages) and messages[-1].source == AIMessageSource.SYSTEM and bool(messages[-1].error)

    def _record(
        self, kind: MissionActivityKind, subject: str, detail: str, mission_id: str | None, more: str = ""
    ) -> None:
        """Append an entry to the activity feed."""
        self._activity.append(MissionActivity(
            kind=kind,
            subject=subject,
            detail=detail,
            mission_id=mission_id,
            occurred_at=datetime.now(timezone.utc),
            more=_more(more),
        ))
