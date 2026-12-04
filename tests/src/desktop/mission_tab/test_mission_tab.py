"""Tests for the Mission Control tab and its widget."""

import asyncio
import dataclasses
import math
from datetime import datetime, timedelta, timezone
import os
import re
import types
from unittest import mock

import pytest

from PySide6.QtCore import QEvent, QPoint, QPointF, QPropertyAnimation, QRect, QRectF, Qt
from PySide6.QtGui import QColor, QFontMetrics, QImage, QMouseEvent, QPainterPath, QRegion, QWheelEvent
from PySide6.QtTest import QTest
from PySide6.QtWidgets import QApplication, QBoxLayout, QFrame, QPushButton, QToolButton, QVBoxLayout, QWidget

from ai import AIConversation, AIConversationEvent, AIMessage, AIMessageSource
from ai_tool import AIToolApprovalKind, AIToolCall
from context.context_registry import ContextEvent
from mission import (
    AutoApproveLevel, Mission, MissionAgent, MissionAgentState, MissionDecision, MissionExchange, MissionMode,
    MissionPhase, MissionSnapshot, MissionSpeaker, MissionStatus, MissionTask, MissionTaskStatus
)
from mission.mission import MissionCheckResult
from mission.mission_snapshot import (
    MissionActivity, MissionActivityKind, MissionFileChange, MissionFileChangeKind, MissionFileChangeState,
    MissionFileDiff, MissionFileDiffLine, MissionFileDiffLineKind, MissionRecovery, MissionStuck, MissionStuckReason
)
from PySide6.QtWidgets import QLabel

from desktop.mission_tab import mission_tab as mission_tab_module
from desktop.mission_tab import mission_report as mission_report_module
from desktop.mission_tab import mission_widget as mission_widget_module
from desktop.mission_tab import mission_scene as mission_scene_module
from desktop.mission_tab import mission_network as mission_network_module
from desktop.mission_tab.mission_display import (
    MissionActivityView, MissionAgentView, MissionChatView, MissionCheckView, MissionDecisionView,
    MissionDiffLineKind,
    MissionDiffLineView, MissionDiffView, MissionFileView, MissionGlanceView, MissionRobotLook,
    MissionHeaderView, MissionPhaseView,
    MissionResultView, MissionStatTarget,
    MissionStatView, MissionStepState, MissionStepView, MissionTone, MissionView, parse_token_count, token_count
)
from desktop.language.language_code import LanguageCode
from desktop.language.language_manager import LanguageManager
from desktop.message_box import MessageBoxButton
from desktop.mindspace.mindspace_manager import MindspaceManager
from desktop.mission_tab.mission_mode_menus import MissionModeMenus
from desktop.mission_tab import mission_diff as mission_diff_module
from desktop.mission_tab import mission_report as mission_report_module
from desktop.mission_tab.mission_service_holder import MissionServiceHolder
from desktop.mission_tab.mission_motion import MissionMotion
from desktop.mission_tab import mission_intro as mission_intro_module
from desktop.mission_tab.mission_intro import MissionIntro
from desktop.mission_tab.mission_notifier import MissionNotifier
from desktop.mission_tab.mission_network import AgentNetworkView
from desktop.mission_tab.mission_painted import BusySpinner, StatusPill, fade_in
from desktop.mission_tab.mission_scene import ConfettiOverlay, MissionJourney
from desktop.color_role import ColorRole
from desktop.style_manager import StyleManager
from desktop.mission_tab.mission_tab import MissionTab, agent_names
from desktop.mission_tab.mission_widget import MissionWidget, submit_key_text


def _decision(destructive: bool = False) -> MissionDecisionView:
    return MissionDecisionView(
        decision_id="d1",
        context_id="c1",
        tool_name="filesystem.write_file",
        source_text="From Chat",
        time_text="10:00",
        reason="Write a file",
        detail="+ hello",
        destructive=destructive,
        reviewing=False,
        review_note="",
        auto_note="",
    )


@pytest.fixture
def submitted(monkeypatch):
    """Record messages submitted to conversations instead of sending them to an AI."""
    calls: list[str] = []

    async def fake_submit(  # pylint: disable=unused-argument
        _self, _requester, user_message, attachment_guids=None, interrupts=True, fresh_context=False
    ):
        calls.append(user_message)

    monkeypatch.setattr(AIConversation, "submit_message", fake_submit)
    return calls


class TestMissionWidget:
    """The widget reports what the user does and holds no state of its own."""

    def test_decision_buttons_report_the_decision(self, qapp) -> None:  # pylint: disable=unused-argument
        """Approve, Unsure and Reject each report the decision they belong to."""
        widget = MissionWidget()
        events: list[tuple[str, str]] = []
        widget.decision_approved.connect(lambda d: events.append(("approve", d)))
        widget.decision_unsure.connect(lambda d: events.append(("unsure", d)))
        widget.decision_rejected.connect(lambda d: events.append(("reject", d)))

        widget.set_decisions([_decision()])
        widget.findChildren(QPushButton, "MissionApprove")[0].click()
        unsure, reject = widget._inbox_card.findChildren(QPushButton, "MissionSecondaryButton")  # pylint: disable=protected-access
        unsure.click()
        reject.click()

        assert events == [("approve", "d1"), ("unsure", "d1"), ("reject", "d1")]
        widget.deleteLater()

    def test_destructive_decision_uses_the_destructive_approve_button(self, qapp) -> None:  # pylint: disable=unused-argument
        """A destructive request is approved with the destructive-styled button."""
        widget = MissionWidget()

        widget.set_decisions([_decision(destructive=True)])

        assert widget.findChildren(QPushButton, "MissionApproveDestructive")
        assert not widget.findChildren(QPushButton, "MissionApprove")
        widget.deleteLater()

    def test_enter_adds_a_line_and_ctrl_enter_sends(self, qapp) -> None:  # pylint: disable=unused-argument
        """As in a conversation, Enter starts a new line and Ctrl+Enter (Cmd+Enter on macOS) sends."""
        widget = MissionWidget()
        sent: list[str] = []
        widget.submit_requested.connect(sent.append)
        composer = widget._input  # pylint: disable=protected-access

        QTest.keyClicks(composer, "first line")
        QTest.keyClick(composer, Qt.Key.Key_Return)
        QTest.keyClicks(composer, "second line")
        assert not sent
        assert composer.toPlainText() == "first line\nsecond line"

        QTest.keyClick(composer, Qt.Key.Key_Return, Qt.KeyboardModifier.ControlModifier)
        assert sent == ["first line\nsecond line"]
        assert composer.toPlainText() == ""
        widget.deleteLater()

    def test_composer_hint_names_the_send_key(self, qapp) -> None:  # pylint: disable=unused-argument
        """The composer says which key sends, as a conversation's input does."""
        widget = MissionWidget()

        assert submit_key_text() in widget._input.placeholderText()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_composer_submits_trimmed_text_and_clears(self, qapp) -> None:  # pylint: disable=unused-argument
        """Sending reports the text without surrounding space and empties the composer."""
        widget = MissionWidget()
        sent: list[str] = []
        widget.submit_requested.connect(sent.append)

        widget._input.setPlainText("  Ship the feature  ")  # pylint: disable=protected-access
        widget._send_button.click()  # pylint: disable=protected-access

        assert sent == ["Ship the feature"]
        assert widget._input.toPlainText() == ""  # pylint: disable=protected-access
        assert not widget._send_button.isEnabled()  # pylint: disable=protected-access
        widget.deleteLater()


def _step(
    task_id: str, state: MissionStepState, progress: str = "", agent_context_id: str = "", can_stop: bool = False
) -> MissionStepView:
    return MissionStepView(
        task_id=task_id, number=task_id, title=f"Step {task_id}", detail="", state=state,
        status_text=state.name, tone=MissionTone.NEUTRAL, progress=progress, evidence="",
        agent_title="dAI-helper" if agent_context_id else "", agent_context_id=agent_context_id,
        can_stop=can_stop,
    )


def _stats() -> list[MissionStatView]:
    return [
        MissionStatView("3", "All", MissionStatTarget.ALL_STEPS),
        MissionStatView("1", "Completed", MissionStatTarget.DONE_STEPS),
        MissionStatView("1", "In progress", MissionStatTarget.ACTIVE_STEPS),
    ]


def _shown_titles(widget: MissionWidget) -> list[str]:
    return [label.text() for label in widget.findChildren(QLabel, "MissionStepTitle") if label.isVisibleTo(widget._plan_card)]


def _plan_filters(widget: MissionWidget) -> list[QPushButton]:
    return [
        button for button in widget._plan_filters.findChildren(QPushButton)  # pylint: disable=protected-access
        if not button.isHidden()
    ]


class TestPlanInteraction:
    """The plan's filters narrow it down, and opening a step shows its progress."""

    def test_filters_narrow_the_plan_and_choosing_again_clears_them(self, qapp) -> None:  # pylint: disable=unused-argument
        """Choosing Completed shows only completed steps; choosing it again, or All, shows them all."""
        widget = MissionWidget()
        widget._set_stats(_stats())  # pylint: disable=protected-access
        widget._set_steps([  # pylint: disable=protected-access
            _step("1", MissionStepState.DONE), _step("2", MissionStepState.ACTIVE), _step("3", MissionStepState.PENDING)
        ])
        assert _shown_titles(widget) == ["Step 1", "Step 2", "Step 3"]
        assert [b.text() for b in _plan_filters(widget)] == ["All  3", "Completed  1", "In progress  1"]
        assert _plan_filters(widget)[0].objectName() == "MissionPlanFilterActive"

        _plan_filters(widget)[1].click()
        assert _shown_titles(widget) == ["Step 1"]
        assert [b.objectName() for b in _plan_filters(widget)] == [
            "MissionPlanFilter", "MissionPlanFilterActive", "MissionPlanFilter"
        ]

        _plan_filters(widget)[1].click()
        assert _shown_titles(widget) == ["Step 1", "Step 2", "Step 3"]

        _plan_filters(widget)[2].click()
        assert _shown_titles(widget) == ["Step 2"]
        _plan_filters(widget)[0].click()
        assert _shown_titles(widget) == ["Step 1", "Step 2", "Step 3"]
        widget.deleteLater()

    def test_opening_a_step_shows_its_progress_and_its_agent(self, qapp) -> None:  # pylint: disable=unused-argument
        """An opened step shows the lead's progress note and can open the conversation working on it."""
        widget = MissionWidget()
        requested: list[str] = []
        widget.conversation_requested.connect(requested.append)
        widget._set_steps([_step("1", MissionStepState.ACTIVE, "Half the tests pass", "ctx-1")])  # pylint: disable=protected-access

        texts = [
            label.text() for label in widget.findChildren(QLabel, "MissionStepProgressText") if label.isVisibleTo(widget._plan_card)
        ]
        assert "Half the tests pass" not in texts

        widget._toggle_step("1")  # pylint: disable=protected-access
        texts = [
            label.text() for label in widget.findChildren(QLabel, "MissionStepProgressText") if label.isVisibleTo(widget._plan_card)
        ]
        assert "Half the tests pass" in texts
        [b for b in widget.findChildren(QPushButton, "MissionGhostButton") if b.isVisibleTo(widget._plan_card)][-1].click()
        assert requested == ["ctx-1"]
        widget.deleteLater()


class TestPlanHistory:
    """Plans finished earlier are kept in a history the user can open."""

    def test_history_button_appears_only_with_earlier_plans(self, qapp) -> None:  # pylint: disable=unused-argument
        """The History button counts earlier plans and is hidden when there are none."""
        widget = MissionWidget()
        widget._set_history([])  # pylint: disable=protected-access
        assert widget._history_button.isHidden()  # pylint: disable=protected-access

        phase = MissionPhaseView("Login page", "", "2026-11-06 10:00", "2 of 2 steps done", [])
        widget._set_history([phase])  # pylint: disable=protected-access
        assert not widget._history_button.isHidden()  # pylint: disable=protected-access
        assert "History (1)" in widget._history_button.text()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_opening_an_earlier_plan_shows_its_steps(self, qapp) -> None:  # pylint: disable=unused-argument
        """Opening the history lists earlier plans; opening one lists its steps."""
        widget = MissionWidget()
        phase = MissionPhaseView(
            "Login page", "", "2026-11-06 10:00", "1 of 1 steps done", [_step("1", MissionStepState.DONE)]
        )
        widget._set_history([phase])  # pylint: disable=protected-access
        assert widget._history_panel.isHidden()  # pylint: disable=protected-access

        widget._history_button.click()  # pylint: disable=protected-access
        assert not widget._history_panel.isHidden()  # pylint: disable=protected-access
        titles = [label.text() for label in widget._history_panel.findChildren(QLabel, "MissionStepTitle")]  # pylint: disable=protected-access
        assert titles == ["Login page"]
        texts = [label.text() for label in widget._history_panel.findChildren(QLabel, "MissionStepProgressText")]  # pylint: disable=protected-access
        assert "Step 1" not in texts

        widget._toggle_phase(widget._phase_key(phase))  # pylint: disable=protected-access
        texts = [label.text() for label in widget._history_panel.findChildren(QLabel, "MissionStepProgressText")]  # pylint: disable=protected-access
        assert "Step 1" in texts
        widget.deleteLater()

    def test_empty_plan_after_history_says_new_work_is_being_planned(self, qapp) -> None:  # pylint: disable=unused-argument
        """With earlier plans and no current one, the plan explains that a new plan is coming."""
        widget = MissionWidget()
        widget._set_history([MissionPhaseView("Old", "", "", "1 of 1 steps done", [])])  # pylint: disable=protected-access
        widget._set_steps([])  # pylint: disable=protected-access
        assert "Earlier plans are in History" in widget._plan_empty.text()  # pylint: disable=protected-access
        widget.deleteLater()


class TestStopTaskButton:
    """A step that can be stopped offers a button that reports which task to stop."""

    def test_stop_button_reports_the_task(self, qapp) -> None:  # pylint: disable=unused-argument
        """Opening a stoppable step shows Stop task, which reports the step's task."""
        widget = MissionWidget()
        stopped: list[str] = []
        widget.task_stop_requested.connect(stopped.append)
        widget._set_steps([_step("4", MissionStepState.ACTIVE, can_stop=True)])  # pylint: disable=protected-access
        widget._toggle_step("4")  # pylint: disable=protected-access

        buttons = [
            b for b in widget.findChildren(QPushButton, "MissionStopTaskButton") if b.isVisibleTo(widget._plan_card)  # pylint: disable=protected-access
        ]
        buttons[0].click()

        assert stopped == ["4"]
        widget.deleteLater()

    def test_finished_step_cannot_be_stopped(self, qapp) -> None:  # pylint: disable=unused-argument
        """A step that cannot be stopped has no Stop task button."""
        widget = MissionWidget()
        widget._set_steps([_step("1", MissionStepState.DONE)])  # pylint: disable=protected-access
        widget._toggle_step("1")  # pylint: disable=protected-access

        buttons = [
            b for b in widget.findChildren(QPushButton, "MissionStopTaskButton") if b.isVisibleTo(widget._plan_card)  # pylint: disable=protected-access
        ]
        assert not buttons
        widget.deleteLater()


class TestLeadMessage:
    """The lead's latest message is shown with a clear place to reply."""

    def test_waiting_message_invites_a_reply(self, qapp) -> None:  # pylint: disable=unused-argument
        """A message the lead is waiting on is shown, and the composer asks for a reply."""
        widget = MissionWidget()

        widget._set_lead_message("Which folder?", "10:30", True)  # pylint: disable=protected-access
        widget._has_mission = True  # pylint: disable=protected-access
        widget._update_composer_target("Mission")  # pylint: disable=protected-access

        assert not widget._lead_card.isHidden()  # pylint: disable=protected-access
        assert not widget._lead_pill.isHidden()  # pylint: disable=protected-access
        assert widget._input.placeholderText().startswith("Reply to the mission lead…")  # pylint: disable=protected-access
        widget.deleteLater()

    def test_reply_is_offered_only_when_the_lead_is_waiting(self, qapp) -> None:  # pylint: disable=unused-argument
        """A progress update shows no Reply button; a question the lead is waiting on does."""
        widget = MissionWidget()

        widget._set_lead_message("Halfway through the tests.", "10:30", False)  # pylint: disable=protected-access
        assert widget._reply_button.isHidden()  # pylint: disable=protected-access

        widget._set_lead_message("Which folder should I use?", "10:31", True)  # pylint: disable=protected-access
        assert not widget._reply_button.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_auto_approve_choice_is_reported(self, qapp) -> None:  # pylint: disable=unused-argument
        """Choosing an auto-approve level reports it for the owner to apply."""
        widget = MissionWidget()
        chosen: list[str] = []
        widget.auto_approve_selected.connect(chosen.append)

        widget._auto_approve_buttons["safe"].click()  # pylint: disable=protected-access

        assert chosen == ["safe"]
        widget.deleteLater()

    def test_no_message_hides_the_card(self, qapp) -> None:  # pylint: disable=unused-argument
        """Without a message from the lead there is no card."""
        widget = MissionWidget()

        widget._set_lead_message("", "", False)  # pylint: disable=protected-access

        assert widget._lead_card.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()


class TestMissionTab:
    """The tab shows the welcome until a mission exists, then shows the mission."""

    def test_new_mission_is_started_from_the_composer_and_shown(self, mindspace_sandbox, submitted) -> None:
        """Submitting an objective starts a mission, briefs its lead and shows the mission."""
        async def run() -> None:
            tab = MissionTab("mission-tab")
            tab.attach_service()
            widget = tab._widget  # pylint: disable=protected-access
            assert not widget._hero.isHidden()  # pylint: disable=protected-access
            assert widget._dashboard.isHidden()  # pylint: disable=protected-access

            widget.submit_requested.emit("Write release notes")
            for _ in range(5):
                await asyncio.sleep(0)

            tab._refresh()  # pylint: disable=protected-access
            assert not tab.can_submit()
            assert widget._hero.isHidden()  # pylint: disable=protected-access
            assert not widget._dashboard.isHidden()  # pylint: disable=protected-access
            assert widget._title.text() == "Write release notes"  # pylint: disable=protected-access
            assert len(submitted) == 1
            assert "Write release notes" in submitted[0]

            tab.close_tab()
            tab.deleteLater()
            MissionServiceHolder().release()

        asyncio.run(run())
        assert not mindspace_sandbox.manager.mindspace().contexts().list_all()

    def test_show_new_mission_leaves_the_mission_on_show(self, mindspace_sandbox, submitted) -> None:  # pylint: disable=unused-argument
        """Asking for the new-mission screen shows it even while a mission is selected, and keeps it shown."""
        async def run() -> None:
            tab = MissionTab("mission-tab")
            tab.attach_service()
            widget = tab._widget  # pylint: disable=protected-access
            widget.submit_requested.emit("Write release notes")
            for _ in range(5):
                await asyncio.sleep(0)

            tab._refresh()  # pylint: disable=protected-access
            assert widget._hero.isHidden()  # pylint: disable=protected-access

            tab.show_new_mission()
            tab._refresh()  # pylint: disable=protected-access

            assert not widget._hero.isHidden()  # pylint: disable=protected-access
            assert widget._dashboard.isHidden()  # pylint: disable=protected-access
            tab.close_tab()
            tab.deleteLater()
            MissionServiceHolder().release()

        asyncio.run(run())

    def test_switching_to_classic_opens_the_conversation_beside_the_tab(self, mindspace_sandbox, submitted) -> None:
        """A new mission has no conversation tab; switching it to classic opens one beside Mission Control."""
        async def run() -> None:
            opened: list[str] = []
            contexts = mindspace_sandbox.manager.mindspace().contexts()
            contexts.register_callback(
                ContextEvent.OPENED, lambda _info, _ephemeral, requester_id: opened.append(requester_id)
            )
            tab = MissionTab("mission-tab")
            tab.attach_service()
            tab._widget.submit_requested.emit("Tidy the docs")  # pylint: disable=protected-access
            for _ in range(5):
                await asyncio.sleep(0)

            assert not opened
            tab._widget.switch_to_classic_requested.emit()  # pylint: disable=protected-access
            assert opened == ["mission-tab"]
            tab._refresh()  # pylint: disable=protected-access
            assert not tab._widget._classic_card.isHidden()  # pylint: disable=protected-access
            assert tab._widget._lower_container.isHidden()  # pylint: disable=protected-access
            assert len(submitted) == 1
            tab.close_tab()
            tab.deleteLater()
            MissionServiceHolder().release()

        asyncio.run(run())

    def test_closing_the_tab_keeps_following_missions(self, mindspace_sandbox) -> None:  # pylint: disable=unused-argument
        """The service outlives the tab, so a reopened tab sees the same missions and activity."""
        tab = MissionTab("mission-tab")
        tab.attach_service()
        first = tab._service  # pylint: disable=protected-access
        tab.close_tab()
        tab.deleteLater()

        again = MissionTab("mission-tab-2")
        again.attach_service()
        assert again._service is first  # pylint: disable=protected-access
        again.close_tab()
        again.deleteLater()
        MissionServiceHolder().release()


class TestModeMenus:
    """Mission conversations offer to switch to the mode they are not in."""

    def test_entries_follow_the_mission_mode(self, mindspace_sandbox, submitted) -> None:  # pylint: disable=unused-argument
        """The sidebar offers Classic for an autonomous mission, and the tab offers Autonomous once it is classic."""
        async def run() -> None:
            tab = MissionTab("mission-tab")
            tab.attach_service()
            tab._widget.submit_requested.emit("Tidy the docs")  # pylint: disable=protected-access
            for _ in range(5):
                await asyncio.sleep(0)

            service = MissionServiceHolder().current_service()
            assert service is not None
            mission = service.missions()[0]
            lead_path = mindspace_sandbox.manager.mindspace().get_absolute_path(mission.lead_path)
            shown: list[str] = []
            menus = MissionModeMenus(tab, shown.append)

            entries = menus.file_entries(lead_path)
            assert [label for label, _ in entries] == ["Switch to Classic mode"]
            assert not menus.file_entries(lead_path + ".other")

            entries[0][1]()
            assert mission.mode == MissionMode.CLASSIC
            assert [label for label, _ in menus.file_entries(lead_path)] == ["Switch to Autonomous mode"]

            tab.close_tab()
            tab.deleteLater()
            MissionServiceHolder().release()

        asyncio.run(run())


class TestAutoApproveBeforeStarting:
    """The auto-approve level can be chosen on the new-mission screen, before the mission starts."""

    def test_new_mission_screen_offers_the_levels(self, qapp) -> None:  # pylint: disable=unused-argument
        """The welcome shows the three levels with Off chosen and explained, and reports a click."""
        widget = MissionWidget()
        widget.set_mission(None)
        buttons = widget._hero_auto_approve_buttons  # pylint: disable=protected-access
        assert [buttons[level].text() for level in ("off", "safe", "all")] == ["Off", "Safe actions", "Everything"]
        assert buttons["off"].isChecked()
        assert widget._hero_auto_approve_note.text()  # pylint: disable=protected-access

        chosen: list[str] = []
        widget.new_mission_auto_approve_selected.connect(chosen.append)
        buttons["safe"].click()
        assert chosen == ["safe"]
        widget.deleteLater()

    def test_mission_starts_with_the_chosen_level(self, mindspace_sandbox, submitted, monkeypatch) -> None:  # pylint: disable=unused-argument
        """A level chosen before starting is the mission's from the start; Everything is confirmed first."""
        async def run() -> None:
            tab = MissionTab("mission-tab")
            tab.attach_service()
            tab.show_new_mission()
            hero = tab._widget._hero_auto_approve_buttons  # pylint: disable=protected-access

            monkeypatch.setattr(mission_tab_module.MessageBox, "show_message", lambda *_a, **_k: MessageBoxButton.NO)
            tab._widget.new_mission_auto_approve_selected.emit("all")  # pylint: disable=protected-access
            assert hero["off"].isChecked()

            monkeypatch.setattr(mission_tab_module.MessageBox, "show_message", lambda *_a, **_k: MessageBoxButton.YES)
            tab._widget.new_mission_auto_approve_selected.emit("all")  # pylint: disable=protected-access
            assert hero["all"].isChecked()

            tab._widget.submit_requested.emit("Tidy the docs")  # pylint: disable=protected-access
            for _ in range(5):
                await asyncio.sleep(0)

            service = MissionServiceHolder().current_service()
            assert service is not None
            assert service.missions()[0].auto_approve == AutoApproveLevel.ALL

            # The next mission starts from Off again unless the user chooses otherwise.
            assert hero["off"].isChecked()
            tab.show_new_mission()
            tab._widget.submit_requested.emit("Fix the tests")  # pylint: disable=protected-access
            for _ in range(5):
                await asyncio.sleep(0)

            newest = service.missions()[0]
            assert newest.objective == "Fix the tests"
            assert newest.auto_approve == AutoApproveLevel.OFF

            tab.close_tab()
            tab.deleteLater()
            MissionServiceHolder().release()

        asyncio.run(run())


class TestSidebarFollowsTheMission:
    """Mission Control says which conversation leads the selected mission, so the sidebar can highlight it."""

    def test_selected_missions_lead_conversation_is_announced(self, mindspace_sandbox, submitted) -> None:  # pylint: disable=unused-argument
        """Selecting a mission announces its lead's file; starting a new mission clears it."""
        async def run() -> None:
            tab = MissionTab("mission-tab")
            announced: list[str] = []
            tab.lead_conversation_changed.connect(announced.append)
            tab.attach_service()
            for objective in ("Tidy the docs", "Fix the tests"):
                tab.show_new_mission()
                tab._widget.submit_requested.emit(objective)  # pylint: disable=protected-access
                for _ in range(5):
                    await asyncio.sleep(0)

            service = MissionServiceHolder().current_service()
            assert service is not None
            newest, oldest = service.missions()
            mindspace = mindspace_sandbox.manager.mindspace()

            tab.show_mission(oldest.mission_id)
            assert tab.lead_conversation_path() == mindspace.get_absolute_path(oldest.lead_path)
            assert announced[-1] == tab.lead_conversation_path()

            tab.show_mission(newest.mission_id)
            assert announced[-1] == mindspace.get_absolute_path(newest.lead_path)

            count = len(announced)
            tab.show_mission(newest.mission_id)
            assert len(announced) == count

            tab.show_new_mission()
            assert tab.lead_conversation_path() == ""
            assert announced[-1] == ""

            tab.close_tab()
            tab.deleteLater()
            MissionServiceHolder().release()

        asyncio.run(run())

    def test_service_gives_no_path_for_an_unknown_mission(self, mindspace_sandbox) -> None:  # pylint: disable=unused-argument
        """Asking for a mission that does not exist gives no path rather than an error."""
        service = MissionServiceHolder().service_for(mindspace_sandbox.manager.mindspace())
        assert service.lead_conversation_path("missing") == ""
        MissionServiceHolder().release()


def _agent_view(context_id: str, is_lead: bool = False, parent_id: str = "", activity: str = "idle") -> MissionAgentView:
    return MissionAgentView(
        context_id=context_id, title=context_id, role_text="role", is_lead=is_lead, state_text=activity,
        tone=MissionTone.NEUTRAL, busy=activity in ("working", "thinking"), clickable=not is_lead,
        name=context_id.upper(), parent_id=parent_id, activity=activity,
    )


@pytest.fixture
def arabic(qapp):
    """Switch Humbug to Arabic, right to left, as the main window does, and back again afterwards."""
    manager = LanguageManager()
    original = manager.current_language()
    manager.set_language(LanguageCode.AR)
    qapp.setLayoutDirection(Qt.LayoutDirection.RightToLeft)
    yield
    manager.set_language(original)
    qapp.setLayoutDirection(Qt.LayoutDirection.LeftToRight)


class TestRightToLeft:
    """In Arabic Mission Control reads from right to left: arrows, icons, rows and spacing follow."""

    def test_send_icon_points_the_way_the_text_reads(self, qapp) -> None:  # pylint: disable=unused-argument
        """The paper plane flies right in English and left in Arabic."""
        left_to_right = mission_widget_module._send_icon(QColor("black"), 24).pixmap(24, 24).toImage()  # pylint: disable=protected-access
        right_to_left = mission_widget_module._send_icon(QColor("black"), 24, True).pixmap(24, 24).toImage()  # pylint: disable=protected-access
        assert right_to_left == left_to_right.mirrored(True, False)

    def test_arrows_spacing_and_rows_follow_arabic(self, arabic) -> None:  # pylint: disable=unused-argument
        """Folded things point left, labels are not letter-spaced, and wrapping buttons start at the right."""
        widget = MissionWidget()
        widget.apply_style()
        assert widget._closed_arrow() == "◀"  # pylint: disable=protected-access
        assert "letter-spacing: 1px" not in widget.styleSheet() and "letter-spacing: 0px" in widget.styleSheet()

        widget.set_mission(dataclasses.replace(_view(completed=True, stage=3), report_files=["a.md", "b.md"]))
        widget.resize(900, 800)
        widget._report_files_layout.setGeometry(QRect(0, 0, 600, 40))  # pylint: disable=protected-access
        first = widget._report_files_layout.itemAt(0).geometry()  # pylint: disable=protected-access
        second = widget._report_files_layout.itemAt(1).geometry()  # pylint: disable=protected-access
        assert first.right() == 599 and second.right() < first.left()
        widget.deleteLater()

    def test_code_in_a_diff_stays_left_to_right(self, arabic) -> None:  # pylint: disable=unused-argument
        """A diff shows code, which reads left to right whatever the language."""
        panel = mission_diff_module.FileDiffPanel([MissionDiffLineView(MissionDiffLineKind.ADDED, "x = 1", "", "1")])
        assert panel.layoutDirection() == Qt.LayoutDirection.LeftToRight
        panel.deleteLater()

    def test_first_answer_comes_first_in_arabic(self, arabic) -> None:  # pylint: disable=unused-argument
        """Yes sits to the right of No in Arabic, where reading starts."""
        view = AgentNetworkView()
        view.resize(600, 500)
        view.set_agents(
            [dataclasses.replace(_agent_view("lead", is_lead=True), speech="Shall I start?", asks_to_start=True)],
            yes_label="Yes", no_label="No",
        )
        view.show()
        # Once the remark has been typed out, the buttons are placed under it.
        view._phase += 60  # pylint: disable=protected-access
        view._place_buttons()  # pylint: disable=protected-access
        buttons = {b.text(): b for b in view.findChildren(QPushButton) if b.text() in ("Yes", "No")}
        assert buttons["Yes"].geometry().left() > buttons["No"].geometry().left()
        view.deleteLater()


class TestKandura:
    """In Arabic the robots wear a kandura, with a ghutra and agal; in other languages they do not."""

    def test_robots_dress_when_humbug_speaks_arabic(self, qapp) -> None:  # pylint: disable=unused-argument
        """Switching to Arabic dresses the robots, and switching back undresses them."""
        manager = LanguageManager()
        original = manager.current_language()
        widget = MissionWidget()
        try:
            manager.set_language(LanguageCode.AR)
            widget.retranslate()
            assert widget._agent_network.dressed()  # pylint: disable=protected-access

            manager.set_language(LanguageCode.EN)
            widget.retranslate()
            assert not widget._agent_network.dressed()  # pylint: disable=protected-access

        finally:
            manager.set_language(original)
            widget.deleteLater()

    def test_dressed_robots_are_drawn_in_every_state(self, qapp) -> None:  # pylint: disable=unused-argument
        """Robots in a kandura draw whatever they are doing, and look different from plain ones."""
        view = AgentNetworkView()
        view.resize(500, 400)
        view.set_agents([
            _agent_view("lead", is_lead=True, activity="thinking"),
            _agent_view("a", parent_id="lead", activity="working"),
            _agent_view("b", parent_id="lead", activity="waiting"),
            _agent_view("c", parent_id="lead", activity="error"),
        ])
        plain = view.grab().toImage()
        view.set_dressed(True)
        dressed = view.grab().toImage()
        assert plain != dressed
        view.deleteLater()


class TestRobotLooks:
    """The lead looks as the user chose; helpers come in both looks; the choice never names a gender."""

    def test_lead_looks_as_chosen_and_helpers_keep_their_look(self, mindspace_sandbox, qapp, monkeypatch) -> None:  # pylint: disable=unused-argument
        """The lead follows the setting; each helper always looks the same, and both looks appear among helpers."""
        settings = types.SimpleNamespace(mission_lead_look="rounded")
        monkeypatch.setattr(mission_tab_module.UserManager, "settings", lambda _self: settings)
        assert MissionTab._robot_look(True, "Atlas") == MissionRobotLook.ROUNDED  # pylint: disable=protected-access
        settings.mission_lead_look = "classic"
        assert MissionTab._robot_look(True, "Atlas") == MissionRobotLook.CLASSIC  # pylint: disable=protected-access

        names = ["Atlas", "Nova", "Iris", "Orion", "Vega", "Lumi", "Sol", "Milo"]
        looks = [MissionTab._robot_look(False, name) for name in names]  # pylint: disable=protected-access
        assert looks == [MissionTab._robot_look(False, name) for name in names]  # pylint: disable=protected-access
        assert set(looks) == {MissionRobotLook.CLASSIC, MissionRobotLook.ROUNDED}

    def test_choosing_a_look_is_kept_and_shown(self, mindspace_sandbox, qapp, monkeypatch) -> None:  # pylint: disable=unused-argument
        """Clicking a look asks for it, keeps it for the user, and marks it chosen."""
        tab = MissionTab("mission")
        kept: list[str] = []
        monkeypatch.setattr(
            mission_tab_module.UserManager, "update_settings_fields",
            lambda _self, **fields: kept.append(fields["mission_lead_look"])
        )
        widget = tab._widget  # pylint: disable=protected-access
        widget._look_buttons["rounded"].click()  # pylint: disable=protected-access
        assert kept == ["rounded"]
        assert widget._look_buttons["rounded"].objectName() == "MissionPlanFilterActive"  # pylint: disable=protected-access
        assert widget._look_buttons["classic"].objectName() == "MissionPlanFilter"  # pylint: disable=protected-access
        tab.deleteLater()

    def test_wording_never_names_a_gender(self) -> None:
        """The look's labels and tip describe shape only, in every language."""
        words = ("girl", "boy", "female", "male", "woman", "man ", "fille", "garçon", "فتاة", "ولد", "أنثى", "ذكر")
        for code in (LanguageCode.EN, LanguageCode.FR, LanguageCode.AR):
            manager = LanguageManager()
            original = manager.current_language()
            manager.set_language(code)
            strings = manager.strings()
            text = " ".join((
                strings.mission_lead_look, strings.mission_look_classic, strings.mission_look_rounded,
                strings.mission_lead_look_tip
            )).lower()
            manager.set_language(original)
            assert not any(word in text for word in words)

    def test_both_looks_are_drawn_plain_and_dressed(self, qapp) -> None:  # pylint: disable=unused-argument
        """The rounded look is drawn differently from the classic one, plain and in traditional dress."""
        images = []
        for dressed in (False, True):
            for look in (MissionRobotLook.CLASSIC, MissionRobotLook.ROUNDED):
                view = AgentNetworkView()
                view.resize(400, 300)
                view.set_dressed(dressed)
                view.set_agents([dataclasses.replace(_agent_view("lead", is_lead=True), look=look)])
                images.append(view.grab().toImage())
                view.deleteLater()

        assert images[0] != images[1] and images[2] != images[3] and images[0] != images[2]


class TestAgentNames:
    """Agents get short, stable, distinct names."""

    def test_names_are_stable_and_distinct(self) -> None:
        """The same agents always get the same names, and no two share one."""
        agents = [
            MissionAgent("lead", "Mission-1", True, MissionAgentState.IDLE, ""),
            MissionAgent("a", "dAI-a", False, MissionAgentState.WORKING, "", "lead"),
            MissionAgent("b", "dAI-b", False, MissionAgentState.THINKING, "", "lead"),
        ]

        first = agent_names("mission-1", agents)
        second = agent_names("mission-1", agents)

        assert first == second
        assert len(set(first.values())) == 3
        assert all(not name.startswith(("Mission-", "dAI-")) for name in first.values())


class TestAgentNetwork:
    """The network places each agent below the one that delegated to it, and opens agents on click."""

    def test_agents_are_laid_out_by_who_delegated_to_whom(self, qapp) -> None:  # pylint: disable=unused-argument
        """The lead is on top, its delegates below it, and theirs below them."""
        network = AgentNetworkView()
        network.resize(800, 600)
        network.set_agents([
            _agent_view("lead", is_lead=True, activity="thinking"),
            _agent_view("a", parent_id="lead", activity="working"),
            _agent_view("b", parent_id="lead", activity="waiting"),
            _agent_view("c", parent_id="a"),
        ])

        levels = {node.node_id: node.level for node in network._nodes}  # pylint: disable=protected-access
        assert levels == {"lead": 0, "a": 1, "b": 1, "c": 2}
        assert network.sizeHint().height() > 2 * 100
        network.deleteLater()

    def test_clicking_an_agent_opens_it(self, qapp) -> None:  # pylint: disable=unused-argument
        """Clicking a delegate's robot asks for its conversation."""
        network = AgentNetworkView()
        network.resize(800, 600)
        clicked: list[str] = []
        network.agent_clicked.connect(clicked.append)
        network.set_agents([_agent_view("lead", is_lead=True), _agent_view("a", parent_id="lead")])
        nodes = {node.node_id: node for node in network._nodes}  # pylint: disable=protected-access

        QTest.mouseClick(network, Qt.MouseButton.LeftButton, pos=nodes["a"].center.toPoint())

        assert clicked == ["a"]
        network.deleteLater()


class TestTalkingAgents:
    """Agents say what they are doing, and a waiting agent can be answered from its speech bubble."""

    def test_waiting_agent_offers_approve_and_reject_once_it_has_spoken(self, qapp) -> None:  # pylint: disable=unused-argument
        """The buttons appear when the remark is typed out, and answering reports the decision once."""
        network = AgentNetworkView()
        network.resize(800, 600)
        approved: list[str] = []
        network.decision_approved.connect(approved.append)
        waiting = dataclasses.replace(
            _agent_view("a", parent_id="lead", activity="waiting"),
            speech="I need your approval: Run the tests", decision_id="decision-1",
        )
        network.set_agents([_agent_view("lead", is_lead=True), waiting], "Approve", "Reject")
        _decision_id, (approve, _unsure, reject, _more) = network._buttons["a"]  # pylint: disable=protected-access
        assert approve.isHidden() and reject.isHidden()

        network._phase += 10  # pylint: disable=protected-access
        network._place_buttons()  # pylint: disable=protected-access
        assert not approve.isHidden() and not reject.isHidden()
        assert approve.text() == "Approve"

        approve.click()
        assert approved == ["decision-1"]
        assert not approve.isEnabled() and not reject.isEnabled()

        network.set_agents([_agent_view("lead", is_lead=True), _agent_view("a", parent_id="lead")])
        assert not network._buttons  # pylint: disable=protected-access
        network.deleteLater()

    def test_a_repeated_remark_is_not_typed_out_again(self, qapp) -> None:  # pylint: disable=unused-argument
        """Only a new remark starts typing afresh."""
        network = AgentNetworkView()
        network.resize(800, 600)
        lead = dataclasses.replace(_agent_view("lead", is_lead=True, activity="thinking"), speech="Thinking…")
        network.set_agents([lead])
        network._phase += 5  # pylint: disable=protected-access
        network.set_agents([lead])
        assert not network._typing("lead")  # pylint: disable=protected-access

        network.set_agents([dataclasses.replace(lead, speech="Writing a.md for you…")])
        assert network._typing("lead")  # pylint: disable=protected-access
        network.deleteLater()

    def test_agents_say_what_they_are_doing(self, mindspace_sandbox, submitted) -> None:  # pylint: disable=unused-argument
        """The lead says which file it is writing, and asks for approval with buttons when it needs it."""
        async def run() -> None:
            tab = MissionTab("mission-tab")
            tab.attach_service()
            tab._widget.submit_requested.emit("Write the docs")  # pylint: disable=protected-access
            for _ in range(5):
                await asyncio.sleep(0)

            service = MissionServiceHolder().current_service()
            assert service is not None
            mission = service.missions()[0]
            conversation = service._lead_for(mission).conversation  # pylint: disable=protected-access
            call = AIMessage.create(source=AIMessageSource.TOOL_CALL, content="", completed=False)
            call.tool_calls = [AIToolCall(id="t", name="filesystem", arguments={
                "operation": "write_file", "path": "docs/guide/intro.md"
            })]
            await conversation._trigger_event(AIConversationEvent.MESSAGE_ADDED, call)  # pylint: disable=protected-access
            tab._refresh()  # pylint: disable=protected-access
            lead = tab._widget._agents[0]  # pylint: disable=protected-access
            assert lead.speech == "Writing intro.md for you…"
            assert not lead.decision_id

            request = asyncio.create_task(conversation._request_tool_authorization(  # pylint: disable=protected-access
                "terminal", {"operation": "send_command"}, "Run the tests", None, True,
                AIToolApprovalKind.STANDARD
            ))
            for _ in range(5):
                await asyncio.sleep(0)

            tab._refresh()  # pylint: disable=protected-access
            lead = tab._widget._agents[0]  # pylint: disable=protected-access
            assert lead.speech == "I need your approval: Run the tests"
            assert lead.decision_id == service.decisions()[0].decision_id
            assert lead.decision_destructive

            request.cancel()
            tab.close_tab()
            tab.deleteLater()
            MissionServiceHolder().release()

        asyncio.run(run())

    def test_waiting_agent_can_be_told_to_finish_waiting(self, qapp) -> None:  # pylint: disable=unused-argument
        """An agent in a clock wait offers Finish waiting, which reports the agent once."""
        network = AgentNetworkView()
        network.resize(800, 600)
        finished: list[str] = []
        network.wait_finish_requested.connect(finished.append)
        sleeping = dataclasses.replace(
            _agent_view("lead", is_lead=True, activity="working"),
            speech="Taking a planned pause of 2m.", wait_seconds=120.0, wait_started=1000.0,
        )
        network.set_agents([sleeping], "Approve", "Reject", "Finish waiting", "{0} left")
        network._phase += 10  # pylint: disable=protected-access
        network._place_buttons()  # pylint: disable=protected-access
        _key, (finish,) = network._buttons["lead"]  # pylint: disable=protected-access
        assert finish.text() == "Finish waiting"
        assert not finish.isHidden()

        finish.click()
        assert finished == ["lead"]
        assert not finish.isEnabled()
        network.deleteLater()

    def test_network_height_does_not_change_as_agents_talk(self, qapp) -> None:  # pylint: disable=unused-argument
        """Every agent has the same space for its card, so speech never makes the view jump."""
        network = AgentNetworkView()
        network.resize(800, 600)
        quiet = _agent_view("lead", is_lead=True)
        network.set_agents([quiet])
        height = network.sizeHint().height()

        network.set_agents([dataclasses.replace(quiet, speech="A much longer remark " * 20)])
        assert network.sizeHint().height() == height
        network.deleteLater()


class TestDecisionReasons:
    """Long approval requests are summarised on the card, with the rest kept in the detail."""

    def test_long_reason_is_split_into_a_summary_and_the_rest(self) -> None:
        """The first paragraph is the summary; later paragraphs go with the detail."""
        summary, rest = mission_widget_module._split_reason(  # pylint: disable=protected-access
            "The AI wants to delegate a task.\n\nTask prompt:\nDo the thing"
        )
        assert summary == "The AI wants to delegate a task."
        assert rest == "Task prompt:\nDo the thing"

        summary, rest = mission_widget_module._split_reason("x" * 500)  # pylint: disable=protected-access
        assert len(summary) <= 220 and summary.endswith("…")
        assert rest == "x" * 500


def _view(completed: bool, stage: int, lead_message: str = "All done: the docs are in docs/.") -> MissionView:
    """Return a minimal mission view at a stage of its journey."""
    header = MissionHeaderView(
        title="Write the docs", summary="", status_text="Done" if completed else "Running",
        tone=MissionTone.SUCCESS if completed else MissionTone.ACCENT, progress=1.0 if completed else 0.5,
        progress_text="", can_stop=not completed, can_resume=False, is_classic=False, live=not completed,
        auto_approve="off", stage=stage, stage_tone=MissionTone.SUCCESS if completed else MissionTone.ACCENT
    )
    return MissionView(
        header=header, stats=_stats(), steps=[], agents=[], agents_badge="", activity=[],
        lead_message="" if completed else lead_message, lead_message_time="10:30", awaiting_reply=False,
        completed=completed, report_text="Steps done: 2 of 2  ·  Agents on the team: 1",
        report_message=lead_message if completed else "",
    )


class TestEverythingBanner:
    """While a mission approves everything, a warning that cannot be scrolled away says so and offers to turn it off."""

    def test_banner_shows_only_while_everything_is_on(self, qapp) -> None:  # pylint: disable=unused-argument
        """The banner names the mission at Everything, and is hidden at other levels, in Classic and with no mission."""
        widget = MissionWidget()
        view = _view(completed=False, stage=2)
        everything = dataclasses.replace(view, header=dataclasses.replace(view.header, auto_approve="all"))

        widget.set_mission(everything)
        assert not widget._everything_banner.isHidden()  # pylint: disable=protected-access
        assert "Write the docs" in widget._everything_text.text()  # pylint: disable=protected-access

        widget.set_mission(view)
        assert widget._everything_banner.isHidden()  # pylint: disable=protected-access

        widget.set_mission(dataclasses.replace(
            everything, header=dataclasses.replace(everything.header, is_classic=True)
        ))
        assert widget._everything_banner.isHidden()  # pylint: disable=protected-access

        widget.set_mission(everything)
        widget.set_mission(None)
        assert widget._everything_banner.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_banner_stays_in_view_outside_the_scrolling_page(self, qapp) -> None:  # pylint: disable=unused-argument
        """The banner is not part of the page that scrolls."""
        widget = MissionWidget()
        assert not widget._scroll.isAncestorOf(widget._everything_banner)  # pylint: disable=protected-access
        widget.deleteLater()

    def test_turn_off_asks_for_off(self, qapp) -> None:  # pylint: disable=unused-argument
        """Turn off asks the owner for the Off level, as choosing Off in the level row does."""
        widget = MissionWidget()
        chosen: list[str] = []
        widget.auto_approve_selected.connect(chosen.append)
        widget._everything_off_button.click()  # pylint: disable=protected-access
        assert chosen == ["off"]
        widget.deleteLater()


@pytest.fixture
def still():
    """Reduce motion for one test, and restore it afterwards, as the choice is shared by every view."""
    MissionMotion().set_reduced(True)
    yield
    MissionMotion().set_reduced(False)


class TestUpdatesKeepWhatIsShown:
    """An update rebuilds only what changed, so a busy mission does not stall the interface."""

    def test_new_message_keeps_the_bubbles_already_shown(self, qapp) -> None:  # pylint: disable=unused-argument
        """Adding to the conversation keeps every earlier row; changing the last entry replaces only it."""
        widget = MissionWidget()
        chat = [MissionChatView("user", "You", "Write the docs", "10:00"), MissionChatView("lead", "Theo", "On it.", "10:01")]
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), conversation=chat))
        first = [row for _key, row in widget._chat_rows]  # pylint: disable=protected-access

        longer = chat + [MissionChatView("tool", "", "Read docs/a.md", "10:02")]
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), conversation=longer))
        rows = [row for _key, row in widget._chat_rows]  # pylint: disable=protected-access
        assert rows[:2] == first and len(rows) == 3
        assert [widget._chat_layout.itemAt(i).widget() for i in range(3)] == rows  # pylint: disable=protected-access

        changed = chat[:1] + [MissionChatView("lead", "Theo", "Done.", "10:03")]
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), conversation=changed))
        rows = [row for _key, row in widget._chat_rows]  # pylint: disable=protected-access
        assert rows[0] is first[0] and rows[1] is not first[1] and len(rows) == 2
        assert widget._chat_layout.count() == 2  # pylint: disable=protected-access
        widget.deleteLater()

    def test_new_activity_keeps_the_rows_already_shown(self, qapp) -> None:  # pylint: disable=unused-argument
        """A new entry at the top is the only row made; the rest are kept, in order."""
        widget = MissionWidget()
        older = [MissionActivityView("▶", f"Step {i}", f"10:00:0{i}", MissionTone.INFO) for i in range(3)]
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), activity=older))
        before = [row for _key, row in widget._activity_rows]  # pylint: disable=protected-access

        newer = [MissionActivityView("✓", "Done", "10:00:09", MissionTone.SUCCESS)] + older
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), activity=newer))
        after = [row for _key, row in widget._activity_rows]  # pylint: disable=protected-access
        assert after[1:] == before
        assert [widget._activity_layout.itemAt(i).widget() for i in range(4)] == after  # pylint: disable=protected-access
        widget.deleteLater()

    def test_hidden_pill_stops_pulsing_until_shown(self, qapp) -> None:  # pylint: disable=unused-argument
        """A live pill that is not on screen keeps no timer running."""
        host = QWidget()
        pill = StatusPill(host)
        pill.set_pill("Running", MissionTone.ACCENT, pulsing=True)
        pill._advance_pulse()  # pylint: disable=protected-access
        assert not pill._pulse_timer.isActive()  # pylint: disable=protected-access

        host.show()
        assert pill._pulse_timer.isActive()  # pylint: disable=protected-access
        host.deleteLater()


class TestReducedMotion:
    """With motion reduced, Mission Control draws everything in its final state at once."""

    def test_remarks_are_shown_whole_and_the_agents_stand_still(self, qapp, still) -> None:  # pylint: disable=unused-argument
        """A new remark is not typed out, and nothing animates while nobody is waiting."""
        network = AgentNetworkView()
        network.resize(800, 600)
        working = dataclasses.replace(
            _agent_view("a", parent_id="lead", activity="working"), speech="Writing intro.md for you…"
        )
        network.set_agents([_agent_view("lead", is_lead=True), working])
        network.show()

        assert not network._typing("a")  # pylint: disable=protected-access
        assert not network._timer.isActive()  # pylint: disable=protected-access
        network.deleteLater()

    def test_remark_being_typed_is_finished_when_motion_is_reduced(self, qapp) -> None:  # pylint: disable=unused-argument
        """Turning motion down shows a half-typed remark whole straight away."""
        network = AgentNetworkView()
        network.resize(800, 600)
        working = dataclasses.replace(
            _agent_view("a", parent_id="lead", activity="working"), speech="Writing intro.md for you…"
        )
        network.set_agents([_agent_view("lead", is_lead=True), working])
        assert network._typing("a")  # pylint: disable=protected-access

        MissionMotion().set_reduced(True)
        try:
            network.apply_motion()
            assert not network._typing("a")  # pylint: disable=protected-access

        finally:
            MissionMotion().set_reduced(False)

        network.deleteLater()

    def test_nothing_fades_spins_pulses_glides_or_flies(self, qapp, still) -> None:  # pylint: disable=unused-argument
        """Fades, spinners, pulses, the journey's glide and confetti all stay still."""
        card = QWidget()
        fade_in(card)
        assert card.graphicsEffect() is None

        spinner = BusySpinner(MissionTone.ACCENT)
        spinner.advance()
        assert spinner._angle == 0  # pylint: disable=protected-access

        pill = StatusPill()
        pill.set_pill("Running", MissionTone.ACCENT, pulsing=True)
        assert not pill._pulse_timer.isActive()  # pylint: disable=protected-access

        journey = MissionJourney()
        journey.set_labels(["You asked", "AI plans it", "AI team works", "Job done"])
        journey.show()
        journey.set_stage(2, MissionTone.ACCENT, live=True)
        assert journey._shown_stage == 2  # pylint: disable=protected-access
        assert not journey._timer.isActive()  # pylint: disable=protected-access

        page = QWidget()
        page.resize(400, 300)
        overlay = ConfettiOverlay(page)
        overlay.burst(QPointF(200, 150))
        assert not overlay.isVisible()
        for widget in (card, spinner, pill, journey, page):
            widget.deleteLater()

    def test_checkbox_shows_the_choice_and_reports_changes(self, qapp) -> None:  # pylint: disable=unused-argument
        """Showing the saved choice reports nothing; ticking the box reports the new choice."""
        widget = MissionWidget()
        changes: list[bool] = []
        widget.reduce_motion_toggled.connect(changes.append)
        try:
            widget.set_reduce_motion(True)
            assert widget._reduce_motion.isChecked() and MissionMotion().reduced()  # pylint: disable=protected-access
            assert not changes

            widget._reduce_motion.setChecked(False)  # pylint: disable=protected-access
            assert changes == [False]

        finally:
            widget.set_reduce_motion(False)

        widget.deleteLater()


class TestAgentPictureForEveryone:
    """The agent picture can be left with Tab and is described in words for assistive technology."""

    def test_tab_moves_on_past_the_picture(self, qapp) -> None:  # pylint: disable=unused-argument
        """Tab and Shift+Tab leave the picture for the controls around it; it does not keep the keyboard."""
        host = QWidget()
        layout = QVBoxLayout(host)
        before, network, after = QPushButton("before"), AgentNetworkView(), QPushButton("after")
        for widget in (before, network, after):
            layout.addWidget(widget)

        network.set_agents([_agent_view("lead", is_lead=True), _agent_view("a", parent_id="lead")])
        host.show()
        QTest.qWaitForWindowExposed(host)

        network.setFocus()
        QTest.keyClick(network, Qt.Key.Key_Tab)
        assert QApplication.focusWidget() is after

        network.setFocus()
        QTest.keyClick(network, Qt.Key.Key_Backtab, Qt.KeyboardModifier.ShiftModifier)
        assert QApplication.focusWidget() is before
        host.deleteLater()

    def test_picture_describes_every_agent_and_the_highlighted_one_first(self, qapp) -> None:  # pylint: disable=unused-argument
        """Each agent is described with what it is doing; moving the highlight brings that agent to the front."""
        network = AgentNetworkView()
        lead = dataclasses.replace(_agent_view("lead", is_lead=True), speech="Planning the docs")
        helper = dataclasses.replace(_agent_view("a", parent_id="lead", activity="working"), speech="Writing intro.md")
        network.set_agents([lead, helper])

        description = network.accessibleDescription()
        assert "LEAD" in description and "Planning the docs" in description
        assert "A" in description and "Writing intro.md" in description

        index = next(i for i, node in enumerate(network._nodes) if node.node_id == "a")  # pylint: disable=protected-access
        network._focus_node(index)  # pylint: disable=protected-access
        assert network.accessibleDescription().splitlines()[0].startswith("A ")
        network.deleteLater()


class TestMissionAtAGlance:
    """The mission is summed up at the top, and the details below can be folded away."""

    @staticmethod
    def _snapshot(
        mission: Mission, status: MissionStatus, lead_state: MissionAgentState = MissionAgentState.IDLE,
        conversation: list[MissionExchange] | None = None, decisions: int = 0
    ) -> MissionSnapshot:
        decision = MissionDecision(
            decision_id="d", context_id="lead", conversation_title="lead", mission_id=mission.mission_id,
            tool_name="terminal", reason="Run make", detail=None, destructive=True,
            requested_at=datetime.now(timezone.utc),
        )
        return MissionSnapshot(
            mission=mission, status=status,
            agents=[MissionAgent("lead", "lead", True, lead_state, "")],
            decisions=[decision] * decisions, activity=[], lead_message="", lead_message_at=None,
            conversation=conversation or [],
        )

    @staticmethod
    def _mission() -> Mission:
        return Mission(
            mission_id="m", objective="Write the docs", title="Write the docs", lead_path="lead.conv",
            created_at="2026-11-10T09:00:00+00:00",
            tasks=[
                MissionTask("1", "Outline", "", MissionTaskStatus.COMPLETED),
                MissionTask("2", "Draft", "", MissionTaskStatus.COMPLETED),
                MissionTask("3", "Review", "", MissionTaskStatus.PENDING),
            ],
        )

    def test_glance_says_what_is_happening_and_how_far_the_mission_has_got(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """The lead says what is happening unless a notice already does; progress names the steps done and next."""
        tab = MissionTab("mission")
        mission = self._mission()

        running = tab._mission_view(self._snapshot(mission, MissionStatus.RUNNING, MissionAgentState.THINKING)).glance  # pylint: disable=protected-access
        assert running is not None
        assert running.now_text.startswith(f"{agent_names('m', [MissionAgent('lead', 'lead', True, MissionAgentState.IDLE, '')])['lead']}: ")
        assert running.progress_text == "Step 2 of 3 done: Draft  ·  Next: Review"

        for noticed in (MissionStatus.INTERRUPTED, MissionStatus.PAUSED, MissionStatus.FAILED):
            glance = tab._mission_view(self._snapshot(mission, noticed)).glance  # pylint: disable=protected-access
            assert glance is not None and glance.now_text == ""

        stopped = tab._mission_view(self._snapshot(mission, MissionStatus.STOPPED)).glance  # pylint: disable=protected-access
        assert stopped is not None and stopped.progress_text == "Finished: Draft"

        mission.tasks[2].status = MissionTaskStatus.BLOCKED
        blocked = tab._mission_view(self._snapshot(mission, MissionStatus.IDLE)).glance  # pylint: disable=protected-access
        assert blocked is not None and blocked.progress_text.endswith("Blocked step: Review")

        mission.tasks = []
        mission.history = [MissionPhase("Earlier docs", "", [], "2026-11-09T09:00:00+00:00")]
        fresh = tab._mission_view(self._snapshot(mission, MissionStatus.PLANNING)).glance  # pylint: disable=protected-access
        assert fresh is not None and fresh.progress_text.startswith("Finished: Earlier docs")
        tab.deleteLater()

    def test_glance_names_what_the_user_asked_for_in_this_round(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """The glance shows the request the current round answers: the objective, then each follow-up as it is sent."""
        tab = MissionTab("mission")
        mission = self._mission()

        def glance() -> MissionGlanceView:
            view = tab._mission_view(self._snapshot(mission, MissionStatus.RUNNING)).glance  # pylint: disable=protected-access
            assert view is not None
            return view

        assert glance().asked_detail == mission.objective
        mission.request = "Add a changelog\nwith every release"
        assert (glance().asked_text, glance().asked_detail) == ("Add a changelog", "Add a changelog\nwith every release")
        mission.follow_up = "Now translate it"
        assert glance().asked_text == "Now translate it"
        tab.deleteLater()

    def test_earlier_round_says_what_it_changed_and_cost(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """A counted round lists its files, lines and tokens; one from before they were kept says nothing."""
        tab = MissionTab("mission")
        counted = MissionPhase(
            "Docs", "", [], "2026-11-09T09:00:00+00:00", tokens=85000, files_created=2, files_changed=1,
            lines_added=120, lines_removed=4,
        )
        assert tab._round_summary(counted) == "2 created  ·  1 changed  ·  +120 −4 lines  ·  85k tokens"  # pylint: disable=protected-access
        assert tab._round_summary(MissionPhase("Old", "", [], "2026-11-09T09:00:00+00:00")) == ""  # pylint: disable=protected-access
        tab.deleteLater()

    def test_tokens_say_what_this_round_has_cost(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """Once a mission has earlier rounds, its token count adds what the current round has used."""
        tab = MissionTab("mission")
        mission = self._mission()
        mission.input_tokens = 1_200_000
        assert "this round" not in tab._tokens_text(mission)  # pylint: disable=protected-access
        mission.history = [MissionPhase("Earlier docs", "", [], "2026-11-09T09:00:00+00:00")]
        mission.round_tokens_from = 1_000_000
        assert tab._tokens_text(mission).endswith("200k this round")  # pylint: disable=protected-access
        tab.deleteLater()

    def test_follow_up_to_a_finished_mission_shows_it_is_being_worked_on(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """While the lead works on the user's latest message, the message is named at the top; not before or after."""
        tab = MissionTab("mission")
        mission = self._mission()
        follow_up = [
            MissionExchange(MissionSpeaker.USER, "Write the docs"),
            MissionExchange(MissionSpeaker.LEAD, "All done."),
            MissionExchange(MissionSpeaker.USER, "Now add a changelog\nwith every release"),
        ]

        working = self._snapshot(mission, MissionStatus.RUNNING, MissionAgentState.THINKING, follow_up)
        assert tab._working_on_text(working) == "Working on your message: \u201cNow add a changelog\u201d"  # pylint: disable=protected-access

        # Just sent: the lead has not connected yet, but the message is already being dealt with.
        sent = self._snapshot(mission, MissionStatus.RUNNING, MissionAgentState.IDLE, follow_up)
        assert tab._working_on_text(sent).startswith("Working on your message")  # pylint: disable=protected-access

        for status, state in (
            (MissionStatus.FAILED, MissionAgentState.ERROR), (MissionStatus.STOPPED, MissionAgentState.IDLE),
            (MissionStatus.INTERRUPTED, MissionAgentState.IDLE),
        ):
            assert tab._working_on_text(self._snapshot(mission, status, state, follow_up)) == ""  # pylint: disable=protected-access

        answered = self._snapshot(
            mission, MissionStatus.RUNNING, MissionAgentState.WORKING,
            follow_up + [MissionExchange(MissionSpeaker.LEAD, "Adding it now.")]
        )
        assert tab._working_on_text(answered) == ""  # pylint: disable=protected-access

        first = self._snapshot(mission, MissionStatus.PLANNING, MissionAgentState.THINKING, follow_up[:1])
        assert tab._working_on_text(first) == ""  # pylint: disable=protected-access

        mission.mode = MissionMode.CLASSIC
        classic = tab._mission_view(working)  # pylint: disable=protected-access
        assert classic.glance is None and classic.working_on_text == ""
        tab.deleteLater()

    def test_details_fold_away_and_come_back(self, qapp) -> None:  # pylint: disable=unused-argument
        """Hiding the details leaves the glance, the header and the inbox; showing them brings everything back."""
        widget = MissionWidget()
        glance = MissionGlanceView("LEAD: Drafting", MissionTone.ACCENT, "Step 1 of 2 done: Outline")
        view = dataclasses.replace(
            _view(completed=False, stage=2), glance=glance,
            results=[MissionResultView("r1", "Round 1", "You asked: docs", "Done.")],
        )
        widget.set_mission(view)
        details = (widget._lower_container, widget._activity_card, widget._results_card)  # pylint: disable=protected-access
        assert not widget._glance.isHidden()  # pylint: disable=protected-access
        assert all(not card.isHidden() for card in details)

        widget._details_button.click()  # pylint: disable=protected-access
        assert all(card.isHidden() for card in details)
        assert not widget._glance.isHidden() and not widget._inbox_card.isHidden()  # pylint: disable=protected-access

        widget._details_button.click()  # pylint: disable=protected-access
        assert all(not card.isHidden() for card in details)
        widget.deleteLater()

    def test_working_on_strip_names_the_message(self, qapp) -> None:  # pylint: disable=unused-argument
        """The strip shows only while there is a message being worked on."""
        widget = MissionWidget()
        widget.set_mission(dataclasses.replace(
            _view(completed=False, stage=2), working_on_text="Working on your message: \u201cAdd a changelog\u201d"
        ))
        assert not widget._working_on.isHidden()  # pylint: disable=protected-access
        assert "Add a changelog" in widget._working_on_text.text()  # pylint: disable=protected-access

        widget.set_mission(_view(completed=False, stage=2))
        assert widget._working_on.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()


class TestMilestonesAndCelebration:
    """A finished step is reported as progress; only the whole mission is celebrated, once, when watched."""

    @staticmethod
    def _mission(statuses: list[MissionTaskStatus]) -> Mission:
        return Mission(
            mission_id="m", objective="Write the docs", title="Write the docs", lead_path="lead.conv",
            created_at="2026-11-10T09:00:00+00:00",
            tasks=[MissionTask(str(i + 1), f"Step {i + 1}", "", status) for i, status in enumerate(statuses)],
        )

    @staticmethod
    def _snapshot(mission: Mission, status: MissionStatus) -> MissionSnapshot:
        return MissionSnapshot(
            mission=mission, status=status, agents=[], decisions=[], activity=[], lead_message="All done.",
            lead_message_at=None,
        )

    def test_finished_step_says_what_comes_next(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """A step done while others remain is reported with the next one, never as the mission done."""
        tab = MissionTab("mission")
        done, active, pending = MissionTaskStatus.COMPLETED, MissionTaskStatus.IN_PROGRESS, MissionTaskStatus.PENDING
        going = self._snapshot(self._mission([done, active, pending]), MissionStatus.RUNNING)
        assert tab._milestone_text(going) == "Step 1 of 3 done: Step 1  ·  Next: Step 2"  # pylint: disable=protected-access

        finished = self._snapshot(self._mission([done, done]), MissionStatus.COMPLETED)
        assert tab._milestone_text(finished) == ""  # pylint: disable=protected-access

        # Every step done, but the goal not yet met: the lead is planning what is left, not finished.
        short_of_goal = self._snapshot(self._mission([done, done]), MissionStatus.RUNNING)
        assert tab._milestone_text(short_of_goal) == (  # pylint: disable=protected-access
            "Step 2 of 2 done: Step 2  ·  Next: planning what is left of the goal"
        )

        asked_more = self._mission([done, done])
        asked_more.follow_up = "Now add a changelog"
        assert tab._milestone_text(self._snapshot(asked_more, MissionStatus.PLANNING)) == (  # pylint: disable=protected-access
            "Step 2 of 2 done: Step 2  ·  Next: planning your new request"
        )

        new_round = self._mission([pending])
        new_round.history = [MissionPhase("Write the guide", "", [], "2026-11-09T09:00:00+00:00")]
        assert tab._milestone_text(self._snapshot(new_round, MissionStatus.RUNNING)) == (  # pylint: disable=protected-access
            "Finished: Write the guide  ·  Next: Step 1"
        )
        assert tab._milestone_text(self._snapshot(self._mission([pending]), MissionStatus.RUNNING)) == ""  # pylint: disable=protected-access
        tab.deleteLater()

    def test_completion_is_celebrated_once_and_only_when_watched(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """Opening a finished mission does not celebrate; watching it finish does, once; finishing again does not."""
        tab = MissionTab("mission")
        tab._widget.isVisible = lambda: True  # type: ignore[method-assign]  # pylint: disable=protected-access
        marked: list[str] = []
        service = types.SimpleNamespace(mark_celebrated=marked.append)
        mission = self._mission([MissionTaskStatus.COMPLETED])

        def shown(status: MissionStatus) -> bool:
            snapshot = self._snapshot(mission, status)
            view = tab._with_celebration(service, snapshot, tab._mission_view(snapshot))  # type: ignore[arg-type]  # pylint: disable=protected-access
            return view.celebrate

        assert not shown(MissionStatus.COMPLETED)
        assert not shown(MissionStatus.RUNNING)
        assert shown(MissionStatus.COMPLETED)
        assert marked == ["m"]

        mission.celebrated = True
        assert not shown(MissionStatus.RUNNING)
        assert not shown(MissionStatus.COMPLETED)
        assert marked == ["m"]
        tab.deleteLater()

    def test_request_is_shown_with_the_whole_of_it_on_hover(self, qapp) -> None:  # pylint: disable=unused-argument
        """What the user asked for is a fact of its own, shortened, with the whole request as its tooltip."""
        widget = MissionWidget()
        widget.set_mission(dataclasses.replace(
            _view(completed=False, stage=2),
            glance=MissionGlanceView("", MissionTone.ACCENT, "", "Add a changelog", "Add a changelog\nwith every release"),
        ))
        cell, _badge, caption, value = widget._glance_cells["asked"]  # pylint: disable=protected-access
        assert not cell.isHidden()
        assert caption.text() == "YOU ASKED"
        assert value.text() == "Add a changelog"
        assert value.toolTip() == "Add a changelog\nwith every release"
        widget.deleteLater()

    def test_glance_facts_show_with_their_text_and_hide_without(self, qapp) -> None:  # pylint: disable=unused-argument
        """Each fact under the title appears only when it has something to say, and the facts go when neither has."""
        widget = MissionWidget()
        view = _view(completed=False, stage=2)
        now_cell, _badge, _caption, now_value = widget._glance_cells["now"]  # pylint: disable=protected-access
        progress_cell, _badge, _caption, progress_value = widget._glance_cells["progress"]  # pylint: disable=protected-access

        widget.set_mission(dataclasses.replace(
            view, glance=MissionGlanceView("Theo: Drafting", MissionTone.ACCENT, "Step 1 of 3 done: Outline")
        ))
        assert not widget._glance.isHidden()  # pylint: disable=protected-access
        assert now_value.text() == "Theo: Drafting" and progress_value.text() == "Step 1 of 3 done: Outline"

        widget.set_mission(dataclasses.replace(view, glance=MissionGlanceView("", MissionTone.ACCENT, "Finished: Draft")))
        assert now_cell.isHidden() and not progress_cell.isHidden()

        widget.set_mission(dataclasses.replace(view, glance=MissionGlanceView("", MissionTone.ACCENT, "")))
        assert widget._glance.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

class TestApprovalComprehension:
    """A destructive request shows its target and whether it can be undone before it can be approved."""

    @staticmethod
    def _decision(destructive: bool, reversible: bool, target: str = "docs/a.md") -> MissionDecision:
        return MissionDecision(
            decision_id="d", context_id="c", conversation_title="Lead", mission_id=None,
            tool_name="filesystem.delete_file", reason="Delete docs/a.md", detail=None, destructive=destructive,
            requested_at=datetime.now(timezone.utc), reversible=reversible, target=target,
        )

    def test_view_names_the_target_and_says_whether_it_can_be_undone(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """Every request names its target; only a destructive one says whether it can be undone."""
        tab = MissionTab("mission")
        undoable = tab._decision_view(self._decision(destructive=True, reversible=True))  # pylint: disable=protected-access
        permanent = tab._decision_view(self._decision(destructive=True, reversible=False))  # pylint: disable=protected-access
        harmless = tab._decision_view(self._decision(destructive=False, reversible=False))  # pylint: disable=protected-access
        untargeted = tab._decision_view(self._decision(destructive=False, reversible=False, target=""))  # pylint: disable=protected-access

        assert undoable.target_text == "Acts on: docs/a.md"
        assert undoable.undo_text.startswith("Can be undone")
        assert permanent.undo_text.startswith("Cannot be undone")
        assert harmless.target_text and not harmless.undo_text
        assert not untargeted.target_text
        tab.deleteLater()

    def test_inbox_card_shows_the_target_and_undo_before_approve(self, qapp) -> None:  # pylint: disable=unused-argument
        """The card carries both facts as text the user can read and select."""
        widget = MissionWidget()
        widget.set_decisions([dataclasses.replace(
            _decision(destructive=True), target_text="Acts on: docs/a.md",
            undo_text="Cannot be undone by Humbug once approved."
        )])
        target = widget.findChildren(QLabel, "MissionDecisionTarget")
        undo = widget.findChildren(QLabel, "MissionDecisionUndo")
        assert [label.text() for label in undo] == ["Cannot be undone by Humbug once approved."]
        assert len(target) == 1 and "docs/a.md" in target[0].text().replace("\u200b", "")
        widget.deleteLater()

    def test_agent_card_sends_a_destructive_request_to_the_inbox(self, qapp) -> None:  # pylint: disable=unused-argument
        """A destructive request offers Review, which opens it in the inbox and approves nothing."""
        network = AgentNetworkView()
        network.resize(800, 600)
        approved: list[str] = []
        shown: list[str] = []
        network.decision_approved.connect(approved.append)
        network.decision_details_requested.connect(shown.append)
        waiting = dataclasses.replace(
            _agent_view("a", parent_id="lead", activity="waiting"),
            speech="I need your approval: Delete docs/a.md", decision_id="decision-1", decision_destructive=True,
        )
        network.set_agents(
            [_agent_view("lead", is_lead=True), waiting], "Approve", "Reject", review_label="Review"
        )
        _key, buttons = network._buttons["a"]  # pylint: disable=protected-access
        assert [button.text() for button in buttons][0] == "Review"
        assert "Approve" not in [button.text() for button in buttons]

        buttons[0].click()
        assert shown == ["decision-1"] and not approved
        network.deleteLater()


class TestPauseControls:
    """A working mission offers Pause; a paused one says so and offers Continue."""

    def test_pause_is_offered_while_working_and_continue_while_paused(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """The header offers Pause to a running mission, Continue to a paused one, and neither in Classic."""
        tab = MissionTab("mission")
        mission = Mission(
            mission_id="m", objective="Write the docs", title="Write the docs", lead_path="lead.conv",
            created_at="2026-11-10T09:00:00+00:00",
        )

        def header(status: MissionStatus) -> MissionHeaderView:
            snapshot = MissionSnapshot(
                mission=mission, status=status, agents=[], decisions=[], activity=[],
                lead_message="", lead_message_at=None,
            )
            return tab._mission_view(snapshot).header  # pylint: disable=protected-access

        running = header(MissionStatus.RUNNING)
        assert running.can_pause and not running.paused

        mission.paused = True
        paused = header(MissionStatus.PAUSED)
        assert paused.paused and not paused.can_pause and paused.can_stop
        assert paused.status_text == "Paused"

        mission.mode = MissionMode.CLASSIC
        classic = header(MissionStatus.PAUSED)
        assert not classic.paused and not classic.can_pause
        tab.deleteLater()

    def test_paused_mission_shows_continue_and_says_why(self, qapp) -> None:  # pylint: disable=unused-argument
        """Continue and the paused notice replace Pause, and each button asks for its action."""
        widget = MissionWidget()
        view = _view(completed=False, stage=2)
        widget.set_mission(dataclasses.replace(view, header=dataclasses.replace(view.header, can_pause=True)))
        assert not widget._pause_button.isHidden()  # pylint: disable=protected-access
        assert widget._unpause_button.isHidden() and widget._paused_notice.isHidden()  # pylint: disable=protected-access

        asked: list[str] = []
        widget.pause_requested.connect(lambda: asked.append("pause"))
        widget.unpause_requested.connect(lambda: asked.append("continue"))
        widget._pause_button.click()  # pylint: disable=protected-access

        widget.set_mission(dataclasses.replace(view, header=dataclasses.replace(view.header, paused=True)))
        assert widget._pause_button.isHidden()  # pylint: disable=protected-access
        assert not widget._unpause_button.isHidden() and not widget._paused_notice.isHidden()  # pylint: disable=protected-access
        widget._unpause_button.click()  # pylint: disable=protected-access
        assert asked == ["pause", "continue"]
        widget.deleteLater()


class TestNarrowWindows:
    """Mission Control fits the window at any width, wrapping and stacking rather than being cut off."""

    @pytest.mark.parametrize("width", [1400, 1050, 900, 700, 520, 360])
    def test_paused_mission_with_a_plan_fits_the_window(self, qapp, width: int) -> None:  # pylint: disable=unused-argument
        """No part of a paused mission's page asks for more width than the window gives it."""
        widget = MissionWidget()
        view = _view(completed=False, stage=2)
        steps = [
            dataclasses.replace(_step(n, MissionStepState.PENDING), arrangeable=True, title="Add synthetic blog data")
            for n in ("1", "2", "3")
        ]
        widget.set_mission(dataclasses.replace(
            view, steps=steps,
            header=dataclasses.replace(view.header, paused=True, can_stop=True, title="Blog page for the CBDC POC"),
        ))
        widget.show()
        widget.resize(width, 900)
        qapp.processEvents()

        content = widget._scroll.widget()  # pylint: disable=protected-access
        assert content.minimumSizeHint().width() <= widget._scroll.viewport().width()  # pylint: disable=protected-access
        assert widget.minimumSizeHint().width() <= width
        widget.deleteLater()


class TestMissionJourney:
    """The mission shows its way from the user's request to the AI's final report."""

    def test_stage_follows_the_mission_status(self) -> None:
        """Planning, working and done map to the journey's stages."""
        stage = mission_tab_module._stage  # pylint: disable=protected-access
        assert stage(MissionStatus.PLANNING, has_plan=False) == 1
        assert stage(MissionStatus.RUNNING, has_plan=False) == 1
        assert stage(MissionStatus.RUNNING, has_plan=True) == 2
        assert stage(MissionStatus.NEEDS_YOU, has_plan=True) == 2
        assert stage(MissionStatus.COMPLETED, has_plan=True) == 3

    def test_journey_has_room_for_the_stage_names(self, qapp) -> None:  # pylint: disable=unused-argument
        """The journey is tall enough for its bars and a line of stage names beneath them."""
        journey = MissionJourney()
        journey.set_labels(["You asked", "AI plans it", "AI team works", "Job done"])
        line = QFontMetrics(journey._label_font()).height()  # pylint: disable=protected-access
        assert journey.sizeHint().height() > line
        journey.deleteLater()

    def test_journey_shows_the_current_stage(self, qapp) -> None:  # pylint: disable=unused-argument
        """The journey bar is given the stage from the view."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2))

        assert widget._journey.stage() == 2  # pylint: disable=protected-access
        assert widget._report_card.isHidden()  # pylint: disable=protected-access
        assert not widget._lead_card.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_finished_mission_shows_the_final_report(self, qapp) -> None:  # pylint: disable=unused-argument
        """Once done, the lead's last message is shown as the final report, and the moment is celebrated when asked."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2))
        widget.set_mission(dataclasses.replace(_view(completed=True, stage=3), celebrate=True))

        assert not widget._report_card.isHidden()  # pylint: disable=protected-access
        assert widget._lead_card.isHidden()  # pylint: disable=protected-access
        assert "docs/" in widget._report_body.text()  # pylint: disable=protected-access
        assert widget._report_stats.text().startswith("Steps done: 2 of 2")  # pylint: disable=protected-access
        assert widget._confetti.is_celebrating()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_suggested_next_steps_are_offered_and_ask_for_the_one_clicked(self, qapp) -> None:  # pylint: disable=unused-argument
        """Each next step the lead suggests is a button on the report, and clicking one asks for it."""
        widget = MissionWidget()
        chosen: list[str] = []
        widget.next_step_selected.connect(chosen.append)
        widget.set_mission(dataclasses.replace(_view(completed=True, stage=3), next_steps=["Add tests", "Deploy"]))

        assert not widget._next_steps_row.isHidden()  # pylint: disable=protected-access
        layout = widget._next_steps_layout  # pylint: disable=protected-access
        rows = [layout.itemAt(i).widget() for i in range(layout.count())]
        assert [row.accessibleName() for row in rows] == ["Add tests", "Deploy"]
        QTest.mouseClick(rows[1], Qt.MouseButton.LeftButton)
        assert chosen == ["Deploy"]
        widget.deleteLater()

    def test_first_suggestion_is_offered_in_the_composer(self, qapp) -> None:  # pylint: disable=unused-argument
        """The composer shows the lead's first suggestion, and Tab in the empty box puts it there to send."""
        widget = MissionWidget()
        widget.set_mission(dataclasses.replace(_view(completed=True, stage=3), next_steps=["Add tests", "Deploy"]))
        widget.resize(1200, 900)
        widget.show()
        QApplication.processEvents()
        composer = widget._input  # pylint: disable=protected-access

        assert "Add tests" in composer.placeholderText()
        QTest.keyClick(composer, Qt.Key.Key_Tab)
        assert composer.toPlainText() == "Add tests"
        widget.deleteLater()

    def test_composer_offers_nothing_once_work_resumes(self, qapp) -> None:  # pylint: disable=unused-argument
        """A mission at work again offers no suggestion, and Tab does not fill the box."""
        widget = MissionWidget()
        widget.set_mission(dataclasses.replace(_view(completed=True, stage=3), next_steps=["Add tests"]))
        widget.set_mission(_view(completed=False, stage=2))
        composer = widget._input  # pylint: disable=protected-access

        assert "Add tests" not in composer.placeholderText()
        QTest.keyClick(composer, Qt.Key.Key_Tab)
        assert composer.toPlainText() == ""
        widget.deleteLater()

    def test_long_suggestions_wrap_rather_than_widen_the_report(self, qapp) -> None:  # pylint: disable=unused-argument
        """However long a suggestion is, the finished report fits a narrow window, and the composer's hint keeps to one line."""
        widget = MissionWidget()
        long_step = "Build a Gateway SDK load generator to replace the CLI-bound performance baseline " * 3
        widget.set_mission(dataclasses.replace(_view(completed=True, stage=3), next_steps=[long_step]))
        widget.resize(420, 900)
        widget.show()
        QApplication.processEvents()

        assert widget._next_steps_row.minimumSizeHint().width() < 300  # pylint: disable=protected-access
        composer = widget._input  # pylint: disable=protected-access
        hint = composer.placeholderText()
        assert hint.endswith("…") and composer.fontMetrics().horizontalAdvance(hint) <= composer.viewport().width()
        assert long_step.strip() in composer.toolTip()
        widget.deleteLater()

    def test_sending_a_message_takes_the_user_to_what_they_asked(self, qapp) -> None:  # pylint: disable=unused-argument
        """Once the mission shows a message the user sent, the page glides to the request; it does not before or again."""
        widget = MissionWidget()
        widget.resize(1200, 900)
        widget.show()
        asked = MissionGlanceView("", MissionTone.ACCENT, "", "Add tests", "Add tests")
        working = dataclasses.replace(_view(completed=False, stage=2), glance=asked)
        glided: list[QWidget] = []
        widget.glide_to = glided.append  # type: ignore[method-assign]

        widget.set_mission(dataclasses.replace(_view(completed=True, stage=3), glance=asked, next_steps=["Add tests"]))
        layout = widget._next_steps_layout  # pylint: disable=protected-access
        QTest.mouseClick(layout.itemAt(0).widget(), Qt.MouseButton.LeftButton)
        # The mission has not taken up the message yet, so the page stays on the report.
        widget.set_mission(dataclasses.replace(_view(completed=True, stage=3), glance=asked, next_steps=["Add tests"]))
        assert not glided

        widget.set_mission(working)
        assert glided == [widget._glance_cells["asked"][0]]  # pylint: disable=protected-access
        widget.set_mission(working)
        assert len(glided) == 1

        widget._input.setPlainText("And the docs")  # pylint: disable=protected-access
        QTest.keyClick(widget._input, Qt.Key.Key_Return, Qt.KeyboardModifier.ControlModifier)  # pylint: disable=protected-access
        widget.set_mission(working)
        assert len(glided) == 2
        widget.deleteLater()

    def test_message_to_a_mission_with_no_request_shown_leaves_the_page(self, qapp) -> None:  # pylint: disable=unused-argument
        """Where nothing shows what was asked, as in a classic mission, sending a message does not move the page later."""
        widget = MissionWidget()
        widget.show()
        glided: list[QWidget] = []
        widget.glide_to = glided.append  # type: ignore[method-assign]
        widget.set_mission(_view(completed=False, stage=2))
        widget._input.setPlainText("Hello")  # pylint: disable=protected-access
        QTest.keyClick(widget._input, Qt.Key.Key_Return, Qt.KeyboardModifier.ControlModifier)  # pylint: disable=protected-access
        widget.set_mission(_view(completed=False, stage=2))
        widget.set_mission(dataclasses.replace(
            _view(completed=False, stage=2), glance=MissionGlanceView("", MissionTone.ACCENT, "", "Later", "Later")
        ))
        assert not glided
        widget.deleteLater()

    def test_run_again_asks_for_the_checks_to_be_run(self, qapp) -> None:  # pylint: disable=unused-argument
        """The Done Checks card's Run again button reports that the user wants the checks run."""
        widget = MissionWidget()
        asked: list[bool] = []
        widget.checks_rerun_requested.connect(lambda: asked.append(True))
        widget._checks_rerun.click()  # pylint: disable=protected-access
        assert asked == [True] and widget._checks_rerun.text() == "Run again"  # pylint: disable=protected-access
        widget.deleteLater()

    def test_report_without_suggestions_offers_none(self, qapp) -> None:  # pylint: disable=unused-argument
        """A finished mission whose lead suggested nothing shows no next steps."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=True, stage=3))
        assert widget._next_steps_row.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_opening_the_report_folds_does_not_celebrate_again(self, qapp) -> None:  # pylint: disable=unused-argument
        """Showing or hiding the steps and what happened after a celebrated finish throws no more confetti."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2))
        bursts: list[QPointF] = []
        widget._confetti.burst = bursts.append  # type: ignore[method-assign]  # pylint: disable=protected-access
        widget.set_mission(dataclasses.replace(_view(completed=True, stage=3), celebrate=True))
        assert len(bursts) == 1

        widget._report_steps_button.click()  # pylint: disable=protected-access
        widget._report_activity_button.click()  # pylint: disable=protected-access
        widget._report_steps_button.click()  # pylint: disable=protected-access

        assert len(bursts) == 1
        widget.deleteLater()

    def test_opening_a_finished_mission_does_not_celebrate_again(self, qapp) -> None:  # pylint: disable=unused-argument
        """Selecting a mission that finished earlier shows the report without the confetti."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=True, stage=3))

        assert not widget._report_card.isHidden()  # pylint: disable=protected-access
        assert not widget._confetti.is_celebrating()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_follow_up_and_new_mission_are_offered(self, qapp) -> None:  # pylint: disable=unused-argument
        """The report offers a new mission, which the widget reports for its owner to start."""
        widget = MissionWidget()
        requested: list[bool] = []
        widget.new_mission_requested.connect(lambda: requested.append(True))
        widget.set_mission(_view(completed=True, stage=3))

        widget._report_new_button.click()  # pylint: disable=protected-access

        assert requested == [True]
        widget.deleteLater()

    def test_activity_feed_gives_way_while_requests_wait(self, qapp) -> None:  # pylint: disable=unused-argument
        """The feed grows to its own limit, a shorter one while requests wait, and the inbox is marked as needing the user."""
        widget = MissionWidget()
        widget.apply_style()
        widget.set_mission(_view(completed=False, stage=2))
        zoom = StyleManager().zoom_factor()

        assert widget._activity_scroll.maximumHeight() == round(mission_widget_module._ACTIVITY_HEIGHT * zoom)  # pylint: disable=protected-access
        assert widget._inbox_card.objectName() == "MissionInboxCard"  # pylint: disable=protected-access

        widget.set_decisions([_decision()])
        assert widget._activity_scroll.maximumHeight() == round(mission_widget_module._ACTIVITY_WAITING_HEIGHT * zoom)  # pylint: disable=protected-access
        assert widget._inbox_card.objectName() == "MissionInboxCardActive"  # pylint: disable=protected-access

        widget.set_decisions([])
        assert widget._activity_scroll.maximumHeight() == round(mission_widget_module._ACTIVITY_HEIGHT * zoom)  # pylint: disable=protected-access
        widget.deleteLater()

    def test_call_to_action_stays_in_view_outside_the_page(self, qapp) -> None:  # pylint: disable=unused-argument
        """The request banner sits above the scrolling page, so scrolling never hides it."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2))
        widget.set_decisions([_decision()])

        assert not widget._attention_bar.isHidden()  # pylint: disable=protected-access
        assert not widget._scroll.widget().isAncestorOf(widget._attention)  # pylint: disable=protected-access

        widget.set_decisions([])
        assert widget._attention_bar.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

class TestMissionScene:
    """The painted scenes keep their state and stop animating when they are done."""

    def test_confetti_falls_and_then_stops(self, qapp, monkeypatch) -> None:  # pylint: disable=unused-argument
        """A burst is in the air for a while, then it is over and the layer is put away."""
        clock = [100.0]
        monkeypatch.setattr(mission_scene_module.time, "monotonic", lambda: clock[0])
        page = QWidget()
        page.resize(400, 300)
        overlay = ConfettiOverlay(page)

        overlay.burst(QPointF(200, 150))
        assert overlay.is_celebrating()
        assert overlay.geometry() == page.rect()

        clock[0] += mission_scene_module._CONFETTI_SECONDS + 0.1  # pylint: disable=protected-access
        assert not overlay.is_celebrating()
        overlay._tick()  # pylint: disable=protected-access
        assert overlay.isHidden()
        page.deleteLater()

    def test_journey_reports_its_stage(self, qapp) -> None:  # pylint: disable=unused-argument
        """The journey keeps the stage it was given."""
        journey = MissionJourney()
        journey.set_labels(["You asked", "AI plans it", "AI team works", "Job done"])

        journey.set_stage(2, MissionTone.ACCENT, live=True)

        assert journey.stage() == 2
        journey.deleteLater()


class TestAgentFollowUp:
    """Waiting agents lead to the full request, and the feed opens to show what happened."""

    def test_read_more_reports_the_decision(self, qapp) -> None:  # pylint: disable=unused-argument
        """Read more, in a waiting agent's bubble, asks to show that agent's request."""
        network = AgentNetworkView()
        network.resize(800, 600)
        shown: list[str] = []
        network.decision_details_requested.connect(shown.append)
        waiting = dataclasses.replace(
            _agent_view("a", parent_id="lead", activity="waiting"),
            speech="I need your approval: Run the tests", decision_id="decision-1",
        )
        network.set_agents([_agent_view("lead", is_lead=True), waiting], "Approve", "Reject", more_label="Read more")
        _decision_id, (_approve, _unsure, _reject, more) = network._buttons["a"]  # pylint: disable=protected-access

        assert more.text() == "Read more"
        more.click()
        assert shown == ["decision-1"]
        network.deleteLater()

    def test_unsure_is_offered_beside_approve_and_reject(self, qapp) -> None:  # pylint: disable=unused-argument
        """A waiting agent's bubble offers Unsure too, and it reports the decision once."""
        network = AgentNetworkView()
        network.resize(800, 600)
        unsure_answers: list[str] = []
        network.decision_unsure.connect(unsure_answers.append)
        waiting = dataclasses.replace(
            _agent_view("a", parent_id="lead", activity="waiting"),
            speech="I need your approval: Run the tests", decision_id="decision-1",
        )
        network.set_agents(
            [_agent_view("lead", is_lead=True), waiting], "Approve", "Reject",
            more_label="Read more", unsure_label="Unsure"
        )
        _decision_id, buttons = network._buttons["a"]  # pylint: disable=protected-access
        assert [button.text() for button in buttons] == ["Approve", "Unsure", "Reject", "Read more"]

        buttons[1].click()
        assert unsure_answers == ["decision-1"]
        assert not any(button.isEnabled() for button in buttons[:3])
        network.deleteLater()

    def test_show_decision_highlights_its_card(self, qapp) -> None:  # pylint: disable=unused-argument
        """Being taken to a decision highlights its card in the inbox until the highlight times out."""
        widget = MissionWidget()
        widget.set_decisions([_decision()])

        widget.show_decision("d1")
        card = widget._decision_cards["d1"]  # pylint: disable=protected-access
        assert card.objectName() == "MissionDecisionCardHighlight"

        widget._clear_highlight()  # pylint: disable=protected-access
        assert card.objectName() == "MissionDecisionCard"
        widget.deleteLater()

    def test_activity_entry_opens_to_show_the_whole_story(self, qapp) -> None:  # pylint: disable=unused-argument
        """An entry with more to tell opens on click and closes on a second click."""
        widget = MissionWidget()
        full = "Please also add a changelog entry, and keep it short."
        widget._set_activity([  # pylint: disable=protected-access
            MissionActivityView("✎", "You: “Please also add…”", "10:00:00", MissionTone.ACCENT, more=full),
            MissionActivityView("▶", "Juno started working", "10:00:01", MissionTone.INFO),
        ])

        def rows() -> list[QWidget]:
            layout = widget._activity_layout  # pylint: disable=protected-access
            return [layout.itemAt(index).widget() for index in range(layout.count())]

        def details() -> list[str]:
            return [label.text() for row in rows() for label in row.findChildren(QLabel, "MissionActivityMore")]

        assert [row.objectName() for row in rows()] == ["MissionActivityRow", ""]
        assert not details()

        QTest.mouseClick(rows()[0], Qt.MouseButton.LeftButton)
        assert rows()[0].objectName() == "MissionActivityRowOpen"
        assert len(details()) == 1 and "changelog" in details()[0]

        QTest.mouseClick(rows()[0], Qt.MouseButton.LeftButton)
        assert not details()
        widget.deleteLater()

    def test_send_button_is_an_icon(self, qapp) -> None:  # pylint: disable=unused-argument
        """The send button shows a send icon, and keeps its name for tooltips and screen readers."""
        widget = MissionWidget()
        widget.apply_style()

        assert not widget._send_button.text()  # pylint: disable=protected-access
        assert not widget._send_button.icon().isNull()  # pylint: disable=protected-access
        assert widget._send_button.accessibleName() == "Send"  # pylint: disable=protected-access
        widget.deleteLater()

    def test_agent_rows_that_cannot_open_are_not_tab_stops(self, qapp) -> None:  # pylint: disable=unused-argument
        """Only agents whose conversation can be shown take keyboard focus."""
        widget = MissionWidget()
        widget._set_agents([_agent_view("lead", is_lead=True), _agent_view("a", parent_id="lead")], "")  # pylint: disable=protected-access

        policies = [row.focusPolicy() for row in widget.findChildren(QFrame, "MissionAgentRow")]

        assert sorted(policies, key=lambda p: p.value) == [Qt.FocusPolicy.NoFocus, Qt.FocusPolicy.StrongFocus]
        widget.deleteLater()

    def test_lead_waiting_on_a_helper_says_so(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """A lead whose delegation is running names the helper it is waiting for."""
        tab = MissionTab("mission")
        lead = MissionAgent(
            context_id="lead", title="lead", is_lead=True, state=MissionAgentState.WORKING,
            tool_name="delegate_ai", tool_target=""
        )
        snapshot = types.SimpleNamespace(mission=None)
        speech = tab._agent_speech(lead, "Theo", "", snapshot, None, ["Ada"])  # type: ignore[arg-type]  # pylint: disable=protected-access
        assert speech == "Waiting for Ada to finish and report back…"
        tab.deleteLater()

    def test_lead_waiting_on_background_helpers_says_so(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """A lead that ended its turn while helpers work in the background names the helpers it is waiting for."""
        tab = MissionTab("mission")
        lead = MissionAgent(
            context_id="lead", title="lead", is_lead=True, state=MissionAgentState.IDLE, tool_name="", tool_target=""
        )
        snapshot = types.SimpleNamespace(mission=None)
        speech = tab._agent_speech(lead, "Theo", "", snapshot, None, ["Ada", "Nova"])  # type: ignore[arg-type]  # pylint: disable=protected-access
        assert speech == "Waiting for Ada, Nova to finish and report back…"
        tab.deleteLater()


class TestFriendlyDashboard:
    """The dashboard says plainly what is happening and what the user needs to do."""

    def test_waiting_requests_raise_a_banner_that_leads_to_them(self, qapp) -> None:  # pylint: disable=unused-argument
        """While requests wait, a banner counts them, and Review now highlights the oldest."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2))
        assert widget._attention.isHidden()  # pylint: disable=protected-access

        widget.set_decisions([_decision()])
        assert not widget._attention.isHidden()  # pylint: disable=protected-access
        assert widget._attention_text.text().startswith("1 ")  # pylint: disable=protected-access

        widget._attention_button.click()  # pylint: disable=protected-access
        assert widget._decision_cards["d1"].objectName() == "MissionDecisionCardHighlight"  # pylint: disable=protected-access

        widget.set_decisions([])
        assert widget._attention.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_auto_approve_level_is_explained(self, qapp) -> None:  # pylint: disable=unused-argument
        """Each auto-approve level comes with a sentence saying what it means."""
        widget = MissionWidget()
        notes = set()
        for level in ("off", "safe", "all"):
            widget._show_auto_approve(level)  # pylint: disable=protected-access
            notes.add(widget._auto_approve_note.text())  # pylint: disable=protected-access

        assert len(notes) == 3 and "" not in notes
        widget.deleteLater()

    def test_agents_list_is_folded_until_asked_for(self, qapp) -> None:  # pylint: disable=unused-argument
        """The list of agents is hidden by default and toggled by its button."""
        widget = MissionWidget()
        assert widget._agents_list.isHidden()  # pylint: disable=protected-access

        widget._agents_list_button.click()  # pylint: disable=protected-access
        assert not widget._agents_list.isHidden()  # pylint: disable=protected-access
        assert "Hide" in widget._agents_list_button.text()  # pylint: disable=protected-access

        widget._agents_list_button.click()  # pylint: disable=protected-access
        assert widget._agents_list.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_journey_fill_follows_the_plan_while_the_team_works(self, qapp) -> None:  # pylint: disable=unused-argument
        """While the team works, the fill heads part of the way to the last stage."""
        journey = MissionJourney()
        journey.set_stage(2, MissionTone.ACCENT, live=True, fraction=0.5)

        assert journey._fill_target() == 2.5  # pylint: disable=protected-access
        journey.deleteLater()


class TestSmoothScrolling:
    """Moving the page to show something glides there rather than jumping."""

    def test_review_now_glides_to_the_request(self, qapp) -> None:  # pylint: disable=unused-argument
        """The page starts where it was and glides until the request is in view."""
        widget = MissionWidget()
        widget.resize(420, 500)
        widget.apply_style()
        widget.show()
        widget.set_mission(_view(completed=False, stage=2))
        widget.set_decisions([_decision()])
        for _ in range(3):
            QApplication.processEvents()

        scrollbar = widget._scroll.verticalScrollBar()  # pylint: disable=protected-access
        assert scrollbar.value() == 0

        widget._attention_button.click()  # pylint: disable=protected-access
        QApplication.processEvents()
        animation = widget._scroll_animations[widget._scroll]  # pylint: disable=protected-access
        assert animation.state() == QPropertyAnimation.State.Running
        assert scrollbar.value() < animation.endValue()

        QTest.qWait(animation.duration() + 100)
        assert scrollbar.value() == animation.endValue() > 0
        widget.deleteLater()


def _waiting_view() -> MissionView:
    """Return a mission whose helper waits for an answer, with a plan tall enough to scroll."""
    waiting = dataclasses.replace(
        _agent_view("a", parent_id="lead", activity="waiting"),
        speech="I need your approval: Write a file", decision_id="d1",
    )
    return dataclasses.replace(
        _view(completed=False, stage=2),
        agents=[_agent_view("lead", is_lead=True), waiting],
        steps=[_step(str(n), MissionStepState.PENDING) for n in range(1, 9)],
    )


class TestAnsweringInPlace:
    """Answering in an agent's bubble leaves the user where they are; only Read more moves the page."""

    def test_answering_in_a_bubble_keeps_the_agents_in_place(self, qapp) -> None:  # pylint: disable=unused-argument
        """The call to action above disappears once answered, and the page makes up for it."""
        widget = MissionWidget()
        widget.resize(900, 600)
        widget.apply_style()
        widget.show()
        widget.set_mission(_waiting_view())
        widget.set_decisions([_decision()])
        approved: list[str] = []
        widget.decision_approved.connect(approved.append)
        QTest.qWait(50)

        network = widget._agent_network  # pylint: disable=protected-access
        content = widget._scroll.widget()  # pylint: disable=protected-access
        scrollbar = widget._scroll.verticalScrollBar()  # pylint: disable=protected-access
        scrollbar.setValue(network.mapTo(content, QPoint(0, 0)).y() - 40)
        on_screen = network.mapTo(content, QPoint(0, 0)).y() - scrollbar.value()
        assert scrollbar.value() > 0

        network.decision_approved.emit("d1")
        widget.set_decisions([])
        QTest.qWait(50)

        assert approved == ["d1"]
        assert widget._attention.isHidden()  # pylint: disable=protected-access
        assert network.mapTo(content, QPoint(0, 0)).y() - scrollbar.value() == on_screen
        widget.deleteLater()

    def test_read_more_glides_to_the_request(self, qapp) -> None:  # pylint: disable=unused-argument
        """Read more is the one button in a bubble that takes the user to the inbox, gliding there."""
        widget = MissionWidget()
        widget.resize(420, 500)
        widget.apply_style()
        widget.show()
        widget.set_mission(_waiting_view())
        widget.set_decisions([_decision()])
        QTest.qWait(50)

        widget._agent_network.decision_details_requested.emit("d1")  # pylint: disable=protected-access
        QApplication.processEvents()
        animation = widget._scroll_animations[widget._scroll]  # pylint: disable=protected-access
        assert animation.state() == QPropertyAnimation.State.Running
        widget.deleteLater()


class TestWaitingAlerts:
    """A mission waiting for an answer is pointed out from wherever the user is."""

    def test_another_waiting_mission_is_one_click_away(self, qapp) -> None:  # pylint: disable=unused-argument
        """The notice names the waiting mission and its button opens it."""
        widget = MissionWidget()
        selected: list[str] = []
        widget.mission_selected.connect(selected.append)
        widget.set_waiting_elsewhere("m2", "“Second” is waiting for your decision")
        assert not widget._elsewhere.isHidden()  # pylint: disable=protected-access
        assert widget._elsewhere_text.text() == "“Second” is waiting for your decision"  # pylint: disable=protected-access

        widget._elsewhere_button.click()  # pylint: disable=protected-access
        assert selected == ["m2"]

        widget.set_waiting_elsewhere("", "")
        assert widget._elsewhere.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_each_mission_shows_only_its_own_requests(self, qapp) -> None:  # pylint: disable=unused-argument
        """Requests from other missions stay out of the inbox and are pointed out; those outside any mission stay."""
        missions = [
            types.SimpleNamespace(mission_id="m1", title="First", mode=MissionMode.AUTONOMOUS, archived=False, objective=""),
            types.SimpleNamespace(mission_id="m2", title="Second", mode=MissionMode.AUTONOMOUS, archived=False, objective=""),
        ]
        service = types.SimpleNamespace(
            missions=lambda: missions,
            snapshot=lambda _mission_id: None,
            status=lambda mission_id: MissionStatus.NEEDS_YOU if mission_id == "m2" else MissionStatus.RUNNING,
            resume_automatically=lambda: False, templates=lambda: [], reduce_motion=lambda: False,
            decisions=lambda: [
                MissionDecision(
                    decision_id="d1", context_id="c1", conversation_title="Helper", mission_id="m2",
                    tool_name="system", reason="Open a tab", detail=None, destructive=False,
                    requested_at=datetime.now(timezone.utc),
                ),
                MissionDecision(
                    decision_id="d2", context_id="c2", conversation_title="Chat", mission_id=None,
                    tool_name="system", reason="Open a tab", detail=None, destructive=False,
                    requested_at=datetime.now(timezone.utc),
                ),
            ],
        )
        tab = MissionTab("mission-tab")
        tab._service = service  # pylint: disable=protected-access
        tab._starting_new = True  # pylint: disable=protected-access
        tab._refresh()  # pylint: disable=protected-access

        widget = tab._widget  # pylint: disable=protected-access
        assert [d.decision_id for d in widget._decisions] == ["d2"]  # pylint: disable=protected-access
        assert widget._elsewhere_mission_id == "m2"  # pylint: disable=protected-access
        assert widget._elsewhere_text.text() == "“Second” is waiting for your decision"  # pylint: disable=protected-access
        tab._service = None  # pylint: disable=protected-access
        tab.deleteLater()


def _waiting_network(helpers: int, width: int) -> AgentNetworkView:
    """Return the agents of a shown Mission Control page, where the last of the lead's helpers waits for an answer."""
    host = MissionWidget()
    host.resize(width, 1200)
    host.apply_style()
    host.show()
    agents = [_agent_view("lead", is_lead=True)]
    for index in range(helpers):
        agents.append(_agent_view(f"h{index}", parent_id="lead"))

    agents[-1] = dataclasses.replace(
        _agent_view(f"h{helpers - 1}", parent_id="lead", activity="waiting"),
        speech="I need your approval: The AI is requesting to GET https://api.example.com/v1/forecast", decision_id="d1",
    )
    host.set_mission(dataclasses.replace(_view(completed=False, stage=2), agents=agents))
    QTest.qWait(50)
    network = host._agent_network  # pylint: disable=protected-access
    network._phase += 10  # pylint: disable=protected-access
    network._place_buttons()  # pylint: disable=protected-access
    return network


class TestBubbleButtons:
    """A waiting agent's bubble answers its request without leaving the agents."""

    def test_reject_reports_the_decision_once(self, qapp) -> None:  # pylint: disable=unused-argument
        """Reject reports a rejection only, and no answer can be given twice."""
        network = _waiting_network(1, 2000)
        approved: list[str] = []
        rejected: list[str] = []
        network.decision_approved.connect(approved.append)
        network.decision_rejected.connect(rejected.append)
        _key, (approve, unsure, reject, _more) = network._buttons["h0"]  # pylint: disable=protected-access

        reject.click()
        assert rejected == ["d1"] and not approved
        assert not approve.isEnabled() and not unsure.isEnabled() and not reject.isEnabled()
        network.window().deleteLater()

    def test_buttons_take_new_labels(self, qapp) -> None:  # pylint: disable=unused-argument
        """Changing language relabels a bubble's buttons in place."""
        network = _waiting_network(1, 2000)
        _key, buttons = network._buttons["h0"]  # pylint: disable=protected-access
        agents = network._nodes  # pylint: disable=protected-access
        views = [node.agent for node in agents if node.agent is not None]
        network.set_agents(views, "Approuver", "Rejeter", "Terminer", "{0}", "Lire la suite", "Pas sûr")

        assert network._buttons["h0"][1] == buttons  # pylint: disable=protected-access
        assert [button.text() for button in buttons] == ["Approuver", "Pas sûr", "Rejeter", "Lire la suite"]
        network.window().deleteLater()

    def test_wide_bubble_keeps_every_button_on_one_row(self, qapp) -> None:  # pylint: disable=unused-argument
        """With room to spare, Read more sits beside the answer buttons."""
        network = _waiting_network(1, 2000)
        _key, buttons = network._buttons["h0"]  # pylint: disable=protected-access
        assert len({button.y() for button in buttons}) == 1
        assert all(button.width() >= button.sizeHint().width() for button in buttons)
        network.window().deleteLater()

    def test_narrow_bubble_moves_read_more_to_its_own_row(self, qapp) -> None:  # pylint: disable=unused-argument
        """Sharing a level, the answer buttons keep their full width and Read more goes above them, inside the card."""
        network = _waiting_network(3, 1300)
        _key, (approve, unsure, reject, more) = network._buttons["h2"]  # pylint: disable=protected-access
        node = next(n for n in network._nodes if n.node_id == "h2")  # pylint: disable=protected-access
        card = network._bubble_rect(node)  # pylint: disable=protected-access

        assert approve.y() == unsure.y() == reject.y()
        assert more.geometry().bottom() < approve.y()
        assert all(button.width() >= button.sizeHint().width() for button in (approve, unsure, reject))
        for button in (approve, unsure, reject, more):
            assert card.contains(QRectF(button.geometry()))

        network.window().deleteLater()

    def test_answering_keeps_focus_on_the_agents(self, qapp) -> None:  # pylint: disable=unused-argument
        """A focused button that is answered hands focus to the picture, not to the next button on the page."""
        network = _waiting_network(1, 2000)
        network.show()
        network.activateWindow()
        _key, (approve, _unsure, _reject, _more) = network._buttons["h0"]  # pylint: disable=protected-access
        approve.setFocus()
        QApplication.processEvents()
        assert approve.hasFocus()

        approve.click()
        assert network.hasFocus()
        network.window().deleteLater()

    def test_finish_waiting_keeps_focus_on_the_agents(self, qapp) -> None:  # pylint: disable=unused-argument
        """Cutting a wait short also keeps focus on the picture."""
        network = AgentNetworkView()
        network.resize(800, 600)
        sleeping = dataclasses.replace(
            _agent_view("a", parent_id="lead", activity="working"), speech="Taking a pause", wait_started=1.0,
            wait_seconds=60.0,
        )
        network.set_agents([_agent_view("lead", is_lead=True), sleeping], finish_label="Finish waiting")
        network._phase += 10  # pylint: disable=protected-access
        network._place_buttons()  # pylint: disable=protected-access
        network.show()
        network.activateWindow()
        finished: list[str] = []
        network.wait_finish_requested.connect(finished.append)
        finish = network._buttons["a"][1][0]  # pylint: disable=protected-access
        finish.setFocus()
        QApplication.processEvents()

        finish.click()
        assert finished == ["a"]
        assert network.hasFocus() and not finish.isEnabled()
        network.deleteLater()

    def test_link_to_a_helper_starts_at_the_bottom_of_the_speaking_agents_bubble(self, qapp) -> None:  # pylint: disable=unused-argument
        """A delegator that is talking is joined to its helper from under its bubble."""
        network = _waiting_network(1, 2000)
        lead = dataclasses.replace(_agent_view("lead", is_lead=True), speech="Bringing in a helper")
        helper = _agent_view("h0", parent_id="lead", activity="working")
        network.set_agents([lead, helper])
        nodes = {node.node_id: node for node in network._nodes}  # pylint: disable=protected-access
        painter = mock.MagicMock()

        network._paint_edge(painter, nodes["lead"], nodes["h0"])  # pylint: disable=protected-access
        path = next(call.args[0] for call in painter.drawPath.call_args_list if isinstance(call.args[0], QPainterPath))
        start = path.elementAt(0)
        assert start.x == nodes["lead"].center.x()
        assert start.y == network._bubble_rect(nodes["lead"]).bottom()  # pylint: disable=protected-access
        network.window().deleteLater()


def _held_widget() -> MissionWidget:
    """Return a shown widget with a waiting helper, scrolled so the agents are part way down the screen."""
    widget = MissionWidget()
    widget.resize(900, 600)
    widget.apply_style()
    widget.show()
    widget.set_mission(_waiting_view())
    widget.set_decisions([_decision()])
    QTest.qWait(50)
    network = widget._agent_network  # pylint: disable=protected-access
    scrollbar = widget._scroll.verticalScrollBar()  # pylint: disable=protected-access
    scrollbar.setValue(network.mapTo(widget._scroll.widget(), QPoint(0, 0)).y() - 40)  # pylint: disable=protected-access
    return widget


class TestHoldingThePage:
    """Every answer given in a bubble holds the agents still; the hold ends on its own or when the user is taken elsewhere."""

    @pytest.mark.parametrize("network_signal, widget_signal, key", [
        ("decision_approved", "decision_approved", "d1"),
        ("decision_unsure", "decision_unsure", "d1"),
        ("decision_rejected", "decision_rejected", "d1"),
        ("wait_finish_requested", "wait_finish_requested", "a"),
    ])
    def test_each_answer_is_passed_on_and_holds_the_agents(self, qapp, network_signal, widget_signal, key) -> None:  # pylint: disable=unused-argument
        """Approve, Unsure, Reject and Finish waiting all reach the owner and hold the page."""
        widget = _held_widget()
        received: list[str] = []
        getattr(widget, widget_signal).connect(received.append)

        getattr(widget._agent_network, network_signal).emit(key)  # pylint: disable=protected-access
        assert received == [key]
        assert widget._hold_offset == 40  # pylint: disable=protected-access
        assert widget._hold_timer.isActive()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_hold_ends_by_itself(self, qapp) -> None:  # pylint: disable=unused-argument
        """Once the hold has run out, a change above the agents moves the page as usual."""
        widget = _held_widget()
        scrollbar = widget._scroll.verticalScrollBar()  # pylint: disable=protected-access
        widget._agent_network.decision_approved.emit("d1")  # pylint: disable=protected-access
        widget._hold_timer.timeout.emit()  # pylint: disable=protected-access
        assert widget._hold_offset is None  # pylint: disable=protected-access

        before = scrollbar.value()
        widget.set_decisions([])
        QTest.qWait(50)
        assert scrollbar.value() == before
        widget.deleteLater()

    def test_read_more_after_answering_is_not_held_back(self, qapp) -> None:  # pylint: disable=unused-argument
        """Being taken to a request ends any hold, so the glide is not undone."""
        widget = _held_widget()
        widget.set_decisions([_decision(), dataclasses.replace(_decision(), decision_id="d2")])
        QTest.qWait(20)
        widget._agent_network.decision_approved.emit("d1")  # pylint: disable=protected-access
        widget.show_decision("d2")
        QApplication.processEvents()
        assert widget._hold_offset is None  # pylint: disable=protected-access
        widget.deleteLater()

    def test_nothing_is_held_while_the_agents_are_hidden(self, qapp) -> None:  # pylint: disable=unused-argument
        """With no agents on screen there is nothing to hold, but the answer is still passed on."""
        widget = MissionWidget()
        approved: list[str] = []
        widget.decision_approved.connect(approved.append)
        widget._agent_network.decision_approved.emit("d1")  # pylint: disable=protected-access
        assert approved == ["d1"]
        assert widget._hold_offset is None  # pylint: disable=protected-access
        widget.deleteLater()


class TestGliding:
    """The page glides only as far as it must, in either direction."""

    def test_glides_up_to_something_above(self, qapp) -> None:  # pylint: disable=unused-argument
        """Something above the screen is glided down to."""
        widget = MissionWidget()
        widget.resize(420, 500)
        widget.apply_style()
        widget.show()
        widget.set_mission(_waiting_view())
        QTest.qWait(50)
        scrollbar = widget._scroll.verticalScrollBar()  # pylint: disable=protected-access
        scrollbar.setValue(scrollbar.maximum())

        widget.glide_to(widget._journey)  # pylint: disable=protected-access
        QApplication.processEvents()
        animation = widget._scroll_animations[widget._scroll]  # pylint: disable=protected-access
        assert animation.state() == QPropertyAnimation.State.Running
        assert animation.endValue() < animation.startValue()
        widget.deleteLater()

    def test_no_move_when_already_in_view(self, qapp) -> None:  # pylint: disable=unused-argument
        """Something already on screen does not move the page."""
        widget = MissionWidget()
        widget.resize(900, 900)
        widget.apply_style()
        widget.show()
        widget.set_mission(_waiting_view())
        QTest.qWait(50)

        widget.glide_to(widget._journey)  # pylint: disable=protected-access
        QApplication.processEvents()
        assert widget._scroll not in widget._scroll_animations  # pylint: disable=protected-access
        widget.deleteLater()

    def test_unknown_request_goes_nowhere(self, qapp) -> None:  # pylint: disable=unused-argument
        """Asking to see a request that has gone moves and highlights nothing."""
        widget = MissionWidget()
        widget.set_decisions([_decision()])
        widget.show_decision("gone")
        assert widget._glide_target is None  # pylint: disable=protected-access
        assert widget._highlighted_card is None  # pylint: disable=protected-access
        widget.deleteLater()

class TestDesignSystemButtons:
    """Mission Control's buttons are painted in the application's button colours."""

    @pytest.mark.parametrize("name, role", [
        ("MissionApprove", ColorRole.BUTTON_BACKGROUND_RECOMMENDED),
        ("MissionReplyButton", ColorRole.BUTTON_BACKGROUND_RECOMMENDED),
        ("MissionSecondaryButton", ColorRole.BUTTON_SECONDARY_BACKGROUND),
        ("MissionGhostButton", ColorRole.BUTTON_SECONDARY_BACKGROUND),
        ("MissionApproveDestructive", ColorRole.BUTTON_BACKGROUND_DESTRUCTIVE),
        ("MissionStopTaskButton", ColorRole.BUTTON_BACKGROUND_DESTRUCTIVE),
    ])
    def test_button_uses_its_colour_role(self, qapp, name, role) -> None:  # pylint: disable=unused-argument
        """Each kind of button fills with the colour the rest of the application uses for it."""
        widget = MissionWidget()
        widget.resize(900, 700)
        widget.apply_style()
        widget.show()
        button = QPushButton("Approve", widget)
        button.setObjectName(name)
        button.show()
        button.adjustSize()
        QApplication.processEvents()

        image = button.grab().toImage()
        assert image.pixelColor(5, image.height() // 2).name() == StyleManager().get_color(role).name()

        button.setEnabled(False)
        QApplication.processEvents()
        image = button.grab().toImage()
        disabled = StyleManager().get_color(ColorRole.BUTTON_BACKGROUND_DISABLED).name()
        assert image.pixelColor(5, image.height() // 2).name() == disabled
        widget.deleteLater()


class TestOutlinedMissionButtons:
    """Stop and Pause are outlined on the card, so the mission's own actions do not shout over its content."""

    @pytest.mark.parametrize("name", ["MissionStopButton", "MissionPauseButton"])
    def test_button_is_outlined_on_the_card(self, qapp, name) -> None:  # pylint: disable=unused-argument
        """The button is filled with the card colour, and greys out when disabled."""
        widget = MissionWidget()
        widget.resize(900, 700)
        widget.apply_style()
        widget.show()
        button = QPushButton("Stop", widget)
        button.setObjectName(name)
        button.show()
        button.adjustSize()
        QApplication.processEvents()

        image = button.grab().toImage()
        assert image.pixelColor(5, image.height() // 2).name() == mission_widget_module.surface_colors()[1].name()

        button.setEnabled(False)
        QApplication.processEvents()
        image = button.grab().toImage()
        disabled = StyleManager().get_color(ColorRole.BUTTON_BACKGROUND_DISABLED).name()
        assert image.pixelColor(5, image.height() // 2).name() == disabled
        widget.deleteLater()


class TestMoreActions:
    """Switching to classic and deleting are kept in the mission's ⋯ menu."""

    @staticmethod
    def _choose(widget: MissionWidget, monkeypatch, label: str) -> list[str]:
        """Open the ⋯ menu, pick the entry with a label, and return the labels offered."""
        offered: list[str] = []
        menu = mock.MagicMock()
        menu.addAction.side_effect = lambda text: offered.append(text) or text
        menu.exec.side_effect = lambda _position: label
        monkeypatch.setattr(widget._style_manager, "create_menu", lambda _parent: menu)  # pylint: disable=protected-access
        widget._show_more_actions(widget._more_button)  # pylint: disable=protected-access
        return offered

    def test_delete_is_in_the_menu(self, qapp, monkeypatch) -> None:  # pylint: disable=unused-argument
        """Choosing Delete asks for the mission to be removed."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2))
        removed: list[bool] = []
        widget.remove_requested.connect(lambda: removed.append(True))
        strings = widget._language_manager.strings()  # pylint: disable=protected-access

        offered = self._choose(widget, monkeypatch, strings.mission_delete)
        assert offered == [strings.mission_switch_to_classic, strings.mission_delete]
        assert removed == [True]
        widget.deleteLater()

    def test_switch_to_classic_is_offered_only_in_autonomous_mode(self, qapp, monkeypatch) -> None:  # pylint: disable=unused-argument
        """An autonomous mission can be switched to classic from the menu; a classic one is not offered it."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2))
        switched: list[bool] = []
        widget.switch_to_classic_requested.connect(lambda: switched.append(True))
        strings = widget._language_manager.strings()  # pylint: disable=protected-access

        self._choose(widget, monkeypatch, strings.mission_switch_to_classic)
        assert switched == [True]

        classic = _view(completed=False, stage=2)
        classic = dataclasses.replace(classic, header=dataclasses.replace(classic.header, is_classic=True))
        widget.set_mission(classic)
        assert self._choose(widget, monkeypatch, "") == [strings.mission_delete]
        widget.deleteLater()


class TestClickableRows:
    """Rows that open something answer the keyboard as well as the mouse."""

    @pytest.mark.parametrize("key", [Qt.Key.Key_Return, Qt.Key.Key_Enter, Qt.Key.Key_Space])
    def test_return_enter_and_space_click_a_row(self, qapp, key) -> None:  # pylint: disable=unused-argument
        """Each of the usual keys opens the row."""
        row = mission_widget_module._ClickableFrame()  # pylint: disable=protected-access
        clicked: list[bool] = []
        row.clicked.connect(lambda: clicked.append(True))
        QTest.keyClick(row, key)
        assert clicked == [True]
        row.deleteLater()

    def test_other_keys_do_not_click(self, qapp) -> None:  # pylint: disable=unused-argument
        """Typing a letter on a row does nothing."""
        row = mission_widget_module._ClickableFrame()  # pylint: disable=protected-access
        clicked: list[bool] = []
        row.clicked.connect(lambda: clicked.append(True))
        QTest.keyClick(row, Qt.Key.Key_A)
        assert not clicked
        row.deleteLater()


class TestScenePainting:
    """The journey and the confetti really draw what they promise."""

    @staticmethod
    def _journey(live: bool) -> MissionJourney:
        journey = MissionJourney()
        journey.set_labels(["You asked", "AI plans it", "AI team works", "Job done"])
        journey.set_stage(1, MissionTone.ACCENT, live)
        journey._shown_stage = 1.0  # pylint: disable=protected-access
        journey.resize(600, journey.sizeHint().height())
        return journey

    @staticmethod
    def _painted(widget: QWidget) -> QImage:
        image = QImage(widget.size(), QImage.Format.Format_ARGB32)
        image.fill(Qt.GlobalColor.transparent)
        widget.render(image, QPoint(), QRegion(), QWidget.RenderFlag.DrawChildren)
        return image

    def test_working_stage_draws_its_sheen_and_still_stage_does_not(self, qapp) -> None:  # pylint: disable=unused-argument
        """Only while the AI works does a sheen travel along the current stage."""
        live = self._journey(True)
        still = self._journey(False)
        live._start = still._start  # pylint: disable=protected-access
        assert self._painted(live) != self._painted(still)
        live.deleteLater()
        still.deleteLater()

    def test_nothing_is_cut_off_at_the_top(self, qapp) -> None:  # pylint: disable=unused-argument
        """The bars sit just below the top edge, so their rounded ends are drawn whole."""
        image = self._painted(self._journey(True))
        assert all(image.pixelColor(x, 0).alpha() < 40 for x in range(image.width()))

    def test_fill_glides_towards_the_current_stage(self, qapp) -> None:  # pylint: disable=unused-argument
        """Each frame moves the fill part of the way, until it arrives."""
        journey = self._journey(False)
        journey._shown_stage = 0.0  # pylint: disable=protected-access
        journey._tick()  # pylint: disable=protected-access
        assert 0.0 < journey._shown_stage < 1.0  # pylint: disable=protected-access

        journey._shown_stage = 0.999  # pylint: disable=protected-access
        journey._tick()  # pylint: disable=protected-access
        assert journey._shown_stage == 1.0  # pylint: disable=protected-access
        journey.deleteLater()

    def test_confetti_draws_pieces(self, qapp) -> None:  # pylint: disable=unused-argument
        """A burst puts coloured pieces on screen."""
        host = QWidget()
        host.resize(600, 400)
        overlay = ConfettiOverlay(host)
        overlay.burst(QPointF(300, 150))
        image = self._painted(overlay)
        assert any(image.pixelColor(x, y).alpha() > 0 for x in range(0, 600, 3) for y in range(0, 400, 3))
        host.deleteLater()


class TestWaitingElsewhereText:
    """The notice about other missions names one, counts several, and never points at the mission on screen."""

    @staticmethod
    def _tab(selected: str | None, waiting: list[str]) -> MissionTab:
        missions = [
            types.SimpleNamespace(
                mission_id=m, title=m.upper(), mode=MissionMode.AUTONOMOUS, auto_approve=AutoApproveLevel.OFF,
                archived=False, objective=m
            )
            for m in ("m1", "m2", "m3")
        ]
        decisions = [
            MissionDecision(
                decision_id=f"d-{m}", context_id=f"c-{m}", conversation_title="Helper", mission_id=m, tool_name="system",
                reason="Open a tab", detail=None, destructive=False, requested_at=datetime.now(timezone.utc),
            )
            for m in waiting
        ]
        service = types.SimpleNamespace(
            missions=lambda: missions, snapshot=lambda _mission_id: None,
            status=lambda mission_id: MissionStatus.NEEDS_YOU if mission_id in waiting else MissionStatus.RUNNING,
            resume_automatically=lambda: False, templates=lambda: [], reduce_motion=lambda: False, decisions=lambda: decisions,
            lead_conversation_path=lambda mission_id: f"/{mission_id}.conv",
        )
        tab = MissionTab("mission-tab")
        tab._service = service  # pylint: disable=protected-access
        tab._selected_mission_id = selected  # pylint: disable=protected-access
        tab._starting_new = selected is None  # pylint: disable=protected-access
        tab._refresh()  # pylint: disable=protected-access
        return tab

    def test_several_waiting_missions_are_counted(self, qapp) -> None:  # pylint: disable=unused-argument
        """With more than one other mission waiting, the notice counts them and goes to the first."""
        tab = self._tab("m1", ["m2", "m3"])
        widget = tab._widget  # pylint: disable=protected-access
        assert widget._elsewhere_text.text() == "2 other missions are waiting for your decisions"  # pylint: disable=protected-access
        assert widget._elsewhere_mission_id == "m2"  # pylint: disable=protected-access
        assert widget._decisions == []  # pylint: disable=protected-access
        tab._service = None  # pylint: disable=protected-access
        tab.deleteLater()

    def test_the_mission_on_screen_is_not_pointed_at(self, qapp) -> None:  # pylint: disable=unused-argument
        """A request from the mission on screen goes in its inbox, with no notice about other missions."""
        tab = self._tab("m2", ["m2"])
        widget = tab._widget  # pylint: disable=protected-access
        assert widget._elsewhere.isHidden()  # pylint: disable=protected-access
        assert [d.decision_id for d in widget._decisions] == ["d-m2"]  # pylint: disable=protected-access
        tab._service = None  # pylint: disable=protected-access
        tab.deleteLater()

    def test_no_notice_without_waiting_missions(self, qapp) -> None:  # pylint: disable=unused-argument
        """Nothing waiting, no notice and no counts on the chips."""
        tab = self._tab("m1", [])
        widget = tab._widget  # pylint: disable=protected-access
        assert widget._elsewhere.isHidden()  # pylint: disable=protected-access
        tab._service = None  # pylint: disable=protected-access
        tab.deleteLater()



def _helper(actions: int = 0, last_tool: str = "", target: str = "", is_lead: bool = False) -> MissionAgent:
    """Return an agent thinking between steps, having taken a number of them."""
    return MissionAgent(
        context_id="h", title="dAI-h", is_lead=is_lead, state=MissionAgentState.THINKING, tool_name="",
        actions=actions, last_tool_name=last_tool, last_tool_target=target, model="Claude Sonnet 4.5",
    )


class TestDashboardOrder:
    """The dashboard shows the team at work first, across the full width, then the plan it carries out."""

    def test_agents_come_before_the_plan(self, qapp) -> None:  # pylint: disable=unused-argument
        """The Agents card sits on its own above the Mission Plan."""
        widget = MissionWidget()
        layout = widget._agents_card.parentWidget().layout()  # pylint: disable=protected-access
        agents = layout.indexOf(widget._agents_card)  # pylint: disable=protected-access
        plan = layout.indexOf(widget._lower_container)  # pylint: disable=protected-access
        assert 0 <= agents < plan
        assert widget._lower.indexOf(widget._agents_card) == -1  # pylint: disable=protected-access
        widget.deleteLater()
        widget.deleteLater()


class TestMissionConversationCard:
    """The conversation with the lead is shown like a conversation tab, without its input."""

    _CHAT = [
        MissionChatView("user", "You", "What does *it* do?", "10:00"),
        MissionChatView("lead", "Theo", "It tracks **missions**.", "10:01", "DeepSeek V4.1 Flash"),
        MissionChatView("tool", "", "filesystem.read_file · README.md", "10:01"),
    ]

    def test_messages_replies_and_tools_are_shown(self, qapp) -> None:  # pylint: disable=unused-argument
        """The user's message keeps what they typed, the lead's reply is formatted, and a tool gets a line."""
        widget = MissionWidget()
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), conversation=self._CHAT))

        assert not widget._chat_card.isHidden()  # pylint: disable=protected-access
        card = widget._chat_card  # pylint: disable=protected-access
        user = card.findChild(QFrame, "MissionChatUser")
        lead = card.findChild(QFrame, "MissionChatLead")
        user_text = [label for label in user.findChildren(QLabel) if label.objectName() == "MissionLeadText"][0]
        lead_text = [label for label in lead.findChildren(QLabel) if label.objectName() == "MissionLeadText"][0]
        assert user_text.text() == "What does *it* do?"
        assert user_text.textFormat() == Qt.TextFormat.PlainText
        assert lead_text.textFormat() == Qt.TextFormat.MarkdownText
        assert any("filesystem.read_file · README.md" in label.text() for label in card.findChildren(QLabel))
        assert widget._chat_pill._text == "1"  # pylint: disable=protected-access
        widget.deleteLater()

    def test_reply_shows_the_model_beside_the_agent_name(self, qapp) -> None:  # pylint: disable=unused-argument
        """The lead's reply is tagged with the model that wrote it; the user's message has no tag."""
        widget = MissionWidget()
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), conversation=self._CHAT))
        card = widget._chat_card  # pylint: disable=protected-access
        lead = card.findChild(QFrame, "MissionChatLead")
        user = card.findChild(QFrame, "MissionChatUser")
        tag = lead.findChild(QLabel, "MissionChatModel")
        assert tag is not None and tag.text() == "DeepSeek V4.1 Flash"
        assert user.findChild(QLabel, "MissionChatModel") is None
        widget.deleteLater()

    def test_model_name_is_shown_whole_when_there_is_room(self, qapp) -> None:  # pylint: disable=unused-argument
        """The tag's padding is allowed for, so a model name that fits is not cut short with an ellipsis."""
        widget = MissionWidget()
        widget.apply_style()
        widget.resize(1500, 1100)
        widget.show()
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), conversation=self._CHAT))
        for _ in range(10):
            QApplication.processEvents()

        tag = widget._chat_card.findChild(QLabel, "MissionChatModel")  # pylint: disable=protected-access
        assert QLabel.text(tag) == "DeepSeek V4.1 Flash"
        widget.deleteLater()

    def test_mediator_passes_on_the_model(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """The model recorded with a reply reaches its display record."""
        tab = MissionTab("mission")
        view = tab._chat_view(MissionExchange(MissionSpeaker.LEAD, "Hi", None, "DeepSeek"), "Theo")  # pylint: disable=protected-access
        assert view.model_text == "DeepSeek"
        tab.deleteLater()

    def test_conversation_is_always_open(self, qapp) -> None:  # pylint: disable=unused-argument
        """The conversation is shown in full as soon as there is one, with no heading to click to open it."""
        widget = MissionWidget()
        widget.resize(1300, 1200)
        widget.show()
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), conversation=self._CHAT))
        QApplication.processEvents()
        assert widget._chat_scroll.isVisible()  # pylint: disable=protected-access
        assert not hasattr(widget, "_toggle_chat")
        widget.deleteLater()

    def test_crowded_reply_keeps_the_height_its_text_needs(self, qapp) -> None:  # pylint: disable=unused-argument
        """Each reply holds its own height, so no layout can squeeze it into a single clipped line."""
        widget = MissionWidget()
        widget.apply_style()
        widget.resize(1300, 1200)
        widget.show()
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), conversation=self._CHAT))
        for _ in range(10):
            QApplication.processEvents()

        labels = widget._chat_card.findChildren(QLabel, "MissionLeadText")  # pylint: disable=protected-access
        assert len(labels) == 2
        for label in labels:
            assert label.minimumHeight() > 0
            assert label.minimumHeight() == label.heightForWidth(label.width())

        widget.deleteLater()

    def test_conversation_scrolls_beyond_its_maximum_height(self, qapp) -> None:  # pylint: disable=unused-argument
        """A short conversation takes only the room it needs; a long one stops at a maximum and scrolls."""
        widget = MissionWidget()
        widget.apply_style()
        widget.resize(1300, 1200)
        widget.show()
        scroll = widget._chat_scroll  # pylint: disable=protected-access

        def show(conversation: list[MissionChatView]) -> None:
            widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), conversation=conversation))
            for _ in range(10):
                QApplication.processEvents()

        show(self._CHAT)
        assert 0 < scroll.height() < scroll.maximumHeight()
        assert scroll.verticalScrollBar().maximum() == 0

        essay = "# Essay\n\n" + "A long paragraph. " * 600
        show(self._CHAT + [MissionChatView("lead", "Theo", essay, "10:02")])
        bar = scroll.verticalScrollBar()
        assert scroll.height() == scroll.maximumHeight()
        assert bar.maximum() > 0
        assert bar.value() == bar.maximum()
        widget.deleteLater()

    def test_conversation_fits_its_content_after_it_changes(self, qapp) -> None:  # pylint: disable=unused-argument
        """No reply is cut off, and nothing is left blank below the newest entry when the content shrinks."""
        StyleManager().set_zoom(1.4)
        widget = MissionWidget()
        widget.apply_style()
        widget.resize(1500, 1100)
        widget.show()
        reply = (
            "Everything is wired correctly. Now let me write the CHANGELOG entry and add entries for the three changes."
        )
        chat = [MissionChatView("user", "You", "Please review this PR", "20:40")]
        for _ in range(8):
            chat.append(MissionChatView("lead", "Orion", reply, "20:52", "DeepSeek V4.1 Flash"))
            chat.append(MissionChatView("tool", "", "filesystem.read_file_lines · CHANGELOG.md", "20:52"))

        def show(conversation: list[MissionChatView]) -> None:
            widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), conversation=conversation))
            for _ in range(10):
                QApplication.processEvents()

        try:
            show(chat + [MissionChatView("lead", "Orion", "A long paragraph. " * 400, "20:53")])
            show(chat[:5])
            feed = widget._chat_scroll.widget()  # pylint: disable=protected-access
            layout = feed.layout()
            last = layout.itemAt(layout.count() - 1).widget()
            assert feed.height() - last.geometry().bottom() <= 2
            for label in widget._chat_card.findChildren(QLabel, "MissionLeadText"):  # pylint: disable=protected-access
                if label.isVisible():
                    assert label.height() >= label.heightForWidth(label.width())

        finally:
            StyleManager().set_zoom(1.0)
            widget.deleteLater()

    def test_wrapped_text_tells_its_layout_the_height_it_needs(self, qapp) -> None:  # pylint: disable=unused-argument
        """Every reply and tool line reports its height for its width, so layouts never guess it and clip it."""
        widget = MissionWidget()
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), conversation=self._CHAT))
        labels = [
            label for label in widget._chat_card.findChildren(QLabel)  # pylint: disable=protected-access
            if label.wordWrap() and label is not widget._chat_hint  # pylint: disable=protected-access
        ]
        assert len(labels) == 3
        for label in labels:
            assert label.sizePolicy().hasHeightForWidth()

        widget.deleteLater()

    def test_conversation_sits_below_the_activity(self, qapp) -> None:  # pylint: disable=unused-argument
        """The conversation is in the side column, directly under Recent Activity."""
        widget = MissionWidget()
        side = widget._side_column.layout()  # pylint: disable=protected-access
        activity = side.indexOf(widget._activity_card)  # pylint: disable=protected-access
        assert side.indexOf(widget._chat_card) == activity + 1  # pylint: disable=protected-access
        widget.set_mission(None)
        assert widget._chat_card.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_card_is_hidden_without_a_conversation_and_in_classic_mode(self, qapp) -> None:  # pylint: disable=unused-argument
        """There is nothing to show before anything is said, and a classic mission has its own tab."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2))
        assert widget._chat_card.isHidden()  # pylint: disable=protected-access

        view = _view(completed=False, stage=2)
        classic = dataclasses.replace(
            view, header=dataclasses.replace(view.header, is_classic=True), conversation=self._CHAT
        )
        widget.set_mission(classic)
        assert widget._chat_card.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_lead_message_card_fits_each_new_message(self, qapp) -> None:  # pylint: disable=unused-argument
        """The card grows for a long message and shrinks back for a short one that follows it."""
        widget = MissionWidget()
        widget.apply_style()
        widget.resize(1300, 1200)
        widget.show()

        def shown_height(message: str) -> int:
            widget.set_mission(_view(completed=False, stage=2, lead_message=message))
            for _ in range(5):
                QApplication.processEvents()

            return widget._lead_body.height()  # pylint: disable=protected-access

        short = shown_height("Short reply.")
        long = shown_height("# Essay\n\n" + "A long paragraph. " * 600)
        after = shown_height("Short again.")
        body = widget._lead_body  # pylint: disable=protected-access
        assert long > short * 10
        assert after == short
        assert body.height() == body.heightForWidth(body.width())
        widget.deleteLater()

    def test_mediator_names_who_said_what(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """The user is "You", the lead goes by its name, and a tool has no speaker."""
        tab = MissionTab("mission")
        at = datetime(2026, 11, 8, 9, 30, tzinfo=timezone.utc)
        views = [
            tab._chat_view(MissionExchange(speaker, "text", at), "Theo")  # pylint: disable=protected-access
            for speaker in (MissionSpeaker.USER, MissionSpeaker.LEAD, MissionSpeaker.TOOL)
        ]
        assert [(v.kind, v.speaker) for v in views] == [("user", "You"), ("lead", "Theo"), ("tool", "")]
        assert views[0].time_text == at.astimezone().strftime("%H:%M")
        assert tab._chat_view(MissionExchange(MissionSpeaker.LEAD, "x"), "Theo").time_text == ""  # pylint: disable=protected-access
        tab.deleteLater()

    def test_long_lead_message_is_shown_whole(self, qapp) -> None:  # pylint: disable=unused-argument
        """The lead's latest message and the final report are never cut short; the report's headings are only made smaller."""
        essay = "# Essay\n\n" + "A long paragraph. " * 800 + "\n\nThe end."
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2, lead_message=essay))
        assert widget._lead_body.text() == essay  # pylint: disable=protected-access

        widget.set_mission(_view(completed=True, stage=3, lead_message=essay))
        assert widget._report_body.text() == essay.replace("# Essay", "#### Essay", 1)  # pylint: disable=protected-access
        widget.deleteLater()


class TestAnsweredQuestions:
    """A question the lead answered is shown as answered, not as work waiting for the user."""

    @staticmethod
    def _view(status: MissionStatus, tasks: list[MissionTask], lead_message: str, report: str = "") -> MissionView:
        tab = MissionTab("mission")
        mission = Mission(
            mission_id="m", objective="What does it do?", title="What does it do?", lead_path="lead.conv",
            created_at="2026-11-08T09:00:00+00:00", tasks=tasks, report=report,
        )
        snapshot = MissionSnapshot(
            mission=mission, status=status, agents=[], decisions=[], activity=[],
            lead_message=lead_message, lead_message_at=None,
        )
        view = tab._mission_view(snapshot)  # pylint: disable=protected-access
        tab.deleteLater()
        return view

    def test_answer_is_shown_as_answered_and_done(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """The answer is the lead's message, without asking the user to reply, and the journey is done."""
        view = self._view(MissionStatus.REPLIED, [], "It tracks missions.")

        assert view.header.status_text == "Answered"
        assert view.header.tone == MissionTone.SUCCESS
        assert view.header.stage == 3
        assert not view.header.can_stop
        assert view.lead_message == "It tracks missions."
        assert not view.awaiting_reply
        assert not view.completed and view.report_message == ""
        assert not view.steps

    def test_failed_mission_is_shown_as_failed_not_done(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """A failed lead turn shows as failed, in red, where the mission had got to, without a final report."""
        view = self._view(MissionStatus.FAILED, [], "Looking at the PR.")

        assert view.header.status_text == "Failed"
        assert view.header.tone == MissionTone.DANGER
        assert view.header.stage_tone == MissionTone.DANGER
        assert view.header.stage == 1
        assert not view.completed and view.report_message == ""
        assert not view.awaiting_reply
        assert mission_tab_module._stage(MissionStatus.FAILED, has_plan=True) == 2  # pylint: disable=protected-access

    def test_answered_stage_is_the_last(self) -> None:
        """An answered question needs no plan, so it is done as soon as it is answered."""
        assert mission_tab_module._stage(MissionStatus.REPLIED, has_plan=False) == 3  # pylint: disable=protected-access

    def test_finished_mission_shows_its_last_message_as_the_report(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """Without a follow-up, the lead's last message is the final report and is not repeated above it."""
        done = [MissionTask("1", "Write", "", MissionTaskStatus.COMPLETED)]
        view = self._view(MissionStatus.COMPLETED, done, "All done.")

        assert view.completed
        assert view.report_message == "All done."
        assert view.lead_message == ""

    def test_answer_to_a_question_after_the_mission_keeps_the_report(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """A question asked once the mission is done is answered on its own; the final report stays as it was."""
        done = [MissionTask("1", "Write", "", MissionTaskStatus.COMPLETED)]
        view = self._view(MissionStatus.COMPLETED, done, "docs/README.md", report="All done.")

        assert view.completed
        assert view.report_message == "All done."
        assert view.lead_message == "docs/README.md"

    def test_widget_shows_the_answer_beside_the_report(self, qapp) -> None:  # pylint: disable=unused-argument
        """The widget shows the report and the later answer each in its own card."""
        widget = MissionWidget()
        view = dataclasses.replace(
            _view(completed=True, stage=3), lead_message="docs/README.md", report_message="All done."
        )
        widget.set_mission(view)

        assert not widget._report_card.isHidden()  # pylint: disable=protected-access
        assert widget._report_body.text() == "All done."  # pylint: disable=protected-access
        assert not widget._lead_card.isHidden()  # pylint: disable=protected-access
        assert widget._lead_body.text() == "docs/README.md"  # pylint: disable=protected-access
        widget.deleteLater()


class TestAgentProgressSpeech:
    """An agent introduces itself once, then tells the user what it has done and how far it has got."""

    @staticmethod
    def _speech(agent: MissionAgent, task_title: str = "") -> str:
        tab = MissionTab("mission")
        mission = types.SimpleNamespace(tasks=[])
        snapshot = types.SimpleNamespace(mission=mission, status=MissionStatus.RUNNING, lead_message="")
        speech = tab._agent_speech(agent, "Mira", task_title, snapshot, None, [])  # type: ignore[arg-type]  # pylint: disable=protected-access
        tab.deleteLater()
        return speech

    def test_new_helper_introduces_itself(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """Before its first step, a helper says hello."""
        assert self._speech(_helper()) == "Hi, I'm Mira! Getting started on my part…"

    def test_helper_does_not_introduce_itself_again(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """Between steps, a helper says what it just did instead of saying hello again."""
        speech = self._speech(_helper(3, "filesystem.read_file", "src/pairing/handshake.py"))
        assert speech == "Read handshake.py, now working out what's next… (3 actions so far)"

    def test_progress_is_shown_even_with_a_plan_step(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """A helper on a plan step also reports its latest step, once it has one."""
        speech = self._speech(_helper(1, "terminal.send_command", "pytest -q"), task_title="Write the tests")
        assert speech == "Ran pytest -q, now reading the result… (1 action so far)"

    def test_lead_reports_its_progress_too(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """The lead, once it has acted, says what it did rather than repeating that it is planning."""
        speech = self._speech(_helper(2, "delegate_ai", "", is_lead=True))
        assert speech == "My helper reported back, now reading what they found… (2 actions so far)"

    @pytest.mark.parametrize("tool, target, expected", [
        ("filesystem.write_file", "docs/a.md", "Wrote a.md, now checking it and moving on…"),
        ("filesystem.delete_file", "old.txt", "Removed old.txt, now moving on…"),
        ("filesystem.move_file", "", "Done with the files, now working out what's next…"),
        ("editor.apply_diff", "src/app.py", "Edited app.py, now checking it and moving on…"),
        ("http.get", "https://example.com", "Got an answer from the web, now reading it…"),
        ("clock", "", "Finished with clock, now working out what's next…"),
    ])
    def test_each_kind_of_step_is_told(self, mindspace_sandbox, qapp, tool, target, expected) -> None:  # pylint: disable=unused-argument
        """Every kind of tool has its own words for having been used."""
        tab = MissionTab("mission")
        assert tab._tool_speech(tool, target, done=True) == expected  # pylint: disable=protected-access
        tab.deleteLater()

    def test_agent_view_carries_the_model(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """The model each agent uses reaches its display record."""
        tab = MissionTab("mission")
        view = tab._agent_view(_helper(), True, "Mira", "")  # pylint: disable=protected-access
        assert view.model_text == "Claude Sonnet 4.5"
        tab.deleteLater()


class TestAgentModel:
    """The model each agent uses is shown beside it, in the picture and in the list."""

    def test_list_names_each_agents_model(self, qapp) -> None:  # pylint: disable=unused-argument
        """The agents list says which model each agent uses after its role."""
        widget = MissionWidget()
        agent = dataclasses.replace(_agent_view("a", parent_id="lead"), model_text="Claude Sonnet 4.5")
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), agents=[_agent_view("lead", is_lead=True), agent]))
        roles = [label.text() for label in widget.findChildren(QLabel, "MissionAgentRole")]
        assert "role  ·  Claude Sonnet 4.5" in roles
        assert "role" in roles
        widget.deleteLater()

    def test_picture_draws_the_model_tag(self, qapp) -> None:  # pylint: disable=unused-argument
        """An agent with a known model has a tag under its name; the space for it is kept either way."""
        def painted(model: str) -> tuple[QImage, int]:
            network = AgentNetworkView()
            agent = dataclasses.replace(_agent_view("a", parent_id="lead"), model_text=model)
            network.set_agents([_agent_view("lead", is_lead=True), agent])
            network.resize(600, network.sizeHint().height())
            image = QImage(network.size(), QImage.Format.Format_ARGB32)
            image.fill(Qt.GlobalColor.transparent)
            network.render(image, QPoint(), QRegion(), QWidget.RenderFlag.DrawChildren)
            height = network.sizeHint().height()
            network.deleteLater()
            return image, height

        with_model, height_with = painted("Claude Sonnet 4.5")
        without_model, height_without = painted("")
        assert with_model != without_model
        assert height_with == height_without

    def test_hover_names_the_model(self, qapp) -> None:  # pylint: disable=unused-argument
        """The tooltip over an agent includes its model."""
        network = AgentNetworkView()
        agent = dataclasses.replace(_agent_view("a", parent_id="lead"), model_text="Claude Sonnet 4.5")
        network.set_agents([_agent_view("lead", is_lead=True), agent])
        network.resize(600, network.sizeHint().height())
        node = next(n for n in network._nodes if n.node_id == "a")  # pylint: disable=protected-access
        shown: list[str] = []
        move = QMouseEvent(
            QEvent.Type.MouseMove, node.center, network.mapToGlobal(node.center), Qt.MouseButton.NoButton,
            Qt.MouseButton.NoButton, Qt.KeyboardModifier.NoModifier
        )
        with mock.patch.object(mission_network_module.QToolTip, "showText", lambda _pos, text, *_args: shown.append(text)):
            network.mouseMoveEvent(move)

        assert shown and "Claude Sonnet 4.5" in shown[-1]
        network.deleteLater()



def _results() -> list[MissionResultView]:
    return [
        MissionResultView("2:b", "Round 2  ·  2026-11-08 10:00  ·  2 of 2 steps done", "You asked: Add a changelog",
                          "**Changelog added.** See CHANGELOG.md."),
        MissionResultView("1:a", "Round 1  ·  2026-11-08 09:00  ·  3 of 3 steps done", "You asked: Write the docs", ""),
    ]


class TestEarlierResultsCard:
    """Earlier rounds stay on screen after a follow-up, each opening to its full report."""

    def test_card_is_hidden_until_there_is_an_earlier_round(self, qapp) -> None:  # pylint: disable=unused-argument
        """A mission on its first round has no earlier results to show."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2))
        assert widget._results_card.isHidden()  # pylint: disable=protected-access

        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), results=_results()))
        assert not widget._results_card.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_rounds_are_listed_newest_first_with_what_was_asked(self, qapp) -> None:  # pylint: disable=unused-argument
        """Each round shows its heading, the request and the first line of its report until opened."""
        widget = MissionWidget()
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), results=_results()))
        texts = [label.text() for label in widget._results_card.findChildren(QLabel)]  # pylint: disable=protected-access
        assert texts.index(_results()[0].heading) < texts.index(_results()[1].heading)
        assert "You asked: Add a changelog" in texts
        assert "Changelog added. See CHANGELOG.md." in texts
        assert "The lead gave no final report for this round." in texts
        widget.deleteLater()

    def test_a_round_opens_to_its_full_report_and_closes_again(self, qapp) -> None:  # pylint: disable=unused-argument
        """Clicking a round shows the whole report as formatted text; clicking again folds it."""
        widget = MissionWidget()
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), results=_results()))

        widget._toggle_result("2:b")  # pylint: disable=protected-access
        bodies = [l for l in widget._results_card.findChildren(QLabel, "MissionLeadText") if not l.isHidden()]  # pylint: disable=protected-access
        assert [b.text() for b in bodies] == ["**Changelog added.** See CHANGELOG.md."]
        assert bodies[0].textFormat() == Qt.TextFormat.MarkdownText

        widget._toggle_result("2:b")  # pylint: disable=protected-access
        QApplication.processEvents()
        layout = widget._results_layout  # pylint: disable=protected-access
        shown = [layout.itemAt(i).widget() for i in range(layout.count())]
        assert all(not row.findChildren(QLabel, "MissionLeadText") for row in shown)
        widget.deleteLater()

    def test_mediator_turns_history_into_rounds(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """Rounds are numbered in order, listed newest first, and plans kept before results were recorded are left out."""
        tab = MissionTab("mission")
        done = [MissionTask("1", "Write", "", MissionTaskStatus.COMPLETED)]
        phases = [
            MissionPhase("Old", "", done, "2026-11-08T08:00:00+00:00"),
            MissionPhase("Docs", "", done, "2026-11-08T09:00:00+00:00", request="Write the docs\nPlease", report="Done."),
            MissionPhase("Log", "", done, "2026-11-08T10:00:00+00:00", request="Add a changelog", report=""),
        ]
        views = [tab._result_view(number, phase) for number, phase in enumerate(phases, start=1)]  # pylint: disable=protected-access
        assert views[1].heading.startswith("Round 2  ·  ")
        assert views[1].heading.endswith("1 of 1 steps done")
        assert views[1].request_text == "You asked: Write the docs"
        assert views[1].report == "Done."
        assert views[0].request_text == ""
        tab.deleteLater()


class TestFailedMissionRecovery:
    """A mission whose lead failed offers a way to find out why and to try again."""

    @staticmethod
    def _failed_view(lead_context_id: str) -> MissionView:
        header = MissionHeaderView(
            title="Review the PR", summary="", status_text="Failed", tone=MissionTone.DANGER,
            progress=0.0, progress_text="", can_stop=False, can_resume=False, is_classic=False,
            live=False, auto_approve="off", stage=2, stage_tone=MissionTone.DANGER,
            lead_context_id=lead_context_id, can_retry=True,
        )
        return MissionView(
            header=header, stats=[], steps=[], agents=[], agents_badge="", activity=[],
            lead_message="", lead_message_time="", awaiting_reply=False,
        )

    def test_failed_mission_is_retried_and_interrupted_one_resumed(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """A failed mission offers Retry and an interrupted one Resume, never the other's action."""
        tab = MissionTab("mission")
        mission = Mission(
            mission_id="m", objective="Review the PR", title="Review the PR", lead_path="lead.conv",
            created_at="2026-11-08T09:00:00+00:00",
        )
        for status, can_retry, can_resume in (
            (MissionStatus.FAILED, True, False), (MissionStatus.INTERRUPTED, False, True)
        ):
            snapshot = MissionSnapshot(
                mission=mission, status=status, agents=[], decisions=[], activity=[],
                lead_message="", lead_message_at=None,
            )
            header = tab._mission_view(snapshot).header  # pylint: disable=protected-access
            assert (header.can_retry, header.can_resume) == (can_retry, can_resume)

        tab.deleteLater()

    def test_failed_mission_shows_retry_without_the_interrupted_notice(self, qapp) -> None:  # pylint: disable=unused-argument
        """Retry asks for the request to be sent again; Resume and the interruption notice stay hidden."""
        widget = MissionWidget()
        widget.set_mission(self._failed_view("lead-ctx"))

        assert not widget._retry_button.isHidden()  # pylint: disable=protected-access
        assert widget._resume_button.isHidden()  # pylint: disable=protected-access
        assert widget._interrupted_notice.isHidden()  # pylint: disable=protected-access

        retried: list[bool] = []
        widget.retry_requested.connect(lambda: retried.append(True))
        widget._retry_button.click()  # pylint: disable=protected-access
        assert retried == [True]
        widget.deleteLater()

    def test_failed_mission_offers_its_lead_conversation(self, qapp) -> None:  # pylint: disable=unused-argument
        """The notice and the button appear only for a failed mission, and the button opens the lead."""
        widget = MissionWidget()
        widget.set_mission(self._failed_view("lead-ctx"))

        assert not widget._failed_notice.isHidden()  # pylint: disable=protected-access
        assert not widget._lead_conversation_button.isHidden()  # pylint: disable=protected-access

        opened: list[str] = []
        widget.conversation_requested.connect(opened.append)
        widget._lead_conversation_button.click()  # pylint: disable=protected-access
        assert opened == ["lead-ctx"]
        widget.deleteLater()

    def test_running_mission_shows_no_failed_notice(self, qapp) -> None:  # pylint: disable=unused-argument
        """A mission that is not failed says nothing about an error."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2))

        assert widget._failed_notice.isHidden()  # pylint: disable=protected-access
        assert widget._lead_conversation_button.isHidden()  # pylint: disable=protected-access
        assert widget._retry_button.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_failed_notice_is_styled_as_a_failure(self, qapp) -> None:  # pylint: disable=unused-argument
        """The notice has a rule of its own, so a failure does not read like the warning an interruption gives."""
        widget = MissionWidget()
        widget.apply_style()
        sheet = widget.styleSheet()
        assert "QLabel#MissionFailedNotice {" in sheet
        assert widget._failed_notice.objectName() == "MissionFailedNotice"  # pylint: disable=protected-access
        widget.deleteLater()


class TestConfettiResize:
    """The celebration covers the page it is thrown over, even if the page changes size."""

    def test_overlay_follows_a_resized_page(self, qapp) -> None:  # pylint: disable=unused-argument
        """Growing the page while the confetti is in the air grows the overlay with it."""
        page = QWidget()
        page.resize(800, 600)
        page.show()
        QApplication.processEvents()

        overlay = ConfettiOverlay(page)
        overlay.burst(QPointF(400, 300))
        QApplication.processEvents()
        assert overlay.geometry() == page.rect()

        page.resize(1200, 900)
        QApplication.processEvents()
        assert overlay.geometry() == page.rect()
        page.deleteLater()


class TestModelTagElision:
    """A long model name is shortened with an ellipsis rather than being cut mid-word."""

    def test_long_model_name_is_elided(self, qapp) -> None:  # pylint: disable=unused-argument
        """The tag keeps the full name for its tooltip and shows an ellipsis when it does not fit."""
        widget = MissionWidget()
        widget.apply_style()
        widget.resize(1300, 1200)
        widget.show()
        QApplication.processEvents()

        name = "DeepSeek V4.1 Flash (deepseek-v4-flash:0731, ollama-cloud)"
        widget.set_mission(dataclasses.replace(
            _view(completed=False, stage=2),
            conversation=[
                MissionChatView("user", "You", "Hi", "10:00"),
                MissionChatView("lead", "Theo", "Hello there.", "10:01", name),
            ],
        ))
        for _ in range(5):
            QApplication.processEvents()

        tag = widget._chat_card.findChild(QLabel, "MissionChatModel")  # pylint: disable=protected-access
        assert tag is not None
        assert tag.text() == name
        assert tag.toolTip() == name
        assert tag.width() <= widget._chat_card.width()  # pylint: disable=protected-access
        widget.deleteLater()


class TestAgentNetworkKeyboard:
    """The picture of who is working can be read and used without a mouse."""

    @staticmethod
    def _agents() -> list[MissionAgentView]:
        return [
            MissionAgentView(
                context_id="lead", title="lead.conv", role_text="Mission lead", is_lead=True,
                state_text="Working", tone=MissionTone.ACCENT, busy=True, clickable=True,
                name="Atlas", speech="Working on it…", model_text="DeepSeek V4.1 Flash",
            ),
            MissionAgentView(
                context_id="helper", title="helper.conv", role_text="Write the docs", is_lead=False,
                state_text="Idle", tone=MissionTone.NEUTRAL, busy=False, clickable=True,
                name="Nova", parent_id="lead",
            ),
        ]

    def test_network_can_take_focus(self, qapp) -> None:  # pylint: disable=unused-argument
        """The view is a focus stop, so a keyboard user can reach it at all."""
        view = AgentNetworkView()
        assert view.focusPolicy() == Qt.FocusPolicy.StrongFocus
        view.deleteLater()

    def test_arrow_keys_move_the_highlight(self, qapp) -> None:  # pylint: disable=unused-argument
        """Down steps to the next agent and wraps round, and Home and End jump to the ends."""
        view = AgentNetworkView()
        view.set_agents(self._agents(), "Approve", "Reject", "Finish waiting", "{0} left", "Read more", "Unsure")
        view.resize(600, 400)
        view.show()
        QApplication.processEvents()

        view.setFocus()
        QApplication.processEvents()
        assert view._hover_id == "lead"  # pylint: disable=protected-access

        QTest.keyClick(view, Qt.Key.Key_Down)
        assert view._hover_id == "helper"  # pylint: disable=protected-access

        QTest.keyClick(view, Qt.Key.Key_Down)
        assert view._hover_id == "lead"  # pylint: disable=protected-access

        QTest.keyClick(view, Qt.Key.Key_End)
        assert view._hover_id == "helper"  # pylint: disable=protected-access

        QTest.keyClick(view, Qt.Key.Key_Home)
        assert view._hover_id == "lead"  # pylint: disable=protected-access
        view.deleteLater()

    def test_return_opens_the_highlighted_agent(self, qapp) -> None:  # pylint: disable=unused-argument
        """Return opens the conversation of the agent the highlight is on."""
        view = AgentNetworkView()
        view.set_agents(self._agents(), "Approve", "Reject", "Finish waiting", "{0} left", "Read more", "Unsure")
        view.resize(600, 400)
        view.show()
        QApplication.processEvents()

        opened: list[str] = []
        view.agent_clicked.connect(opened.append)
        view.setFocus()
        QApplication.processEvents()
        QTest.keyClick(view, Qt.Key.Key_Return)
        assert opened == ["lead"]
        QTest.keyClick(view, Qt.Key.Key_Down)
        QTest.keyClick(view, Qt.Key.Key_Return)
        assert opened == ["lead", "helper"]
        view.deleteLater()


class TestStylesheetAndStageTones:
    """The built stylesheet stays readable, and every status has its own journey tone."""

    def test_scoped_stylesheet_keeps_its_line_breaks(self, qapp) -> None:  # pylint: disable=unused-argument
        """Each rule starts on its own line rather than being glued to the closing brace before it."""
        widget = MissionWidget()
        widget.apply_style()
        sheet = widget.styleSheet()
        assert "}#MissionWidget" not in sheet
        assert "\n#MissionWidget" in sheet
        widget.deleteLater()

    def test_every_status_has_a_stage_tone(self) -> None:
        """Interrupted and stopped are named in the stage tones rather than falling back silently."""
        tones = mission_tab_module._STAGE_TONES  # pylint: disable=protected-access
        assert tones[MissionStatus.INTERRUPTED] == MissionTone.WARNING
        assert tones[MissionStatus.STOPPED] == MissionTone.DANGER


class TestChatHintVisibility:
    """The conversation hint only appears alongside messages."""

    def test_hint_is_hidden_when_there_is_no_conversation(self, qapp) -> None:  # pylint: disable=unused-argument
        """With no messages the hint is hidden; with messages it is shown."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2))
        assert widget._chat_hint.isHidden()  # pylint: disable=protected-access

        widget.set_mission(dataclasses.replace(
            _view(completed=False, stage=2),
            conversation=[MissionChatView("user", "You", "Hi", "10:00")],
        ))
        assert not widget._chat_hint.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()


class TestComposerTools:
    """The composer attaches files and opens AI settings as a conversation's input does, without naming the mission."""

    def test_composer_does_not_repeat_the_missions_name(self, qapp) -> None:  # pylint: disable=unused-argument
        """Guiding the mission on show, the composer shows no pill naming it; a new mission is still marked."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2))
        assert widget._target_pill.isHidden()  # pylint: disable=protected-access

        widget.set_mission(None)
        assert not widget._target_pill.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_attach_and_settings_buttons_ask_the_owner(self, qapp) -> None:  # pylint: disable=unused-argument
        """In a mission, the paperclip asks for a file and the cog for settings, carrying the conversation input's icons and tips."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2))
        widget.apply_style()
        asked: list[str] = []
        widget.attach_requested.connect(lambda: asked.append("attach"))
        widget.settings_requested.connect(lambda: asked.append("settings"))
        widget._attach_button.click()  # pylint: disable=protected-access
        widget._settings_button.click()  # pylint: disable=protected-access
        assert asked == ["attach", "settings"]
        assert not widget._attach_button.icon().isNull()  # pylint: disable=protected-access
        assert not widget._settings_button.icon().isNull()  # pylint: disable=protected-access
        assert widget._attach_button.toolTip()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_attached_files_are_shown_removable_and_taken_once(self, qapp) -> None:  # pylint: disable=unused-argument
        """Each attached file is shown as a chip that can be removed, and sending takes the files."""
        widget = MissionWidget()
        widget.add_attachment("a.txt", "A")
        widget.add_attachment("b.txt", "B")
        assert not widget._attachments_bar.isHidden()  # pylint: disable=protected-access

        widget._attachments_bar.findChildren(QToolButton, "_attachment_remove")[0].click()  # pylint: disable=protected-access
        assert widget.take_attachments() == [("b.txt", "B")]
        assert widget.take_attachments() == []
        assert widget._attachments_bar.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_composer_scrollbar_uses_the_shared_style(self, qapp) -> None:  # pylint: disable=unused-argument
        """The composer's scrollbar is styled as every other scrollbar is."""
        widget = MissionWidget()
        widget.apply_style()
        assert "#MissionComposerInput QScrollBar" in widget.styleSheet()
        widget.deleteLater()

    def test_attached_file_reaches_the_new_missions_lead(self, mindspace_sandbox, monkeypatch, tmp_path) -> None:  # pylint: disable=unused-argument
        """A file attached in the composer is read as a conversation tab reads it and sent with the mission's brief."""
        sent: list[list[str] | None] = []

        async def fake_submit(  # pylint: disable=unused-argument
            _self, _requester, _user_message, attachment_guids=None, interrupts=True, fresh_context=False
        ):
            sent.append(attachment_guids)

        monkeypatch.setattr(AIConversation, "submit_message", fake_submit)
        notes = tmp_path / "notes.md"
        notes.write_text("Use tabs", encoding="utf-8")
        monkeypatch.setattr(mission_tab_module, "choose_attachment", lambda _parent: str(notes))

        async def run() -> None:
            tab = MissionTab("mission-tab")
            tab.attach_service()
            widget = tab._widget  # pylint: disable=protected-access
            widget._attach_button.click()  # pylint: disable=protected-access
            widget.submit_requested.emit("Format the code")
            for _ in range(5):
                await asyncio.sleep(0)

            service = tab._service  # pylint: disable=protected-access
            assert service is not None
            mission = service.missions()[0]
            history = service._lead_for(mission).transcript.get_conversation_history()  # pylint: disable=protected-access
            assert history.get_attachment(sent[-1][0])["content"] == "Use tabs"
            assert widget.take_attachments() == []

            tab.close_tab()
            tab.deleteLater()
            MissionServiceHolder().release()

        asyncio.run(run())


class TestWrappedTextIsMeasuredOnce:
    """Wrapped text is measured once for each width, and again whenever what it needs could change."""

    def test_height_follows_text_format_and_font(self, qapp) -> None:  # pylint: disable=unused-argument
        """After the text, its format or the font changes, the height is the one a label measuring every time gives."""
        label = mission_widget_module._WrapLabel()  # pylint: disable=protected-access
        plain = QLabel()
        plain.setWordWrap(True)
        heights: list[int] = []

        def check() -> None:
            heights.append(label.heightForWidth(200))
            assert heights[-1] == label.heightForWidth(200) == plain.heightForWidth(200)

        for widget in (label, plain):
            widget.setText("One line")
        check()

        for widget in (label, plain):
            widget.setText("A much longer piece of text that has to wrap onto several lines at this width " * 3)
        check()

        for widget in (label, plain):
            widget.setText("Intro\n\n- one\n- two\n- three")
        check()

        for widget in (label, plain):
            widget.setTextFormat(Qt.TextFormat.MarkdownText)
        check()

        font = label.font()
        font.setPointSizeF(font.pointSizeF() * 3)
        for widget in (label, plain):
            widget.setFont(font)
        check()

        assert heights[1] > heights[0] and heights[4] > heights[3]
        label.deleteLater()
        plain.deleteLater()

    def test_setting_the_text_already_shown_keeps_its_measurements(self, qapp, monkeypatch) -> None:  # pylint: disable=unused-argument
        """Showing the same text or format again measures nothing; new text is measured at its new height."""
        label = mission_widget_module._WrapLabel("A piece of text long enough to wrap at a narrow width " * 2)  # pylint: disable=protected-access
        label.setTextFormat(Qt.TextFormat.MarkdownText)
        first = label.heightForWidth(200)
        measured: list[int] = []
        original = QLabel.heightForWidth
        monkeypatch.setattr(QLabel, "heightForWidth", lambda self, width: measured.append(width) or original(self, width))

        label.setText(label.text())
        label.setTextFormat(Qt.TextFormat.MarkdownText)
        assert label.heightForWidth(200) == first
        assert not measured

        label.setText("Short")
        assert label.heightForWidth(200) < first
        assert measured == [200]
        label.deleteLater()


class TestLongConversations:
    """A long conversation with the lead is shown from its latest entries, and earlier ones on request."""

    @staticmethod
    def _chat(count: int, first: str = "Write the docs") -> list[MissionChatView]:
        return [MissionChatView("user", "You", first, "10:00")] + [
            MissionChatView("lead", "Theo", f"Reply {i}", "10:01") for i in range(1, count)
        ]

    @staticmethod
    def _shown(widget: MissionWidget) -> list[str]:
        return [key.text for key, _row in widget._chat_rows]  # pylint: disable=protected-access

    def test_latest_entries_are_shown_and_earlier_ones_offered(self, qapp) -> None:  # pylint: disable=unused-argument
        """Only the latest page is shown, with a button saying how many earlier entries there are."""
        widget = MissionWidget()
        page = mission_widget_module._CHAT_PAGE  # pylint: disable=protected-access
        chat = self._chat(page + 25)

        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), conversation=chat))

        assert self._shown(widget) == [entry.text for entry in chat[-page:]]
        button = widget._chat_earlier_button  # pylint: disable=protected-access
        assert not button.isHidden()
        assert "25" in button.text()
        widget.deleteLater()

    def test_showing_earlier_entries_adds_a_page_and_keeps_it_as_the_conversation_grows(self, qapp) -> None:  # pylint: disable=unused-argument
        """Each click shows another page; new entries keep what was opened, and a different conversation starts afresh."""
        widget = MissionWidget()
        page = mission_widget_module._CHAT_PAGE  # pylint: disable=protected-access
        chat = self._chat(page + 25)
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), conversation=chat))

        widget._chat_earlier_button.click()  # pylint: disable=protected-access
        assert self._shown(widget) == [entry.text for entry in chat]
        assert widget._chat_earlier_button.isHidden()  # pylint: disable=protected-access

        longer = chat + [MissionChatView("lead", "Theo", "Another reply", "10:02")]
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), conversation=longer))
        assert self._shown(widget) == [entry.text for entry in longer]

        other = self._chat(page + 25, first="Tidy the tests")
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), conversation=other))
        assert self._shown(widget) == [entry.text for entry in other[-page:]]
        widget.deleteLater()


class TestRefreshDescribesTheSelectedMission:
    """A refresh reads only the mission on show, however many missions there are."""

    def test_refresh_snapshots_only_the_selected_mission(self, mindspace_sandbox, submitted, monkeypatch) -> None:  # pylint: disable=unused-argument
        """Other missions are not described again when the mission on show is refreshed."""
        async def run() -> None:
            tab = MissionTab("mission-tab")
            tab.attach_service()
            service = tab._service  # pylint: disable=protected-access
            await service.create_mission("First objective")
            second = await service.create_mission("Second objective")
            tab.show_mission(second.mission_id)
            described: list[str] = []
            original = type(service).snapshot
            monkeypatch.setattr(
                type(service), "snapshot", lambda self, mission_id: described.append(mission_id) or original(self, mission_id)
            )

            tab._refresh()  # pylint: disable=protected-access

            assert described == [second.mission_id]
            tab.close_tab()
            tab.deleteLater()
            MissionServiceHolder().release()

        asyncio.run(run())


class TestEverythingNeedsNoAnswer:
    """Mission Control never asks the user to answer a request from a mission that approves everything."""

    def test_unanswerable_decision_has_no_buttons(self, qapp) -> None:  # pylint: disable=unused-argument
        """A card for a request the user is not asked to answer shows the request but no Approve, Unsure or Reject."""
        widget = MissionWidget()

        widget.set_decisions([dataclasses.replace(_decision(destructive=True), answerable=False)])

        assert widget._decision_cards["d1"] is not None  # pylint: disable=protected-access
        assert not widget.findChildren(QPushButton, "MissionApprove")
        assert not widget.findChildren(QPushButton, "MissionApproveDestructive")
        assert not widget._inbox_card.findChildren(QPushButton, "MissionSecondaryButton")  # pylint: disable=protected-access
        widget.deleteLater()

    def test_only_requests_of_a_mission_at_everything_are_unanswerable(self, mindspace_sandbox, submitted) -> None:  # pylint: disable=unused-argument
        """Requests from a mission at Everything get no buttons; other missions and outside conversations keep them."""
        async def run() -> None:
            tab = MissionTab("mission-tab")
            tab.attach_service()
            service = tab._service  # pylint: disable=protected-access
            everything = await service.create_mission("Run it all", AutoApproveLevel.ALL)
            off = await service.create_mission("Ask me first")

            def view(mission_id: str | None) -> MissionDecisionView:
                decision = MissionDecision(
                    decision_id="d", context_id="c", conversation_title="Chat", mission_id=mission_id,
                    tool_name="terminal.send_command", reason="Run make", detail=None, destructive=True,
                    requested_at=datetime.now(timezone.utc),
                )
                return tab._decision_view(decision)  # pylint: disable=protected-access

            assert not view(everything.mission_id).answerable
            assert view(off.mission_id).answerable
            assert view(None).answerable

            service.pause_mission(everything.mission_id)
            paused = view(everything.mission_id)
            assert not paused.answerable
            assert paused.auto_note == tab._strings().mission_auto_approve_note_everything_paused  # pylint: disable=protected-access

            tab.close_tab()
            tab.deleteLater()
            MissionServiceHolder().release()

        asyncio.run(run())


class TestReportHeadlineStaysInView:
    """A long final report keeps its headline above the page while it is read, and uses the card's whole width."""

    def test_headline_is_pinned_only_while_the_report_is_read_below_it(self, qapp) -> None:
        """At the top the headline is on the page; reading further pins it; scrolling past the report lets it go."""
        widget = MissionWidget()
        report = "\n\n".join(f"Paragraph {i} of the final report, long enough to take up some room." for i in range(60))
        widget.set_mission(dataclasses.replace(
            _view(completed=True, stage=3), report_message=report,
            steps=[_step(str(n), MissionStepState.DONE) for n in range(1, 15)],
        ))
        # The steps are shown, and the view is short enough that they fill it once the report has scrolled past.
        widget._toggle_report_steps()  # pylint: disable=protected-access
        widget.resize(1400, 480)
        widget.show()
        qapp.processEvents()
        scrollbar = widget._scroll.verticalScrollBar()  # pylint: disable=protected-access
        pin = widget._report_pin  # pylint: disable=protected-access

        assert pin.isHidden()

        header = widget._report_header  # pylint: disable=protected-access
        scrollbar.setValue(header.mapTo(widget._scroll.widget(), QPoint(0, header.height())).y() + 40)  # pylint: disable=protected-access
        qapp.processEvents()
        assert not pin.isHidden()
        assert widget._report_pin_title.text() and "2 of 2" in widget._report_pin_stats.text()  # pylint: disable=protected-access
        card = widget._report_card  # pylint: disable=protected-access
        card_left = card.mapTo(widget._scroll.viewport(), QPoint(0, 0)).x()  # pylint: disable=protected-access
        assert (pin.x(), pin.y(), pin.width()) == (card_left, 0, card.width())
        shadow = widget._report_pin_shadow  # pylint: disable=protected-access
        assert not shadow.isHidden() and shadow.y() == pin.height()
        assert card_left < shadow.x() and shadow.x() + shadow.width() < card_left + card.width()

        scrollbar.setValue(scrollbar.maximum())
        qapp.processEvents()
        assert card.mapTo(widget._scroll.viewport(), QPoint(0, card.height())).y() <= 0  # pylint: disable=protected-access
        assert pin.isHidden()

        scrollbar.setValue(0)
        qapp.processEvents()
        assert pin.isHidden() and widget._report_pin_shadow.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_back_to_top_brings_the_report_headline_back(self, qapp) -> None:
        """Back to top on the pinned headline scrolls the report's own headline into view, and the pin goes."""
        widget = MissionWidget()
        report = "\n\n".join(f"Paragraph {i} of the final report, long enough to take up some room." for i in range(60))
        widget.set_mission(dataclasses.replace(_view(completed=True, stage=3), report_message=report))
        widget.set_reduce_motion(True)
        widget.resize(1400, 480)
        widget.show()
        qapp.processEvents()
        header = widget._report_header  # pylint: disable=protected-access
        scrollbar = widget._scroll.verticalScrollBar()  # pylint: disable=protected-access
        scrollbar.setValue(header.mapTo(widget._scroll.widget(), QPoint(0, header.height())).y() + 200)  # pylint: disable=protected-access
        qapp.processEvents()
        assert not widget._report_pin.isHidden()  # pylint: disable=protected-access

        widget._report_pin_top.click()  # pylint: disable=protected-access
        QTest.qWait(600)

        assert header.mapTo(widget._scroll.viewport(), QPoint(0, 0)).y() >= 0  # pylint: disable=protected-access
        assert widget._report_pin.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_report_body_spans_the_card_below_the_headline(self, qapp) -> None:
        """The report starts below the orb and headline, at the card's left edge, not beside the orb."""
        widget = MissionWidget()
        widget.set_mission(dataclasses.replace(_view(completed=True, stage=3), report_message="All done."))
        widget.resize(1400, 900)
        widget.show()
        qapp.processEvents()
        body = widget._report_body  # pylint: disable=protected-access
        header = widget._report_header  # pylint: disable=protected-access

        assert body.geometry().top() >= header.geometry().bottom()
        assert body.geometry().left() == header.geometry().left()
        widget.deleteLater()


def _snapshot(status: MissionStatus, **kwargs) -> MissionSnapshot:
    """A snapshot of a mission with one pending step, in the given status."""
    mission = Mission(
        mission_id="m", objective="Write the guide", title="Write the guide", lead_path="lead.conv",
        created_at="2026-11-25T09:00:00+00:00",
        tasks=[MissionTask(task_id="1", title="Outline", status=MissionTaskStatus.PENDING)],
    )
    kwargs.setdefault("agents", [])
    return MissionSnapshot(
        mission=mission, status=status, decisions=[], activity=[], lead_message="", lead_message_at=None, **kwargs,
    )


class TestReconnectingMission:
    """A mission that lost the AI service says when it will try again, and can be retried at once."""

    def test_reconnecting_mission_says_when_it_will_retry(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """The notice says when and which attempt, keeps the service's error to its tooltip, and offers Retry now."""
        tab = MissionTab("mission")
        recovery = MissionRecovery(
            attempt=2, attempts=6, retry_at=datetime(2026, 11, 25, 9, 30, tzinfo=timezone.utc),
            error="Network error: Cannot connect to host\nmore detail",
        )
        view = tab._mission_view(_snapshot(MissionStatus.RECOVERING, recovery=recovery))  # pylint: disable=protected-access

        header = view.header
        assert header.status_text == "Reconnecting"
        assert header.can_retry and header.can_stop and header.can_pause
        assert "Network error" not in header.recovery_text
        assert "attempt 2 of 6" in header.recovery_text
        assert header.recovery_error == "Network error: Cannot connect to host\nmore detail"

        widget = tab._widget  # pylint: disable=protected-access
        widget.set_mission(view)
        assert not widget._recovery_notice.isHidden()  # pylint: disable=protected-access
        assert widget._recovery_notice.toolTip() == header.recovery_error  # pylint: disable=protected-access
        assert widget._failed_notice.isHidden()  # pylint: disable=protected-access
        assert widget._lead_conversation_button.isHidden()  # pylint: disable=protected-access
        assert widget._retry_button.text().endswith("Retry now")  # pylint: disable=protected-access
        tab.deleteLater()

    def test_reconnecting_lead_is_not_shown_as_stopped(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """While its request will be retried, the lead reads as reconnecting; once retrying is over, as stopped."""
        tab = MissionTab("mission")
        lead = MissionAgent(context_id="lead", title="Lead", is_lead=True, state=MissionAgentState.ERROR, tool_name="")
        recovery = MissionRecovery(attempt=1, attempts=6, retry_at=datetime.now(timezone.utc), error="Network error")

        view = tab._mission_view(_snapshot(MissionStatus.RECOVERING, recovery=recovery, agents=[lead]))  # pylint: disable=protected-access
        assert (view.agents[0].state_text, view.agents[0].tone) == ("Reconnecting", MissionTone.WARNING)

        view = tab._mission_view(_snapshot(MissionStatus.FAILED, agents=[lead]))  # pylint: disable=protected-access
        assert view.agents[0].tone == MissionTone.DANGER
        tab.deleteLater()

    def test_failed_mission_has_no_reconnecting_notice(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """Once retrying is over, the mission is shown failed, with Retry."""
        tab = MissionTab("mission")
        view = tab._mission_view(_snapshot(MissionStatus.FAILED))  # pylint: disable=protected-access

        assert view.header.recovery_text == ""
        widget = tab._widget  # pylint: disable=protected-access
        widget.set_mission(view)
        assert widget._recovery_notice.isHidden()  # pylint: disable=protected-access
        assert not widget._failed_notice.isHidden()  # pylint: disable=protected-access
        assert widget._retry_button.text().endswith("Retry")  # pylint: disable=protected-access
        tab.deleteLater()


class TestStuckMission:
    """A mission Mission Control stopped driving says why, and offers to carry on."""

    def test_repeating_mission_names_the_agent_and_the_action(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """The notice says who repeated what and how often, and Carry on replaces Continue."""
        tab = MissionTab("mission")
        stuck = MissionStuck(
            reason=MissionStuckReason.REPEATING, count=4, agent_title="Lead", tool_name="filesystem.read_file",
            tool_target="docs/a.txt"
        )
        snapshot = _snapshot(MissionStatus.STUCK, stuck=stuck)
        snapshot.mission.paused = True
        tab._agent_display_names = {"Lead": "Atlas"}  # pylint: disable=protected-access
        view = tab._mission_view(snapshot)  # pylint: disable=protected-access

        header = view.header
        assert header.status_text == "Looks stuck"
        assert not header.paused
        assert "Atlas read a.txt 4 times in a row" in header.stuck_text
        assert "filesystem" not in header.stuck_text

        widget = tab._widget  # pylint: disable=protected-access
        widget.set_mission(view)
        assert not widget._stuck_notice.isHidden()  # pylint: disable=protected-access
        assert not widget._carry_on_button.isHidden()  # pylint: disable=protected-access
        assert widget._unpause_button.isHidden()  # pylint: disable=protected-access
        assert widget._paused_notice.isHidden()  # pylint: disable=protected-access

        carried: list[bool] = []
        widget.carry_on_requested.connect(lambda: carried.append(True))
        widget._carry_on_button.click()  # pylint: disable=protected-access
        assert carried == [True]
        tab.deleteLater()

    def test_mission_without_progress_says_how_many_continues_were_tried(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """A mission whose continues finished nothing says so."""
        tab = MissionTab("mission")
        stuck = MissionStuck(reason=MissionStuckReason.NO_PROGRESS, count=3)
        view = tab._mission_view(_snapshot(MissionStatus.STUCK, stuck=stuck))  # pylint: disable=protected-access

        assert "3 continues in a row" in view.header.stuck_text
        tab.deleteLater()

    def test_carry_on_reaches_the_service(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """Pressing Carry on asks the service to let the selected mission carry on."""
        tab = MissionTab("mission")
        carried: list[str] = []
        tab._service = types.SimpleNamespace(carry_on=carried.append)  # pylint: disable=protected-access
        tab._selected_mission_id = "m"  # pylint: disable=protected-access

        tab._on_carry_on_requested()  # pylint: disable=protected-access

        assert carried == ["m"]
        tab._service = None  # pylint: disable=protected-access
        tab.deleteLater()

    def test_running_mission_shows_neither_notice(self, qapp) -> None:  # pylint: disable=unused-argument
        """A mission that is working says nothing about reconnecting or being stuck."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2))

        assert widget._recovery_notice.isHidden()  # pylint: disable=protected-access
        assert widget._stuck_notice.isHidden()  # pylint: disable=protected-access
        assert widget._carry_on_button.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()


class TestMissionNotifier:
    """Mission Control's news reaches the user wherever they are looking."""

    @staticmethod
    def _notifier(window_active: bool) -> tuple[MissionNotifier, types.SimpleNamespace, list[str], list[tuple]]:
        window = QWidget()
        window.isActiveWindow = lambda: window_active  # type: ignore[method-assign]
        marked: list[str] = []
        shown: list[tuple] = []
        notifier = MissionNotifier(window, lambda _mission_id: None, marked.append)
        notifier._notify = lambda *args: shown.append(args)  # type: ignore[method-assign]  # pylint: disable=protected-access
        listeners: list = []
        service = types.SimpleNamespace(
            mission_list=[], statuses={},
            add_listener=listeners.append, remove_listener=listeners.remove,
            decisions=lambda: [],
        )
        service.missions = lambda: service.mission_list
        service.status = service.statuses.get
        service.listeners = listeners
        return notifier, service, marked, shown

    @staticmethod
    def _add(service: types.SimpleNamespace, status: MissionStatus) -> None:
        service.mission_list.append(types.SimpleNamespace(mission_id="m", title="Write the guide"))
        service.statuses["m"] = status

    def test_finished_mission_in_the_background_is_announced(self, qapp) -> None:  # pylint: disable=unused-argument
        """While the window is in the background, a finished mission marks its tab and shows a notification."""
        notifier, service, marked, shown = self._notifier(window_active=False)
        self._add(service, MissionStatus.RUNNING)
        notifier.follow(service)  # type: ignore[arg-type]
        assert service.listeners

        service.statuses["m"] = MissionStatus.COMPLETED
        with mock.patch.object(QApplication, "alert") as alert:
            notifier._check()  # pylint: disable=protected-access

        assert marked == ["m"]
        alert.assert_called_once()
        assert shown == [("m", "Mission accomplished", "Write the guide")]
        notifier.follow(None)
        assert not service.listeners

    def test_user_in_the_window_only_sees_the_tab_marked(self, qapp) -> None:  # pylint: disable=unused-argument
        """While the user is in Humbug, nothing pops up: the mission's tab is only marked as updated."""
        notifier, service, marked, shown = self._notifier(window_active=True)
        self._add(service, MissionStatus.RUNNING)
        notifier.follow(service)  # type: ignore[arg-type]

        service.statuses["m"] = MissionStatus.STUCK
        with mock.patch.object(QApplication, "alert") as alert:
            notifier._check()  # pylint: disable=protected-access

        assert marked == ["m"]
        alert.assert_not_called()
        assert not shown

    def test_what_was_already_so_is_not_announced(self, qapp) -> None:  # pylint: disable=unused-argument
        """A mission that had finished before watching began is not news."""
        notifier, service, marked, shown = self._notifier(window_active=False)
        self._add(service, MissionStatus.COMPLETED)
        notifier.follow(service)  # type: ignore[arg-type]

        notifier._check()  # pylint: disable=protected-access

        assert not marked and not shown


def _tool_used(subject: str, tool: str, target: str, minute: int) -> MissionActivity:
    return MissionActivity(
        kind=MissionActivityKind.TOOL_USED, subject=subject, detail=tool, mission_id="m",
        occurred_at=datetime(2026, 11, 25, 9, minute, tzinfo=timezone.utc), more=target,
    )


class TestReadableActivity:
    """Recent Activity reads as what happened, not as a log of tool names."""

    @pytest.mark.parametrize("tool, target, expected", [
        ("filesystem.read_file", "docs/install.md", "Nova read install.md"),
        ("filesystem.write_file", "docs/guide.md", "Nova wrote guide.md"),
        ("filesystem.delete_file", "old.txt", "Nova deleted old.txt"),
        ("filesystem.list_directory", "", "Nova worked with files"),
        ("editor.apply_diff", "src/app.py", "Nova edited app.py"),
        ("terminal.send_command", "make docs", "Nova ran make docs"),
        ("delegate_ai.delegate", "", "Nova handed work to a helper"),
        ("http.get", "https://example.com", "Nova looked something up on the web"),
        ("clock.sleep", "", "Nova used clock.sleep"),
    ])
    def test_tool_use_is_told_in_plain_words(self, mindspace_sandbox, qapp, tool, target, expected) -> None:  # pylint: disable=unused-argument
        """Each kind of tool use is described by what it did, naming the file or command."""
        tab = MissionTab("mission")
        tab._agent_display_names = {"Lead": "Nova"}  # pylint: disable=protected-access
        views = tab._activity_views([_tool_used("Lead", tool, target, 0)])  # pylint: disable=protected-access
        assert [view.text for view in views] == [expected]
        tab.deleteLater()

    def test_repeats_in_a_row_are_shown_once_with_a_count(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """The same action several times in a row is one line, at the time it last happened."""
        tab = MissionTab("mission")
        tab._agent_display_names = {"Lead": "Nova"}  # pylint: disable=protected-access
        entries = [
            _tool_used("Lead", "filesystem.read_file", "a.txt", 4),
            _tool_used("Lead", "filesystem.read_file", "a.txt", 3),
            _tool_used("Lead", "filesystem.read_file", "a.txt", 2),
            _tool_used("Lead", "filesystem.read_file", "b.txt", 1),
            _tool_used("Lead", "filesystem.read_file", "a.txt", 0),
        ]
        views = tab._activity_views(entries)  # pylint: disable=protected-access

        assert [view.text for view in views] == ["Nova read a.txt  ×3", "Nova read b.txt", "Nova read a.txt"]
        assert views[0].time_text == tab._activity_view(entries[0]).time_text  # pylint: disable=protected-access
        tab.deleteLater()


class TestAgentsAlwaysDrawn:
    """The agents are always drawn as robots, however small the team, with the list folded away until asked for."""

    @pytest.mark.parametrize("count", [1, 2, 3])
    def test_robots_are_drawn_for_any_team(self, qapp, count) -> None:  # pylint: disable=unused-argument
        """A lead alone, or with any number of helpers, is drawn, and the list stays folded until asked for."""
        widget = MissionWidget()
        agents = [_agent_view("lead", is_lead=True)] + [
            _agent_view(f"h{n}", parent_id="lead") for n in range(count - 1)
        ]
        widget._set_agents(agents, "")  # pylint: disable=protected-access

        assert not widget._agent_network.isHidden()  # pylint: disable=protected-access
        assert widget._agents_list.isHidden()  # pylint: disable=protected-access

        widget._toggle_agents_list()  # pylint: disable=protected-access
        assert not widget._agents_list.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()


class TestQuietInbox:
    """An inbox with nothing in it is a single line."""

    def test_empty_inbox_says_all_clear(self, qapp) -> None:  # pylint: disable=unused-argument
        """With nothing waiting, the inbox's pill says so; with requests, it counts them."""
        widget = MissionWidget()
        widget.set_decisions([])
        assert widget._inbox_pill._text == "All clear"  # pylint: disable=protected-access

        widget.set_decisions([_decision()])
        assert widget._inbox_pill._text == "1"  # pylint: disable=protected-access
        widget.deleteLater()


class TestNewMissionScreen:
    """Starting a mission is a page of its own, with the inbox only when something waits for the user."""

    def test_inbox_is_left_out_while_nothing_waits(self, qapp) -> None:  # pylint: disable=unused-argument
        """With no request waiting, the side column is hidden and the welcome takes the whole width."""
        widget = MissionWidget()
        widget.set_mission(None)
        widget.set_decisions([])

        assert widget._side_column.isHidden()  # pylint: disable=protected-access
        assert widget._inbox_card.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_waiting_request_brings_the_inbox_back(self, qapp) -> None:  # pylint: disable=unused-argument
        """A request from a conversation outside any mission is still shown, so it is never missed."""
        widget = MissionWidget()
        widget.set_mission(None)
        widget.set_decisions([_decision()])

        assert not widget._side_column.isHidden()  # pylint: disable=protected-access
        assert not widget._inbox_card.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_mission_always_has_its_inbox(self, qapp) -> None:  # pylint: disable=unused-argument
        """A mission's page keeps its inbox, saying all is clear when nothing waits."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2))
        widget.set_decisions([])

        assert not widget._inbox_card.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()


@pytest.fixture
def moving():
    """Let things move for one test, whatever an earlier test left the shared choice at, and restore it afterwards."""
    was = MissionMotion().reduced()
    MissionMotion().set_reduced(False)
    yield
    MissionMotion().set_reduced(was)


class TestIntro:
    """Humbug's logo arrives on the new-mission screen once, then rests there."""

    def test_story_plays_only_the_first_time(self, qapp, moving) -> None:  # pylint: disable=unused-argument
        """The first play animates; showing the screen again rests on the final frame."""
        intro = MissionIntro()
        intro.play_once()
        assert intro.is_playing()

        intro._timer.stop()  # pylint: disable=protected-access
        intro._started = None  # pylint: disable=protected-access
        intro.play_once()
        assert not intro.is_playing()
        intro.deleteLater()

    def test_story_can_be_played_again(self, qapp, monkeypatch, moving) -> None:  # pylint: disable=unused-argument
        """Once the story has settled a button plays it again; the button is put away while it plays."""
        clock = [100.0]
        monkeypatch.setattr(mission_intro_module.time, "monotonic", lambda: clock[0])
        intro = MissionIntro()
        intro.play_once()
        replay = intro._replay  # pylint: disable=protected-access
        assert replay.isHidden()

        clock[0] += mission_intro_module._DURATION + 0.1  # pylint: disable=protected-access
        intro._tick()  # pylint: disable=protected-access
        assert not replay.isHidden() and not intro.is_playing()

        replay.click()
        assert intro.is_playing() and replay.isHidden()
        intro.deleteLater()

    def test_opening_the_new_mission_screen_plays_it_again(self, qapp, monkeypatch, moving) -> None:  # pylint: disable=unused-argument
        """Opening the new-mission screen on purpose plays the story from the start, even after it has played."""
        clock = [100.0]
        monkeypatch.setattr(mission_intro_module.time, "monotonic", lambda: clock[0])
        tab = MissionTab("mission-tab")
        intro = tab._widget._intro  # pylint: disable=protected-access
        intro.play_once()
        clock[0] += mission_intro_module._DURATION + 0.1  # pylint: disable=protected-access
        intro._tick()  # pylint: disable=protected-access
        assert not intro.is_playing()

        tab.show_new_mission()
        assert intro.is_playing()
        tab.deleteLater()

    def test_switching_back_to_the_tab_does_not_play_it(self, qapp, monkeypatch, moving) -> None:  # pylint: disable=unused-argument
        """Coming back to a tab that already shows the new-mission screen leaves the story at rest."""
        clock = [100.0]
        monkeypatch.setattr(mission_intro_module.time, "monotonic", lambda: clock[0])
        tab = MissionTab("mission-tab")
        intro = tab._widget._intro  # pylint: disable=protected-access
        intro.play_once()
        clock[0] += mission_intro_module._DURATION + 0.1  # pylint: disable=protected-access
        intro._tick()  # pylint: disable=protected-access

        tab.activate()
        assert not intro.is_playing()
        tab.deleteLater()

    def test_opening_the_screen_with_motion_reduced_keeps_it_still(self, qapp, still) -> None:  # pylint: disable=unused-argument
        """With motion reduced, opening the new-mission screen shows how the story ends rather than playing it."""
        intro = MissionIntro()
        intro.play()
        assert not intro.is_playing()
        intro.deleteLater()

    def test_replay_plays_even_with_motion_reduced(self, qapp, still) -> None:  # pylint: disable=unused-argument
        """Asking to see the story again plays it, though motion is otherwise reduced."""
        intro = MissionIntro()
        intro.play_once()
        assert not intro.is_playing()

        intro.replay()
        assert intro.is_playing()
        intro.deleteLater()

    def test_reduced_motion_shows_how_the_story_ends(self, qapp, still) -> None:  # pylint: disable=unused-argument
        """With motion reduced, nothing moves: the picture is drawn as it ends."""
        intro = MissionIntro()
        intro.play_once()
        assert not intro.is_playing()
        intro.deleteLater()

    def test_settles_once_its_time_is_up(self, qapp, monkeypatch, moving) -> None:  # pylint: disable=unused-argument
        """The animation stops by itself after it has played, so a settled picture costs nothing."""
        clock = [100.0]
        monkeypatch.setattr(mission_intro_module.time, "monotonic", lambda: clock[0])
        intro = MissionIntro()
        intro.play_once()
        clock[0] += mission_intro_module._DURATION + 0.1  # pylint: disable=protected-access
        intro._tick()  # pylint: disable=protected-access
        assert not intro.is_playing()
        intro.deleteLater()

    def test_story_moves_from_the_streams_to_the_logo(self, qapp, monkeypatch, moving) -> None:  # pylint: disable=unused-argument
        """Each part of the story draws a different picture: the streams of light, the logo turning in, and the logo at rest."""
        clock = [0.0]
        monkeypatch.setattr(mission_intro_module.time, "monotonic", lambda: clock[0])
        intro = MissionIntro()
        intro.resize(600, 260)
        intro.play_once()

        def painted(moment: float) -> QImage:
            clock[0] = moment
            image = QImage(intro.size(), QImage.Format.Format_ARGB32)
            image.fill(Qt.GlobalColor.transparent)
            intro.render(image, QPoint(), QRegion(), QWidget.RenderFlag.DrawChildren)
            return image

        streams = painted(mission_intro_module._STREAM_SECONDS * 0.5)  # pylint: disable=protected-access
        turning = painted(mission_intro_module._ARRIVE_AT + mission_intro_module._TURN_SECONDS * 0.3)  # pylint: disable=protected-access
        resting = painted(mission_intro_module._DURATION)  # pylint: disable=protected-access
        assert streams != turning and turning != resting and streams != resting

        # Once it has settled, the picture no longer changes with time.
        intro._tick()  # pylint: disable=protected-access
        assert not intro.is_playing()
        settled = painted(mission_intro_module._DURATION)  # pylint: disable=protected-access
        assert painted(mission_intro_module._DURATION + 5.0) == settled  # pylint: disable=protected-access
        intro.deleteLater()

    def test_logo_is_drawn_at_rest(self, qapp, still) -> None:  # pylint: disable=unused-argument
        """The resting picture shows the logo: its colours are there, in the middle of the stage."""
        intro = MissionIntro()
        intro.resize(600, 260)
        with_logo = QImage(intro.size(), QImage.Format.Format_ARGB32)
        intro.render(with_logo, QPoint(), QRegion(), QWidget.RenderFlag.DrawChildren)

        intro._source = QImage()  # pylint: disable=protected-access
        intro._logo = QImage()  # pylint: disable=protected-access
        without_logo = QImage(intro.size(), QImage.Format.Format_ARGB32)
        intro.render(without_logo, QPoint(), QRegion(), QWidget.RenderFlag.DrawChildren)
        assert with_logo != without_logo
        intro.deleteLater()

    def test_new_mission_screen_plays_the_story(self, qapp) -> None:  # pylint: disable=unused-argument
        """Opening the new-mission screen plays the picture."""
        widget = MissionWidget()
        widget.set_mission(None)
        assert widget._intro._played  # pylint: disable=protected-access
        widget.deleteLater()


class TestFinalReport:
    """The final report reads as a document: the mission's name, what was done, and what to do next."""

    def test_report_is_headed_by_the_mission(self, qapp) -> None:  # pylint: disable=unused-argument
        """The headline is the mission's own name, under a caption saying it is accomplished."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=True, stage=3))

        assert widget._report_title.text() == widget._view.header.title  # pylint: disable=protected-access
        assert widget._report_caption.text() == "MISSION ACCOMPLISHED"  # pylint: disable=protected-access
        widget.deleteLater()

    @pytest.mark.parametrize("before, after", [
        ("Upcoming:\n| Date | Holiday |\n|---|---|\n| 2 Dec | National Day |",
         "Upcoming:\n\n| Date | Holiday |\n|---|---|\n| 2 Dec | National Day |"),
        ("Upcoming:\n\n| Date | Holiday |\n|:---|---:|\n| 2 Dec | National Day |",
         "Upcoming:\n\n| Date | Holiday |\n|:---|---:|\n| 2 Dec | National Day |"),
        ("| A | B |\n|---|---|\n| 1 | 2 |", "| A | B |\n|---|---|\n| 1 | 2 |"),
        ("A line with a | bar\nand another line", "A line with a | bar\nand another line"),
    ])
    def test_table_written_under_its_sentence_is_recognised(self, before, after) -> None:
        """A table straight under the line introducing it is set apart, and nothing else is changed."""
        assert mission_report_module.with_tables_set_apart(before) == after

    def test_table_under_its_sentence_is_shown_and_copied_as_a_table(self, qapp) -> None:  # pylint: disable=unused-argument
        """Such a table is drawn as a table in the report, and copied as one."""
        widget = MissionWidget()
        report = "**Upcoming:**\n| Date | Holiday |\n|---|---|\n| 2 Dec | National Day |"
        widget.set_mission(dataclasses.replace(_view(completed=True, stage=3), report_message=report))

        assert "\n\n| Date | Holiday |" in widget._report_body.text()  # pylint: disable=protected-access
        widget._report_copy_button.click()  # pylint: disable=protected-access
        copied = QApplication.clipboard().mimeData()
        assert "<table" in copied.html() and "|---|" not in copied.html()
        assert copied.text() == report
        widget._report_copied_timer.stop()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_report_headings_are_no_larger_than_bold_text(self) -> None:
        """Headings of every level become the smallest heading, and other lines are left as they are."""
        report = "# Done\n## What I did\n### Detail\n#### Kept\nA #hashtag stays.\n#NoSpace stays"
        assert mission_widget_module._report_markdown(report) == (  # pylint: disable=protected-access
            "#### Done\n#### What I did\n#### Detail\n#### Kept\nA #hashtag stays.\n#NoSpace stays"
        )


class TestFinishedMissionPage:
    """A finished mission is its report and its conversation: what showed it working is put away, and its detail is a click off."""

    @staticmethod
    def _finished(conversation: list[MissionChatView] | None = None) -> MissionWidget:
        widget = MissionWidget()
        view = dataclasses.replace(
            _view(completed=True, stage=3),
            agents=[_agent_view("lead", is_lead=True)],
            steps=[_step("1", MissionStepState.DONE), _step("2", MissionStepState.DONE)],
            conversation=conversation or [MissionChatView("lead", "Theo", "All done.", "10:05")],
        )
        widget.set_mission(view)
        widget.set_decisions([])
        return widget

    def test_working_cards_are_put_away(self, qapp) -> None:  # pylint: disable=unused-argument
        """The mission card, the agents, the plan, the activity and the empty inbox are hidden; the report and the conversation stay."""
        widget = self._finished()

        assert not widget._report_card.isHidden()  # pylint: disable=protected-access
        assert not widget._chat_card.isHidden()  # pylint: disable=protected-access
        for card in ("_header_card", "_agents_card", "_lower_container", "_activity_card", "_inbox_card"):
            assert getattr(widget, card).isHidden(), card

        widget.deleteLater()

    def test_report_actions_sit_under_the_mission_details(self, qapp) -> None:  # pylint: disable=unused-argument
        """Copy, New mission, Ask a follow-up and the menu are in one row below the mission's name and figures."""
        widget = self._finished()
        widget.resize(1400, 900)
        widget.show()
        QApplication.processEvents()
        stats = widget._report_stats  # pylint: disable=protected-access
        header = widget._report_header  # pylint: disable=protected-access
        buttons = [
            widget._report_copy_button, widget._report_new_button,  # pylint: disable=protected-access
            widget._follow_up_button, widget._report_more_button,  # pylint: disable=protected-access
        ]
        tops = {button.mapTo(header, QPoint(0, 0)).y() for button in buttons}
        assert len(tops) == 1
        assert tops.pop() >= stats.mapTo(header, QPoint(0, stats.height())).y()
        assert buttons[0].mapTo(header, QPoint(0, 0)).x() == stats.mapTo(header, QPoint(0, 0)).x()
        widget.deleteLater()

    def test_steps_and_activity_open_from_the_report(self, qapp) -> None:  # pylint: disable=unused-argument
        """Each link under the report shows what it names, and folds it away again."""
        widget = self._finished()

        widget._report_steps_button.click()  # pylint: disable=protected-access
        assert not widget._lower_container.isHidden()  # pylint: disable=protected-access
        assert widget._report_steps_button.text().endswith("Hide the steps")  # pylint: disable=protected-access
        widget._report_steps_button.click()  # pylint: disable=protected-access
        assert widget._lower_container.isHidden()  # pylint: disable=protected-access

        widget._report_activity_button.click()  # pylint: disable=protected-access
        assert not widget._activity_card.isHidden()  # pylint: disable=protected-access
        widget._report_activity_button.click()  # pylint: disable=protected-access
        assert widget._activity_card.isHidden()  # pylint: disable=protected-access
        assert not widget._chat_card.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_report_is_copied_formatted_and_as_markdown(self, qapp) -> None:  # pylint: disable=unused-argument
        """Copy report offers the report formatted, for where formatting is kept, and as its Markdown, for where it is not."""
        widget = MissionWidget()
        report = "## Weather\n\n| Metric | Value |\n|---|---|\n| Temperature | **25 °C** |\n\n- Wrote **docs/guide.md**"
        widget.set_mission(dataclasses.replace(_view(completed=True, stage=3), report_message=report))
        QApplication.clipboard().setText("")

        widget._report_copy_button.click()  # pylint: disable=protected-access

        copied = QApplication.clipboard().mimeData()
        assert copied.text() == report
        html = copied.html()
        assert "<h2" in html and "<table" in html and "<li" in html
        assert "font-weight:700" in html
        # The formatted copy is the rendered report, not its Markdown marks.
        assert "##" not in html and "|---|" not in html and "**" not in html
        assert widget._report_copy_button.text().endswith("Copied")  # pylint: disable=protected-access
        widget._report_copied_timer.stop()  # pylint: disable=protected-access
        widget._update_report_copy_button()  # pylint: disable=protected-access
        assert widget._report_copy_button.text() == "Copy report"  # pylint: disable=protected-access
        widget.deleteLater()

    def test_waiting_request_still_shows_the_inbox(self, qapp) -> None:  # pylint: disable=unused-argument
        """A request that needs the user is never hidden, finished mission or not."""
        widget = self._finished()
        widget.set_decisions([_decision()])

        assert not widget._inbox_card.isHidden()  # pylint: disable=protected-access
        assert not widget._side_column.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_mission_at_work_keeps_its_cards(self, qapp) -> None:  # pylint: disable=unused-argument
        """A mission that is still going, as one sent a follow-up is again, shows everything as before."""
        widget = self._finished()
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), agents=[_agent_view("lead", is_lead=True)]))

        for card in ("_header_card", "_agents_card", "_lower_container", "_activity_card", "_inbox_card"):
            assert not getattr(widget, card).isHidden(), card

        widget.deleteLater()

    def test_rarer_actions_are_offered_on_the_report(self, qapp, monkeypatch) -> None:  # pylint: disable=unused-argument
        """With the mission card put away, the report's own menu offers keeping the report as Word or PDF, switching mode and deleting."""
        widget = self._finished()
        offered: list[str] = []
        menu = mock.MagicMock()
        menu.addAction.side_effect = lambda text: offered.append(text) or text
        menu.exec.side_effect = lambda _position: None
        monkeypatch.setattr(widget._style_manager, "create_menu", lambda _parent: menu)  # pylint: disable=protected-access
        strings = widget._language_manager.strings()  # pylint: disable=protected-access

        widget._report_more_button.click()  # pylint: disable=protected-access
        assert offered == [
            strings.mission_report_save_word, strings.mission_report_save_pdf, strings.mission_report_copy_image,
            strings.mission_run_again,
            strings.mission_switch_to_classic, strings.mission_delete,
        ]
        widget.deleteLater()


class TestNewMissionScreenKeepsToTheEssentials:
    """The new-mission screen shows what starting needs; options are a click away and shown while on."""

    def test_cog_opens_the_options_on_the_new_mission_screen(self, qapp) -> None:  # pylint: disable=unused-argument
        """On the new-mission screen the cog opens the options, whose AI settings button asks for settings."""
        widget = MissionWidget()
        widget.set_mission(None)
        widget.show()
        asked: list[str] = []
        widget.settings_requested.connect(lambda: asked.append("settings"))

        widget._settings_button.click()  # pylint: disable=protected-access
        panel = widget._options_panel  # pylint: disable=protected-access
        assert panel.isVisible() and not asked
        assert panel.isAncestorOf(widget._review_plan_check)  # pylint: disable=protected-access

        widget._ai_settings_button.click()  # pylint: disable=protected-access
        assert asked == ["settings"] and not panel.isVisible()
        widget.deleteLater()

    def test_an_option_that_is_on_shows_a_chip_that_turns_it_off(self, qapp) -> None:  # pylint: disable=unused-argument
        """Reviewing the plan, once chosen, shows as a chip on the screen; clicking the chip turns it off."""
        widget = MissionWidget()
        widget.set_mission(None)
        chip = widget._review_chip  # pylint: disable=protected-access
        assert chip.isHidden()

        widget._review_plan_check.setChecked(True)  # pylint: disable=protected-access
        assert not chip.isHidden()

        chip.click()
        assert not widget._review_plan_check.isChecked() and chip.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_remembered_level_chip_forgets_the_level(self, qapp) -> None:  # pylint: disable=unused-argument
        """The chip for starting every mission at a level, when clicked, reports that the level is no longer remembered."""
        widget = MissionWidget()
        widget.set_mission(None)
        widget.set_new_mission_auto_approve("safe", remembered=True)
        reported: list[bool] = []
        widget.new_mission_level_remembered.connect(reported.append)
        assert not widget._level_chip.isHidden()  # pylint: disable=protected-access

        widget._level_chip.click()  # pylint: disable=protected-access
        assert reported == [False] and widget._level_chip.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_examples_are_offered_only_before_the_first_mission(self, qapp) -> None:  # pylint: disable=unused-argument
        """Examples help with a first mission and are put away once there are missions."""
        widget = MissionWidget()
        widget.set_mission(None)
        widget.set_has_missions(False)
        assert not widget._examples.isHidden()  # pylint: disable=protected-access

        widget.set_has_missions(True)
        assert widget._examples.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    @pytest.mark.parametrize("level, shown", [("off", False), ("safe", True), ("all", True)])
    def test_level_is_explained_in_view_only_when_it_approves_for_the_user(self, qapp, level: str, shown: bool) -> None:  # pylint: disable=unused-argument
        """Off needs no explaining; a level that approves on the user's behalf says what it does in plain view."""
        widget = MissionWidget()
        widget.set_mission(None)
        widget.set_new_mission_auto_approve(level)
        assert widget._hero_auto_approve_note.isHidden() != shown  # pylint: disable=protected-access
        assert widget._hero_auto_approve_buttons[level].toolTip()  # pylint: disable=protected-access
        widget.deleteLater()


class TestTokenLimitScreen:
    """A token limit is chosen for a new mission, and a mission that used it offers two ways to carry on."""

    @pytest.mark.parametrize("text, tokens", [
        ("50000", 50000), ("50,000", 50000), ("50k", 50000), ("1.5m", 1_500_000), (" 200K ", 200000),
        ("", 0), ("lots", 0), ("0", 0), ("-5k", 0), ("nan", 0), ("inf", 0),
    ])
    def test_typed_token_counts_are_read(self, text: str, tokens: int) -> None:
        """Plain numbers, thousands separators and k or m are understood; anything else is no number of tokens."""
        assert parse_token_count(text) == tokens

    def test_new_mission_has_no_limit_unless_one_is_chosen(self, qapp) -> None:  # pylint: disable=unused-argument
        """The limit is optional: without the option, typed or not, the next mission has none."""
        widget = MissionWidget()
        widget.set_mission(None)
        widget._token_limit_input.setText("100k")  # pylint: disable=protected-access
        assert widget.token_budget() == 0

        widget._token_limit_option.setChecked(True)  # pylint: disable=protected-access
        assert widget.token_budget() == 100000
        widget.deleteLater()

    def test_chosen_limit_shows_as_a_chip_that_removes_it(self, qapp) -> None:  # pylint: disable=unused-argument
        """A limit chosen in the options shows on the screen; its chip takes the limit off."""
        widget = MissionWidget()
        widget.set_mission(None)
        widget._token_limit_option.setChecked(True)  # pylint: disable=protected-access
        widget._token_limit_input.setText("200k")  # pylint: disable=protected-access
        chip = widget._tokens_chip  # pylint: disable=protected-access
        assert not chip.isHidden() and "200k" in chip.text()

        chip.click()
        assert widget.token_budget() == 0 and chip.isHidden()
        widget.deleteLater()

    def test_mission_out_of_tokens_offers_to_add_tokens_or_remove_the_limit(self, qapp) -> None:  # pylint: disable=unused-argument
        """The notice offers both ways on; adding needs a number of tokens, and each reports the user's choice."""
        widget = MissionWidget()
        view = _view(completed=False, stage=2)
        widget.set_mission(dataclasses.replace(
            view, header=dataclasses.replace(view.header, token_limit_text="Used 205k of 200k tokens")
        ))
        added: list[int] = []
        removed: list[bool] = []
        widget.token_limit_extended.connect(added.append)
        widget.token_limit_removed.connect(lambda: removed.append(True))
        assert not widget._token_limit_box.isHidden()  # pylint: disable=protected-access

        add = widget._token_add_button  # pylint: disable=protected-access
        assert not add.isEnabled()
        widget._token_amount.setText("50k")  # pylint: disable=protected-access
        add.click()
        assert added == [50000]

        widget._token_remove_button.click()  # pylint: disable=protected-access
        assert removed == [True]
        widget.deleteLater()

    def test_mission_within_its_limit_shows_no_notice(self, qapp) -> None:  # pylint: disable=unused-argument
        """Without the limit reached there is nothing to choose, so the notice is not shown."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2))
        assert widget._token_limit_box.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()


class TestTemplatesOnTheNewMissionScreen:
    """Saved requests are offered on the new-mission screen, to start from again."""

    def test_templates_are_offered_and_fill_the_box(self, qapp) -> None:  # pylint: disable=unused-argument
        """Each template is a chip; choosing one puts its request in the box, and its cross asks to delete it."""
        widget = MissionWidget()
        widget.set_mission(None)
        widget.set_templates([("Review a PR", "Review the open pull request")])
        deleted: list[str] = []
        widget.template_delete_requested.connect(deleted.append)

        assert not widget._templates_label.isHidden()  # pylint: disable=protected-access
        chips = [b for b in widget._templates_bar.findChildren(QPushButton) if b.text().endswith("Review a PR")]  # pylint: disable=protected-access
        chips[0].click()
        assert widget._input.toPlainText() == "Review the open pull request"  # pylint: disable=protected-access

        widget._templates_bar.findChildren(QToolButton, "MissionTemplateRemove")[0].click()  # pylint: disable=protected-access
        assert deleted == ["Review a PR"]
        widget.deleteLater()

    def test_templates_sit_by_the_box_only_on_the_new_mission_screen(self, qapp) -> None:  # pylint: disable=unused-argument
        """Templates start a new mission, so they are offered beside the box only while one is being started."""
        widget = MissionWidget()
        widget.set_templates([("Review a PR", "Review the open pull request")])
        widget.set_mission(None)
        assert not widget._templates_bar.isHidden()  # pylint: disable=protected-access

        widget.set_mission(_view(completed=False, stage=2))
        assert widget._templates_bar.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_no_templates_no_heading(self, qapp) -> None:  # pylint: disable=unused-argument
        """Without templates, there is no heading for them."""
        widget = MissionWidget()
        widget.set_templates([])
        assert widget._templates_label.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_saving_needs_something_typed(self, qapp) -> None:  # pylint: disable=unused-argument
        """Save as a template is offered once there is a request in the box, and passes it on."""
        widget = MissionWidget()
        saved: list[str] = []
        widget.template_save_requested.connect(saved.append)
        assert not widget._save_template_button.isEnabled()  # pylint: disable=protected-access

        widget._input.setPlainText("  Write the release notes  ")  # pylint: disable=protected-access
        assert widget._save_template_button.isEnabled()  # pylint: disable=protected-access
        widget._save_template_button.click()  # pylint: disable=protected-access
        assert saved == ["Write the release notes"]
        widget.deleteLater()

    def test_tab_names_and_saves_the_template(self, mindspace_sandbox, qapp, monkeypatch) -> None:  # pylint: disable=unused-argument
        """The tab asks for a name, offering the request's first line, and saves the template under it."""
        tab = MissionTab("mission")
        saved: list[tuple[str, str]] = []
        tab._service = types.SimpleNamespace(save_template=lambda n, r: saved.append((n, r)))  # pylint: disable=protected-access
        offered: list[str] = []

        def ask(_parent, _title, _label, text=""):
            offered.append(text)
            return "Release notes", True

        monkeypatch.setattr(mission_tab_module.QInputDialog, "getText", ask)
        tab._save_template("Write the release notes\nfor version 2")  # pylint: disable=protected-access

        assert offered == ["Write the release notes"]
        assert saved == [("Release notes", "Write the release notes\nfor version 2")]
        tab._service = None  # pylint: disable=protected-access
        tab.deleteLater()


class TestPlanReady:
    """A plan waiting for the user is shown with a way to start it."""

    def test_plan_ready_offers_start_work(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """The header says the plan is ready, and Start work asks for it to be approved."""
        tab = MissionTab("mission")
        view = tab._mission_view(_snapshot(MissionStatus.PLAN_READY))  # pylint: disable=protected-access
        assert view.header.plan_ready and view.header.status_text == "Plan ready" and view.header.can_stop

        widget = tab._widget  # pylint: disable=protected-access
        widget.set_mission(view)
        assert not widget._plan_ready_notice.isHidden()  # pylint: disable=protected-access
        started: list[bool] = []
        widget.start_work_requested.connect(lambda: started.append(True))
        widget._start_work_button.click()  # pylint: disable=protected-access
        assert started == [True]
        tab.deleteLater()

    def test_lead_asks_whether_to_start_and_answers_from_its_bubble(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """The lead's bubble asks whether to start, with Yes to start the work and No to ask for changes."""
        tab = MissionTab("mission")
        lead = MissionAgent("lead", "Mission-1", True, MissionAgentState.IDLE, "")
        view = tab._mission_view(_snapshot(MissionStatus.PLAN_READY, agents=[lead]))  # pylint: disable=protected-access
        agent = view.agents[0]
        assert agent.asks_to_start and agent.speech == "Here's my plan. Shall I start?"

        widget = tab._widget  # pylint: disable=protected-access
        widget.show()
        widget.set_mission(view)
        started: list[bool] = []
        widget.start_work_requested.connect(lambda: started.append(True))
        buttons = {b.text(): b for b in widget._agent_network.findChildren(QPushButton) if b.text()}  # pylint: disable=protected-access
        assert {"Yes, start", "No"} <= set(buttons)

        buttons["No"].click()
        assert not started and widget.focusWidget() is widget._input  # pylint: disable=protected-access
        assert widget._input.placeholderText().startswith("Tell the lead what to change in the plan")  # pylint: disable=protected-access
        buttons["Yes, start"].click()
        assert started == [True] and not buttons["Yes, start"].isEnabled()
        tab.deleteLater()

    def test_changed_plan_is_asked_about_afresh(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """Once the user has changed the plan, the lead asks whether to go ahead with the changed plan."""
        tab = MissionTab("mission")
        lead = MissionAgent("lead", "Mission-1", True, MissionAgentState.IDLE, "")
        snapshot = _snapshot(MissionStatus.PLAN_READY, agents=[lead])
        snapshot.mission.tasks.append(MissionTask(task_id="2", title="Write", status=MissionTaskStatus.STOPPED))
        snapshot.mission.skipped_tasks = ["2"]
        snapshot.mission.reviewed_order = ["1", "2"]
        view = tab._mission_view(snapshot)  # pylint: disable=protected-access

        assert view.agents[0].speech == "You changed the plan. Shall I go ahead with the changed plan?"
        assert [(s.arrangeable, s.skipped, s.status_text, s.can_stop) for s in view.steps] == [
            (True, False, "Pending", False), (True, True, "Skipped", False)
        ]
        assert view.header.steps_text.startswith("0 of 1")
        tab.deleteLater()

    def test_steps_can_be_moved_and_skipped_only_while_the_plan_waits(self, qapp) -> None:  # pylint: disable=unused-argument
        """Arrangeable steps have a handle and Skip; moving and skipping ask for the new plan."""
        widget = MissionWidget()
        steps = [
            dataclasses.replace(_step(n, MissionStepState.PENDING), arrangeable=True) for n in ("1", "2", "3")
        ]
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), steps=steps))
        asked: list[tuple[list[str], list[str]]] = []
        widget.plan_rearranged.connect(lambda order, skipped: asked.append((order, skipped)))
        handles = widget.findChildren(QLabel, "MissionStepHandle")
        assert len(handles) == 3

        widget._move_step("3", "1", False)  # pylint: disable=protected-access
        widget._move_step("1", "3", True)  # pylint: disable=protected-access
        next(b for b in widget.findChildren(QPushButton) if b.text() == "Skip").click()
        assert asked == [(["3", "1", "2"], []), (["2", "3", "1"], []), (["1", "2", "3"], ["1"])]

        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), steps=[_step("1", MissionStepState.PENDING)]))
        rows = [r for r in widget.findChildren(mission_widget_module._StepRow) if not r.isHidden()]  # pylint: disable=protected-access
        assert len(rows) == 1
        assert not rows[0].findChildren(QLabel, "MissionStepHandle")
        assert not [b for b in rows[0].findChildren(QPushButton) if b.text() == "Skip"]
        widget.deleteLater()

    def test_paused_mission_lets_only_steps_not_started_move(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """While paused, steps not started can be rearranged; done and running steps cannot."""
        tab = MissionTab("mission")
        lead = MissionAgent("lead", "Mission-1", True, MissionAgentState.IDLE, "")
        snapshot = _snapshot(MissionStatus.PAUSED, agents=[lead])
        snapshot.mission.tasks = [
            MissionTask(task_id="1", title="Read", status=MissionTaskStatus.COMPLETED),
            MissionTask(task_id="2", title="Write", status=MissionTaskStatus.IN_PROGRESS),
            MissionTask(task_id="3", title="Link", status=MissionTaskStatus.PENDING),
            MissionTask(task_id="4", title="Check", status=MissionTaskStatus.STOPPED),
        ]
        snapshot.mission.skipped_tasks = ["4"]
        snapshot.mission.reviewed_order = ["1", "2", "4", "3"]
        view = tab._mission_view(snapshot)  # pylint: disable=protected-access

        assert [step.arrangeable for step in view.steps] == [False, False, True, True]
        assert view.agents[0].speech == "You changed the plan. I'll follow the changed plan when you resume."
        assert not view.agents[0].asks_to_start
        tab.deleteLater()

    def test_moves_never_shift_a_step_that_has_started(self, qapp) -> None:  # pylint: disable=unused-argument
        """Dragging or nudging a step past one under way or done is not done."""
        widget = MissionWidget()
        steps = [
            _step("1", MissionStepState.DONE),
            dataclasses.replace(_step("2", MissionStepState.PENDING), arrangeable=True),
            dataclasses.replace(_step("3", MissionStepState.PENDING), arrangeable=True),
        ]
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), steps=steps))
        asked: list[list[str]] = []
        widget.plan_rearranged.connect(lambda order, _skipped: asked.append(order))

        widget._move_step("3", "1", False)  # pylint: disable=protected-access
        widget._nudge_step("2", -1)  # pylint: disable=protected-access
        assert not asked

        widget._move_step("3", "2", False)  # pylint: disable=protected-access
        assert asked == [["1", "3", "2"]]
        widget.deleteLater()

    def test_alt_arrows_move_a_step(self, qapp) -> None:  # pylint: disable=unused-argument
        """Alt+Up and Alt+Down move the focused step one place, without a mouse."""
        widget = MissionWidget()
        steps = [
            dataclasses.replace(_step(n, MissionStepState.PENDING), arrangeable=True) for n in ("1", "2", "3")
        ]
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), steps=steps))
        asked: list[list[str]] = []
        widget.plan_rearranged.connect(lambda order, _skipped: asked.append(order))
        rows = widget.findChildren(mission_widget_module._StepRow)  # pylint: disable=protected-access
        second = next(row for row in rows if "Step 2" in row.accessibleName())

        QTest.keyClick(second, Qt.Key.Key_Up, Qt.KeyboardModifier.AltModifier)
        QTest.keyClick(second, Qt.Key.Key_Down, Qt.KeyboardModifier.AltModifier)
        assert asked == [["2", "1", "3"], ["1", "3", "2"]]
        widget.deleteLater()

    def test_running_mission_has_no_start_button(self, qapp) -> None:  # pylint: disable=unused-argument
        """A mission at work shows neither the notice nor the button."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2))
        assert widget._plan_ready_notice.isHidden() and widget._start_work_button.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_review_choice_reaches_the_new_mission(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """Ticking the option on the new-mission screen is what the next mission is started with."""
        tab = MissionTab("mission")
        created: list[bool] = []

        async def create(_objective, _level, _attachments, _settings, review_plan=False, done_checks=None, token_budget=0):  # pylint: disable=unused-argument
            created.append(review_plan)
            raise mission_tab_module.MissionError("stop here")

        tab._widget._review_plan_check.setChecked(True)  # pylint: disable=protected-access
        tab._show_error = lambda _message: None  # type: ignore[method-assign]  # pylint: disable=protected-access
        asyncio.run(tab._create_mission(types.SimpleNamespace(create_mission=create), "Do it", []))  # type: ignore[arg-type]  # pylint: disable=protected-access
        assert created == [True]
        tab.deleteLater()


class TestDoneChecksScreen:
    """Done checks are optional on the new-mission screen, and shown with their results on the mission."""

    def test_checks_box_appears_only_when_asked_for(self, qapp) -> None:  # pylint: disable=unused-argument
        """The box is hidden until ticked; its lines are the checks, and unticking means there are none."""
        widget = MissionWidget()
        assert widget._checks_editor.isHidden()  # pylint: disable=protected-access
        widget._checks_option.setChecked(True)  # pylint: disable=protected-access
        assert not widget._checks_editor.isHidden()  # pylint: disable=protected-access
        widget._checks_input.setPlainText("npm test passes\n\n  Docs updated  ")  # pylint: disable=protected-access
        assert widget.done_checks() == ["npm test passes", "Docs updated"]

        widget._checks_option.setChecked(False)  # pylint: disable=protected-access
        assert widget.done_checks() == []
        widget.deleteLater()

    def test_checks_reach_the_new_mission_and_are_then_cleared(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """The checks written are what the mission starts with, and the next mission starts without them."""
        tab = MissionTab("mission")
        created: list[list[str] | None] = []

        async def create(_objective, _level, _attachments, _settings, review_plan=False, done_checks=None, token_budget=0):  # pylint: disable=unused-argument
            created.append(done_checks)
            return types.SimpleNamespace(mission_id="m")

        tab._widget._checks_option.setChecked(True)  # pylint: disable=protected-access
        tab._widget._checks_input.setPlainText("npm test passes")  # pylint: disable=protected-access
        tab._on_service_changed = lambda: None  # type: ignore[method-assign]  # pylint: disable=protected-access
        asyncio.run(tab._create_mission(types.SimpleNamespace(create_mission=create), "Do it", []))  # type: ignore[arg-type]  # pylint: disable=protected-access

        assert created == [["npm test passes"]]
        assert tab._widget.done_checks() == []  # pylint: disable=protected-access
        tab.deleteLater()

    def test_checks_show_their_results(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """Each check shows passed, failed or not run yet, with what the lead saw, and the count passed."""
        tab = MissionTab("mission")
        mission = Mission(mission_id="m", objective="o", title="t", lead_path="l.conv", created_at="")
        mission.done_checks = ["npm test", "Linked", "Docs"]
        mission.check_results = [MissionCheckResult("npm test", True, "42 passed"), MissionCheckResult("Linked", False, "no link")]

        views = tab._check_views(mission)  # pylint: disable=protected-access
        assert [(v.glyph, v.state_text, v.evidence) for v in views] == [
            ("✓", "Passed", "42 passed"), ("✗", "Failed", "no link"), ("○", "Not run yet", "")
        ]
        assert tab._checks_summary(mission) == "1/3 passed"  # pylint: disable=protected-access
        mission.done_checks = []
        assert tab._checks_summary(mission) == ""  # pylint: disable=protected-access
        tab.deleteLater()

    def test_card_lists_the_checks(self, qapp) -> None:  # pylint: disable=unused-argument
        """The Done Checks card shows each check and its result, and is hidden for a mission without checks."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2))
        assert widget._checks_card.isHidden()  # pylint: disable=protected-access

        view = dataclasses.replace(
            _view(completed=False, stage=2), checks_summary="1/1 passed",
            checks=[MissionCheckView("npm test", "✓", MissionTone.SUCCESS, "Passed", "42 passed")],
        )
        widget.set_mission(view)
        labels = [label.text() for label in widget._checks_card.findChildren(QLabel)]  # pylint: disable=protected-access
        assert not widget._checks_card.isHidden()  # pylint: disable=protected-access
        assert "npm test" in labels and "Passed  ·  42 passed" in labels
        widget.deleteLater()

    def test_every_activity_kind_can_be_shown(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """Whatever happened in a mission, the feed has words for it."""
        tab = MissionTab("mission")
        for kind in MissionActivityKind:
            entry = MissionActivity(kind, "Lead", "2", "m", datetime(2026, 11, 25, tzinfo=timezone.utc))
            assert tab._activity_view(entry).text  # pylint: disable=protected-access

        tab.deleteLater()

    def test_failing_checks_explain_why_the_mission_waits(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """A mission waiting because its checks kept failing says so, and how to carry on."""
        tab = MissionTab("mission")
        snapshot = types.SimpleNamespace(
            status=MissionStatus.STUCK, stuck=MissionStuck(reason=MissionStuckReason.CHECKS_FAILING, count=3)
        )
        text = tab._stuck_text(snapshot)  # type: ignore[arg-type]  # pylint: disable=protected-access
        assert "3 tries" in text and "Carry on" in text
        tab.deleteLater()


class TestRememberedLevel:
    """The level new missions start at can be kept for the project, except Everything."""

    def test_remembered_level_is_offered_and_kept(self, qapp) -> None:  # pylint: disable=unused-argument
        """The option is ticked for a remembered level, and cannot be ticked for Everything."""
        widget = MissionWidget()
        widget.set_new_mission_auto_approve("safe", remembered=True)
        check = widget._remember_level_check  # pylint: disable=protected-access
        assert check.isEnabled() and check.isChecked()

        widget.set_new_mission_auto_approve("all", remembered=True)
        assert not check.isEnabled() and not check.isChecked()
        widget.deleteLater()

    def test_tab_saves_the_level_for_every_mission(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """Ticking the option saves the chosen level; clearing it goes back to Off."""
        tab = MissionTab("mission")
        saved: list[AutoApproveLevel] = []
        tab._service = types.SimpleNamespace(  # pylint: disable=protected-access
            set_default_auto_approve=saved.append,
            default_auto_approve=lambda: saved[-1] if saved else AutoApproveLevel.OFF,
        )
        tab._new_mission_auto_approve = AutoApproveLevel.SAFE  # pylint: disable=protected-access

        tab._on_new_mission_level_remembered(True)  # pylint: disable=protected-access
        tab._on_new_mission_level_remembered(False)  # pylint: disable=protected-access

        assert saved == [AutoApproveLevel.SAFE, AutoApproveLevel.OFF]
        tab._service = None  # pylint: disable=protected-access
        tab.deleteLater()


class TestDecisionShortcuts:
    """Requests in the Decision Inbox can be answered from the keyboard."""

    @staticmethod
    def _inbox(*decisions: MissionDecisionView) -> MissionWidget:
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2))
        widget.set_decisions(list(decisions))
        return widget

    @staticmethod
    def _answers(widget: MissionWidget) -> list[tuple[str, str]]:
        answers: list[tuple[str, str]] = []
        widget.decision_approved.connect(lambda d: answers.append(("approve", d)))
        widget.decision_rejected.connect(lambda d: answers.append(("reject", d)))
        widget.decision_unsure.connect(lambda d: answers.append(("unsure", d)))
        return answers

    def test_keys_answer_the_selected_request(self, qapp) -> None:  # pylint: disable=unused-argument
        """A approves, R rejects and U is unsure, each for the request selected; N and P move the selection."""
        first = dataclasses.replace(_decision(), decision_id="d1")
        second = dataclasses.replace(_decision(), decision_id="d2")
        widget = self._inbox(first, second)
        answers = self._answers(widget)

        QTest.keyClick(widget, Qt.Key.Key_A)
        QTest.keyClick(widget, Qt.Key.Key_N)
        QTest.keyClick(widget, Qt.Key.Key_R)
        QTest.keyClick(widget, Qt.Key.Key_P)
        QTest.keyClick(widget, Qt.Key.Key_U)

        assert answers == [("approve", "d1"), ("reject", "d2"), ("unsure", "d1")]
        widget.deleteLater()

    def test_destructive_request_needs_shift(self, qapp) -> None:  # pylint: disable=unused-argument
        """A on a destructive request only takes the user to it; Shift+A approves it."""
        widget = self._inbox(dataclasses.replace(_decision(destructive=True), decision_id="d1"))
        answers = self._answers(widget)

        QTest.keyClick(widget, Qt.Key.Key_A)
        assert not answers
        assert widget._highlighted_card is widget._decision_cards["d1"]  # pylint: disable=protected-access

        QTest.keyClick(widget, Qt.Key.Key_A, Qt.KeyboardModifier.ShiftModifier)
        assert answers == [("approve", "d1")]
        widget.deleteLater()

    def test_selection_is_marked_once_the_keyboard_is_used(self, qapp) -> None:  # pylint: disable=unused-argument
        """The selected request is ringed only after the user starts answering by keyboard."""
        first = dataclasses.replace(_decision(), decision_id="d1")
        second = dataclasses.replace(_decision(), decision_id="d2")
        widget = self._inbox(first, second)
        cards = widget._decision_cards  # pylint: disable=protected-access
        assert not cards["d1"].property("selected")

        QTest.keyClick(widget, Qt.Key.Key_N)
        assert cards["d2"].property("selected") and not cards["d1"].property("selected")
        widget.deleteLater()

    def test_typing_and_shortcuts_with_modifiers_are_left_alone(self, qapp) -> None:  # pylint: disable=unused-argument
        """Letters typed in the message box are text, and Ctrl+A is not an approval."""
        widget = self._inbox(dataclasses.replace(_decision(), decision_id="d1"))
        answers = self._answers(widget)

        QTest.keyClick(widget._input, Qt.Key.Key_A)  # pylint: disable=protected-access
        QTest.keyClick(widget, Qt.Key.Key_A, Qt.KeyboardModifier.ControlModifier)

        assert not answers
        assert widget._input.toPlainText() == "a"  # pylint: disable=protected-access
        widget.deleteLater()

    def test_shortcuts_are_listed_while_something_can_be_answered(self, qapp) -> None:  # pylint: disable=unused-argument
        """The inbox lists its keys while a request can be answered, and not when it is empty."""
        widget = self._inbox(dataclasses.replace(_decision(), decision_id="d1"))
        assert not widget._inbox_keys.isHidden()  # pylint: disable=protected-access
        widget.set_decisions([])
        assert widget._inbox_keys.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()


class TestMissionTiming:
    """The header says how long a working mission has been at it, or when a resting one was started."""

    def test_working_mission_says_how_long(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """Under a minute it has just started; after that it gives the minutes it has been working."""
        tab = MissionTab("mission")
        now = datetime.now(timezone.utc)
        fresh = tab._mission_view(_snapshot(MissionStatus.RUNNING, working_since=now))  # pylint: disable=protected-access
        assert fresh.header.timing_text == "Just started"

        later = tab._mission_view(  # pylint: disable=protected-access
            _snapshot(MissionStatus.RUNNING, working_since=now - timedelta(minutes=4, seconds=20))
        )
        assert later.header.timing_text == "Working for 4m"
        tab.deleteLater()

    def test_resting_mission_says_when_it_started(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """A mission not working gives the time it was started, with the day when that was not today."""
        tab = MissionTab("mission")
        today = _snapshot(MissionStatus.COMPLETED)
        started = datetime.now(timezone.utc) - timedelta(seconds=30)
        today.mission.created_at = started.isoformat()
        assert tab._mission_view(today).header.timing_text == f"Started {started.astimezone():%H:%M}"  # pylint: disable=protected-access

        earlier = _snapshot(MissionStatus.COMPLETED)
        earlier.mission.created_at = "2026-03-04T09:30:00+00:00"
        text = tab._mission_view(earlier).header.timing_text  # pylint: disable=protected-access
        assert text.startswith("Started ") and "Mar" in text
        tab.deleteLater()

    def test_timing_is_shown_beside_the_status(self, qapp) -> None:  # pylint: disable=unused-argument
        """The widget shows the timing text next to the status pill, and hides it when there is none."""
        widget = MissionWidget()
        view = _view(completed=False, stage=2)
        widget.set_mission(dataclasses.replace(view, header=dataclasses.replace(view.header, timing_text="Working for 4m")))
        assert widget._timing_label.text() == "Working for 4m" and not widget._timing_label.isHidden()  # pylint: disable=protected-access
        widget.set_mission(view)
        assert widget._timing_label.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()


class TestTokenUse:
    """How many tokens a mission has used is shown beside its status and in its report."""

    def test_tokens_are_shown_compactly_with_the_split_on_hover(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """The total is given compactly, with input and output in its tooltip; a mission with none says nothing."""
        tab = MissionTab("mission")
        snapshot = _snapshot(MissionStatus.RUNNING)
        assert tab._mission_view(snapshot).header.tokens_text == ""  # pylint: disable=protected-access

        snapshot.mission.input_tokens, snapshot.mission.output_tokens = 10_100, 2_300
        header = tab._mission_view(snapshot).header  # pylint: disable=protected-access
        assert header.tokens_text == "12.4k tokens"
        assert "10.1k" in header.tokens_detail and "2.3k" in header.tokens_detail
        tab.deleteLater()

    @pytest.mark.parametrize("count, text", [(950, "950"), (12_400, "12.4k"), (200_000, "200k"), (1_250_000, "1.2M"), (2_000_000, "2M")])
    def test_counts_are_compact(self, count, text) -> None:
        """Counts are written as they are read: thousands as k and millions as M."""
        assert token_count(count) == text


class TestFilesChanged:
    """The files a mission changed are listed, each a click from being opened or undone."""

    @staticmethod
    def _file(
        path: str, can_undo: bool = True, can_open: bool = True, state_text: str = "",
        lines: tuple[int, int] | None = None, review_sequence: int | None = None
    ) -> MissionFileView:
        return MissionFileView(
            path=path, glyph="✎", tone=MissionTone.ACCENT, kind_text="Changed", state_text=state_text,
            can_undo=can_undo, can_open=can_open,
            lines_added=lines[0] if lines else None, lines_removed=lines[1] if lines else None,
            lines_text=f"{lines[0]} lines added, {lines[1]} removed" if lines else "",
            review_sequence=review_sequence,
        )

    def test_file_shows_its_name_folder_and_line_counts(self, qapp) -> None:  # pylint: disable=unused-argument
        """A file is named first, with its folder beside what was done, and how many lines were added and removed."""
        widget = MissionWidget()
        view = dataclasses.replace(
            _view(completed=False, stage=2), files=[self._file("docs/guide.md", lines=(12, 3))],
            files_summary="1 changed  ·  +12 −3 lines",
        )
        widget.set_mission(view)

        labels = [label.text() for label in widget._files_card.findChildren(QLabel)]  # pylint: disable=protected-access
        assert "guide.md" in labels
        assert "docs/  ·  Changed" in labels
        assert any("+12" in text and "−3" in text for text in labels)
        assert widget._files_summary.text() == "1 changed  ·  +12 −3 lines"  # pylint: disable=protected-access
        assert not widget._files_summary.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_changes_can_be_seen_only_where_there_is_an_earlier_version(self, qapp) -> None:  # pylint: disable=unused-argument
        """See changes asks to compare a changed file with its earlier version; a new file has nothing to compare."""
        widget = MissionWidget()
        view = dataclasses.replace(
            _view(completed=False, stage=2),
            files=[self._file("new.md"), self._file("old.md", review_sequence=7)],
        )
        widget.set_mission(view)
        reviewed: list[tuple[str, int]] = []
        widget.file_review_requested.connect(lambda path, sequence: reviewed.append((path, sequence)))

        buttons = [
            b for b in widget._files_card.findChildren(QToolButton, "MissionFileAction")  # pylint: disable=protected-access
            if b.accessibleName() == "See changes"
        ]
        assert len(buttons) == 1
        buttons[0].click()
        assert reviewed == [("old.md", 7)]
        widget.deleteLater()

    def test_only_the_last_file_row_has_no_dividing_line(self, qapp) -> None:  # pylint: disable=unused-argument
        """The rows are divided by lines, but the last row ends the list without one beneath it."""
        widget = MissionWidget()
        files = [self._file("a.md", lines=(1, 1)), self._file("b.md", lines=(2, 0)), self._file("c.md", lines=(0, 3))]
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), files=files))
        rows = widget._files_card.findChildren(QFrame, "MissionFileRow")  # pylint: disable=protected-access
        assert [row.property("last") for row in rows] == [False, False, True]
        widget.deleteLater()

    def test_text_file_unfolds_into_its_diff(self, qapp) -> None:  # pylint: disable=unused-argument
        """Clicking a text file's row asks for its diff once, shows it under the row, and folds it away again."""
        widget = MissionWidget()
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), files=[self._file("a.md", lines=(1, 1))]))
        asked: list[str] = []
        widget.file_diff_requested.connect(asked.append)
        row = widget._files_card.findChildren(QFrame, "MissionFileRow")[0]  # pylint: disable=protected-access
        diff = widget._files_card.findChild(QFrame, "MissionFileDiff")  # pylint: disable=protected-access

        row.clicked.emit()
        assert asked == ["a.md"]
        widget.set_file_diff("a.md", MissionDiffView([
            MissionDiffLineView(MissionDiffLineKind.REMOVED, "old", "1", ""),
            MissionDiffLineView(MissionDiffLineKind.ADDED, "new", "", "1"),
        ]))
        assert not diff.isHidden()
        assert len(diff.findChildren(mission_diff_module.FileDiffPanel)) == 1

        row.clicked.emit()
        assert diff.isHidden()
        row.clicked.emit()
        assert not diff.isHidden() and asked == ["a.md"]
        widget.deleteLater()

    def test_unfolded_file_stays_unfolded_when_the_list_changes(self, qapp) -> None:  # pylint: disable=unused-argument
        """When the mission changes more files, a file already unfolded stays open and its diff is asked for again."""
        widget = MissionWidget()
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), files=[self._file("a.md", lines=(1, 0))]))
        asked: list[str] = []
        widget.file_diff_requested.connect(asked.append)
        widget._files_card.findChildren(QFrame, "MissionFileRow")[0].clicked.emit()  # pylint: disable=protected-access

        widget.set_mission(dataclasses.replace(
            _view(completed=False, stage=2), files=[self._file("b.md", lines=(2, 0)), self._file("a.md", lines=(3, 0))]
        ))
        assert asked == ["a.md", "a.md"]
        widget.deleteLater()

    def test_heading_reads_as_a_card_title(self, qapp) -> None:  # pylint: disable=unused-argument
        """The card's title is larger than the text under it, like every other card's title."""
        widget = MissionWidget()
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), files=[self._file("a.md")]))
        assert widget._files_title.text() == "Files Changed"  # pylint: disable=protected-access
        stylesheet = widget._build_stylesheet()  # pylint: disable=protected-access

        def size(name: str) -> float:
            match = re.search(rf"QLabel#{name}[^{{]*{{[^}}]*?font-size: ([0-9.]+)pt", stylesheet)
            assert match is not None
            return float(match.group(1))

        assert size("MissionCardTitle") > size("MissionHintText")
        assert size("MissionCardTitle") > size("MissionFilePath")
        widget.deleteLater()

    def test_file_that_is_not_text_does_not_unfold(self, qapp) -> None:  # pylint: disable=unused-argument
        """A file without line counts has nothing to show line by line, so clicking it asks for nothing."""
        widget = MissionWidget()
        widget.set_mission(dataclasses.replace(_view(completed=False, stage=2), files=[self._file("image.png")]))
        asked: list[str] = []
        widget.file_diff_requested.connect(asked.append)
        widget._files_card.findChildren(QFrame, "MissionFileRow")[0].clicked.emit()  # pylint: disable=protected-access
        assert not asked
        widget.deleteLater()

    def test_change_bar_shows_the_share_added_and_removed(self, qapp) -> None:  # pylint: disable=unused-argument
        """The bar fills in proportion to what was added and removed, and a small change leaves blocks empty."""
        assert sum(mission_diff_module.DiffStatBar(10, 10).blocks()) == 5
        assert mission_diff_module.DiffStatBar(30, 10).blocks() == (4, 1)
        assert mission_diff_module.DiffStatBar(1, 0).blocks() == (1, 0)
        assert mission_diff_module.DiffStatBar(100, 1).blocks() == (4, 1)
        assert mission_diff_module.DiffStatBar(0, 0).blocks() == (0, 0)

    def test_diff_is_described_for_the_widget(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """The service's diff becomes numbered lines with gaps in words, and a missing diff is explained."""
        tab = MissionTab("mission")
        tab._selected_mission_id = "m"  # pylint: disable=protected-access
        shown: list[tuple[str, MissionDiffView]] = []
        tab._widget.set_file_diff = lambda path, view: shown.append((path, view))  # type: ignore[method-assign]  # pylint: disable=protected-access
        diffs = {
            "a.md": MissionFileDiff([
                MissionFileDiffLine(MissionFileDiffLineKind.GAP, "", skipped=12),
                MissionFileDiffLine(MissionFileDiffLineKind.ADDED, "new", new_number=13),
            ], 5),
            "b.md": None,
        }
        tab._service = types.SimpleNamespace(file_diff=lambda _m, path: diffs[path])  # pylint: disable=protected-access

        tab._on_file_diff_requested("a.md")  # pylint: disable=protected-access
        tab._on_file_diff_requested("b.md")  # pylint: disable=protected-access

        a_view, b_view = shown[0][1], shown[1][1]
        assert a_view.lines[0] == MissionDiffLineView(MissionDiffLineKind.GAP, "12 unchanged lines")
        assert a_view.lines[1] == MissionDiffLineView(MissionDiffLineKind.ADDED, "new", "", "13")
        assert a_view.note.startswith("5 more lines")
        assert not b_view.lines and "no longer" in b_view.note
        tab._service = None  # pylint: disable=protected-access
        tab.deleteLater()

    def test_summary_counts_what_was_done_and_the_lines(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """The summary says how many files were created, changed and deleted, and the lines added and removed."""
        tab = MissionTab("mission")
        changes = [
            MissionFileChange("a.md", MissionFileChangeKind.CREATED, 1, MissionFileChangeState.CURRENT, "", 5, 0),
            MissionFileChange("b.md", MissionFileChangeKind.MODIFIED, 1, MissionFileChangeState.CURRENT, "", 2, 1, 4),
            MissionFileChange("c.png", MissionFileChangeKind.MODIFIED, 1, MissionFileChangeState.CURRENT, ""),
        ]
        assert tab._files_summary(changes) == "1 created  ·  2 changed  ·  +7 −1 lines"  # pylint: disable=protected-access
        view = tab._file_view(changes[1])  # pylint: disable=protected-access
        assert view.review_sequence == 4 and view.lines_text == "2 lines added, 1 removed"
        tab.deleteLater()

    def test_files_are_listed_with_their_actions(self, qapp) -> None:  # pylint: disable=unused-argument
        """Each file can be opened and undone; Undo all is offered when more than one file can be."""
        widget = MissionWidget()
        view = dataclasses.replace(_view(completed=False, stage=2), files=[self._file("a.md"), self._file("b.md")])
        widget.set_mission(view)
        opened: list[str] = []
        undone: list[str] = []
        widget.file_open_requested.connect(opened.append)
        widget.file_undo_requested.connect(undone.append)

        assert not widget._files_card.isHidden()  # pylint: disable=protected-access
        assert not widget._files_undo_all.isHidden()  # pylint: disable=protected-access
        buttons = widget._files_card.findChildren(QToolButton, "MissionFileAction")  # pylint: disable=protected-access
        assert all(not b.icon().isNull() and not b.text() for b in buttons)
        open_button = next(b for b in buttons if b.accessibleName() == "Open")
        undo_button = next(b for b in buttons if b.accessibleName() == "Undo")
        assert "a.md" in open_button.toolTip() and "a.md" in undo_button.toolTip()
        open_button.click()
        undo_button.click()
        widget._files_undo_all.click()  # pylint: disable=protected-access

        assert opened == ["a.md"]
        assert undone == ["a.md", ""]
        widget.deleteLater()

    def test_undone_file_offers_no_undo(self, qapp) -> None:  # pylint: disable=unused-argument
        """A file already put back says so, and has no Undo; a deleted one has nothing to open."""
        widget = MissionWidget()
        view = dataclasses.replace(
            _view(completed=False, stage=2),
            files=[self._file("a.md", can_undo=False, can_open=False, state_text="Undone")],
        )
        widget.set_mission(view)
        assert not widget._files_card.findChildren(QToolButton, "MissionFileAction")  # pylint: disable=protected-access
        assert widget._files_undo_all.isHidden()  # pylint: disable=protected-access
        labels = [label.text() for label in widget._files_card.findChildren(QLabel)]  # pylint: disable=protected-access
        assert "Changed  ·  Undone" in labels
        widget.deleteLater()

    def test_no_files_no_card(self, qapp) -> None:  # pylint: disable=unused-argument
        """A mission that changed no files has no card for them."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=False, stage=2))
        assert widget._files_card.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_finished_mission_keeps_its_files_in_view(self, qapp) -> None:  # pylint: disable=unused-argument
        """The files a finished mission changed stay on its result page, not folded away with its plan."""
        widget = MissionWidget()
        widget.set_mission(dataclasses.replace(_view(completed=True, stage=3), files=[self._file("a.md")]))
        assert not widget._files_card.isHidden()  # pylint: disable=protected-access
        widget.deleteLater()

    def test_undo_asks_first_and_reports_what_failed(self, mindspace_sandbox, qapp, monkeypatch) -> None:  # pylint: disable=unused-argument
        """Nothing is undone without a yes; files that could not be put back are reported."""
        tab = MissionTab("mission")
        calls: list[tuple[str, str | None]] = []
        tab._service = types.SimpleNamespace(  # pylint: disable=protected-access
            undo_file_changes=lambda m, p: calls.append((m, p)) or ["a.md: conflict"]
        )
        tab._selected_mission_id = "m"  # pylint: disable=protected-access
        answers = iter([MessageBoxButton.NO, MessageBoxButton.YES])
        monkeypatch.setattr(mission_tab_module.MessageBox, "show_message", lambda *_a, **_k: next(answers))
        errors: list[str] = []
        tab._show_error = errors.append  # type: ignore[method-assign]  # pylint: disable=protected-access

        tab._on_file_undo_requested("a.md")  # pylint: disable=protected-access
        assert not calls
        tab._on_file_undo_requested("")  # pylint: disable=protected-access
        assert calls == [("m", None)]
        assert errors and "a.md: conflict" in errors[0]
        tab._service = None  # pylint: disable=protected-access
        tab.deleteLater()


class TestReportActions:
    """A finished report can be taken further: its files opened, and itself kept as a document or a picture."""

    def test_files_named_in_the_report_are_offered(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """Files the report names that exist are offered once each, in order; names of missing files are not."""
        mindspace = MindspaceManager().mindspace()
        root = mindspace.mindspace_path()
        os.makedirs(os.path.join(root, "docs"), exist_ok=True)
        for name in ("docs/guide.md", "README.md"):
            with open(os.path.join(root, name), "w", encoding="utf-8") as handle:
                handle.write("x")

        report = "Wrote `docs/guide.md` and **README.md**; see docs/guide.md again, and missing.md, and v1.2."
        assert mission_report_module.report_files(report, mindspace) == ["docs/guide.md", "README.md"]

    def test_report_files_open_from_the_report(self, qapp) -> None:  # pylint: disable=unused-argument
        """Each file the report names is a button that asks for the file to be opened."""
        widget = MissionWidget()
        widget.set_mission(dataclasses.replace(_view(completed=True, stage=3), report_files=["docs/guide.md"]))
        opened: list[str] = []
        widget.file_open_requested.connect(opened.append)

        assert not widget._report_files_row.isHidden()  # pylint: disable=protected-access
        next(b for b in widget._report_files_row.findChildren(QPushButton) if b.text() == "docs/guide.md").click()  # pylint: disable=protected-access
        assert opened == ["docs/guide.md"]
        widget.deleteLater()

    def test_report_buttons_wrap_rather_than_widen_the_page(self, qapp) -> None:  # pylint: disable=unused-argument
        """However many files the report names, its buttons take more rows instead of more width."""
        widget = MissionWidget()
        names = [f"folder/a-rather-long-file-name-{n}.html" for n in range(6)]
        widget.set_mission(dataclasses.replace(_view(completed=True, stage=3), report_files=names))
        layout = widget._report_files_layout  # pylint: disable=protected-access
        one_row = layout.sizeHint()

        assert layout.minimumSize().width() < one_row.width() / 3
        assert layout.heightForWidth(one_row.width() // 3) > one_row.height()
        widget.deleteLater()

    def test_report_becomes_a_word_document(self) -> None:
        """The report is turned into a Word document holding its words."""
        document = mission_report_module.report_as_word("# Done\n\n- Wrote **docs/guide.md**")
        assert document[:2] == b"PK"
        assert b"word/document.xml" in document

    def test_report_becomes_a_pdf(self, qapp) -> None:  # pylint: disable=unused-argument
        """The report is turned into a PDF document of at least one page."""
        document = mission_report_module.report_as_pdf(
            "# Done\n\nWrote the guide.\n| Area | Status |\n|---|---|\n| Docs | Done |", QApplication.font()
        )
        assert document.startswith(b"%PDF")
        assert b"/Type /Page" in document

    def test_saved_report_is_recorded_in_the_journal(self, mindspace_sandbox) -> None:  # pylint: disable=unused-argument
        """Saving the report in the mindspace records the write, so it can be undone like any change."""
        mindspace = MindspaceManager().mindspace()
        path = os.path.join(mindspace.mindspace_path(), "report.docx")
        before = mindspace.file_journal().newest_sequence()

        mission_report_module.save_report(mindspace, path, b"document")

        with open(path, "rb") as handle:
            assert handle.read() == b"document"

        assert mindspace.file_journal().newest_sequence() == before + 1
        assert mindspace.file_journal().entries_for_path("report.docx")

    def test_tab_saves_the_report_where_the_user_chooses(self, mindspace_sandbox, qapp, monkeypatch, tmp_path) -> None:  # pylint: disable=unused-argument
        """The tab asks where to save, offering the mission's name, and writes the Word document there."""
        tab = MissionTab("mission")
        tab.attach_service()
        offered: list[str] = []

        def ask(_parent, _title, directory, _filter):
            offered.append(directory)
            return str(tmp_path / "out.docx"), ""

        monkeypatch.setattr(mission_tab_module.QFileDialog, "getSaveFileName", ask)
        tab._selected_mission_id = "m"  # pylint: disable=protected-access
        tab._on_report_export_requested("# Done")  # pylint: disable=protected-access

        assert offered and offered[0].endswith("Mission report.docx")
        assert (tmp_path / "out.docx").read_bytes()[:2] == b"PK"
        tab.close_tab()
        MissionServiceHolder().release()

    def test_tab_saves_the_report_as_a_pdf(self, mindspace_sandbox, qapp, monkeypatch, tmp_path) -> None:  # pylint: disable=unused-argument
        """Save as PDF offers the mission's name with a .pdf extension and writes a PDF there."""
        tab = MissionTab("mission")
        tab.attach_service()
        offered: list[str] = []

        def ask(_parent, _title, directory, _filter):
            offered.append(directory)
            return str(tmp_path / "out.pdf"), ""

        monkeypatch.setattr(mission_tab_module.QFileDialog, "getSaveFileName", ask)
        tab._selected_mission_id = "m"  # pylint: disable=protected-access
        tab._on_report_pdf_requested("# Done")  # pylint: disable=protected-access

        assert offered and offered[0].endswith("Mission report.pdf")
        assert (tmp_path / "out.pdf").read_bytes().startswith(b"%PDF")
        tab.close_tab()
        MissionServiceHolder().release()

    def test_report_is_copied_as_a_picture(self, qapp) -> None:  # pylint: disable=unused-argument
        """Copy as an image puts a picture of the report card on the clipboard."""
        widget = MissionWidget()
        widget.resize(1000, 800)
        widget.set_mission(_view(completed=True, stage=3))
        widget.show()
        QApplication.clipboard().clear()

        widget._copy_report_image()  # pylint: disable=protected-access

        assert not QApplication.clipboard().pixmap().isNull()
        widget._report_copied_timer.stop()  # pylint: disable=protected-access
        widget.deleteLater()


class TestRunAgain:
    """An earlier mission can be started again from its menu or its report."""

    def test_report_asks_to_run_again(self, qapp, monkeypatch) -> None:  # pylint: disable=unused-argument
        """Run again on the report means the mission on screen."""
        widget = MissionWidget()
        widget.set_mission(_view(completed=True, stage=3))
        asked: list[str] = []
        widget.mission_rerun_requested.connect(asked.append)
        strings = widget._language_manager.strings()  # pylint: disable=protected-access
        menu = mock.MagicMock()
        menu.addAction.side_effect = lambda text: text
        menu.exec.side_effect = lambda _position: strings.mission_run_again
        monkeypatch.setattr(widget._style_manager, "create_menu", lambda _parent: menu)  # pylint: disable=protected-access

        widget._show_report_actions()  # pylint: disable=protected-access

        assert asked == [""]
        widget.deleteLater()


class TestGuide:
    """A short guide explains Mission Control on the new-mission screen until it is put away."""

    def test_guide_and_its_link_take_turns(self, qapp) -> None:  # pylint: disable=unused-argument
        """While the guide is shown there is no link to it; once put away, the link brings it back."""
        widget = MissionWidget()
        widget.set_guide_visible(True)
        assert not widget._guide.isHidden() and widget._guide_link.isHidden()  # pylint: disable=protected-access
        answers: list[bool] = []
        widget.guide_dismissed.connect(answers.append)

        widget._guide._dismiss.click()  # pylint: disable=protected-access
        widget.set_guide_visible(False)
        assert widget._guide.isHidden() and not widget._guide_link.isHidden()  # pylint: disable=protected-access
        widget._guide_link.click()  # pylint: disable=protected-access

        assert answers == [True, False]
        widget.deleteLater()

    def test_guide_has_three_steps(self, qapp) -> None:  # pylint: disable=unused-argument
        """The guide's three steps each have a heading and an explanation."""
        widget = MissionWidget()
        assert len(widget._guide._steps) == 3  # pylint: disable=protected-access
        assert all(heading.text() and body.text() for heading, body in widget._guide._steps)  # pylint: disable=protected-access
        widget.deleteLater()

    @pytest.mark.parametrize("width, side_by_side", [(1200, True), (500, False)])
    def test_steps_sit_side_by_side_only_when_there_is_room(self, qapp, width: int, side_by_side: bool) -> None:  # pylint: disable=unused-argument
        """On a wide window the steps sit side by side; on a narrow one they stack, one under another."""
        widget = MissionWidget()
        widget.set_guide_visible(True)
        widget.show()
        widget.resize(width, 900)
        qapp.processEvents()

        direction = widget._guide._steps_layout.direction()  # pylint: disable=protected-access
        assert (direction == QBoxLayout.Direction.LeftToRight) == side_by_side
        widget.deleteLater()

    def test_dismissal_is_saved_for_the_user(self, mindspace_sandbox, qapp, monkeypatch) -> None:  # pylint: disable=unused-argument
        """Putting the guide away saves that for the user, so it stays away in every mindspace."""
        tab = MissionTab("mission")
        saved: list[dict] = []
        monkeypatch.setattr(mission_tab_module.UserManager, "update_settings_fields", lambda _self, **f: saved.append(f))

        tab._on_guide_dismissed(True)  # pylint: disable=protected-access

        assert saved == [{"mission_guide_dismissed": True}]
        assert tab._widget._guide.isHidden()  # pylint: disable=protected-access
        tab.deleteLater()


class TestFriendlyFailures:
    """A failed mission says what went wrong and what to do, for the kinds of error AI services report."""

    @pytest.mark.parametrize("code, words", [
        ("401", "API key"), ("authentication_error", "API key"), ("permission_error", "API key"),
        ("404", "not found"), ("not_found_error", "not found"),
        ("400", "too long"), ("invalid_request_error", "too long"),
        ("429", "limiting"), ("rate_limit", "limiting"),
        ("network_error", "internet connection"),
        ("503", "on its side"), ("server_error", "on its side"), ("overloaded_error", "on its side"),
        ("backend_error", "No AI backend"), ("cancelled", "before finishing"),
    ])
    def test_known_errors_are_explained(self, mindspace_sandbox, qapp, code, words) -> None:  # pylint: disable=unused-argument
        """Each kind of error gets words saying what to do about it."""
        tab = MissionTab("mission")
        view = tab._mission_view(_snapshot(MissionStatus.FAILED, failure_code=code, failure_message="raw"))  # pylint: disable=protected-access
        assert words in view.header.failure_text
        assert view.header.failure_detail == "raw"
        tab.deleteLater()

    def test_unknown_error_gets_the_general_notice(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """An error of no known kind is shown with the general failure notice, the service's words on hover."""
        tab = MissionTab("mission")
        view = tab._mission_view(_snapshot(MissionStatus.FAILED, failure_code="process_error", failure_message="boom"))  # pylint: disable=protected-access
        assert view.header.failure_text == ""

        widget = tab._widget  # pylint: disable=protected-access
        widget.set_mission(view)
        assert widget._failed_notice.text().startswith("My last reply ended in an error")  # pylint: disable=protected-access
        assert widget._failed_notice.toolTip() == "boom"  # pylint: disable=protected-access
        tab.deleteLater()


class TestOneMissionPerTab:
    """Each Mission Control tab shows one mission, so missions can be watched side by side."""

    def test_a_new_tab_waits_for_a_request_and_then_follows_its_mission(self, mindspace_sandbox, submitted) -> None:  # pylint: disable=unused-argument
        """A new tab shows the new-mission screen even when missions exist, and is named after the mission it starts."""
        async def run() -> None:
            service = MissionServiceHolder().service_for(mindspace_sandbox.manager.mindspace())
            await service.create_mission("Earlier work")
            tab = MissionTab("mission-tab")
            titles: list[str] = []
            tab.tab_label_changed.connect(lambda _tab_id, title: titles.append(title))
            tab.attach_service()
            tab._refresh()  # pylint: disable=protected-access
            assert tab.mission_id() == ""
            assert tab.tab_title_from_path() == tab._strings().mission_new  # pylint: disable=protected-access

            tab._widget.submit_requested.emit("Write release notes")  # pylint: disable=protected-access
            for _ in range(5):
                await asyncio.sleep(0)

            tab._refresh()  # pylint: disable=protected-access
            mission = next(m for m in service.missions() if m.mission_id == tab.mission_id())
            assert mission.objective == "Write release notes"
            assert titles[-1] == mission.title == tab.tab_title_from_path()
            tab.close_tab()
            tab.deleteLater()
            MissionServiceHolder().release()

        asyncio.run(run())

    def test_other_missions_are_opened_rather_than_shown_here(self, qapp) -> None:  # pylint: disable=unused-argument
        """Going to a waiting mission or starting a new one asks for another tab, leaving this one as it is."""
        tab = MissionTab("mission-tab", selected_mission_id="mine")
        opened: list[str] = []
        new_tabs: list[bool] = []
        tab.mission_open_requested.connect(opened.append)
        tab.new_mission_tab_requested.connect(lambda: new_tabs.append(True))

        tab._widget.mission_selected.emit("other")  # pylint: disable=protected-access
        tab._widget.new_mission_requested.emit()  # pylint: disable=protected-access

        assert opened == ["other"] and new_tabs == [True]
        assert tab.mission_id() == "mine"
        tab.deleteLater()

    def test_running_again_opens_the_new_mission_elsewhere(self, mindspace_sandbox, submitted) -> None:  # pylint: disable=unused-argument
        """Run again starts a new mission and asks for it to be opened, leaving the earlier one on show here."""
        async def run() -> None:
            service = MissionServiceHolder().service_for(mindspace_sandbox.manager.mindspace())
            earlier = await service.create_mission("Earlier work")
            tab = MissionTab("mission-tab", selected_mission_id=earlier.mission_id)
            tab.attach_service()
            opened: list[str] = []
            tab.mission_open_requested.connect(opened.append)

            tab._widget.mission_rerun_requested.emit("")  # pylint: disable=protected-access
            for _ in range(5):
                await asyncio.sleep(0)

            assert len(opened) == 1 and opened[0] != earlier.mission_id
            assert tab.mission_id() == earlier.mission_id
            tab.close_tab()
            tab.deleteLater()
            MissionServiceHolder().release()

        asyncio.run(run())


class TestLockedDecisions:
    """A request held for a file another mission is changing says so, and cannot be approved until it is free."""

    def test_a_locked_request_cannot_be_approved(self, qapp) -> None:  # pylint: disable=unused-argument
        """The card names the file and the mission holding it, and Approve is off, by click or by key."""
        widget = MissionWidget()
        locked = dataclasses.replace(_decision(), lock_text="docs/a.md is being changed", locked=True)
        widget.set_decisions([locked])
        approved: list[str] = []
        widget.decision_approved.connect(approved.append)

        notes = widget._inbox_card.findChildren(QLabel, "MissionDecisionLocked")  # pylint: disable=protected-access
        assert [note.text().replace("\u200b", "") for note in notes] == ["docs/a.md is being changed"]
        approve = next(
            b for b in widget._inbox_card.findChildren(QPushButton)  # pylint: disable=protected-access
            if b.text() == widget._language_manager.strings().mission_approve  # pylint: disable=protected-access
        )
        assert not approve.isEnabled()

        QTest.keyClick(widget, Qt.Key.Key_A)
        assert not approved
        widget.deleteLater()

    def test_a_freed_request_can_be_approved(self, qapp) -> None:  # pylint: disable=unused-argument
        """Once the file is free the card says so and Approve works again."""
        widget = MissionWidget()
        freed = dataclasses.replace(_decision(), lock_text="docs/a.md is free again")
        widget.set_decisions([freed])

        notes = widget._inbox_card.findChildren(QLabel, "MissionDecisionUnlocked")  # pylint: disable=protected-access
        assert [note.text().replace("\u200b", "") for note in notes] == ["docs/a.md is free again"]
        approve = next(
            b for b in widget._inbox_card.findChildren(QPushButton)  # pylint: disable=protected-access
            if b.text() == widget._language_manager.strings().mission_approve  # pylint: disable=protected-access
        )
        assert approve.isEnabled()
        widget.deleteLater()

    def test_view_of_a_held_request(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """A held request names the file and its mission and cannot be approved; a freed one can, even at Everything."""
        tab = MissionTab("mission")
        decision = MissionDecision(
            decision_id="d", context_id="c", conversation_title="Lead", mission_id=None,
            tool_name="filesystem.write_file", reason="Write docs/a.md", detail=None, destructive=False,
            requested_at=datetime.now(timezone.utc), reversible=True, target="docs/a.md",
        )
        strings = tab._strings()  # pylint: disable=protected-access
        held = tab._decision_view(dataclasses.replace(  # pylint: disable=protected-access
            decision, locked_by="Write the guide", locked_path="docs/a.md"
        ))
        freed = tab._decision_view(dataclasses.replace(decision, unlocked_path="docs/a.md"))  # pylint: disable=protected-access

        assert held.locked and held.lock_text == strings.mission_decision_locked.format("docs/a.md", "Write the guide")
        assert not freed.locked and freed.lock_text == strings.mission_decision_unlocked.format("docs/a.md")
        assert not tab._decision_view(decision).lock_text  # pylint: disable=protected-access

        mission = types.SimpleNamespace(auto_approve=AutoApproveLevel.ALL, mode=MissionMode.AUTONOMOUS)
        tab._decision_mission = lambda _decision: mission  # type: ignore[method-assign]  # pylint: disable=protected-access
        tab._auto_approve_note = lambda _decision, _mission: ""  # type: ignore[method-assign]  # pylint: disable=protected-access
        assert not tab._decision_view(decision).answerable  # pylint: disable=protected-access
        assert tab._decision_view(dataclasses.replace(decision, unlocked_path="docs/a.md")).answerable  # pylint: disable=protected-access
        tab.deleteLater()


class TestMissionTabWidth:
    """Mission Control keeps room for its full layout when columns are shared."""

    def test_minimum_width_is_the_full_layout_width(self, mindspace_sandbox, qapp) -> None:  # pylint: disable=unused-argument
        """The tab asks for the width at which its dashboard keeps the side panel beside the main column."""
        tab = MissionTab("mission")

        assert tab.minimum_width() == math.ceil(1020 * StyleManager().zoom_factor())
        tab.deleteLater()
