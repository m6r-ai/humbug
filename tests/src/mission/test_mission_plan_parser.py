"""Tests for reading mission plans out of the mission lead's messages."""

from mission.mission import MissionTaskStatus
from mission.mission_plan_parser import parse_mission_plan


def _block(body: str) -> str:
    return f"Here is the plan.\n\n```mission-plan\n{body}\n```\n"


class TestParseMissionPlan:
    """The parser finds the current plan and tolerates loosely written plans."""

    def test_message_without_plan_has_no_plan(self):
        """Ordinary text yields no plan."""
        assert parse_mission_plan("Nothing to see here.") is None

    def test_plan_is_read_with_title_summary_and_tasks(self):
        """A well-formed block yields its title, summary and tasks in order."""
        plan = parse_mission_plan(_block(
            '{"title": "Ship it", "summary": "Do the thing", "tasks": ['
            '{"id": "1", "title": "Survey", "status": "completed"},'
            '{"id": "2", "title": "Build", "detail": "Write code", "status": "in_progress"}]}'
        ))

        assert plan is not None
        assert plan.title == "Ship it"
        assert plan.summary == "Do the thing"
        assert [t.title for t in plan.tasks] == ["Survey", "Build"]
        assert plan.tasks[0].status == MissionTaskStatus.COMPLETED
        assert plan.tasks[1].status == MissionTaskStatus.IN_PROGRESS
        assert plan.tasks[1].detail == "Write code"

    def test_last_valid_block_is_the_current_plan(self):
        """When a message repeats the plan, the last valid block wins."""
        text = (
            _block('{"tasks": [{"title": "Old"}]}')
            + _block('{"tasks": [{"title": "New"}]}')
            + _block("not json")
        )

        plan = parse_mission_plan(text)

        assert plan is not None
        assert [t.title for t in plan.tasks] == ["New"]

    def test_block_without_tasks_is_ignored(self):
        """A block with no usable tasks is not treated as an empty plan."""
        assert parse_mission_plan(_block('{"title": "Empty", "tasks": []}')) is None
        assert parse_mission_plan(_block('{"tasks": [{"detail": "no title"}]}')) is None

    def test_tasks_without_ids_are_numbered(self):
        """Tasks missing an id are numbered by position."""
        plan = parse_mission_plan(_block('{"tasks": [{"title": "A"}, {"title": "B"}]}'))

        assert plan is not None
        assert [t.task_id for t in plan.tasks] == ["1", "2"]

    def test_status_aliases_and_unknown_values(self):
        """Common status spellings are understood and unknown ones count as pending."""
        plan = parse_mission_plan(_block(
            '{"tasks": [{"title": "A", "status": "done"}, {"title": "B", "status": "In Progress"},'
            '{"title": "C", "status": "failed"}, {"title": "D", "status": "whatever"}]}'
        ))

        assert plan is not None
        assert [t.status for t in plan.tasks] == [
            MissionTaskStatus.COMPLETED,
            MissionTaskStatus.IN_PROGRESS,
            MissionTaskStatus.BLOCKED,
            MissionTaskStatus.PENDING,
        ]

    def test_progress_evidence_and_agent_are_read(self):
        """A task's progress note, evidence and delegate are kept."""
        plan = parse_mission_plan(_block(
            '{"tasks": [{"title": "A", "status": "completed", "progress": "Done it", '
            '"evidence": "Tests pass", "agent": ".humbug/conversations/dAI-1.conv"}, {"title": "B"}]}'
        ))

        assert plan is not None
        assert (plan.tasks[0].progress, plan.tasks[0].evidence, plan.tasks[0].agent) == (
            "Done it", "Tests pass", ".humbug/conversations/dAI-1.conv"
        )
        assert (plan.tasks[1].progress, plan.tasks[1].evidence, plan.tasks[1].agent) == ("", "", "")


class TestGoalMet:
    """The lead says when the user's whole goal is met, separately from finishing the plan's tasks."""

    @staticmethod
    def _plan(goal: str) -> str:
        return (
            '```mission-plan\n{"title": "T", "summary": "S", ' + goal +
            '"tasks": [{"id": "1", "title": "Do it", "status": "completed"}]}\n```'
        )

    def test_goal_met_is_read_only_when_reported_true(self) -> None:
        """Only an explicit true reports the goal met; false, a missing field or anything else does not."""
        for goal, met in (
            ('"goal_met": true, ', True), ('"goal_met": false, ', False), ("", False), ('"goal_met": "yes", ', False)
        ):
            plan = parse_mission_plan(self._plan(goal))
            assert plan is not None and plan.goal_met is met


class TestCheckResults:
    """The lead reports what it found running the user's done checks alongside the plan."""

    @staticmethod
    def _plan(checks: str) -> str:
        return (
            '```mission-plan\n{"title": "T", "summary": "S", "goal_met": true, '
            '"tasks": [{"id": "1", "title": "Do it", "status": "completed"}]' + checks + '}\n```'
        )

    def test_results_are_read_in_order(self) -> None:
        """Each result keeps its check, whether it passed and what the lead saw."""
        plan = parse_mission_plan(self._plan(
            ', "checks": [{"check": "npm test", "passed": true, "evidence": "42 passed"}, '
            '{"check": "Linked", "passed": false, "evidence": "no link"}]'
        ))
        assert plan is not None and plan.checks is not None
        assert [(c.check, c.passed, c.evidence) for c in plan.checks] == [
            ("npm test", True, "42 passed"), ("Linked", False, "no link")
        ]

    def test_only_an_explicit_true_passes(self) -> None:
        """A loosely written result is a failure, not a pass."""
        plan = parse_mission_plan(self._plan(', "checks": [{"check": "a", "passed": "yes"}]'))
        assert plan is not None and plan.checks is not None and not plan.checks[0].passed

    def test_plan_without_checks_reports_none(self) -> None:
        """A plan that says nothing about checks is told apart from one reporting no results."""
        plan = parse_mission_plan(self._plan(""))
        assert plan is not None and plan.checks is None


class TestNextSteps:
    """The lead suggests what the user could ask for next alongside a finished plan."""

    @staticmethod
    def _plan(next_steps: str) -> str:
        return (
            '```mission-plan\n{"title": "T", "summary": "S", "goal_met": true, '
            '"tasks": [{"id": "1", "title": "Do it", "status": "completed"}]' + next_steps + '}\n```'
        )

    def test_suggestions_are_read_in_order(self) -> None:
        """Each suggestion is kept as written, without surrounding space, in the order given."""
        plan = parse_mission_plan(self._plan(', "next_steps": ["  Add tests ", "Write the docs"]'))
        assert plan is not None and plan.next_steps == ["Add tests", "Write the docs"]

    def test_empty_and_non_text_suggestions_are_left_out(self) -> None:
        """Only suggestions with text in them are offered."""
        plan = parse_mission_plan(self._plan(', "next_steps": ["", "   ", 3, null, "Deploy it"]'))
        assert plan is not None and plan.next_steps == ["Deploy it"]

    def test_at_most_four_suggestions_are_kept(self) -> None:
        """A long list of suggestions is cut to the first four."""
        plan = parse_mission_plan(self._plan(', "next_steps": ["a", "b", "c", "d", "e"]'))
        assert plan is not None and plan.next_steps == ["a", "b", "c", "d"]

    def test_plan_without_suggestions_reports_none(self) -> None:
        """A plan that says nothing about next steps is told apart from one suggesting none."""
        plan = parse_mission_plan(self._plan(""))
        assert plan is not None and plan.next_steps is None
        plan = parse_mission_plan(self._plan(', "next_steps": []'))
        assert plan is not None and plan.next_steps == []

    def test_suggestions_listed_in_the_reply_are_read(self) -> None:
        """A finished plan without the field takes the list under a "Next steps" heading in the reply."""
        text = (
            "All done.\n\n## Next steps\n\n- \"Add tests for the parser\"\n- **Write the user guide**\n"
            "1. Deploy to staging\n\nThanks.\n\n" + self._plan("")
        )
        plan = parse_mission_plan(text)
        assert plan is not None
        assert plan.next_steps == ["Add tests for the parser", "Write the user guide", "Deploy to staging"]

    def test_bold_what_next_line_introduces_suggestions(self) -> None:
        """A line of its own such as "What next?" in bold introduces suggestions as a heading does."""
        plan = parse_mission_plan("**What next?**\n* Add caching\n\n" + self._plan(""))
        assert plan is not None and plan.next_steps == ["Add caching"]

    def test_field_wins_over_the_reply(self) -> None:
        """Suggestions in the plan block are taken over a list in the reply."""
        plan = parse_mission_plan("## Next steps\n- From prose\n\n" + self._plan(', "next_steps": ["From the field"]'))
        assert plan is not None and plan.next_steps == ["From the field"]

    def test_reply_list_is_not_read_before_the_goal_is_met(self) -> None:
        """A "Next steps" list in a reply on unfinished work is the lead's own plan, not suggestions."""
        text = '## Next steps\n- Keep going\n\n```mission-plan\n{"title": "T", "goal_met": false, ' \
            '"tasks": [{"id": "1", "title": "Do it", "status": "in_progress"}]}\n```'
        plan = parse_mission_plan(text)
        assert plan is not None and plan.next_steps is None

    def test_heading_without_a_list_suggests_nothing(self) -> None:
        """A "Next steps" heading followed by prose rather than a list gives no suggestions."""
        plan = parse_mission_plan("## Next steps\nNothing more is needed.\n- Not under it\n\n" + self._plan(""))
        assert plan is not None and plan.next_steps is None
