"""Extraction of mission plans written by the mission lead."""

from dataclasses import dataclass
import json
import re

from mission.mission import MissionCheckResult, MissionTask


PLAN_FENCE = "mission-plan"

MAX_NEXT_STEPS = 4

_PLAN_BLOCK = re.compile(r"```" + PLAN_FENCE + r"[ \t]*\n(.*?)```", re.DOTALL)

# A heading or a line of its own that introduces suggestions, such as "## Next steps" or "**What next?**".
_NEXT_STEPS_HEADING = re.compile(
    r"^\s*(?:#+\s*)?[*_]*\s*(?:suggested\s+|possible\s+)?(?:next\s+steps?|what(?:'s|\s+is)?\s+next)\b.*$",
    re.IGNORECASE
)

_LIST_ITEM = re.compile(r"^\s*(?:[-*+•]|\d+[.)])\s+(.*\S)\s*$")

_QUOTES = "\"'“”‘’`"


@dataclass(frozen=True)
class MissionPlan:
    """
    A plan reported by the mission lead.

    `goal_met` is True only when the lead reports that the user's whole goal is achieved,
    which finishing every task of the plan does not by itself mean.  `checks` holds the
    results of the user's done checks when the lead reported them, and is None when it did not.
    `next_steps` are the follow-up requests the lead suggests, at most MAX_NEXT_STEPS of them, and
    None when it suggested none.  They are read from the plan block, or, for a plan that reports
    the goal met without them, from a "Next steps" list in the reply around it.
    """
    title: str
    summary: str
    tasks: list[MissionTask]
    goal_met: bool = False
    checks: list[MissionCheckResult] | None = None
    next_steps: list[str] | None = None


def strip_mission_plan(text: str) -> str:
    """
    Return a message with its plan blocks removed.

    The plan is shown separately, so what remains is what the lead said to the user.

    Args:
        text: Message text written by the mission lead

    Returns:
        The text without plan blocks, trimmed
    """
    return _PLAN_BLOCK.sub("", text).strip()


def _written_next_steps(text: str) -> list[str]:
    """
    Return the next steps a lead listed in its reply rather than in the plan block.

    A lead sometimes ends its report with a "Next steps" heading and a list instead of the
    plan's `next_steps` field.  The list under the last such heading is taken, each item
    without surrounding quotes or bold marks.

    Args:
        text: The lead's reply, without its plan blocks
    """
    lines = text.splitlines()
    starts = [index for index, line in enumerate(lines) if _NEXT_STEPS_HEADING.match(line)]
    if not starts:
        return []

    steps: list[str] = []
    for line in lines[starts[-1] + 1:]:
        item = _LIST_ITEM.match(line)
        if item is None:
            if line.strip() or steps:
                break

            continue

        step = item.group(1).strip().strip("*_").strip().strip(_QUOTES).strip()
        if step:
            steps.append(step)

    return steps[:MAX_NEXT_STEPS]


def parse_mission_plan(text: str) -> MissionPlan | None:
    """
    Return the last valid plan block in a message, if there is one.

    The mission lead reports its plan as JSON in a fenced block tagged
    `mission-plan`.  A message may repeat the block as the plan evolves, so the
    last block that parses is the current one.  Blocks that are not valid JSON
    or have no tasks are ignored rather than treated as an empty plan.

    Args:
        text: Message text written by the mission lead

    Returns:
        The plan, or None if the message contains no usable plan
    """
    for block in reversed(_PLAN_BLOCK.findall(text)):
        try:
            data = json.loads(block)

        except json.JSONDecodeError:
            continue

        if not isinstance(data, dict):
            continue

        raw_tasks = data.get("tasks")
        if not isinstance(raw_tasks, list):
            continue

        tasks: list[MissionTask] = []
        for index, raw in enumerate(raw_tasks, start=1):
            if not isinstance(raw, dict):
                continue

            task = MissionTask.from_dict(raw)
            if not task.title:
                continue

            if not task.task_id:
                task.task_id = str(index)

            tasks.append(task)

        if not tasks:
            continue

        title = data.get("title")
        summary = data.get("summary")
        raw_checks = data.get("checks")
        raw_next = data.get("next_steps")
        written_next = _written_next_steps(strip_mission_plan(text)) if data.get("goal_met") is True else []
        return MissionPlan(
            title=title.strip() if isinstance(title, str) else "",
            summary=summary.strip() if isinstance(summary, str) else "",
            tasks=tasks,
            goal_met=data.get("goal_met") is True,
            checks=(
                [MissionCheckResult.from_dict(raw) for raw in raw_checks if isinstance(raw, dict)]
                if isinstance(raw_checks, list) else None
            ),
            next_steps=(
                [step.strip() for step in raw_next if isinstance(step, str) and step.strip()][:MAX_NEXT_STEPS]
                if isinstance(raw_next, list) else (written_next or None)
            ),
        )

    return None
