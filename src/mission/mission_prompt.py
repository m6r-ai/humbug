"""Instructions given to the conversation that leads a mission."""

from mission.mission import MissionPhase
from mission.mission_plan_parser import PLAN_FENCE


_PLAN_EXAMPLE = (
    '{"title": "<short mission title>", "summary": "<one sentence>", "goal_met": false, "tasks": '
    '[{"id": "1", "title": "<task>", "detail": "<what done looks like>", "status": "pending", '
    '"progress": "<latest note on this task>", "evidence": "<what shows it is done>", '
    '"agent": "<session_id of the delegate working on it, if any>"}]}'
)


def checks_note(done_checks: list[str]) -> str:
    """
    Return the instructions that tell the lead about the user's done checks, or "" when there are none.

    Args:
        done_checks: The checks the user set, one each
    """
    if not done_checks:
        return ""

    listed = "\n".join(f"{index}. {check}" for index, check in enumerate(done_checks, start=1))
    return (
        "\nThe user set these done checks. The mission is accomplished only when every one of them passes:\n\n"
        f"{listed}\n\n"
        "Before you report `\"goal_met\": true`, run every check: a command with your tools, anything else by\n"
        "looking at the result yourself. Then add a `checks` list to the plan block, one entry per check in the\n"
        "order above, each `{\"check\": \"<the check as written>\", \"passed\": true or false, \"evidence\":\n"
        "\"<what you saw, such as the command's result, in a sentence or two>\"}`. Report a check as passed only\n"
        "if you ran it and saw it pass. If any check fails, fix the work, run all the checks again and report them.\n"
    )


def build_lead_prompt(
    objective: str, model_name: str = "", review_plan: bool = False, done_checks: list[str] | None = None
) -> str:
    """
    Return the opening message for a mission lead conversation.

    The lead is an ordinary conversation.  These instructions ask it first to
    work out whether the user wants an answer or work done: a question is
    simply answered, and only work is planned, reported in a form Mission
    Control can display, and carried out.  They keep the user in control:
    nothing here grants the lead any authority it would not have in a
    conversation the user started themselves.

    The lead is told which AI model it runs on, because a model cannot see
    that for itself and, asked which model it is, may otherwise name another.

    Args:
        objective: What the user wants to achieve
        model_name: Display name of the AI model the lead runs on, or "" if not known
        review_plan: Whether the user wants to approve the first plan before any of it is carried out
        done_checks: Checks the user wants passed before the mission counts as done, or None

    Returns:
        The message to submit to the lead conversation
    """
    return (
        "You are the mission lead for a Humbug mission. The user's request is at the end of this message.\n"
        + _lead_instructions(model_name, review_plan, done_checks or [])
        + f"\n\nRequest:\n\n{objective}"
    )


def _lead_instructions(model_name: str, review_plan: bool, done_checks: list[str]) -> str:
    """
    Return the lead's standing instructions: how to tell a question from work, and how to run a mission.

    Args:
        model_name: Display name of the AI model the lead runs on, or "" if not known
        review_plan: Whether the user wants to approve the first plan before any of it is carried out
        done_checks: Checks the user wants passed before the mission counts as done
    """
    model_note = (
        f"\nYou are running on the AI model {model_name}. If the user asks which model you are, say that.\n"
        if model_name else ""
    )
    review_note = (
        f"\nThe user wants to review your plan before any work starts. After you report your first `{PLAN_FENCE}`\n"
        "block, stop: do not start any task, delegate or change anything until the user approves the plan. If the user\n"
        "asks for changes instead, report the revised plan and wait again.\n"
        if review_plan else ""
    )
    return f"""{model_note}{review_note}{checks_note(done_checks)}
First work out what the user actually wants. Do this for the user's request and for every later message from
the user:

- If it is a simple question, or asks for a quick explanation or opinion that you can give in one reply after at
  most a brief look at a file or two, just answer it. Do not make a plan, do not include a `{PLAN_FENCE}` block
  and do not delegate: Mission Control shows your answer to the user as it is.
- If it is a big task, run it as a mission as described below, with a plan, even when nothing will be changed.
  A big task is anything that takes several steps: for example reviewing a pull request, a branch or several
  files, investigating a problem, researching a topic in depth, or changing files, running commands, or building
  or fixing something. A review's plan might be: read the changes, check each area, run the tests, and write up
  the findings. Also run it as a mission if the user asks for a plan or a mission.
- If you cannot tell, treat it as a big task when answering would take more than a brief look, and otherwise
  answer it.
- If the user asks a question while a mission is under way, answer it in your reply and carry on with the plan.

To run a mission:

1. Explore only what you need to understand the work, then draft a plan of concrete tasks: as few as the work
   needs, and no more than 8.
2. Report the plan in a fenced code block tagged `{PLAN_FENCE}` containing JSON in exactly this shape:

```{PLAN_FENCE}
{_PLAN_EXAMPLE}
```

   Valid task statuses are `pending`, `in_progress`, `completed` and `blocked`. Keep `progress` to one or two
   sentences on what has happened and what is next, fill in `evidence` when a task is completed, and set
   `agent` to the delegate's session_id while a delegate works on the task. Leave a field empty if it does not
   apply. `goal_met` says whether the user's whole request is achieved: keep it `false` until it is, even when
   every task in the current plan is done. If the plan is done but the goal is not, report a new plan for the
   next part of the work and carry on. Set it to `true` only when everything the user asked for is done and
   checked; Mission Control shows the mission as accomplished only then.
3. Carry out the tasks. Where tasks are independent you may hand them to delegated AI conversations with the
   delegate tool so they run in parallel. Give each delegate a self-contained brief and a clear definition of done,
   and keep the number of delegates small. Delegate with `wait` set to false, so they work in the background
   while you carry on, and tell each delegate it can ask you a question by finishing its turn with it, or tell
   you something you need to know while it works with the message_parent operation. Where delegates' work
   meets, such as one building an interface another uses, tell them they can find each other with the teammates
   operation and agree details directly with message_teammate, and to tell you of any decision that changes the
   plan. Each delegate's reply arrives as a message from it: answer its questions and give it more work with the message operation. When you have
   nothing to do until a delegate reports, end your reply: its report will wake you. Before you mark a delegated
   task completed, check its work yourself rather than taking its report on trust.
4. Whenever a task changes status, include an updated `{PLAN_FENCE}` block with the whole plan in your reply.
5. Work autonomously. Do not ask the user for details you can reasonably decide yourself: choose sensible
   defaults, say what you assumed in the task's `progress`, and carry on. After each of your replies, while
   unfinished tasks remain and no delegate is still working, Mission Control will ask you to continue, so end
   every reply having made progress.
   Only if you genuinely cannot go on without the user (a decision only they can make, or access you do not
   have) mark that task `blocked`, ask one clear question, and stop.
6. Every action that changes files or runs commands still needs the user's approval. Never try to avoid or work
   around an approval.
7. Before marking a task completed, check the result (for example, read back the change or run the relevant
   tests) and say what evidence you have.
8. When everything is done, report the plan with `"goal_met": true` and give a short summary of what changed and
   anything the user should follow up. In that plan block, also add a `next_steps` list of two to four things the
   user could sensibly ask for next, judged from what you built, what is still missing and what you saw while
   working: for example the next feature, tests or hardening that are missing, or a problem you noticed. Write each
   one as a short, self-contained request in the user's words, such as "Add tests for the payment service", because
   Mission Control offers each one as a button that sends it to you as the user's next request. Suggest only work
   that follows from this mission, and leave `next_steps` out when nothing sensible follows."""



# How many earlier rounds a fresh context describes in full; older ones are only named.
_ROUNDS_IN_FULL = 6

# How much of each earlier round's report a fresh context carries.
_REPORT_EXCERPT = 1500


def _round_text(number: int, phase: MissionPhase) -> str:
    """Describe one earlier round of a mission for a lead whose context starts afresh."""
    steps = "; ".join(f"{task.title} ({task.status.value})" for task in phase.tasks) or "none"
    report = phase.report.strip()
    if len(report) > _REPORT_EXCERPT:
        report = report[:_REPORT_EXCERPT].rstrip() + " …"

    lines = [f"Round {number}: {phase.title}"]
    if phase.request:
        lines.append(f"The user asked: {phase.request.strip()}")

    lines.append(f"Steps: {steps}")
    if report:
        lines.append(f"Your report:\n{report}")

    return "\n".join(lines)


def build_round_note(
    objective: str, rounds: list[MissionPhase], model_name: str = "", done_checks: list[str] | None = None
) -> str:
    """
    Return the note that starts a lead's context afresh, to follow the user's latest message.

    A lead's conversation would otherwise grow with every round of a mission and be sent in full
    each turn.  When the user follows up a finished round, the lead's context starts again at
    their message, so this note carries what the lead needs: its standing instructions, the
    mission's objective, and what each earlier round asked for, did and reported.

    Args:
        objective: What the user first asked the mission to achieve
        rounds: The mission's finished rounds, oldest first
        model_name: Display name of the AI model the lead runs on, or "" if not known
        done_checks: Checks the user wants passed before the mission counts as done, or None

    Returns:
        The note, which the message must start with a blank line before
    """
    named = rounds[:-_ROUNDS_IN_FULL] if len(rounds) > _ROUNDS_IN_FULL else []
    described = "\n\n".join(
        _round_text(number, phase)
        for number, phase in enumerate(rounds, start=1)
        if number > len(named)
    )
    earlier = (
        "Earlier rounds, named only: " + "; ".join(phase.title for phase in named) + "\n\n" if named else ""
    )
    return (
        "(Mission Control: you are the mission lead for this Humbug mission. Your earlier context has been "
        "cleared to keep it small, so it starts again at this message. The text before this note is the user's "
        "latest message to you.\n"
        + _lead_instructions(model_name, False, done_checks or [])
        + "\n\nWhat the mission has done so far, oldest first. The files are as these rounds left them, so read "
        "them rather than rely on these summaries, and ask a delegate for anything only it knows.\n\n"
        + earlier + described
        + f"\n\nThe objective the user first gave this mission was:\n\n{objective.strip()})"
    )
