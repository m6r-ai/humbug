# ADR-0028: A mission lead's context starts afresh with each round of work

Date: 2026-12-04  
Status: Accepted

## Context

A mission lead (ADR-0026) is an ordinary conversation, and a conversation sends
the AI its whole history on every turn. A mission that runs for many rounds, each
a follow-up the user sends once the previous plan is done, keeps that history
growing: every file read, every tool result and every helper report from every
round is sent again on each turn. One mission had used about fifteen million
input tokens by its fourth round. It gets slower and more expensive with each
turn, and eventually it reaches the model's context limit and cannot go on.

The lead's opening instructions are also only in its first message. A round late
in a long mission works from instructions far back in its context, and a mission
started before an instruction was added never receives it.

A finished round is already a clean seam. Mission Control knows what the user
asked for in it, the plan it carried out, the lead's report on it and the files
it changed (the round's file changes, its tokens and the plan all move to the
mission's history together), and the files themselves are on disk.

## Decision

1. **A follow-up to a finished round starts the lead's context afresh.** The
   follow-up becomes the first message the AI is sent; nothing before it is.
   The transcript keeps the whole history, so the conversation, the activity and
   classic mode's tab are unchanged; only what is sent to the AI starts later.
2. **The message that starts it carries what the lead needs.** After the user's
   own words, a note from Mission Control gives the lead's standing
   instructions again, the mission's objective, and for each earlier round what
   the user asked for, its steps and the lead's report on it, with the oldest
   rounds named only. It tells the lead to read the files rather than rely on
   the summaries.
3. **Where the context starts is part of the conversation, not the mission.**
   The transcript records the message the AI's context starts at, and every
   front end that loads the conversation honours it, so a mission moved to
   classic mode or reopened after a restart sends the same context.
4. **Only a follow-up starts a round's fresh context.** Work inside a round,
   including Mission Control's own continue messages and a lead moving on to the
   next part of the goal by itself, keeps its context, so a lead is never cut off
   from what it was doing a moment ago.

## Alternatives considered

- **A new lead conversation for each round.** It achieves the same, but a
  mission would then be several conversations, and its chat, its classic-mode
  tab, its helpers' ownership (ADR-0011) and its file-change records would all
  have to follow it from one to the next.
- **Summarising the history with the AI and replacing it.** It would keep more
  of the detail, but it costs an AI turn each time, the summary is the model's
  judgement of what matters, and the history the user sees would be rewritten.
- **Dropping old messages to stay under a size.** It bounds the cost, but cuts at
  an arbitrary point, often in the middle of the work the lead is doing.

## Consequences

### Positive

- A mission's cost per turn stays roughly that of its current round, however
  many rounds it has had, so a long mission stays usable.
- Each round starts from the current instructions.
- Nothing the user sees is lost: the whole conversation stays in the transcript.

### Negative

- The lead forgets the detail of earlier rounds. It has their requests, steps and
  reports, and the files, but not what it read or reasoned on the way. A
  follow-up that is only a question about an earlier round is answered from that
  summary and the files.
- Each round's first message is long: it repeats the instructions and the
  earlier rounds' reports, which are cut short beyond a fixed length.
- A round that never ends, with the user never following up, still grows: this
  bounds a mission's rounds, not a single round.
