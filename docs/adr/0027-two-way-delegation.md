# ADR-0027: Two-way messaging between a delegating conversation and its children

Date: 2026-11-30  
Status: Accepted

## Context

A conversation delegates a task with the delegate tool, and until now the
exchange went one way at a time. The parent sent a brief and blocked until the
child's turn ended. The child's last reply came back as the tool result, and
the parent could only answer by delegating to the same session again. A child
could not tell its parent anything until it stopped, and the parent could not
redirect a child that was working.

For a single sub-task that is enough. For a lead running several helpers on a
larger piece of work (ADR-0026), it is not. The lead sits idle while its
helpers run, a helper with a question has to stop and wait a full round trip,
and a decision one helper makes cannot reach the lead until that helper is
done.

Most of what is needed already existed. `AIConversation.submit_message`
queues a message for a busy conversation and delivers it at the next point the
AI reads messages, or starts a turn when the conversation is idle. Session
ownership (ADR-0011) already decides which conversation may reach which child.
What stood in the way was the parent blocking on its children.

## Decision

1. **A delegation can run in the background.** The delegate operation takes a
   `wait` argument. With `wait` true, the default, it behaves as it always has:
   the parent blocks and the reply is the tool result. With `wait` false it
   returns at once with the session id, and the child works while the parent
   carries on.
2. **A turn's end is a message.** When a child working in the background ends
   its turn, its reply is sent to the parent as a message from it. That covers
   a finished result and a question alike. An idle parent is woken by it, so a
   parent that has nothing to do ends its turn to wait.
3. **Either side can message the other at any time.** `message` sends to a
   child the parent delegated to: a working child reads it at its next step,
   and one that has finished is resumed with it in the background.
   `message_parent` lets a working child send its parent a note without
   stopping. Both use the ownership check of ADR-0011, and neither asks the
   user: starting the child was approved, and anything it then does with its
   tools asks as it always does.
4. **A message from another AI does not interrupt.** A message the user types
   mid-turn ends their standing approval (ADR-0022) and refuses the next tool
   authorization, so the AI reads it first. A message between AIs does
   neither: it waits for the next point the AI reads messages, so a helper's
   report cannot make the lead's next approved write fail.
5. **Mission Control leaves a waiting lead alone.** A lead that ends its turn
   while helpers are at work is not asked to continue and its mission stays
   active, because a helper's report will wake it.
6. **Children of the same parent can message each other.** A working child can
   list the others working for its parent, with their tasks, and send one of them
   a message it reads at its next step. Only a child at work for the same parent
   can be reached this way: a conversation cannot use it to reach one it has no
   relationship with, or to resume a child that has finished, which stays the
   parent's to do.
7. **A message waiting to be read is kept with the transcript.** It is written to
   the receiving conversation's transcript when it is queued and removed when it
   is read, so closing Humbug does not lose it: it is delivered with the next
   message the conversation is sent. A mission records which of its helpers are
   part way through a turn, and a lead resumed after Humbug closed is told which
   of them never reported.

## Alternatives considered

- **Make every delegation run in the background.** Simpler, with one mode to
  explain to the model, but it changes what an ordinary conversation does: the
  user's conversation would start turns by itself whenever a child reported.
  Keeping blocking as the default leaves existing conversations unchanged.
- **A shared board every agent in a mission reads.** It would let helpers
  coordinate with each other as well, but it is more machinery (storage,
  ordering, what each agent reads and when) than direct messages between
  children of the same parent, which reuse the queue every other message uses.
- **Approve each message.** Safer in principle, but a working team would flood
  the user with requests that change nothing by themselves.

## Consequences

### Positive

- A lead can keep working, answer questions and redirect helpers while they
  run, which is what lets several helpers work on a larger task as a team.
- A helper's question costs one message rather than a stopped turn and a new
  delegation.
- Ordinary conversations are unaffected unless the AI asks not to wait.

### Negative

- A child working in the background when Humbug closes is stopped part way, and
  its report is never written. Its transcript keeps what it did, and a resumed
  mission's lead is told to ask it where it got to, but the work does not carry on
  by itself. A message already waiting is kept; one stopped by the user cancelling
  the turn is dropped, as the user stopping the work means.
- Children talking to each other can agree something their parent does not hear
  of. They are told to report decisions that change the plan, but nothing
  enforces it.
- A child's report is not delivered to a parent that has been closed: a
  conversation whose tab was closed, or a mission lead that switching from
  Classic back to Autonomous replaced. It is logged instead. Having no tab is
  not being closed: a mission lead Mission Control runs has none, and is
  reached all the same.
- Every message is more history in the receiving conversation. A lead that
  talks a lot with its helpers fills its context faster.
- Whether a parent waits, and how much it talks to its children, is the
  model's decision. The tool description and the mission prompt guide it;
  nothing enforces it.
