# Delegating Tasks Between AIs

Humbug supports **AI task delegation** — the ability for one AI conversation to spawn a
second, focused AI conversation to handle a specific sub-task on its behalf. This lets you
tackle complex, multi-part problems without one conversation accumulating an unmanageable
amount of context.

---

## How delegation works

When the AI decides a sub-task is better handled in isolation, it can request to open a
new child conversation. This appears in Humbug as a tool request requiring your **explicit
approval** — you can see what the child AI will be asked to do before it starts.

Once you approve, a new conversation tab opens for the child AI. The AI chooses whether to wait
for the child or to keep working alongside it:

- **Waiting** is what happens unless the AI asks otherwise. The parent AI is paused while the
  child works. When the child completes its task, it returns a result to the parent, which then
  continues.
- **Working in the background**: the parent carries on with its own work, or finishes its reply,
  while the child works. When the child finishes, its reply arrives in the parent conversation as
  a message from it, and the parent picks it up, starting a new reply by itself if it had
  finished. The approval request says when a child will work in the background.

---

## How parent and child talk to each other

The parent and child can send each other messages, much as two people working on the same task
would:

- **A child can ask its parent a question** by finishing its reply with it. The question reaches
  the parent like any other reply from the child, and the parent answers it.
- **A child can tell its parent something while it keeps working**, such as a decision that
  affects the parent's other work.
- **A parent can message a child**: to answer it, redirect it, or give it more to do. A child that
  is working reads the message when it next pauses between steps. A child that has finished picks
  its task up again with the message, in the background.
- **Children of the same parent can message each other** while they work: a child can see which
  others are working for its parent, with their tasks, and send one of them a message, for example
  to agree how two pieces of work fit together. Only children that are working for the same parent
  can reach each other this way; a child that has finished can only be picked up again by its
  parent.

Messages between AIs appear in the receiving conversation under the sending AI's name. None of
them asks for your approval: you approved the delegation, and anything the child then does with
its tools asks you as it always does. A message from another AI never cancels an approval you have
already given for the current reply, and it never stops the AI's next request from reaching you.

What this cannot do:

- **A child working in the background stops if Humbug closes.** A message already waiting to be
  read is kept and delivered with the next message the conversation is sent, but a child cut off
  part way never sends its reply. Its conversation keeps what it did, and a resumed mission's lead
  is told which of its helpers did not report, but the work does not carry on by itself. A message
  waiting when you stop the AI's reply is dropped.
- **A child's reply is not delivered to a parent whose tab you have closed.** It is recorded in the
  mindspace log instead.
- **Children can agree things their parent does not hear about.** They are asked to tell the
  parent about any decision that changes its plan, but that is the AI's judgement.
- **The AI decides how much to talk.** Whether a parent waits, and how often parent and child
  message each other, is the AI's judgement. More messages also mean a longer conversation, which
  uses more tokens.

---

## What you see

- A **tool approval widget** appears in the parent conversation, describing what the child
  AI will be asked to do and which model it will use
- The **child conversation tab** opens in a new column so you can watch it work alongside
  the parent
- In the **Conversations view**, child conversations appear nested beneath their parent,
  so you can see the relationship clearly
- The parent conversation shows a **rotating colour border** on its active message while
  waiting for the child, indicating it is still alive but paused
- A child working in the background keeps its tab open until it finishes its reply, and opens it
  again if the parent sends it more to do

---

## Interacting with a child AI

The child conversation's input area remains active while it is working. You can type a
message and submit it to provide feedback, redirect the child AI, or ask it to stop. Submitting
while the child is waiting on a tool approval cancels that request first, so your message is not
left queued behind a prompt you are no longer interested in — the same rule that applies to the AI
you are talking to directly.

---

## What a child AI can and cannot do

Delegation is deliberately narrow, so that spawning a helper cannot become a way around the limits
you set:

- A child conversation may only be opened by the conversation that delegated it. No other
  conversation can resume or message it, so one conversation cannot reach into another's history
- A child can message only the conversation that delegated its task
- The delegation tool can only reach the child it created: it cannot open or resume any other
  conversation
- Everything else works as it does for you: the child uses the same tools, in the same mindspace,
  under the same approvals

---

## When to expect delegation

Delegation is an AI-driven decision — it happens when the AI judges that a task is
best handled separately. You are most likely to see it when:

- You ask the AI to handle a complex, multi-stage task
- The AI wants to research or process something without cluttering the main conversation
- You have explicitly asked the AI to break work into parallel or sequential sub-tasks

You always have the opportunity to approve or reject a delegation request before any child
AI is created.

---

## Child conversations and session history

Child conversations are saved alongside parent conversations in your mindspace. Their
relationship to the parent is preserved, so you can review the full picture of what
happened — both the parent's reasoning and the child's work — even after the session ends.

In the Conversations view the child appears beneath its parent, and the relationship survives
renaming and moving: the link is recorded in the conversations themselves, not in the folder
layout.

---

*[Index](index.md) · Previous: [Forking & Managing Conversations](forking-conversations.md) · Next: [Token Usage](token-usage.md)*
