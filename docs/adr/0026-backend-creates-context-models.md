# ADR-0026: The backend creates context models; a frontend attaches views to them

Date: 2026-12-17  
Status: Proposed

## Context

ADR-0008 made the `ContextRegistry` the owner of layout and the frontend-agnostic context models
(`ConversationContext`, `EditorContext`, `TerminalContext`, `PreviewContext`, `DiffContext`) the
owners of content. It said who owns that state. It did not say who builds the models, and in
practice the desktop frontend does.

When a context is opened, the registry emits `OPENED`. The desktop tab manager handles the event
by building a Qt tab, and the tab then builds its own model and registers it. The tab also owns the
live resources behind the model: the editor document, the terminal process and the emulator state
it feeds, the AI conversation, and a preview's content. A model's constructor takes callbacks into
the tab's widgets, such as scrolling to a message, jumping to a line, or reading the cursor and
selection.

That means a context has no model unless a Qt tab exists for it. The AI tools find their targets
through the registry's models, so with no tab there is nothing for them to act on. An AI that
opens a terminal through the system tool gets a context but no terminal. Restoring a session has
the same dependency: the registry hands each context's content state back to whatever handles
`OPENED`, and the desktop frontend's factories are what turn that into models. ADR-0008 says a
headless frontend can restore a session. In practice it cannot, because none of that reconstruction
happens outside the desktop.

A second frontend is now planned to sit beside the desktop rather than replace it. If it had to
build its models the way the desktop does, there would be two implementations of each model's
construction, and the AI tools would behave differently depending on which frontend happened to be
running. The tool set has already been moved into one shared definition for the same reason.

There is a related defect in how opening carries its arguments. `ContextRegistry.open()` accepts an
`initial_model`, which is stored as the context's model before `OPENED` is emitted. Some callers
pass a real model (an AI conversation for a fork or a delegated child), but others use the slot to
pass open-time parameters: the text of an earlier version of a file, a line to jump to, or a journal
entry to diff against. The desktop factory reads those values and the tab then replaces them with
the real model. The slot's type therefore changes over the context's life, and lookups by type
cannot tell a line number from a model.

## Decision

**A context's model is created by the frontend-agnostic layer when the context opens.** Each
context type has one model factory, defined once and shared by every frontend in the same way as
the AI tool set. The registry runs the factory and stores the model before it emits `OPENED`, so
any frontend handling the event, and any AI tool asked to act straight afterwards, finds a working
model. A context type without a factory has no model, as now.

**Open parameters are not models.** Opening takes the parameters the factory needs, such as an
earlier version's text, a target line or a journal entry, separately from the model. The model
slot only ever holds the model. Forks and delegated conversations, which already create their AI
conversation before opening, pass it as a parameter to the conversation factory rather than placing
it in the slot.

**Live resources belong to the model, and live as long as the context does.** The editor document,
the terminal process and its emulator state, the AI conversation and a preview's content are
created by the model and released when the context closes, not when a tab is destroyed. A frontend
renders and edits them but does not own them.

**A frontend attaches a view to a model and detaches it when the view goes away.** Each context
type that needs one defines a view interface for the live operations only a view can perform:
scrolling to a position, jumping to a line, reporting the cursor and selection. A model with no
view attached still serves every operation that does not need one. An operation that does need one
reports that no view is attached rather than doing nothing silently. At most one view is attached
to a model at a time; more than one is a later decision, in the same way ADR-0008 deferred
namespacing the frontend state blob.

**Restoring a session builds models through the same factories.** The registry passes each
context's content state to its type's factory. A frontend restores only its own view state, from
the `frontend_state` blob, and no longer reads content state.

**A column move no longer carries live state.** ADR-0008 made a frontend that recreates its
representation of a context during a move responsible for carrying the live state across. With
live state held by the model, a frontend only detaches its old view and attaches the new one. This
supersedes that one paragraph of ADR-0008; the rest of ADR-0008 stands.

## Alternatives considered

- **Each frontend builds its own models.** This is the current arrangement, extended to a second
  frontend. It was rejected because construction would be duplicated per frontend and would drift,
  and the AI tools' behaviour would depend on which frontend was running. A headless use of Humbug
  would have to write a third copy.

- **AI tools create a model when they first need one.** A tool finding a context without a model
  would build one itself. This was rejected because a context would then have two possible creators,
  racing each other whenever a frontend and a tool both acted on a newly opened context, and
  restoring a session would still depend on a frontend.

- **Models keep their constructor callbacks, supplied by the backend as no-ops until a frontend
  replaces them.** This keeps the current model constructors. It was rejected because it hides the
  absence of a view: an AI asking to scroll to a message would be told it succeeded when nothing
  happened, and replacing individual callbacks after construction is the attach operation under
  another name.

- **Views subscribe to model events instead of attaching.** Events would suit commands such as
  scrolling, but queries such as the cursor position need an immediate answer from a specific view.
  A single attached view serves both, and an event mechanism alongside it would be a second way to
  do the same thing.

- **Keep `initial_model` as an untyped payload.** This avoids changing `open()`. It was rejected
  because it keeps the defect described above: a slot whose type changes over a context's life,
  and lookups by type that cannot tell an open parameter from a model.

This is not the view-state protocol ADR-0008 rejected. That protocol was about persisting view state,
which remains an opaque blob. The view interface here carries live operations requested at runtime
and is never persisted.

## Consequences

### Positive

- Every context has a working model whether or not any frontend is showing it, so the AI tools
  behave the same with any frontend or none.

- A second frontend only has to render models and supply views. It does not reimplement model
  construction, session restore or resource lifetimes.

- Session restore happens in the frontend-agnostic layer, as ADR-0008 intended.

- Moving a tab between columns no longer has to hand live resources from one tab to another.

- Model construction and restore can be tested without Qt.

### Negative

- A terminal keeps running while no view shows it, and its emulator state has to be fed from the
  process on the event loop without a widget driving it. A frontend that opens many terminals and
  shows none still pays for all of them.

- A view that keeps its own copy of content, as an editor widget does, has to be kept in step with
  the model's document. That synchronisation is now required, not optional, because the AI and a
  second frontend act on the model directly.

- Work such as building a preview's content moves from the tab to the model, and so runs whenever
  the context opens rather than when a tab is built.

- Every context type changes, as do `ContextRegistry.open()` and its callers. The migration can be
  done one context type at a time, but until it finishes the two construction paths coexist.

- An operation that needs a view now fails visibly when there is none. Callers, including the AI
  tools' descriptions, have to account for that outcome.
