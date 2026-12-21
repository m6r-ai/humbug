# Architecture Decision Records (ADRs)

This directory contains ADRs for the Humbug project. Each ADR records a significant
architectural or design decision: the context, the decision, the alternatives that
were considered, and the consequences.

## Relationship to other documents

- **AGENTS.md** — points contributors here for the definitive index of decisions
  and the conventions for writing new ADRs.
- **blueprint.md** — captures the project's purpose and core principles. ADRs
  record specific decisions that follow from those principles.
- **CONTRIBUTING.md** — points contributors here for design context before
  proposing changes.

## How to write an ADR

Use the next available four-digit number. Copy the structure of an existing ADR:

```markdown
# ADR-NNNN: Title

Date: YYYY-MM-DD  
Status: Accepted

## Context

What problem were we solving? What forces were at play?

## Decision

What did we decide?

## Alternatives considered

What else was on the table, and why did we reject it?

## Consequences

### Positive

What benefits does this decision bring?

### Negative

What costs, risks, or constraints does this decision impose?
```

### Status values

- **Proposed** — decision is under discussion, not yet final.
- **Accepted** — decision is final and implemented (or being implemented).
- **Superseded by ADR-XXXX** — replaced by a later decision.
- **Deprecated** — no longer relevant, but not superseded by a specific ADR.

### Principles

- An ADR records context, alternatives, and reasoning - the things that are
  not in the code. Do not reproduce implementation details that can be read from
  the source.

- An ADR is written when the decision is settled, not while it is still under
  discussion. Use a working document for proposals, then create the ADR once the
  approach is confirmed.

- Once accepted, an ADR is not updated to reflect implementation details. If the
  decision itself changes, write a new ADR that supersedes the old one.

## Index

| Number | Title | Status |
|--------|-------|--------|
| [0001](0001-conversation-as-primary-mode.md) | Conversation as the primary mode of operation | Accepted |
| [0002](0002-os-neutrality.md) | OS neutrality — one experience on Windows, macOS, and Linux | Accepted |
| [0003](0003-local-first-data-ownership.md) | Local-first data ownership | Accepted |
| [0004](0004-minimal-dependencies.md) | Minimal dependencies | Accepted |
| [0005](0005-desktop-ui-toolkit-qt.md) | Desktop UI toolkit — Qt | Accepted |
| [0006](0006-humans-and-ais-are-equal-actors.md) | Humans and AIs are equal actors | Accepted |
| [0007](0007-tool-approval-policy.md) | Tool approval policy — persistent vs ephemeral state | Superseded by ADR-0025 (editor operations) |
| [0008](0008-workspace-state-ownership.md) | Workspace state ownership — layout, content, and view | Superseded by ADR-0026 (column moves only) |
| [0009](0009-logging-level-policy.md) | Logging level policy | Accepted |
| [0010](0010-openai-responses-api.md) | OpenAI backend uses the Responses API | Accepted |
| [0011](0011-conversation-relationships.md) | Conversation relationships and delegated-session authorisation | Accepted |
| [0012](0012-message-edit-and-delete.md) | Message edit and delete — deferred truncation and a single editing surface | Accepted |
| [0013](0013-filesystem-transform-and-bounds.md) | Filesystem transforms, binary content, context-window bounds, and transform symmetry | Superseded by ADR-0024 (bounds only) |
| [0014](0014-multiple-instances-and-mindspaces.md) | Multiple instances and multiple mindspaces | Accepted |
| [0015](0015-interruptible-tool-waits.md) | Interruptible tool waits | Accepted |
| [0016](0016-http-access-allowlist.md) | HTTP access allowlist for read-only requests | Accepted |
| [0017](0017-interaction-log-storage.md) | Interaction log storage — append-only segments, no truncation | Accepted |
| [0018](0018-file-change-journal.md) | File change journal — reversible file mutations inside the mindspace | Accepted |
| [0019](0019-conversation-identity.md) | Conversation identity — a UUID in the transcript, distinct from its path | Accepted |
| [0020](0020-terminal-command-effects.md) | Terminal command effects — checkpointing the mindspace so a restore covers them | Accepted |
| [0021](0021-one-home-per-removal.md) | One home per removal — the trash keeps conversations, the journal keeps everything else | Accepted |
| [0022](0022-turn-scoped-file-change-approval.md) | A turn-scoped standing approval for journalled file changes | Accepted |
| [0023](0023-journalling-a-creation.md) | Journalling a creation, so a directory can be reversed | Accepted |
| [0024](0024-two-bounds-context-and-load.md) | Two bounds — context and load | Accepted |
| [0025](0025-editor-writes-are-file-writes.md) | An editor write is a file write | Accepted |
| [0026](0026-backend-creates-context-models.md) | The backend creates context models; a frontend attaches views to them | Accepted |
| [0027](0027-backend-server-web-client-tauri.md) | A second frontend — a backend server, one web client, and a Tauri shell | Proposed |
| [0028](0028-electron-desktop-shell.md) | Electron as the desktop shell for the second frontend | Proposed |
| [0029](0029-monaco-code-editor.md) | Monaco as the second frontend's code editor | Proposed |
