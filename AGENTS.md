# AGENTS.md - Humbug Project Structure

## Overview

Humbug is a platform for human-AI collaboration, written in Python. This document describes how AI agents should navigate the codebase.

## Architecture decisions

Significant architectural and design decisions are recorded as ADRs in [`docs/adr/`](docs/adr/README.md), which holds the definitive index and the conventions for writing new ADRs.
Consult it before proposing changes that touch established decisions.

## Tool use

- If you want to use the terminal you will require user authorization every time you send keystrokes.  If you load files into
  an editor tab, however, you don't.  If you just want to do a simple search of a file then consider using the editor
  tabs.  They can get pretty cluttered though so if you don't need the tab again then close it.
- If you open a terminal it will automatically be in the root of the mindspace directory.  Don't change directory unless
  you want to be somewhere else.
- Terminals will not open with a python virtual environment by default.  The venv is at `venv/` in the mindspace root.
- Do not pipe pytest output through `grep` or other filtering tools.  pytest interleaves progress dots on stderr with
  summary lines on stdout, so filtering mangles the output and hides the pass/fail counts.  Run pytest with no flags
  and pipe through `tail` only if the output is too long to read in full:
  ```bash
  python -m pytest tests/src/menai_ai_tool/ 2>&1 | tail -10
  ```

## Menai C VM binary

- Menai is installed from [PyPI](https://pypi.org/project/menai/) as a dependency of Humbug (`pip install menai`).
- Pre-built wheels include the C VM binary for all supported platforms (Linux, macOS, and Windows on x86_64 and ARM64,
  Python 3.10–3.14), so no separate clone, build, or download step is needed.
- Humbug's `pyproject.toml` does not pin a version, so `pip install` always fetches the latest version from PyPI.
- For local development on Menai itself, clone the [menai repository](https://github.com/m6r-ai/menai) and install
  it as an editable dependency: `pip install -e /path/to/menai`.

## App builds

- GitHub Actions builds and packages the desktop app for macOS, Windows, and Linux via manual trigger
  only (see `.github/workflows/build-app.yml`).
- The workflow installs menai from PyPI (including the pre-built C VM) via `pip install menai`.
- macOS produces a signed/notarized `.dmg`, Windows produces an `.exe` installer via Inno Setup,
  and Linux produces an `.AppImage` for x86_64 and ARM64 via `build-appimage.sh`.

## Code quality

- Before considering any code change complete, run the full suite of static analysis tools:
  ```bash
  source venv/bin/activate && python -m tools.code_checker
  ```
  All checks must pass cleanly before the work is done.

## Documentation

Humbug has two user-facing documents. `docs/user-manual/` explains the interface, and `README.md`
explains what the project offers. A capability either one fails to describe is one the user has to
discover by accident, so document it.

### User manual

- A change that alters what the user sees or can do — a new sidebar panel, tab type, menu action,
  keyboard shortcut, settings page or setting, approval behaviour, AI tool, or storage location —
  must update the matching chapter in the same change that introduces it.
- Adding a chapter means three edits: create the file, add it to the numbered list in
  `docs/user-manual/index.md`, and update the `Previous`/`Next` footers of the chapters it now sits
  between. The manual is a chain, and a missing link breaks navigation from both sides.
- `docs/user-manual/README.md` maps each chapter to the code it documents. Use it to find the
  chapter a change affects, and update it when chapters are added or removed.
- Describe behaviour as the user experiences it, not as the code implements it. Do not enumerate
  model names, releases, or other facts that change without the manual changing.
- Where a feature has limits, say so plainly. Humbug's users are asked to trust it with their
  work; documentation that overstates what a feature can do is worse than documentation that is
  unflattering. The Journal and Trash chapters are the pattern to follow.

### `README.md`

`README.md` is the project's front page: the first thing a prospective user or contributor reads,
and the only description of Humbug many of them will see. It is an overview rather than a changelog,
so most changes leave it untouched, but a change that alters something the README states updates it
in the same change that invalidates it. The rule above about not overstating what a feature can do
applies here too: the README argues for Humbug, and its argument has to be true.

What goes stale fastest:

- **The capability list.** The bullets describing what Humbug's tools enable — git queries, HTTP
  access under allow and deny lists, document conversion, UI orchestration and the rest — mirror the
  registered AI tools. A new tool, or a new operation on an existing one, belongs there.
- **The AI backends.** The provider list is stated in `README.md` and again in `blueprint.md`, and
  `src/ai/` decides it. Adding or dropping a backend means editing both.
- **The desktop description.** The sidebar panels and tab types are enumerated in "The desktop GUI"
  and named again in "Rich user interactions"; `src/desktop/sidebar_manager/` and
  `src/desktop/tab_manager/` decide them.
- **The dependency counts.** "Only 3 third party runtime dependencies" appears twice, beside the
  named list (PySide6, qasync, certifi). A change to `pyproject.toml` invalidates both.
- **The installation steps.** They quote the `pip install` command, the launch command, and the
  supported Python versions, all of which come from `pyproject.toml`.

## Code generation

- Do not write lengthy file-level docstrings.  These go stale very fast as the code evolves.
- Do not add comments marking blocks of functionality within files.  Functions, classes, etc., have docstrings so we have
  everything we need anyway and these sorts of delimeter comments simply add clutter to the code.
- If you are writing tests, the tests must reflect the correct and desired behaviour.  NEVER write or patch a test to
  mask broken implementation logic.  If the logic is wrong then a test must fail.
- Test docstrings must describe the expected correct behaviour only.  They must not reference previously broken
  behaviour, historical bugs, or implementation details of past fixes.  A test is a specification, not a changelog.
- Do not write block comments using lines of dashes.  E.g. never do this:
  ```python
  # -----------------------------------------------------------
  # This is a block level comment because I like wasting tokens
  # -----------------------------------------------------------
  ```
  Functions/methods have doc strings and we don't need comments about grouping of things because they go stale.
- We use modern Python, so never use `Optional`, always use `type | None`.
- Never use `Union[X, Y]`; always use the modern `X | Y` syntax.
- Never import legacy typing aliases.  Use builtins (`dict`, `list`, `set`, `tuple`, `type`,
  `frozenset`) or `collections.abc` (`Callable`, `Awaitable`, `AsyncGenerator`, `Generator`,
  `Iterator`, `Sequence`, `Coroutine`) instead of `typing.Dict`, `typing.List`, etc.
- Do not use `@property`.  Simple getter methods (e.g. `def foo(self) -> T:`) are used instead.
- Do not pad-align `=` signs in consecutive assignment statements.  Each assignment should have a single space before
  the `=`, regardless of surrounding assignments.
- Never use `QTimer.singleShot()` in Qt desktop code.  It creates an unparented timer that keeps a
  Python reference to its callable, so the callback can fire after the target widget's C++ object has
  been deleted (a `RuntimeError: libshiboken` crash).  Instead create an instance timer parented to the
  widget — `self._timer = QTimer(self)`, `setSingleShot(True)`, connect `timeout` to the handler, and
  call `start(delay)` — so Qt destroys it with the widget and a pending callback can never fire after
  teardown.  See `conversation_widget.py` (`_sticky_update_timer`, `_re_enable_updates_timer`) for the
  established pattern.
- Put a blank line after any code block.  If the code dedents then there should be a blank line before it.
- Multi-line docstrings must have the opening `"""` and closing `"""` on their own lines, with no other text.
- These and other style rules are enforced by the style checker pylint plugin (`tools/style_checker/`), which runs
  automatically as part of `python -m tools.code_checker`.

## YAGNI (You Aren't Gonna Need It)

Humbug strongly follows the YAGNI principle.  If there is no clear reason for a feature, method, or helper to exist,
it should not be added.

- Every method, function, class, and module must be used somewhere in the codebase.  If code cannot be reached at
  runtime in Humbug or its supporting tools, remove it.
- Do not add speculative helper functions, convenience methods, or abstraction layers that are not called by real
  code.  "It might be useful someday" is not a valid reason.
- When restructuring or refactoring, remove any code that is no longer called rather than leaving it in place.

## Code restructuring

- When restructuring or rewriting code you MUST NOT remove comments.  If a comment is likely or definitely wrong then draw the
  user's attention to it and seek advice.

## Top-Level structure

```text
humbug/
├── client/                 # The Electron window for `python -m ui` (TypeScript)
├── docs/                   # Documentation
├── icons/                  # Application icons
├── menai-lib/              # Reusable Menai library modules for this mindspace
├── src/                    # Main source code
├── tests/                  # Test suite
├── tools/                  # Development and analysis tools
└── pyproject.toml          # Python project configuration
```

## `src/` Directory

### `src/ai/`
Multi-backend AI conversation system.

**Backend subdirectories:**
- `anthropic/` - Claude models
- `deepseek/` - DeepSeek models
- `google/` - Gemini models
- `mistral/` - Mistral models
- `ollama/` - Local Ollama models
- `openai/` - GPT models
- `vllm/` - vLLM server integration
- `xai/` - xAI (Grok) models
- `zai/` - Z.ai models

### `src/ai_tool/`
Core framework for AI tools and capabilities (base classes, manager, definitions, exceptions).

Every authorization request carries an `AIToolApprovalKind` saying what the request would change:
`STANDARD`, or `MINDSPACE_FILE_CHANGE` for one whose whole effect the change journal records.  A
tool classifies its own requests, because only it knows the paths it resolved, but it never decides
whether the classification matters: `AIConversation` holds the user's turn-scoped standing
approval and is the only thing that can resolve a request without asking.  See ADR-0022.

### `src/ai_tool_setup/`
The one definition of the AI tool set: `register_ai_tools(mindspace, get_user_settings)`
registers every tool with `AIToolManager`, together with the path resolver the filesystem
and document converter tools use and the access lists built from the user's settings.  The
filesystem denylist always gains the open mindspace's `.humbug/**`.  Every front-end calls
this rather than registering tools itself, so a new tool, or a change to an access rule, is
made once.  A new tool is added here, and to the README's capability list.  The AI system
prompt is defined here too (`set_ai_system_prompt`), for the same reason.

### `src/ai_transcript_conversation/`
AI transcript and conversation support.

### `src/clock_ai_tool/`
AI tool implementation for date/time operations.

### `src/context/`
Registry infrastructure for tracking open contexts within a mindspace.
The registry is the source of truth for mindspace layout (which contexts are
open, their column, position, and focus) and serialises session state.  Each
context model supplies its own content state via `save_content_state`; the
frontend supplies view state as an opaque blob.  See ADR-0008.

A context type with a model factory (`register_model_factory`) gets its model from the
registry: the factory runs as the context opens, before `OPENED`, with the opener's
`parameters`, and on restore with the saved content state, so the model exists with or
without a frontend.  A frontend attaches its view to that model and detaches it when the
view goes away.  A factory registered with a `release` function holds live resources,
such as a terminal's process; the registry releases them when the context closes or the
registry is cleared, never when a view goes away.  See ADR-0026.

### `src/context_model_setup/`
The one definition of how context models are built: `register_model_factories(mindspace,
on_terminal_activity)` gives the mindspace's registry each context type's factory.  The
callback is the front-end's hook for terminal input and output, which the desktop uses to
trigger the change poller.  Every front-end calls this, as it calls
`register_ai_tools`, so a context type moved to a factory is moved for all of them.

### `src/conversation_ai_tool/`
AI tool implementation for conversation tab operations (read, search, navigate messages).

### `src/conversation_context/`
Context model for open conversation tabs (`ConversationContext`).  `create_conversation_context`
is the conversation type's model factory: it adopts a conversation created before it was
opened (a fork, a delegated child, or one given settings by the shell or system tool),
passed as the `transcript` open parameter, and otherwise reads the transcript at the path,
starting from the default settings.  On restore it applies the settings saved with the
session.  `ConversationContextView` is what a frontend implements to be attached as a
conversation's view.

`ConversationContext` is also what every frontend acts through when the user sends a prompt,
answers a tool approval, interrupts a tool's wait, retries a failed turn or cancels a turn, and it records the
conversation's activity in the interaction log (prompts, responses, tool approvals, failures)
for as long as the context is open, whether or not a view shows it.  A frontend must not call
the transcript's `submit_message`, `approve_pending_tool_calls`, `retry_last_request` and the like directly, or
those actions would go unrecorded.  The log is written through a function the factory is given
(`context_model_setup.conversation_interaction_log`), because `mindspace` depends on this
module.  `is_displayable` is the one rule for which messages a conversation view shows.

### `src/conversation_dag/`
Frontend-agnostic DAG model of the conversation files in a mindspace conversations
directory (`ConversationDag`). Tracks delegation edges (from each child's parent
metadata) and inferred fork edges (from message IDs shared across files), and
resolves parent/child relationships. Pure and Qt-free; the desktop conversation
sidebar wraps it with file-watching and signals, and the delegate AI tool uses it
to enforce session ownership.

### `src/delegate_ai_tool/`
AI tool implementation for task delegation to child AI instances. Contains the backend
logic (conversation creation, session management, persistence, completion handling) and
the `DelegateAIListener` protocol for frontend integration. GUI wiring lives in `src/desktop/`.
Enforces that a delegated session may only be resumed by the conversation that delegated it.

### `src/desktop/`
Qt desktop front-end for Humbug. This is the graphical desktop application built on top of
the front-end-agnostic modules (`mindspace`, the `*_context` modules, `ai`, the `*_ai_tool`
modules, etc.). It is one of potentially several front-ends (e.g. a future CLI).

**Subdirectories:**
- `journal_sidebar/` - Journal panel: lists the mutations recorded in the change
  journal and reverses them
- `conversation_sidebar/` - Conversations panel implementation
- `conversation_tab/` - Conversation tab implementation
- `diff_tab/` - Diff tab implementation
- `editor_tab/` - Editor tab implementation
- `file_sidebar/` - Files panel implementation
- `file_watcher/` - Singleton file/directory polling service: drives
  `file_watcher.FileChangeTracker` from a Qt timer that runs only while something is watched
- `icons/` - Application icon pack
- `language/` - Localization support
- `log_tab/` - Log tab implementation
- `markdown/` - Markdown and code rendering stack
- `mindspace/` - Qt-facing mindspace singleton (`MindspaceManager`, which wraps
  `mindspace.MindspaceSession` with Qt signals), directory tracking, the VCS poller's Qt
  wrapper, and mindspace folder management
- `preview_sidebar/` - Preview panel implementation
- `preview_tab/` - Preview tab implementation
- `search_sidebar/` - Search panel implementation
- `settings/` - Application and user settings UI widgets
- `shell_tab/` - Shell tab implementation
- `sidebar/` - Shared sidebar component infrastructure (breadcrumbs, tree views, delegates, pane styles) used by individual `*_sidebar/` panels
- `sidebar_manager/` - Sidebar manager: generic sidebar container with panel registration
- `tab/` - Abstract tab contract, including the view-state and migration-state contracts
- `tab_manager/` - Tab manager: generic tab container with context factory registration and session restore
- `terminal_tab/` - Terminal tab implementation
- `trash_sidebar/` - Trash panel: lists deleted conversations and restores or destroys
  them
- `user/` - Qt-facing user management: the settings singleton (`UserManager`) that
  wraps `user.UserSettingsStore`, re-emits its changes as a Qt signal and gives it the
  desktop `FileWatcher` to watch with, and launching a second instance with the same
  configuration (`LaunchContext`)
- `vcs_sidebar/` - VCS/diff panel implementation
- `widgets/` - Reusable Qt widgets

### `src/diff/`
Unified diff parsing and application with fuzzy matching.

### `src/diff_context/`
Context model for open diff tabs (`DiffContext`), the sources a diff is loaded from
(`GitWorkingTreeDiffSource`, `JournalDiffSource`), and the row model a diff view is
built from (`DiffRow`, `DiffViewBuilder`).  No Qt dependencies.
`create_diff_context` is the diff type's model factory, and `DiffContextView` is what a
frontend implements to be attached as a diff's view.  `load_diff` builds the rows a view
shows, or the message it shows instead; every frontend loads a diff through it.

### `src/document_converter_ai_tool/`
AI tool implementation for converting documents between supported formats (e.g. Markdown ↔ DOCX).
Both input and output paths must be inside the mindspace. Write operations require user authorization
and are audit-logged. Conversion pipelines are built on `src/markdown_/` and `src/docx/`.

### `src/document_ir`
Abstract document IR.

### `src/docx/`
DOCX file handling support, including converting to/from a DOCX AST.

### `src/editor_ai_tool/`
AI tool implementation for editor tab operations (read, search, navigate, change).
`apply_diff` and `transform` write the file as part of the operation, so the approval the user
answers is the file change and the buffer is never a separate persistence step.  A refused or
failed write is undone in the buffer.  See ADR-0025.

### `src/editor_context/`
Context model for open editor tabs (`EditorContext`, `EditorDiffApplier`).  The model owns
the document a view edits: `create_editor_context` reads it from the file, or takes the
`content` open parameter for text that is not on disk, such as an earlier version.
`EditorContext.write_to_file` is the one place an editor's content reaches its file, and
it records the write in the change journal, so a save made with no tab open is recorded
like any other.  With a view attached, edits and saves go through the view, so they join
its undo history and file watching; `EditorContextView` is what a frontend implements.

### `src/file_watcher/`
Front-end-agnostic file and directory change detection (`FileChangeTracker`).  It polls
modification times and directory listings rather than using OS notifications, so it
works on network filesystems and needs only the standard library.  Each
(path, callback) registration keeps its own baseline.  It has no clock of its own: the
front-end calls `poll()` and is told through `on_active_changed` when there is anything
to poll for.

### `src/filesystem_ai_tool/`
AI tool implementation for file operations.

### `src/git/`
Lightweight, GUI-free tools for git operations. Provides repository discovery (including
mindspace-bounded resolution), status, diff, log, branch, file-at-ref, and changed-files-at-ref queries. No GUI
dependencies. Used by the VCS sidebar, diff tabs, and the git AI tool.

`GitStatusPoller` keeps a mindspace's working-tree status current on the asyncio event loop: git
runs on the executor, a 10-second timer catches edits, and the front-end's file watching function
(passed in) triggers an immediate poll when `.git/HEAD`, `.git/index` or the mindspace root
changes.  The desktop's `MindspaceVCSPoller` wraps it and re-emits its callbacks as Qt signals.

### `src/git_ai_tool/`
AI tool implementation for version control operations. Exposes read-only git operations
(status, diff, log, branch, show, stat) to the AI.

### `src/help_ai_tool/`
AI tool implementation for tool documentation.

### `src/http_ai_tool/`
AI tool implementation for HTTP operations, wrapping the `http_client` library.
Exposes GET, HEAD, POST, PUT, PATCH, DELETE, and download operations.
GET and HEAD are auto-approved when their URL matches the user's allowlist and does
not match the denylist; every other operation always prompts.  `HttpAccessSettings`
holds the master switch and the two lists.  Every redirect target is re-checked before
it is followed, so the client is used with `follow_redirects=False` for these methods.
See ADR-0016.

### `src/html_/`
HTML document processing. Includes a self-contained lexer and DOM-building parser
(no external dependencies), a plain-text extractor, and converters to/from the
`document_ir` intermediate representation. Supports HTML5 implied-close rules and
void elements. Used by the filesystem tool (transparent text extraction on read)
and the document converter tool (HTML ↔ other formats).

### `src/http_client/`
Async HTTP client built on the Python standard library (`asyncio` streams + `ssl`).
No external dependencies.  Provides `HttpClient` and `HttpResponse` with GET/HEAD/POST/PUT/PATCH/DELETE,
TLS, streaming, timeouts, redirect following, transparent gzip/deflate decompression,
HTTP CONNECT/SOCKS5 proxy tunneling, and a structured exception hierarchy.

### `src/json_store/`
Atomic JSON file helpers shared by the settings, the instance registry and the
mindspace's home config: reads that treat a missing or corrupt file as absent, writes
through a temporary file and rename, read-modify-write under a file lock, and a
non-blocking claim held for as long as a process keeps it (`acquire`, which is what marks
a mindspace as open).  Standard library only.

### `src/markdown_/`
Advanced markdown support, including converting to/from a markdown AST.
Includes `doc_ir_to_markdown.py` for serialising a doc_ir tree to Markdown text.

### `src/menai_ai_tool/`
AI tool implementation for Menai language execution and for running Menai test suites
(`*.test.menai`) from the mindspace.

### `src/mindspace/`
Front-end-agnostic mindspace model. Manages the mindspace path, settings, search,
interactions log, the context registry, and the conversations directory (`.humbug/conversations/`).
Conversations are migrated from the legacy `conversations/` root directory on open.
No Qt or GUI dependencies.

`MindspaceSession` is a process's hold on the mindspace it has open, and is what a
front-end opens and closes a mindspace through.  It owns the `Mindspace` model, the
exclusive claim (a `json_store.acquire` lock under `.humbug/`) that refuses a mindspace
another instance already has open, the last and recently opened mindspaces in
`~/.humbug/mindspace.json` (merged on write so every instance's entries survive), and the
change poller.  Every front-end must open mindspaces through it, or two front-ends could
hold the same mindspace at once.  A front-end that is quitting calls `shut_down` rather than
`close_mindspace`, so the mindspace stays recorded as the last one opened.

The interaction log (`MindspaceInteractions`) is an append-only store of segmented JSON Lines
files under `.humbug/log/`, addressed by contiguous sequence numbers that start at 1.  It never
truncates, never rewrites and never deletes: segments rotate at a size threshold and that is the
only limit on the log.  Individual records are bounded in size and reads are bounded by the
caller.  See ADR-0017.

An entry that is part of a conversation's activity carries that conversation in the record's
structured context, keyed `conversation` and holding the conversation's mindspace-relative
transcript path.  Anything writing an entry while acting for a conversation must attribute it
with `Mindspace.add_interaction(..., context=Mindspace.conversation_log_context(requester))`,
where `requester` is the conversation the entry belongs to, rather than embedding the identifier
in the content text.

`Mindspace.resolve_tool_path()` is the single mechanism every AI tool must use to
resolve a path argument.  It enforces the mindspace boundary and rejects paths inside
the `.humbug/` directory (via `Mindspace.is_humbug_path()`), resolving symlinks on both
the target and the mindspace root.  Do not re-implement this check in individual tools;
delegate to it.  The separate `Mindspace.get_mindspace_relative_path()` is for internal
use only and does not apply the `.humbug/` exclusion.

The change journal (`file_journal.py`, `journal_entry.py`, `journal_index.py`,
`journal_blob_store.py`, `journal_reversal.py`) records the pre-image of every file
mutation made through Humbug so that it can be reversed; see ADR-0018.  It is a
different store from the interaction log, with the opposite retention rule: the log is
never truncated, while journal blobs are reclaimed by `FileJournal.purge_before()`.
Writers record before they mutate and call `FileJournal.void_entries()` if the mutation
then fails, so the journal never claims a change that did not happen.  A new writer
joins by calling the same `record_*` helpers; do not give it its own capture policy.

The journal is the only capture for a removal of mindspace content, and the trash is the
only one for a conversation: a transcript lives under `.humbug/`, which the journal never
covers.  `Mindspace.remove_path()` is the single entry point a removal takes, for the AI's
filesystem tool and for the desktop panels alike, and it decides between the two with
`Mindspace.journal_target()`.  Do not add a second removal path, or a second place for
removed content to survive; see ADR-0021.  A conversation, or an empty conversations folder,
is moved to the trash with `Mindspace.move_to_trash()`, which every front-end's Conversations
panel uses.

`Mindspace.journalled_path()` is the same scope test without the journal itself, and it is what
an AI tool calls to classify a request as a change the journal will record.  That classification
is what a user's turn-scoped standing approval covers, so a write the journal will not record
belongs to `AIToolApprovalKind.STANDARD` and keeps asking; see ADR-0022.  Unlike `journal_target`,
it resolves symlinks, so a path reached through a link that lands outside the mindspace is not
reported as covered.

A creation is recorded with `FileJournal.record_creation()`, which writes an entry with no
pre-image and says whether the path will hold a directory.  That is what lets reversal remove what
a creation made rather than unlink it, and it is why a folder creation is a journalled change like
any other; see ADR-0023.  Reversal removes a created directory only when it is empty and orders
paths deepest-first, so a folder created with its parents unwinds from the inside out.

The change watcher (`mindspace_change_watcher.py`, `mindspace_tree_scanner.py`) compares
successive metadata walks of the tree and reports the files that changed without a
journal entry to account for them; see ADR-0020.  A detected change is recorded as an
ordinary journal entry with the actor `unattributed`, carrying the digests before and
after, so it is reversible by the existing reversal path and needs no separate store.
A checkpoint's stored content is the pre-image of the interval that follows it.  The
baseline is a file under `.humbug/watch/`, which is what makes a change made while
Humbug was closed reportable at the next open, and it is written on the assumption that
only one instance has a mindspace open.  A checkpoint never names a command, an actor
or a process as the cause of a change.

Checkpoints are taken by `MindspaceChangePoller`, on the asyncio event loop: on the
watcher's interval, and whenever a front-end calls `trigger()` (the desktop does so on
terminal input and output).  The walk runs on the executor and the journal write on the
loop's thread, and two walks never run at once.  The desktop's `MindspaceManager` owns
the one poller and exposes it as `change_poller()`.

What the walk covers is a per-mindspace setting (`changes.prunedPaths`, edited on the
Changes page of the settings dialog) rather than a constant.
`mindspace_scan_pruned_paths.scan_pruned_paths()` normalises a mindspace's list and
always adds `.git` and `.humbug`, because scanning `.humbug` would record the act of
watching as a change; it also refuses an entry that matches everything (`*`, `**`),
which the shared rule would accept and which would silently leave the change list
empty.  What an entry *means* is not decided here: it is
`path_matching.PathPatterns`, the same rule the filesystem tool's access lists use, so
an entry cannot mean two things in two places.  Do not re-test entries anywhere else.
`DEFAULT_SCAN_PRUNED_PATHS` is only the default a new mindspace starts from.  Because a
walk with a different set sees different files, the baseline records the set it was
taken with, and a baseline whose set no longer matches is discarded rather than read:
otherwise the files under a newly ignored path would be reported as removals that never
happened.

A view that lists entries should hold them and ask `entries_from(sequence, limit)` for
what has been added since, rather than calling `all_entries()` again: the index skips
segments older than the requested sequence and reads only the tail of the newest one,
which is the difference between a listing that can stay open and one that cannot.  A
purge or a cancellation invalidates what the view holds, so both must reload.

An outside-boundary path raises `MindspaceError`; a `.humbug/` path raises
`MindspaceHumbugPathError` (a subclass).  The distinction matters to the filesystem
tool, which offers outside-boundary paths to the user for external approval but must
reject `.humbug/` paths outright.  As defence in depth, `_get_filesystem_access_settings`
also appends the current mindspace's `.humbug/**` to the effective denylist, so such a
path is denied by the same always-deny mechanism as `~/.ssh/**`.

### `src/path_matching/`
Matching of a path against a list of glob entries, shared by the filesystem tool's file
access lists and the change scanner (`PathPatterns`).  One implementation, deliberately:
an entry the user writes must not mean one thing in an access list and another in the
tree being watched.  The rule is the access lists' existing one — `fnmatch` over the
whole path, `Path.match` over trailing components, and `/**` extending an entry to the
base and what is below it — and the module's own docstring states its consequences.  A
literal entry is matched by comparing components rather than by running the glob tests,
which is the same answer worked out in advance and is what keeps a scan of every file
affordable; an entry containing a wildcard goes through the tests themselves.

### `src/pdf/`
Pure-Python PDF text extraction (stdlib only). Parses PDF structure, decodes streams
(FlateDecode, ASCII85Decode, ASCIIHexDecode), and extracts text from content streams.
Public API: `parse(data: bytes) -> PDFDocument` and `extract_text(doc: PDFDocument) -> str`.

### `src/preview_ai_tool/`
AI tool implementation for preview tab operations (search, scroll).

### `src/preview_context/`
Context model for open preview tabs (`PreviewContext`) and the reader that builds a
preview's content for a file or directory (`PreviewContent`).  The model owns the content:
it reads it when first needed and again whenever a view reloads it, so the AI searches
what the tab shows.  `create_preview_context` is the preview type's model factory, and
`PreviewContextView` is what a frontend implements to be attached as a preview's view.
`follow_preview_link` is what every frontend does when the user follows a link in a
preview: it opens, or focuses, a preview of the path the link names, and leaves an
external link to the frontend.

### `src/quick_switcher/`
The Quick Switcher's rules for `python -m ui`: gathering the open tabs, conversations and files it
offers (`build_quick_switcher_entries`), the fuzzy score (`fuzzy_match_score`), and ranking them
against what the user has typed, with its `>`, `@`, `:line` and `file:line` forms
(`filter_quick_switcher_entries`).  They follow the Qt desktop's switcher
(`src/desktop/quick_switcher/`), which keeps its own copy, since the Qt application is not changed
for the new UI.  No Qt dependencies.

### `src/syntax/`
Language-specific syntax highlighting system.  `TOKEN_STYLES` is the one table of which style
each kind of token is coloured in; each front-end turns a style number into its theme's colour.

**Language subdirectories:**
- `bash/`, `batch/`, `c/`, `cpp/`, `csharp/`, `css/`, `diff/`, `go/`, `html/`, `java/`
- `javascript/`, `json/`, `kotlin/`, `lua/`, `markdown/`, `menai/`, `metaphor/`, `move/`
- `pascal/`, `python/`, `rust/`, `scheme/`, `solidity/`, `swift/`, `text/`, `toml/`, `typescript/`, `xml/`, `yaml/`

### `src/system_ai_tool/`
AI tool implementation for system/mindspace operations (tab lifecycle, layout,
system info). Moved from `src/desktop/` to make it frontend-agnostic.

### `src/terminal/`
Cross-platform terminal emulator with Unix and Windows implementations.

### `src/terminal_ai_tool/`
AI tool implementation for terminal tab operations (read, write, status).

### `src/terminal_context/`
Context model for open terminal tabs (`TerminalContext`).  The model owns the terminal's
process and emulator state and runs the loop that reads the process's output into that
state, so a terminal runs whether or not a view shows it, and a column move only moves the
view.  `create_terminal_context` is the terminal type's model factory; the process is
terminated when the context closes.  `TerminalContextView` is what a frontend implements
to be told about new output.  Input is written to the process in the order `write_input`
was given it, by one task at a time, so keys that arrive together never overtake each other.

### `src/ui/`
The backend server for the second frontend (ADR-0027), run with `python -m ui [mindspace]`.
It opens a mindspace through `MindspaceSession`, registers the AI tools and model factories
as the Qt desktop does, restores the saved contexts, and serves them to one client at a
time over a WebSocket (`ui_server.py`, with the protocol's framing in `websocket.py`,
written on the standard library).  It listens only on the loopback interface, and a
connection must present the token printed in the URL on startup; the request line is never
logged because it carries the token.  The client is sent the layout of the open contexts on
connecting and whenever it changes.  No Qt dependencies.

The client says which contexts it is showing (a `show` message naming them all), and the
server attaches a remote view to each of their models and detaches it when the context is
no longer shown, closes, or the client goes; a model therefore has a view only while the
window shows it, as ADR-0026 intends.  A remote view implements the model's view protocol
by sending the window messages, and sends what the window needs to draw the context: so
far diffs (`remote_diff_view.py`, the two versions compared, rebuilt from `load_diff`'s rows and
each coloured as an editor would be, for the window to diff and draw; a journal diff's path is
kept within the mindspace's path as opened, which the journal compares it with), previews
(`remote_preview_view.py`), each resent when a file it was built from changes, and conversations (`remote_conversation_view.py`), sent
whole when shown and then message by message as they are added, streamed or completed,
with the turn's state (in progress, a tool call awaiting approval, a tool's wait, whether a
failed turn can be retried, the model in use).  The window acts on a conversation with a
`conversation_action` message, which the server carries out through the `ConversationContext`;
after a retry the whole conversation is sent again, without the failed attempt.  A
conversation's settings are offered as `conversation_settings.py` works them out: the models
whose backend is configured, each with what it supports, so the window decides nothing about
models; settings the window sends back are refused unless they are among those offered.  Editors (`remote_editor_view.py`) keep the
model's document as the text: the window sends each edit as a range and its replacement,
counted in characters, against a version number; a change that starts on the server (an
AI's diff, the file changing on disk) is sent as the whole text with a new version, and an
edit made to an older version is dropped.  Saving goes through `EditorContext.write_to_file`,
so the change journal records it.  An editor's text is coloured on the server with Humbug's
own parsers (`code_highlighter.py`), which colour again after a change only from the first
changed line until a line starts from the parser state it started from before; the window
is sent the changed lines' colours as a splice (`editor_highlight`).  Terminals (`remote_terminal_view.py`) keep the emulator on
the server and send the window the lines that changed, at most once a frame, as runs of
characters that look the same; a line in the history never changes, so it is sent once, and
a history trimmed from the front is sent as a count of lines to drop.  The window sends keys
as the browser names them, and `terminal_keys.py` turns them into the bytes the Qt terminal
sends, following the program's cursor-key mode.  Markdown is parsed on the server with Humbug's own
parser and sent as a tree of nodes (`markdown_tree.py`), so the window adds no Markdown
library and draws the same structure the Qt desktop does.  A code block in a language Humbug
colours carries its colours, from the same highlighter as an editor's text.  `UIFileWatcher` gives the
shared `FileChangeTracker` a clock on the event loop.

The server also answers `GET /image?token=…&path=…` with an image file for a preview.  It
serves only files with an image extension, and resolves the path with
`Mindspace.resolve_tool_path`, so nothing outside the mindspace or under `.humbug/` is ever
served.  The window never fetches web images itself.

A web link the user follows in a preview or a conversation is opened in the system's browser
by the server, which is on the window's machine while it listens only on loopback.  Only
`http` and `https` links are opened; any other scheme could start whatever program the system
has registered for it.  A link with no context (About's) is only ever opened as a web link.

The window manages its tabs by asking the server, which applies the Qt desktop's tab manager's
rules (`ui_tabs.py`): a tab the user opens goes in the focused tab's column and is focused; a
tab another context opens (an AI's, say) goes in the column beside it and takes no focus;
opening a tab closes the ephemeral tab in its column; an ephemeral tab that is changed, kept or
moved becomes permanent; and a column left empty is removed.  The rules react to registry
events, so they hold however a tab was opened.  A file opens as the Files panel opens it (a
preview for a folder or an image, otherwise an editor), and a file already open is brought
forward.  Closing a tab that would lose unsaved changes or stop a responding conversation is
not done at once: the server sends `confirm_close`, and the window asks again with the user's
answer; a save that fails leaves the tab open.  The tab each column shows is what the session
saves as that column's current tab.  The View menu's column and tab arrangements (split, merge
and swap a column, move a tab within its column) are `arrange_tab`, done by `UITabs.arrange`
through the registry; merging a column right is done as its right neighbour merging left,
because the registry's `merge_column` cannot merge right.  The Files panel asks for the folders it has open
(`list_folders`), and the server sends each one's entries (`folder_listing.py`), again whenever
they change; nothing outside the mindspace, and never `.humbug`, is listed.  The layout names
each tab's file as the panel names it (`mindspace_file`, resolved as a folder is listed), so the
panel can mark the focused tab's file without working out paths itself.  The layout also
carries Humbug's version, which About shows.

The server runs with or without a mindspace open, and the window can switch between them: the
layout names the open mindspace (`""` for none) and the colours the user's theme asks for
(`window_theme.py`: light, dark, or the system's; the window has the default palettes only).
The backend is reached through the `UIHost` protocol, which `UIBackend` implements.  The window
lists the recent mindspaces and browses folders to find one (`folder_browser.py`, which lists
only folders, anywhere on the machine, since a mindspace may be anywhere); a folder that is not
a mindspace is made one only after the window asks the user (`not_a_mindspace`).  Nothing is
closed while an editor has unsaved changes or a conversation is responding; if the new
mindspace cannot be opened, the previous one is opened again.  A change to the user's settings,
including one another instance makes, resends the layout, the folders and the conversations.

The window names the sidebar panel it shows (`panel`), and the server keeps only that one
current: the Conversations panel (`conversation_panel.py`, from `ConversationDag`, with
delegated conversations beneath their parents), the Version Control panel (`vcs_panel.py`, from
the shared `GitStatusPoller`), and the Journal panel (`journal_panel.py`, the newest 500 entries,
read incrementally with `entries_from`, and the view, compare, revert and
restore actions, which confirm with the window first), and the Trash panel (`trash_panel.py`,
which opens a trashed conversation, restores an item, and deletes one forever or empties the
trash after the window confirms; a tab follows a restored conversation and closes with a
destroyed one).  Search (`search_results.py`) runs the
shared `MindspaceSearchEngine` on the executor; a result opens its file or conversation, and the
server moves the tab to the match once the window shows it, since a model with no view cannot
move; in an editor, the match is found again in the line as it is then (`match_span`) and selected
(`editor_select`).  The Conversations panel's pinning, renaming, duplicating, deleting and new
folders are carried out by `conversation_actions.py`, on paths inside the conversations folder
only; deleting moves to the trash, taking the conversations delegated from the deleted one, and
the window confirms first with their names.  The Files panel's new files and folders, renames,
duplicates and deletions are carried out by `file_actions.py`, on paths resolved with
`Mindspace.resolve_tool_path`, so never outside the mindspace or in `.humbug`.  Each is recorded
in the change journal before it is made, and the record cancelled if it fails, so the Journal
panel can undo it: a new folder as a creation, a new file as a write of its empty content, a
file's rename and duplicate as the Qt Files panel records them, and a deletion through
`Mindspace.remove_path`.  A file or folder dragged onto another folder is moved there (`move`),
recorded as a rename is; a folder's rename or move is not recorded.  Files and folders dragged
in from the system are copied into the folder they are dropped on (`copy_in`, by their full paths,
which only the window's shell can give), recorded as the creation of each folder and the write of
each file in one group, so one undo removes the copy; nothing is copied over what is there.  Deleting, moving, and a rename
that changes a file's extension are confirmed by the window first (`file_confirm`).  Undo is not
offered.  A rename or move gives the models of the tabs it moves their new path too
(`UITabs.follow_rename`), so an editor saves, and a conversation writes, where the file now is.

Files are attached to a conversation's next prompt with `attach` and `detach` conversation actions
(`attachments.py`): the paperclip's chosen file, or one dragged onto the prompt from the Files panel
or the system, anywhere on the machine as in the Qt desktop, but never under `.humbug`.  The server
reads the file when it is attached (a PDF's or Word document's text through `src/pdf` and
`src/docx`), asks the window first for one over 100KB (`attachment_confirm`), and sends what is
attached (`attachments`); sending the prompt stores each in the conversation's history, which the
prompt refers to, as the Qt conversation tab does, and a prompt may be only attachments.  Each
message names its attached files, and a prompt, reply or reasoning carries the Markdown it was
written in (`text`), which the window copies, saves and shares.  The actions on a message are
`message_actions.py`'s, sent as conversation actions naming the message: `fork` (a prompt's fork
holds what came before it, as the Qt desktop's does, and a reply's includes the reply; it opens in a
tab with the conversation's settings, named "… - fork" as Qt names it), `edit` (the prompt and its
files go back to the window, `conversation_edit`, and nothing is taken until the window sends the
prompt with `edit_from`, which cuts the conversation there first; `cancel_edit` drops the reloaded
files), `delete` (a prompt and everything after it) and `regenerate` (a reply's prompt sent again,
with its files, in place of the reply and what followed, which the Qt desktop offers only for a
failed turn).  Deleting, and asking again for a reply that is not the last, are confirmed by the
window first (`message_confirm`, counting the shown messages that would go).  The conversation is
sent whole again after it is cut.  The mindspace's prompt-markers setting is in the layout
(`prompt_markers`), and `set_prompt_markers` changes only it, as the Qt View menu's item does.  The
layout says whether the user has yet to see the tour (`tour_due`, from the onboarding tour settings
the Qt desktop keeps, so a tour seen in one is not shown again in the other), and `tour_done` records
that it was completed or skipped.  The
status bar is sent the mindspace's git branch and how many files have uncommitted changes
(`git_summary.py`, `git_summary`), from a git status poller of its own and the repository's HEAD.
A dragged tab is moved with `move_tab` and a `position` among its new column's tabs.

The Quick Switcher (`quick_switch.py`) gathers its entries when the window opens it and ranks each
query with `src/quick_switcher`; the window sends the commands it can run then, and runs a command
or a `:line` itself.  Anything else picked must be among the entries last offered.  Open File and
Open Diff use it limited to files.  New File opens an untitled editor, and Save As
(`editor_save_as`) saves an editor to a path in the mindspace, confirming first
(`save_as_confirm`) before replacing a file.

The window's settings dialog offers the user settings it honours (`user_settings_form.py`): the
theme, the file order, file and network access with their lists, and each AI backend.  With a
mindspace open it also offers that mindspace's settings (`mindspace_settings_form.py`,
`get_mindspace_settings` and `set_mindspace_settings`): the model new conversations start with,
the AI tools enabled, the editor's indent, the diff's layout, the terminal's width, history and
closing, and the journal's interval and unwatched paths.  The values are checked against the
same limits the Qt dialog has, and every other mindspace setting is kept as it is.  The View
menu's Theme items change only the theme (`set_theme`).  An API key
is never sent to the window, only whether one is set; a key the window sends replaces it, an
empty one clears it, and none keeps it.  The custom theme's colours, saved themes and the theme in
use are changed with `set_colours` (`colours_from_window`, which checks each role and `#rrggbb`
colour); the layout carries the palette (`window_theme(theme, custom_colors)` and the colours) and
the font size and ligatures, and the window's colour picker (`client/src/colour-picker.ts`) uses
the roles, sections and presets copied from the Qt desktop (`client/src/palette-data.ts`).  A
backend's Test Connection, Update Models, Remove Fetched Models and Ollama's Pull Model are
`backend_action` (`backend_actions.py`), answered with `backend_status`; they use the backends'
own `test_connection`, `fetch_models` and `pull_model`, and the fetched-models cache the Qt
desktop keeps.  The Mindspace Log and Token Usage are `get_log`, `get_usage` and `reset_usage`
(`mindspace_reports.py`, whose `UsageRecorder` records each conversation's usage as the Qt
conversation tab does).  Open in New Window (`open_in_new_window`) starts another `python -m ui`
on a folder.  The Journal panel also views the version a change replaced and forgets changes
(`forget_through`, `forget_all`, purging the journal after the window confirms).  The Preview
panel is the Files panel opening previews.  Each conversation in the layout says whether it is
responding or waiting for an approval (`activity`), from `conversation_activity.py`, which follows
every open conversation's turns, shown or not, and resends the layout when one starts or ends; the
window's title bar counts them.  Settings are changed field by field
(`UserSettingsStore.update_settings_fields`), so a setting another instance changed meanwhile is
kept.

`python -m ui` opens the window app built from `client/` (`ui_window.py`), passing it the
server's address in the `HUMBUG_UI_URL` environment variable rather than on its command line,
and shuts the backend down when the window closes.  Closing the window or quitting asks the
server first (`quit`): if an editor has unsaved changes or a conversation is responding, the
window confirms with the user (`confirm_quit`), and can save every editor before quitting; a
save that fails stops the quit.  Once the server has quit, `__main__` closes the window.  It refuses to start if the window has not
been built.  With no mindspace to open, or one that cannot be opened, it starts with none, and
the window shows the mindspace picker (and, for a mindspace named on the command line, why it is not
open: most often that another Humbug window has it, which is said in those words), which cannot then be dismissed until one is chosen.

### `src/user/`
Front-end-agnostic user state: the store that loads and saves the global settings and
keeps the AI backends in step with them (`UserSettingsStore`, which reports changes
through a callback and reloads when another instance writes a newer revision, using
whatever file watching function the front-end passes to `start_watching`), the global
settings dataclass (`UserSettings`) and the values it holds (`ColorTheme`,
`LanguageCode`, `OnboardingTourStatus`, `UserFileSortOrder`), and the registry of
running instances (`InstanceRegistry`).  No Qt dependencies.

### `src/version/`
The single source of truth for the Humbug version number (`CURRENT_VERSION`).  The
desktop app, `system_ai_tool`'s `get_system_info`, `pyproject.toml` (via
`[tool.hatch.version]`) and the build scripts all read it from here, so bumping the
version is a one-line change in `src/version/version.py`.

## `client/` Directory

The window for `python -m ui` (ADR-0027, ADR-0028): a TypeScript page built with Vite, inside an
Electron shell (`electron/`).  It is the only place npm packages are used, and every one is pinned
in the committed lock file (`package-lock.json`); add one only when the client cannot do without
it.  No Humbug behaviour belongs here: the page draws what the server sends and asks the server
to act, and the shell's main process only opens the window, hands the page the server's address,
builds the menu bar, and turns closing the window, and Quit however it is asked for, into a
request to the page to quit.  A page that is not connected to Humbug cannot ask, so the window is
then closed at once.  `python -m ui` closes the window's input when Humbug has quit or is
stopping, and the window then closes without asking.

The page runs with no access to Node or Electron: it is isolated and sandboxed, served from the
build under the window's own `humbug:` scheme with a content security policy that lets it reach
only the server on the loopback interface, and it cannot navigate, open windows or be granted
permissions.  Its preload script gives it one thing, the server's address.  The shell gives the
window, and on a Mac the Dock, Humbug's icon, since Electron run from the build has its own.  The shell's logic that
can be tested without Electron (the menu bar's template, shortcuts as accelerators, the address
check and which file of the build a request names) is in `electron/shell.ts`.

The menu bar is defined once, in `src/menu.json`, which the page reads (`src/commands.ts`) and
the shell reads as it starts, so the two cannot disagree.  It has the Qt desktop's menus and shortcuts,
for the commands the window has, with Command as the modifier on a Mac and Control elsewhere;
a named slot stands for Electron's own items: `edit` (undo and the clipboard) and `zoom` on every
platform, with the clipboard's shortcuts left to the page except on a Mac so a terminal keeps
Control-C, and `app`, `fullscreen` and `window` for the items macOS expects, and for nothing
elsewhere.  A shortcut marked `bare` holds no Command or Control, as Qt's Alt+Down for Next
Message does.  Of the Qt desktop's menu items, the window does not have Humbug Shell, or Check for Updates.  It has no Close Window, whose Command-W would take the page's Close
Tab.  The shell tells the page which command was chosen (`__humbugCommand`), and cannot grey out
a command that cannot be done then: the page does nothing instead.  The page also runs a
shortcut it sees, before a tab's own keys, as in the Qt desktop, except when the command cannot
be done then; since which of the page and the menu bar sees a shortcut differs between
platforms, the menu bar's report of a command the page has just run is ignored
(`CommandRunner`).  Working in a tab's content makes it the focused tab, so a command acts on
the tab the user is working in.  A command may have its own Mac shortcut (`macShortcut`), with
`control` for the Control key, as Qt's "Meta" is.  An editor is Monaco (ADR-0029), with only its
editing features bundled: the server's colours reach it as semantic tokens (`src/monaco.ts`), a
change the server makes is applied as an edit so the user's undo survives it, and Find, Find and
Replace and Go to Line in an editor are Monaco's own.  A diff tab is Monaco's diff editor
(`src/diff-pane.ts`), side by side or inline as the mindspace's settings say until the user
switches it, with unchanged regions folded if the user asks.  Settings, a conversation's settings
and About open in a modal (`src/ui/modal.ts`; the settings dialog is `src/settings-dialog.ts`).
The Files panel's first row is the mindspace, it marks the focused tab's file and opens the
folders it is in, and it is a tree the arrow keys move through; a row is dragged onto a folder to
move it, or onto a conversation's prompt to attach it, and files dragged in from the system are
copied in.  A scroll the user asks for, such as a prompt marker's, Jump to Latest or a find
match, glides there (`src/motion.ts`), and a tab switched to or a sidebar panel chosen fades in.  A file's tab has the path to it above it
(`breadcrumbs` in `src/files.ts`), whose folders show themselves in the Files panel.  A tab is
dragged along its row or onto another column, and a row of tabs that does not fit lists them all
from a button at its end.  The View menu's Keyboard Shortcuts (`src/shortcut-sheet.ts`, from the
menu bar's own shortcuts) and the settings dialog have search boxes, and Focus Mode hides
everything but the tabs.  Other tabs have the window's find bar, which
searches the text the tab shows and replaces nothing.  Monaco writes its own style elements, so the
content security policy allows inline styles; scripts and workers still come only from the build.

- `npm install`, then `npm run app:build`, builds the window `python -m ui` runs, packaged for
  this machine into `out/Humbug-<platform>-<architecture>`.
- `npm test` runs the page's and the shell's tests with Node's built-in test runner; `npm run
  build` type-checks and builds the page, and `npm run shell:build` the shell.
- `npm run e2e` runs the end-to-end tests (`e2e/`): each starts Humbug's server on a new mindspace
  with a home folder of its own (`python -m tools.ui_test_server`, from the repository's `venv`) and
  drives the built Electron window with Playwright.  A test can give that home folder user
  settings; the streaming tests configure the vLLM backend to use a stand-in model server
  (`e2e/fake-model.ts`) that streams the replies the test sets.  `npm run screenshots` saves pictures of each
  of the window's main screens in both themes.  The shell watches its input for Humbug closing it only when that input
  is a pipe, as `python -m ui` gives it, so a window started any other way keeps running.
- The window is drawn in the user's language (English, French or Arabic; the layout carries it).
  Text is written as `t("English")` (`src/i18n.ts`), and counts as `plural(n, "…", "…")`; the
  English is the key, and the French and Arabic are in `src/i18n/parts/`, one file per area.
  `src/i18n.test.ts` fails if any text the page shows lacks a translation, so `t`'s argument is
  always one string literal.  The menu bar's names are in `src/menu.json` beside each label, and the
  page tells the shell its language (`humbug:language`).  A change of language reloads the page,
  which starts in the language it last had, kept in its own storage.  In Arabic the page is
  mirrored: styles use logical properties (`margin-inline-start`, not `margin-left`), and code,
  terminals and paths stay left to right.  Text from the server stays in English.
- The window has its own design system (`docs/ui/design-system.md`; the architecture is in
  `docs/ui/architecture.md`).  Its tokens are CSS custom properties prefixed `--hb-` in
  `src/styles/tokens.css`, coloured from the Qt desktop's palette roles, which are read and never
  changed; a component uses tokens only, never a colour or size of its own, so a theme is a block
  of tokens.  Reusable components are in `src/ui/` (icons, button, dialog, notifications, sash) with
  their styles in `src/styles/components.css`; the workbench's parts (status bar, the sizes the
  sidebar and columns can be dragged to) are in `src/workbench/`.  Every component is usable from
  the keyboard and carries the ARIA roles its behaviour matches.  The sidebar's panels are chosen
  from an activity rail; the sidebar and the columns are resized by dragging, and the sidebar's
  width and whether it is hidden are kept in the window's own storage.  A title bar
  (`src/workbench/title-bar.ts`) runs across the top: Back and Forward through the tabs focused, a
  search box naming the mindspace that opens the Quick Switcher, the number of conversations
  responding or waiting for an approval (a menu of them), and New Conversation with a menu of the
  conversation commands, shown only over an open mindspace's workbench, never over the picker.  On a Mac it is the window's title bar (`windowFrame` in
  `electron/shell.ts`); elsewhere the system's frame is above it.  The Tab Overview and the Tab
  Carousel (`src/tab-views.ts`, with the order, keyboard moves and carousel positions in
  `src/tab-cards.ts`) show every open tab as a card, from the View menu, their shortcuts or the
  rail; a card is chosen, dragged up or deleted to close its tab.  A card's picture is taken by the
  shell (`humbug:capture`, checked by `captureArea`): of the page's own window only, a moment after
  a tab is drawn.  Besides the address and pictures, the page asks the shell only to name its
  language and recent mindspaces for the menu bar (`humbug:language`, `humbug:recent`), to show
  the system's folder chooser for the mindspace picker (`humbug:chooseFolder`) and its file chooser
  for attaching a file to a prompt (`humbug:chooseFile`), each of which gives the page only what
  the user chose, and, in the preload alone, the path of a file the user dragged in from the system
  (`webUtils.getPathForFile`).  It also asks the shell to save a message's Markdown where the user
  chooses in the system's save dialog (`humbug:saveText`, checked by `savedText`, whose name is
  only offered and never a path), and, on a Mac, to show the system's share menu for a message's
  text (`humbug:share`, checked by `sharedText`).  A conversation that finishes its reply, or comes
  to wait for an approval, while the window is not in use is told about in a desktop notification
  (`humbug:notify`, checked by `notice`; which ones is `src/notices.ts`), and clicking it brings
  that tab forward.  The shell keeps the window's size, place, maximised or full-screen state and
  zoom in its own data folder (`window-state.json`), and puts them back only where the window would
  still be on a screen (`restoredState`).
- The tour (`src/tour.ts`) is the Qt desktop's eight steps, in its words: shown once a mindspace is
  open if it is due, and again from Humbug → Take a Tour; each step spotlights the part of the
  window it is about, falling back to the workspace when that part is not shown.
- The mindspace picker (`src/picker.ts`) is a modal: over the open mindspace, which Cancel and
  Escape go back to, or, with none open, over Humbug's mark, and then it cannot be dismissed
  until a mindspace is chosen.  It offers the recent mindspaces, a typed path, Browse… (the
  system's folder chooser) and the server's folder listing.
- Message decoding (`src/protocol.ts`, which checks every message from the server before
  it is used), layout, address, editing, highlighting, settings-choice and terminal-frame
  logic, finding text in a tab (`src/find.ts`), the Files panel's folder tree (`src/files.ts`), where a tab can move (`src/tab-moves.ts`),
  the theme (`src/theme.ts`), the title bar's history of focused tabs (`src/tab-history.ts`), the hints that tell tabs
  of the same name apart (`src/tab-labels.ts`), which ways a row of tabs can scroll
  (`src/tab-scroll.ts`), the icon each file is drawn with (`src/file-icons.ts`), the sidebar panels' grouping and labels (`src/panels.ts`) and the
  commands' shortcuts (`src/commands.ts`)
  live in modules with no DOM access, so they can be tested; `src/main.ts` and the panes (`src/preview.ts`,
  `src/conversation.ts`, `src/settings-form.ts`, `src/editor.ts`, `src/terminal.ts`, `src/files-panel.ts`,
  `src/conversations-panel.ts`, `src/vcs-panel.ts`, `src/journal-panel.ts`, `src/trash-panel.ts`, `src/search-panel.ts`,
  `src/picker.ts`, `src/menu.ts`, `src/confirm.ts`, `src/find-bar.ts`, `src/ui/`, `src/workbench/status-bar.ts`) draw.  A
  conversation (`src/conversation.ts`) keeps only the messages near its view in the page, with
  spacers for the rest (`src/virtual-list.ts` works out which), draws changes once a frame, and
  searches every message, drawn or not, when the find bar is open on it.  The page builds its DOM with `textContent`,
  never from HTML strings.

## `tools/` Directory

Development and debugging utilities:
- `__init__.py` — makes `tools/` a package so mypy resolves all tool subpackages as `tools.*`
- `convert_document/` - Document conversion between docx, html, and md formats
- `code_checker/` - Runs all static analysis tools (dependency checker, mypy, pylint) in sequence
- `conversation_profile/` - Offscreen benchmark that measures where a conversation view spends its time (construct, load, resize, scroll) and attributes it to Qt event types
- `dependency_checker/` - Module dependency validation
- `ui_test_server/` - Serves a mindspace as `python -m ui` does but prints the window's address instead of starting the window, for the window's end-to-end tests
- `style_checker/` - Pylint plugin enforcing Humbug-specific code style conventions
- `pdf/` - PDF-related tooling

## `tests/` Directory

The test suite mirrors the top-level source layout so that a test's location
corresponds to the module it covers:

- `tests/src/` mirrors `src/` — one subdirectory per `src/` module (e.g.
  `tests/src/mindspace/` tests `src/mindspace/`).
- `tests/tools/` mirrors `tools/` — one subdirectory per `tools/` module (e.g.
  `tests/tools/style_checker/` tests `tools/style_checker/`).
- `tests/conftest.py` provides fixtures shared across the whole suite.

The mirroring is recursive: within a module's test directory the layout follows
that module's own subpackage structure (e.g. `tests/src/desktop/tour/` tests
`src/desktop/tour/`, and `tests/src/desktop/conversation_sidebar/` tests
`src/desktop/conversation_sidebar/`).  Tests for a module's top-level files sit
directly in its test directory (e.g. `tests/src/desktop/test_palette.py` tests
`src/desktop/palette.py`).

When adding tests for a module, place them under the matching path in `tests/`.
Tests import shared fixtures via `from tests.conftest import ...` and may import
helpers from other test modules via their full path (e.g.
`from tests.src.http_client.test_http_client import MockHTTPServer`).

## Key Documentation Files

- `README.md` - Project overview, and the project's front page (see Documentation above)
- `CHANGELOG.md` - Version history
- `blueprint.md` - Purpose and intent of the repository
- Component-specific README.md files in subdirectories
