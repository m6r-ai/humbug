import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { parseServerMessage } from "./protocol.ts";
import type { ContextSummary, LayoutMessage } from "./protocol.ts";

function context(id: string, column: number, position: number): ContextSummary {
  return {
    context_id: id,
    context_type: "editor",
    path: `/m/${id}.py`,
    file: `${id}.py`,
    conversation: "",
    title: `${id}.py`,
    is_modified: false,
    is_ephemeral: false,
    activity: "",
    read_only: false,
    column,
    position,
  };
}

function layout(contexts: ContextSummary[], overrides: Partial<LayoutMessage> = {}): LayoutMessage {
  return { type: "layout", mindspace: "/ms", theme: "system", palette: { theme: "SYSTEM", custom: {} }, font_size: null, font_ligatures: true, language: "EN", prompt_markers: false, tour_due: false, version: 60, contexts, focused_id: null, num_columns: 1, current_by_column: {}, ...overrides };
}

describe("parseServerMessage", () => {
  test("a layout message is decoded with its contexts", () => {
    const message = layout([context("a", 0, 0)], { focused_id: "a", current_by_column: { "0": "a" } });
    assert.deepEqual(parseServerMessage(JSON.stringify(message)), message);
  });

  test("an error message is decoded with its text", () => {
    assert.deepEqual(parseServerMessage('{"type": "error", "message": "no"}'), { type: "error", message: "no" });
  });

  for (const [name, text] of [
    ["not JSON", "{"],
    ["not an object", "[1]"],
    ["an unknown type", '{"type": "other"}'],
    ["an error without text", '{"type": "error"}'],
    ["a layout without contexts", '{"type": "layout", "mindspace": "/ms", "theme": "system", "focused_id": null, "num_columns": 1, "current_by_column": {}}'],
    [
      "a layout with a malformed context",
      '{"type": "layout", "mindspace": "/ms", "theme": "system", "contexts": [{"context_id": 1}], "focused_id": null, "num_columns": 1, "current_by_column": {}}',
    ],
    [
      "a layout with a fractional column count",
      '{"type": "layout", "mindspace": "/ms", "theme": "system", "contexts": [], "focused_id": null, "num_columns": 1.5, "current_by_column": {}}',
    ],
    [
      "a layout with a malformed current tab",
      '{"type": "layout", "mindspace": "/ms", "theme": "system", "contexts": [], "focused_id": null, "num_columns": 1, "current_by_column": {"0": 3}}',
    ],
  ]) {
    test(`${name} is not understood`, () => {
      assert.equal(parseServerMessage(text), null);
    });
  }
});

describe("parseServerMessage for diffs", () => {
  const diff = {
    type: "diff",
    context_id: "d1",
    language: "Python",
    old_text: "a\nb",
    new_text: "a\nc",
    old_colours: [[[1, 3]], [[1, 3]]],
    new_colours: [[[1, 3]], [[1, 0]]],
    message: null,
    initial_line: 2,
    side_by_side: false,
  };

  test("a diff message is decoded with both versions and their colours", () => {
    assert.deepEqual(parseServerMessage(JSON.stringify(diff)), diff);
  });

  test("a diff with a message and no versions is decoded", () => {
    const message = { ...diff, old_text: "", new_text: "", old_colours: [], new_colours: [], message: "No differences", initial_line: null };
    assert.deepEqual(parseServerMessage(JSON.stringify(message)), message);
  });

  test("a scroll request is decoded with its line", () => {
    assert.deepEqual(parseServerMessage('{"type": "diff_scroll", "context_id": "d1", "line": 4}'), {
      type: "diff_scroll",
      context_id: "d1",
      line: 4,
    });
  });

  for (const [name, message] of [
    ["a diff without a context", { ...diff, context_id: undefined }],
    ["a diff without its new version", { ...diff, new_text: undefined }],
    ["a version that is not text", { ...diff, old_text: 3 }],
    ["colours that are not runs", { ...diff, new_colours: [[["a", 1]]] }],
    ["a colour out of range", { ...diff, old_colours: [[[1, 9999]]] }],
    ["a diff without its language", { ...diff, language: null }],
    ["a fractional initial line", { ...diff, initial_line: 1.5 }],
    ["a diff without its layout", { ...diff, side_by_side: undefined }],
    ["a scroll to line zero", { type: "diff_scroll", context_id: "d", line: 0 }],
    ["a scroll without a context", { type: "diff_scroll", line: 3 }],
  ] as const) {
    test(`${name} is not understood`, () => {
      assert.equal(parseServerMessage(JSON.stringify(message)), null);
    });
  }
});

describe("parseServerMessage for previews", () => {
  const tree = {
    kind: "document",
    children: [
      { kind: "heading", level: 2, anchor: "intro", line: 0, children: [{ kind: "text", text: "Intro", children: [] }] },
      { kind: "paragraph", line: 2, children: [{ kind: "link", url: "b.md", title: null, children: [] }] },
      { kind: "code_block", language: "python", text: "x = 1", line: 4, lines: [[[1, 3], [4, 0]]], children: [] },
      { kind: "table_cell", header: true, align: "right", children: [] },
    ],
  };

  test("a preview message is decoded with its blocks", () => {
    const message = {
      type: "preview",
      context_id: "p1",
      blocks: [
        { kind: "markdown", tree, source: false },
        { kind: "file", text: "x = 1\n", source: true },
      ],
      message: null,
      initial_line: 3,
    };
    assert.deepEqual(parseServerMessage(JSON.stringify(message)), message);
  });

  test("a code block whose colours are not runs of a length and a style is not understood", () => {
    for (const lines of [[[[1]]], [[["a", 1]]], [[[1, 9999]]], "x"]) {
      const bad = { kind: "document", children: [{ kind: "code_block", text: "x", lines, children: [] }] };
      const message = { type: "preview", context_id: "p1", blocks: [{ kind: "markdown", tree: bad, source: false }], message: null, initial_line: null };
      assert.equal(parseServerMessage(JSON.stringify(message)), null);
    }
  });

  test("scroll requests are decoded", () => {
    assert.deepEqual(parseServerMessage('{"type": "preview_scroll_line", "context_id": "p1", "line": 2}'), {
      type: "preview_scroll_line",
      context_id: "p1",
      line: 2,
    });
    assert.deepEqual(
      parseServerMessage('{"type": "preview_scroll_block", "context_id": "p1", "block": 0, "viewport": "top"}'),
      { type: "preview_scroll_block", context_id: "p1", block: 0, viewport: "top" },
    );
  });

  function preview(blocks: unknown[]): string {
    return JSON.stringify({ type: "preview", context_id: "p", blocks, message: null, initial_line: null });
  }

  function nested(depth: number): unknown {
    let node: unknown = { kind: "text", text: "deep", children: [] };
    for (let index = 0; index < depth; index++) {
      node = { kind: "blockquote", children: [node] };
    }

    return node;
  }

  for (const [name, text] of [
    ["an unknown node kind", preview([{ kind: "markdown", tree: { kind: "script", children: [] }, source: false }])],
    ["a node without children", preview([{ kind: "markdown", tree: { kind: "document" }, source: false }])],
    ["a heading level out of range", preview([{ kind: "markdown", tree: { kind: "heading", level: 9, children: [] }, source: false }])],
    ["text that is not a string", preview([{ kind: "markdown", tree: { kind: "text", text: 3, children: [] }, source: false }])],
    ["a block without its source flag", preview([{ kind: "file", text: "x" }])],
    ["an unknown block kind", preview([{ kind: "video", source: false }])],
    ["a tree nested too deeply", preview([{ kind: "markdown", tree: nested(250), source: false }])],
    ["a scroll to an unknown placement", '{"type": "preview_scroll_block", "context_id": "p", "block": 0, "viewport": "left"}'],
    ["a scroll to a negative block", '{"type": "preview_scroll_block", "context_id": "p", "block": -1, "viewport": "top"}'],
    ["a scroll to line zero", '{"type": "preview_scroll_line", "context_id": "p", "line": 0}'],
  ]) {
    test(`${name} is not understood`, () => {
      assert.equal(parseServerMessage(text), null);
    });
  }
});

describe("parseServerMessage for conversations", () => {
  const entry = {
    id: "m1",
    source: "ai",
    tree: { kind: "document", children: [{ kind: "paragraph", children: [{ kind: "text", text: "Hi", children: [] }] }] },
    shown: true,
    completed: false,
    model: "model-x",
    user_name: null,
    error: false,
    attachments: ["notes.md"],
    text: "Hello **there**",
  };
  const approval = {
    message_id: "m1",
    tool: "filesystem",
    operation: "write_file",
    reason: "Write a.md",
    context: null,
    destructive: false,
    file_change: true,
  };

  test("a conversation is decoded with its messages and state", () => {
    const message = { type: "conversation", context_id: "c", messages: [entry], busy: true, approval, wait: 12.5, can_retry: false, model: "M" };
    assert.deepEqual(parseServerMessage(JSON.stringify(message)), message);
  });

  test("the status bar's git summary is decoded, and a negative count is not understood", () => {
    const summary = { type: "git_summary", available: true, branch: "main", changes: 3 };
    assert.deepEqual(parseServerMessage(JSON.stringify(summary)), summary);
    assert.equal(parseServerMessage(JSON.stringify({ ...summary, changes: -1 })), null);
  });

  test("a prompt's attachments, the next prompt's attachments and a request to confirm a large one are decoded", () => {
    const listed = { type: "attachments", context_id: "c", attachments: [{ id: "a1", name: "notes.md", size: 12 }] };
    const confirm = { type: "attachment_confirm", context_id: "c", path: "big.log", name: "big.log", size_kb: 140 };
    assert.deepEqual(parseServerMessage(JSON.stringify(listed)), listed);
    assert.deepEqual(parseServerMessage(JSON.stringify(confirm)), confirm);
    assert.equal(parseServerMessage(JSON.stringify({ ...listed, attachments: [{ id: "a1", name: "notes.md" }] })), null);
    assert.equal(parseServerMessage(JSON.stringify({ type: "conversation_message", context_id: "c", message: { ...entry, attachments: undefined } })), null);
  });

  test("a request to confirm taking messages away, and a prompt put back to be edited, are decoded", () => {
    const confirm = { type: "message_confirm", context_id: "c", message_id: "m1", action: "delete", count: 4 };
    const edit = { type: "conversation_edit", context_id: "c", message_id: "m1", text: "Again" };
    assert.deepEqual(parseServerMessage(JSON.stringify(confirm)), confirm);
    assert.deepEqual(parseServerMessage(JSON.stringify({ ...confirm, action: "regenerate" })), { ...confirm, action: "regenerate" });
    assert.deepEqual(parseServerMessage(JSON.stringify(edit)), edit);
    assert.equal(parseServerMessage(JSON.stringify({ ...confirm, action: "explode" })), null);
    assert.equal(parseServerMessage(JSON.stringify({ ...confirm, count: -1 })), null);
    assert.equal(parseServerMessage(JSON.stringify({ ...edit, text: 3 })), null);
    assert.equal(parseServerMessage(JSON.stringify({ type: "conversation_message", context_id: "c", message: { ...entry, text: undefined } })), null);
  });

  test("a changed message, a change of state and a scroll are decoded", () => {
    for (const message of [
      { type: "conversation_message", context_id: "c", message: entry },
      { type: "conversation_state", context_id: "c", busy: false, approval: null, wait: null, can_retry: true, model: "M" },
      { type: "conversation_scroll", context_id: "c", message_id: "m1" },
    ]) {
      assert.deepEqual(parseServerMessage(JSON.stringify(message)), message);
    }
  });

  for (const [name, message] of [
    ["a message from an unknown source", { type: "conversation_message", context_id: "c", message: { ...entry, source: "robot" } }],
    ["a message without its shown flag", { type: "conversation_message", context_id: "c", message: { ...entry, shown: undefined } }],
    ["an approval without its tool", { type: "conversation_state", context_id: "c", busy: true, approval: { ...approval, tool: 1 }, wait: null }],
    ["a negative wait", { type: "conversation_state", context_id: "c", busy: true, approval: null, wait: -1 }],
    ["a state without busy", { type: "conversation_state", context_id: "c", approval: null, wait: null, can_retry: false }],
    ["a state without retry", { type: "conversation_state", context_id: "c", busy: false, approval: null, wait: null }],
    ["a scroll without a message", { type: "conversation_scroll", context_id: "c" }],
  ] as const) {
    test(`${name} is not understood`, () => {
      assert.equal(parseServerMessage(JSON.stringify(message)), null);
    });
  }
});

describe("parseServerMessage for editors", () => {
  test("an editor, a new version of its text and a move are decoded", () => {
    for (const message of [
      {
        type: "editor",
        context_id: "e",
        text: "x = 1\n",
        version: 0,
        read_only: false,
        language: "Python",
        indent: "    ",
        line: null,
        column: null,
      },
      { type: "editor_text", context_id: "e", text: "y", version: 3 },
      { type: "editor_goto", context_id: "e", line: 2, column: 1 },
    ]) {
      assert.deepEqual(parseServerMessage(JSON.stringify(message)), message);
    }
  });

  for (const [name, message] of [
    ["an editor without its indent", { type: "editor", context_id: "e", text: "", version: 0, read_only: false, language: "", line: null, column: null }],
    ["a negative version", { type: "editor_text", context_id: "e", text: "", version: -1 }],
    ["a move to line zero", { type: "editor_goto", context_id: "e", line: 0, column: 1 }],
  ] as const) {
    test(`${name} is not understood`, () => {
      assert.equal(parseServerMessage(JSON.stringify(message)), null);
    });
  }
});

describe("parseServerMessage for terminals", () => {
  const message = {
    type: "terminal",
    context_id: "t",
    reset: false,
    trim: 1,
    total: 3,
    rows: 2,
    cols: 80,
    cursor: [2, 4, true],
    reverse: false,
    title: "zsh",
    lines: [[2, [["ls", 1, 0xff0000, null]]]],
  };

  test("a terminal frame is decoded", () => {
    assert.deepEqual(parseServerMessage(JSON.stringify(message)), message);
  });

  for (const [name, broken] of [
    ["a line past the end", { ...message, lines: [[3, []]] }],
    ["a colour out of range", { ...message, lines: [[0, [["x", 0, 0x1000000, null]]]] }],
    ["a run without its colours", { ...message, lines: [[0, [["x", 0]]]] }],
    ["a cursor without its visibility", { ...message, cursor: [0, 0] }],
    ["zero columns", { ...message, cols: 0 }],
  ] as const) {
    test(`${name} is not understood`, () => {
      assert.equal(parseServerMessage(JSON.stringify(broken)), null);
    });
  }
});

describe("parseServerMessage for editor colours", () => {
  const message = {
    type: "editor_highlight",
    context_id: "e",
    reset: false,
    start: 2,
    removed: 1,
    lines: [[[3, 13], [2, 0]], []],
  };

  test("an editor's colours are decoded", () => {
    assert.deepEqual(parseServerMessage(JSON.stringify(message)), message);
  });

  for (const [name, broken] of [
    ["a style past the last", { ...message, lines: [[[3, 22]]] }],
    ["an empty run", { ...message, lines: [[[0, 1]]] }],
    ["a negative start", { ...message, start: -1 }],
    ["a missing reset", { ...message, reset: undefined }],
  ] as const) {
    test(`${name} is not understood`, () => {
      assert.equal(parseServerMessage(JSON.stringify(broken)), null);
    });
  }
});


describe("parseServerMessage for conversation settings", () => {
  const choice = {
    model: "m",
    provider: "p",
    name: "M",
    reasoning: ["NO_REASONING"],
    efforts: ["low"],
    temperature: [null, "low"],
    context_window: 1000,
    max_output_tokens: 100,
  };
  const message = {
    type: "conversation_settings",
    context_id: "c",
    settings: { model: "m", provider: "p", temperature: 0.7, reasoning: "NO_REASONING", reasoning_effort: null },
    models: [choice],
  };

  test("a conversation's settings and its choices are decoded", () => {
    assert.deepEqual(parseServerMessage(JSON.stringify(message)), message);
  });

  for (const [name, broken] of [
    ["a model with no reasoning choice", { ...message, models: [{ ...choice, reasoning: [] }] }],
    ["a model without its limits", { ...message, models: [{ ...choice, context_window: undefined }] }],
    ["settings without a temperature", { ...message, settings: { ...message.settings, temperature: "warm" } }],
  ] as const) {
    test(`${name} is not understood`, () => {
      assert.equal(parseServerMessage(JSON.stringify(broken)), null);
    });
  }
});

describe("parseServerMessage for folders and closing", () => {
  test("a folder and a request to confirm a close are decoded", () => {
    for (const message of [
      { type: "folder", path: "docs", entries: [{ name: "a.md", is_dir: false }], missing: false },
      { type: "confirm_close", context_id: "c", reason: "unsaved", title: "a.md" },
    ]) {
      assert.deepEqual(parseServerMessage(JSON.stringify(message)), message);
    }
  });

  for (const [name, message] of [
    ["an entry without a name", { type: "folder", path: "", entries: [{ name: "", is_dir: false }], missing: false }],
    ["a folder without missing", { type: "folder", path: "", entries: [] }],
    ["an unknown reason", { type: "confirm_close", context_id: "c", reason: "bored", title: "t" }],
  ] as const) {
    test(`${name} is not understood`, () => {
      assert.equal(parseServerMessage(JSON.stringify(message)), null);
    });
  }
});

describe("parseServerMessage for choosing a mindspace", () => {
  test("recent mindspaces, browsed folders and a folder that is not a mindspace are decoded", () => {
    for (const message of [
      { type: "mindspaces", recent: ["/a", "/b"] },
      { type: "folders_browsed", path: "/home", parent: "/", is_mindspace: false, entries: [{ name: "ms", is_mindspace: true }] },
      { type: "folders_browsed", path: "/", parent: null, is_mindspace: false, entries: [] },
      { type: "not_a_mindspace", path: "/plain" },
    ]) {
      assert.deepEqual(parseServerMessage(JSON.stringify(message)), message);
    }
  });

  for (const [name, message] of [
    ["a layout with an unknown theme", { type: "layout", mindspace: "", theme: "sepia", version: 60, contexts: [], focused_id: null, num_columns: 1, current_by_column: {} }],
    ["a layout without Humbug's version", { type: "layout", mindspace: "", theme: "dark", palette: { theme: "DARK", custom: {} }, font_size: null, font_ligatures: true, language: "EN", prompt_markers: false, tour_due: false, contexts: [], focused_id: null, num_columns: 1, current_by_column: {} }],
    [
      "a tab without its file",
      { type: "layout", mindspace: "/m", theme: "dark", palette: { theme: "DARK", custom: {} }, font_size: null, font_ligatures: true, language: "EN", prompt_markers: false, tour_due: false, version: 60, contexts: [{ ...context("a", 0, 0), file: undefined }], focused_id: null, num_columns: 1, current_by_column: {} },
    ],
    ["a layout in a language Humbug is not written in", { type: "layout", mindspace: "", theme: "dark", palette: { theme: "DARK", custom: {} }, font_size: null, font_ligatures: true, language: "DE", version: 60, contexts: [], focused_id: null, num_columns: 1, current_by_column: {} }],
    ["a layout without a mindspace", { type: "layout", theme: "dark", palette: { theme: "DARK", custom: {} }, font_size: null, font_ligatures: true, language: "EN", prompt_markers: false, tour_due: false, version: 60, contexts: [], focused_id: null, num_columns: 1, current_by_column: {} }],
    ["a layout without its palette", { ...layout([]), palette: undefined }],
    ["a layout whose custom colours are not #rrggbb", { ...layout([]), palette: { theme: "CUSTOM", custom: { TEXT_PRIMARY: { DARK: "red" } } } }],
    ["a layout with a font size that is not a number", { ...layout([]), font_size: "large" }],
    ["a browsed folder without a parent", { type: "folders_browsed", path: "/", is_mindspace: false, entries: [] }],
  ] as const) {
    test(`${name} is not understood`, () => {
      assert.equal(parseServerMessage(JSON.stringify(message)), null);
    });
  }
});

describe("parseServerMessage for the sidebar panels", () => {
  test("each panel's messages are decoded", () => {
    for (const message of [
      {
        type: "conversations",
        pinned: [],
        tree: [
          {
            name: "a", path: "a.conv", is_dir: false, pinned: false, can_pin: true,
            children: [{ name: "b", path: "b.conv", is_dir: false, pinned: false, can_pin: false, children: [] }],
          },
        ],
      },
      { type: "conversation_confirm", kind: "conversation", path: "a.conv", also: ["b"], kept: [] },
      { type: "vcs", available: true, files: [{ status: "R", path: "b.py", original_path: "a.py" }] },
      {
        type: "journal",
        entries: [
          {
            sequence: 3, path: "a.py", operation: "write", actor: "ai", timestamp: "2026-01-02T03:04:05+00:00",
            conversation: "", revertable: true, replaced: true, is_directory: false,
          },
        ],
        older: 0,
      },
      { type: "journal_confirm", action: "restore", sequence: 3, path: "a.py", count: 4 },
      { type: "journal_result", message: "Reverted 1 of 1 files." },
      {
        type: "search_results", request_id: 2, truncated: false, problem: null,
        results: [{ kind: "file", path: "a.py", label: "a.py", matches: [{ line: 4, text: "x", is_path_match: false, message_id: null }] }],
      },
    ]) {
      assert.deepEqual(parseServerMessage(JSON.stringify(message)), message);
    }
  });

  for (const [name, message] of [
    ["a conversation without children", { type: "conversations", pinned: [], tree: [{ name: "a", path: "a", is_dir: false, pinned: false, can_pin: true }] }],
    ["conversations without a Pinned section", { type: "conversations", tree: [] }],
    ["a journal row without a sequence", { type: "journal", entries: [{ path: "a" }], older: 0 }],
    ["a confirmation of an unknown action", { type: "journal_confirm", action: "explode", sequence: 1, path: "a", count: 1 }],
    ["a search result of an unknown kind", { type: "search_results", request_id: 1, truncated: false, problem: null, results: [{ kind: "x", path: "", label: "", matches: [] }] }],
  ] as const) {
    test(`${name} is not understood`, () => {
      assert.equal(parseServerMessage(JSON.stringify(message)), null);
    });
  }
});

describe("parseServerMessage for the user's settings", () => {
  const settings = {
    theme: "SYSTEM", themes: ["SYSTEM", "DARK"], file_sort_order: "directories_first",
    custom_colors: { TEXT_PRIMARY: { DARK: "#ffffff" } }, saved_color_themes: { Mine: {} }, active_custom_theme_name: null,
    language: "EN", languages: ["EN", "FR", "AR"], font_size: null, font_sizes: [8, 24], font_ligatures: true, check_for_updates: true,
    allow_external_file_access: true, allow_external_http_access: false,
    external_file_allowlist: [], external_file_denylist: ["~/.ssh/**"],
    external_http_allowlist: [], external_http_denylist: [],
    backends: [{ id: "anthropic", enabled: true, has_key: true, url: "", default_url: "https://api" }],
  };

  test("the settings are decoded", () => {
    const message = { type: "user_settings", settings };
    assert.deepEqual(parseServerMessage(JSON.stringify(message)), message);
  });

  test("settings with a saved colour theme whose colours are not #rrggbb are not understood", () => {
    const saved_color_themes = { Mine: { TEXT_PRIMARY: { DARK: "white" } } };
    assert.equal(parseServerMessage(JSON.stringify({ type: "user_settings", settings: { ...settings, saved_color_themes } })), null);
  });

  test("settings with a backend's key in place of whether it has one are not understood", () => {
    const backends = [{ id: "anthropic", enabled: true, api_key: "secret", url: "", default_url: "" }];
    assert.equal(parseServerMessage(JSON.stringify({ type: "user_settings", settings: { ...settings, backends } })), null);
  });
});

describe("parseServerMessage for the mindspace's settings", () => {
  const settings = {
    ai: {
      settings: { model: "m", provider: "p", temperature: 0.7, reasoning: "NO_REASONING", reasoning_effort: null },
      models: [{ model: "m", provider: "p", name: "M", reasoning: ["NO_REASONING"], efforts: [], temperature: [null], context_window: 1, max_output_tokens: 1 }],
    },
    tools: [{ name: "git", label: "Git", enabled: true }],
    soft_tabs: true,
    auto_backup: false,
    auto_backup_interval: 300,
    prompt_markers_visible: false,
    tab_size: 4,
    diff_side_by_side: false,
    terminal_fixed_width_enabled: true,
    terminal_fixed_width: 80,
    terminal_scrollback_enabled: true,
    terminal_scrollback_lines: 10000,
    terminal_close_on_exit: true,
    journal_checkpoint_interval: 5,
    journal_pruned_paths: ["node_modules"],
    limits: { tab_size: [1, 8], auto_backup_interval: [60, 3600], terminal_fixed_width: [40, 200], terminal_scrollback_lines: [500, 10000], journal_checkpoint_interval: [1, 600] },
  };

  test("the settings and their limits are decoded", () => {
    const message = { type: "mindspace_settings", settings };
    assert.deepEqual(parseServerMessage(JSON.stringify(message)), message);
  });

  for (const [name, broken] of [
    ["a tool without its label", { ...settings, tools: [{ name: "git", enabled: true }] }],
    ["a setting that is not on or off", { ...settings, soft_tabs: "yes" }],
    ["a number without its limits", { ...settings, limits: { ...settings.limits, tab_size: undefined } }],
    ["limits the wrong way round", { ...settings, limits: { ...settings.limits, tab_size: [8, 1] } }],
    ["no AI model settings", { ...settings, ai: { models: [] } }],
  ] as const) {
    test(`${name} is not understood`, () => {
      assert.equal(parseServerMessage(JSON.stringify({ type: "mindspace_settings", settings: broken })), null);
    });
  }
});

describe("parseServerMessage for the mindspace's log and token usage", () => {
  const entry = { sequence: 4, level: "info", timestamp: "2026-12-21T10:00:00+00:00", content: "Opened", conversation: "a.conv" };
  const model = { provider: "openai", model: "m", name: "M", input_tokens: 10, output_tokens: 5, cache_write_tokens: 0, cache_read_tokens: 0 };

  test("a page of the log and the usage are decoded", () => {
    const log = { type: "log", before: null, entries: [entry], has_older: true };
    assert.deepEqual(parseServerMessage(JSON.stringify(log)), log);
    const usage = { type: "usage", models: [model] };
    assert.deepEqual(parseServerMessage(JSON.stringify(usage)), usage);
  });

  for (const [name, broken] of [
    ["a log entry without its text", { type: "log", before: null, entries: [{ ...entry, content: undefined }], has_older: false }],
    ["a log page before something that is not a sequence number", { type: "log", before: "x", entries: [], has_older: false }],
    ["usage with a negative count", { type: "usage", models: [{ ...model, input_tokens: -1 }] }],
    ["usage without a model's name", { type: "usage", models: [{ ...model, name: undefined }] }],
  ] as const) {
    test(`${name} is not understood`, () => {
      assert.equal(parseServerMessage(JSON.stringify(broken)), null);
    });
  }
});

describe("parseServerMessage for how an action on an AI backend went", () => {
  const status = { type: "backend_status", backend: "openai", action: "update_models", state: "success", message: "Added 2 new model(s).", models: ["a", "b"] };

  test("the backend, the action, how it went and the fetched models are decoded", () => {
    assert.deepEqual(parseServerMessage(JSON.stringify(status)), status);
  });

  for (const [name, broken] of [
    ["an unknown action", { ...status, action: "format_disk" }],
    ["an unknown state", { ...status, state: "maybe" }],
    ["models that are not names", { ...status, models: [1] }],
    ["no backend", { ...status, backend: undefined }],
  ] as const) {
    test(`${name} is not understood`, () => {
      assert.equal(parseServerMessage(JSON.stringify(broken)), null);
    });
  }
});

describe("parseServerMessage for a search match in an editor", () => {
  test("a selection is decoded, and one of no length is not", () => {
    const message = { type: "editor_select", context_id: "e", line: 3, column: 5, length: 6 };
    assert.deepEqual(parseServerMessage(JSON.stringify(message)), message);
    assert.equal(parseServerMessage(JSON.stringify({ ...message, length: 0 })), null);
  });
});

describe("parseServerMessage for the trash", () => {
  const row = {
    name: "1a2b3c4d_plan.conv", title: "plan.conv", location: ".humbug/conversations", deleted_at: "2026-12-20T10:00:00+00:00",
    is_dir: false, is_conversation: true, prompt: "Plan the release",
  };

  test("the trash and a request to confirm are decoded, with an unknown location as null", () => {
    const trash = { type: "trash", entries: [row, { ...row, location: null }] };
    assert.deepEqual(parseServerMessage(JSON.stringify(trash)), trash);
    const confirm = { type: "trash_confirm", action: "empty", name: "", title: "" };
    assert.deepEqual(parseServerMessage(JSON.stringify(confirm)), confirm);
  });

  test("a request to confirm anything but deleting or emptying is not understood", () => {
    assert.equal(parseServerMessage(JSON.stringify({ type: "trash_confirm", action: "restore", name: "x", title: "x" })), null);
  });
});

describe("parseServerMessage for quitting", () => {
  test("a request to confirm quitting names the unsaved and the responding", () => {
    const message = { type: "confirm_quit", unsaved: ["notes.md"], responding: ["plan.conv"] };
    assert.deepEqual(parseServerMessage(JSON.stringify(message)), message);
    assert.equal(parseServerMessage(JSON.stringify({ type: "confirm_quit", unsaved: ["notes.md"] })), null);
  });
});

describe("parseServerMessage for the Files panel's confirmations", () => {
  test("deleting and changing an extension are decoded", () => {
    const deleting = { type: "file_confirm", action: "delete", kind: "file", path: "docs/a.txt", name: "a.txt" };
    const { kind: _kind, ...renamingBase } = deleting;
    const renaming = { ...renamingBase, action: "rename", name: "a.md", old_extension: ".txt", new_extension: ".md" };
    assert.deepEqual(parseServerMessage(JSON.stringify(deleting)), deleting);
    assert.deepEqual(parseServerMessage(JSON.stringify(renaming)), renaming);
  });

  test("a deletion that does not say what it deletes is not understood", () => {
    const deleting = { type: "file_confirm", action: "delete", path: "docs", name: "docs" };
    assert.equal(parseServerMessage(JSON.stringify(deleting)), null);
    assert.equal(parseServerMessage(JSON.stringify({ ...deleting, kind: "link" })), null);
    const conversation = { type: "conversation_confirm", path: "a.conv", also: [], kept: [] };
    assert.equal(parseServerMessage(JSON.stringify(conversation)), null);
  });

  test("a move is decoded with the folder it moves to, and not without it", () => {
    const moving = { type: "file_confirm", action: "move", kind: "folder", path: "notes", target: "archive", name: "notes" };
    assert.deepEqual(parseServerMessage(JSON.stringify(moving)), moving);
    assert.equal(parseServerMessage(JSON.stringify({ ...moving, target: undefined })), null);
  });

  test("a rename without its extensions is not understood", () => {
    const message = { type: "file_confirm", action: "rename", path: "a.txt", name: "a.md" };
    assert.equal(parseServerMessage(JSON.stringify(message)), null);
  });
});

describe("parseServerMessage for the Quick Switcher", () => {
  test("its results are decoded, and an entry missing a field is not understood", () => {
    const entry = { id: "file:/m/a.md", kind: "file", title: "a.md", subtitle: "." };
    const message = { type: "quick_switcher_results", query: "a", notice: "hint", entries: [entry] };
    assert.deepEqual(parseServerMessage(JSON.stringify(message)), message);
    const broken = { ...message, entries: [{ ...entry, title: 3 }] };
    assert.equal(parseServerMessage(JSON.stringify(broken)), null);
  });
});

describe("parseServerMessage for Save As", () => {
  test("a request to confirm replacing a file is decoded", () => {
    const message = { type: "save_as_confirm", context_id: "c1", path: "docs/a.md" };
    assert.deepEqual(parseServerMessage(JSON.stringify(message)), message);
    assert.equal(parseServerMessage(JSON.stringify({ ...message, path: 1 })), null);
  });
});
