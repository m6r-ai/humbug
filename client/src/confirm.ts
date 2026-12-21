import { h } from "./dom.ts";
import { t } from "./i18n.ts";
import type { ButtonKind } from "./ui/button.ts";
import { openDialog } from "./ui/dialog.ts";
import type { ConfirmCloseMessage } from "./protocol.ts";

/**
 * A choice the user can make: its label, the answer it gives (null for none), and whether it is the main choice.
 *
 * A main choice whose label says it deletes, discards or stops something is
 * drawn as destructive, so the dialog's look matches what the choice does.
 */
export type Choice = [label: string, answer: string | null, primary: boolean];

const DESTRUCTIVE = /^(Delete|Discard|Empty|Stop|Replace|Revert|Quit Without)/;

/** How the same labels start in the window's language. */
const DESTRUCTIVE_STARTS = [
  t("Delete"), t("Discard"), t("Empty Trash"), t("Stop and Close"), t("Replace"), t("Revert"), t("Quit Without Saving"),
];

function kindOf([label, , primary]: Choice): ButtonKind {
  if (!primary) {
    return "secondary";
  }

  return DESTRUCTIVE.test(label) || DESTRUCTIVE_STARTS.some((start) => label.startsWith(start)) ? "danger" : "primary";
}

/**
 * Ask the user a question, and give their answer, or null if they changed their mind.
 */
export function ask(question: string, choices: Choice[], answer: (choice: string | null) => void): void {
  openDialog(
    {
      message: question,
      actions: choices.map((choice) => ({ label: choice[0], value: choice[1], kind: kindOf(choice) })),
    },
    answer,
  );
}

/**
 * Ask the user for a name, and give it, or null if they changed their mind.
 */
export function askText(question: string, initial: string, action: string, answer: (text: string | null) => void): void {
  const input = h("input", { className: "hb-input", attributes: { type: "text", "aria-label": question } });
  input.value = initial;
  const typed = (): string | null => (input.value.trim() === "" ? null : input.value.trim());
  openDialog(
    {
      message: question,
      body: input,
      focus: input,
      submit: typed,
      actions: [
        { label: action, value: "ok", kind: "primary" },
        { label: t("Cancel"), value: null },
      ],
    },
    (value) => answer(value === null ? null : typed()),
  );
  input.select();
}

/**
 * Ask the user what to do before a tab is closed.
 *
 * An editor with unsaved changes can be saved or its changes discarded; a
 * conversation that is responding can be stopped.
 */
export function confirmClose(message: ConfirmCloseMessage, answer: (choice: string | null) => void): void {
  if (message.reason === "unsaved") {
    ask(
      t("{title} has unsaved changes. Save them before closing?", { title: message.title }),
      [[t("Save"), "save", true], [t("Don't Save"), "discard", false], [t("Cancel"), null, false]],
      answer,
    );
  } else {
    ask(
      t("{title} is still responding. Stop it and close the tab?", { title: message.title }),
      [[t("Stop and Close"), "close", true], [t("Cancel"), null, false]],
      answer,
    );
  }
}
