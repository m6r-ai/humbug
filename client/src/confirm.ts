import { button } from "./dom.ts";
import type { ConfirmCloseMessage } from "./protocol.ts";

/**
 * Ask the user what to do before a tab is closed, and give their answer, or null if they changed their mind.
 *
 * An editor with unsaved changes can be saved or its changes discarded; a
 * conversation that is responding can be stopped.
 */
export function confirmClose(message: ConfirmCloseMessage, answer: (choice: string | null) => void): void {
  const dialog = document.createElement("dialog");
  dialog.className = "confirm";
  const text = document.createElement("p");
  const choices: [string, string | null, boolean][] =
    message.reason === "unsaved"
      ? [["Save", "save", true], ["Don't Save", "discard", false], ["Cancel", null, false]]
      : [["Stop and Close", "close", true], ["Cancel", null, false]];
  text.textContent =
    message.reason === "unsaved"
      ? `${message.title} has unsaved changes. Save them before closing?`
      : `${message.title} is still responding. Stop it and close the tab?`;
  const buttons = document.createElement("div");
  buttons.className = "confirm-buttons";
  let answered = false;
  for (const [label, choice, primary] of choices) {
    buttons.append(
      button(label, primary ? "primary" : "", () => {
        answered = true;
        dialog.close();
        answer(choice);
      }),
    );
  }

  // Escape closes the dialog without an answer, which is the same as Cancel.
  dialog.addEventListener("close", () => {
    dialog.remove();
    if (!answered) {
      answer(null);
    }
  });
  dialog.append(text, buttons);
  document.body.append(dialog);
  dialog.showModal();
}
