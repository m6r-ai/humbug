import { button } from "./dom.ts";
import type { ConfirmCloseMessage } from "./protocol.ts";

/**
 * A choice the user can make: its label, the answer it gives (null for none), and whether it is the main choice.
 */
export type Choice = [label: string, answer: string | null, primary: boolean];

/**
 * Ask the user a question, and give their answer, or null if they changed their mind.
 */
export function ask(question: string, choices: Choice[], answer: (choice: string | null) => void): void {
  const dialog = document.createElement("dialog");
  dialog.className = "confirm";
  const text = document.createElement("p");
  text.textContent = question;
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

/**
 * Ask the user for a name, and give it, or null if they changed their mind.
 */
export function askText(question: string, initial: string, action: string, answer: (text: string | null) => void): void {
  const dialog = document.createElement("dialog");
  dialog.className = "confirm";
  const form = document.createElement("form");
  form.method = "dialog";
  const text = document.createElement("p");
  text.textContent = question;
  const input = document.createElement("input");
  input.type = "text";
  input.className = "confirm-input";
  input.value = initial;
  input.setAttribute("aria-label", question);
  const buttons = document.createElement("div");
  buttons.className = "confirm-buttons";
  const ok = button(action, "primary", () => undefined);
  ok.type = "submit";
  let answered: string | null = null;
  buttons.append(ok, button("Cancel", "", () => dialog.close()));
  form.addEventListener("submit", (event) => {
    event.preventDefault();
    if (input.value.trim() !== "") {
      answered = input.value.trim();
      dialog.close();
    }
  });
  dialog.addEventListener("close", () => {
    dialog.remove();
    answer(answered);
  });
  form.append(text, input, buttons);
  dialog.append(form);
  document.body.append(dialog);
  dialog.showModal();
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
      `${message.title} has unsaved changes. Save them before closing?`,
      [["Save", "save", true], ["Don't Save", "discard", false], ["Cancel", null, false]],
      answer,
    );
  } else {
    ask(
      `${message.title} is still responding. Stop it and close the tab?`,
      [["Stop and Close", "close", true], ["Cancel", null, false]],
      answer,
    );
  }
}
