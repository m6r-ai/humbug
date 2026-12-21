import { h } from "../dom.ts";
import { makeButton } from "./button.ts";
import type { ButtonKind } from "./button.ts";
import { icon } from "./icons.ts";
import type { IconName } from "./icons.ts";

/**
 * A choice a dialog offers: its label, the answer it gives (null for none), and how it looks.
 */
export interface DialogAction {
  label: string;
  value: string | null;
  kind?: ButtonKind;
}

/**
 * What a dialog shows: an optional title and icon, its message, anything else it holds, and its choices.
 */
export interface DialogOptions {
  title?: string;
  icon?: IconName;
  message: string;
  /** More content, such as a field to type in. */
  body?: HTMLElement;
  actions: DialogAction[];
  /** The value given when the user submits the dialog's form, as by pressing Enter in its field. */
  submit?: () => string | null;
  /** What has the keyboard when the dialog opens; the first choice otherwise. */
  focus?: HTMLElement;
}

let counter = 0;

/**
 * Show a modal dialog, and give the user's answer: the value of the choice made, or null for none.
 *
 * The rest of the window cannot be reached while it is open; Escape closes it
 * with no answer, and the keyboard goes back to where it was.
 */
export function openDialog(options: DialogOptions, answer: (value: string | null) => void): void {
  counter += 1;
  const titleId = `hb-dialog-title-${counter}`;
  const messageId = `hb-dialog-message-${counter}`;
  const returnTo = document.activeElement instanceof HTMLElement ? document.activeElement : null;
  const dialog = h("dialog", {
    className: "hb-dialog",
    attributes: { "aria-describedby": messageId, ...(options.title !== undefined ? { "aria-labelledby": titleId } : {}) },
  });
  if (options.title === undefined) {
    dialog.setAttribute("aria-label", options.message);
  }

  let given: string | null = null;
  const close = (value: string | null): void => {
    given = value;
    dialog.close();
  };
  const buttons = options.actions.map((action) =>
    makeButton({ label: action.label, kind: action.kind ?? "secondary", onClick: () => close(action.value) }),
  );
  const form = h("form", {
    className: "hb-dialog-form",
    attributes: { method: "dialog" },
    children: [
      options.title === undefined
        ? null
        : h("h2", {
            className: "hb-dialog-title",
            attributes: { id: titleId },
            children: [options.icon === undefined ? null : icon(options.icon, 18), document.createTextNode(options.title)],
          }),
      h("p", { className: "hb-dialog-message hb-selectable", text: options.message, attributes: { id: messageId } }),
      options.body,
      h("div", { className: "hb-dialog-actions", children: buttons }),
    ],
  });
  form.addEventListener("submit", (event) => {
    event.preventDefault();
    if (options.submit !== undefined) {
      const value = options.submit();
      if (value !== null) {
        close(value);
      }
    }
  });
  dialog.addEventListener("close", () => {
    dialog.remove();
    if (returnTo !== null && returnTo.isConnected) {
      returnTo.focus({ preventScroll: true });
    }

    answer(given);
  });
  dialog.append(form);
  document.body.append(dialog);
  dialog.showModal();
  (options.focus ?? buttons.find((_, index) => options.actions[index].kind === "primary") ?? buttons[0])?.focus();
}
