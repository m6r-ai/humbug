import { h } from "../dom.ts";
import { t } from "../i18n.ts";
import { makeButton } from "./button.ts";
import { icon } from "./icons.ts";
import type { IconName } from "./icons.ts";

/**
 * What a modal window holds: its title, its content, the buttons along its foot, and how wide it is.
 */
export interface ModalOptions {
  title: string;
  icon?: IconName;
  body: HTMLElement;
  /** The buttons along its foot, if any; the content may have its own. */
  footer?: HTMLElement[];
  /** A wide modal for content with its own navigation, such as the settings; a large one for a longer form. */
  size?: "medium" | "large" | "wide";
  /** Whether the user can close it without choosing anything; a modal with nothing behind it to go back to cannot be. */
  dismissable?: boolean;
  /** Called once it has closed, however that happened. */
  onClose?: () => void;
}

/**
 * A modal window open over the rest of the window, which closes it.
 */
export interface Modal {
  readonly element: HTMLDialogElement;
  close(): void;
}

let counter = 0;

/**
 * Open a modal window with a title bar and a close button.
 *
 * The rest of the window cannot be reached while it is open; Escape or the
 * close button closes it, and the keyboard goes back to where it was.
 */
export function openModal(options: ModalOptions): Modal {
  counter += 1;
  const titleId = `hb-modal-title-${counter}`;
  const returnTo = document.activeElement instanceof HTMLElement ? document.activeElement : null;
  const dialog = h("dialog", {
    className: `hb-modal hb-modal-${options.size ?? "medium"}`,
    attributes: { "aria-labelledby": titleId },
  });
  const close = makeButton({ label: t("Close"), icon: "close", iconOnly: true, kind: "ghost", size: "sm", onClick: () => dialog.close() });
  if (options.dismissable === false) {
    close.hidden = true;
    // Escape asks a dialog to cancel; one that cannot be dismissed stays.
    dialog.addEventListener("cancel", (event) => event.preventDefault());
  }

  const header = h("header", {
    className: "hb-modal-header",
    children: [
      h("h2", {
        className: "hb-modal-title",
        attributes: { id: titleId },
        children: [options.icon === undefined ? null : icon(options.icon, 16), document.createTextNode(options.title)],
      }),
      close,
    ],
  });
  dialog.append(header, h("div", { className: "hb-modal-body", children: [options.body] }));
  if (options.footer !== undefined) {
    dialog.append(h("footer", { className: "hb-modal-footer", children: options.footer }));
  }

  dialog.addEventListener("close", () => {
    dialog.remove();
    if (returnTo !== null && returnTo.isConnected) {
      returnTo.focus({ preventScroll: true });
    }

    options.onClose?.();
  });
  document.body.append(dialog);
  dialog.showModal();
  return { element: dialog, close: () => dialog.close() };
}
