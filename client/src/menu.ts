import { h } from "./dom.ts";
import { isRightToLeft } from "./i18n.ts";

/**
 * An item in a menu: its text and what it does, or a disabled item.
 */
export interface MenuItem {
  label: string;
  action: (() => void) | null;
}

let openMenu: { element: HTMLElement; returnTo: HTMLElement | null } | null = null;

function closeMenu(restoreFocus: boolean): void {
  if (openMenu === null) {
    return;
  }

  const { element, returnTo } = openMenu;
  openMenu = null;
  element.remove();
  if (restoreFocus && returnTo !== null && returnTo.isConnected) {
    returnTo.focus({ preventScroll: true });
  }
}

let listening = false;

/**
 * Close an open menu when the user presses elsewhere or leaves the window, listening from the first menu shown.
 *
 * Listening only then lets a module that shows menus be loaded where there is no page, as its tests are.
 */
function listenForDismissal(): void {
  if (listening) {
    return;
  }

  listening = true;
  document.addEventListener("mousedown", (event) => {
    if (openMenu !== null && !openMenu.element.contains(event.target as Node)) {
      closeMenu(false);
    }
  });
  window.addEventListener("blur", () => closeMenu(false));
}

/**
 * Move the keyboard within an open menu: arrows, Home and End, and the first letter of an item.
 */
function onMenuKey(event: KeyboardEvent, entries: HTMLButtonElement[]): void {
  const enabled = entries.filter((entry) => !entry.disabled);
  const index = enabled.indexOf(document.activeElement as HTMLButtonElement);
  let target: HTMLButtonElement | undefined;
  if (event.key === "ArrowDown") {
    target = enabled[(index + 1) % enabled.length];
  } else if (event.key === "ArrowUp") {
    target = enabled[(index - 1 + enabled.length) % enabled.length];
  } else if (event.key === "Home") {
    target = enabled[0];
  } else if (event.key === "End") {
    target = enabled[enabled.length - 1];
  } else if (event.key === "Escape" || event.key === "Tab") {
    event.preventDefault();
    closeMenu(true);
    return;
  } else if (event.key.length === 1 && /\S/.test(event.key)) {
    const letter = event.key.toLowerCase();
    const after = [...enabled.slice(index + 1), ...enabled.slice(0, index + 1)];
    target = after.find((entry) => entry.textContent?.trim().toLowerCase().startsWith(letter));
  }

  if (target !== undefined) {
    event.preventDefault();
    target.focus();
  }
}

/**
 * Show a menu where the user right-clicked, or below the element a key opened it from, replacing any menu already open.
 *
 * The first item that can be chosen has the keyboard, so the menu is used
 * from the keyboard as well as the pointer; Escape closes it and gives the
 * keyboard back.
 */
export function showMenu(event: MouseEvent, items: (MenuItem | "separator")[]): void {
  event.preventDefault();
  listenForDismissal();
  closeMenu(false);
  const returnTo = document.activeElement instanceof HTMLElement ? document.activeElement : null;
  const children: HTMLElement[] = [];
  const entries: HTMLButtonElement[] = [];
  for (const item of items) {
    if (item === "separator") {
      children.push(h("div", { className: "hb-menu-separator", attributes: { role: "separator" } }));
      continue;
    }


    const entry = h("button", {
      className: "hb-menu-item",
      text: item.label,
      attributes: { type: "button", role: "menuitem", tabindex: "-1" },
    });
    const { action } = item;
    entry.disabled = action === null;
    entry.addEventListener("click", () => {
      closeMenu(true);
      action?.();
    });
    entry.addEventListener("mousemove", () => {
      if (!entry.disabled && document.activeElement !== entry) {
        entry.focus({ preventScroll: true });
      }
    });
    entries.push(entry);
    children.push(entry);
  }

  const menu = h("div", { className: "hb-menu menu", attributes: { role: "menu" }, children });
  menu.addEventListener("keydown", (keyEvent) => onMenuKey(keyEvent, entries));
  menu.addEventListener("contextmenu", (menuEvent) => menuEvent.preventDefault());
  document.body.append(menu);

  // A menu opened from the keyboard has no pointer position, so it opens below what has the keyboard.
  let { clientX: x, clientY: y } = event;
  if (x === 0 && y === 0 && returnTo !== null) {
    const box = returnTo.getBoundingClientRect();
    x = isRightToLeft() ? box.right - 8 : box.left + 8;
    y = box.bottom;
  }

  const { innerWidth, innerHeight } = window;
  const { width, height } = menu.getBoundingClientRect();
  // The menu opens towards the end of the line from the pointer: leftwards in Arabic.
  const start = isRightToLeft() ? x - width : x;
  menu.style.left = `${Math.max(4, Math.min(start, innerWidth - width - 4))}px`;
  menu.style.top = `${Math.max(4, Math.min(y, innerHeight - height - 4))}px`;
  openMenu = { element: menu, returnTo };
  entries.find((entry) => !entry.disabled)?.focus({ preventScroll: true });
}
