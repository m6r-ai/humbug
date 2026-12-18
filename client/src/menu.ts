/**
 * An item in a menu: its text and what it does, or a disabled item.
 */
export interface MenuItem {
  label: string;
  action: (() => void) | null;
}

let openMenu: HTMLElement | null = null;

function closeMenu(): void {
  openMenu?.remove();
  openMenu = null;
}

document.addEventListener("mousedown", (event) => {
  if (openMenu !== null && !openMenu.contains(event.target as Node)) {
    closeMenu();
  }
});
document.addEventListener("keydown", (event) => {
  if (event.key === "Escape") {
    closeMenu();
  }
});
window.addEventListener("blur", closeMenu);

/**
 * Show a menu where the user right-clicked, replacing any menu already open.
 */
export function showMenu(event: MouseEvent, items: MenuItem[]): void {
  event.preventDefault();
  closeMenu();
  const menu = document.createElement("div");
  menu.className = "menu";
  menu.setAttribute("role", "menu");
  for (const item of items) {
    const entry = document.createElement("button");
    entry.type = "button";
    entry.className = "menu-item";
    entry.setAttribute("role", "menuitem");
    entry.textContent = item.label;
    const { action } = item;
    entry.disabled = action === null;
    entry.addEventListener("click", () => {
      closeMenu();
      action?.();
    });
    menu.append(entry);
  }

  document.body.append(menu);
  const { innerWidth, innerHeight } = window;
  const { width, height } = menu.getBoundingClientRect();
  menu.style.left = `${Math.min(event.clientX, innerWidth - width - 4)}px`;
  menu.style.top = `${Math.min(event.clientY, innerHeight - height - 4)}px`;
  openMenu = menu;
}
