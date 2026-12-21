/**
 * Return a button that runs an action when clicked.
 */
export function button(label: string, className: string, onClick: () => void): HTMLButtonElement {
  const node = document.createElement("button");
  node.type = "button";
  node.className = className;
  node.textContent = label;
  node.addEventListener("click", onClick);
  return node;
}

/** Whether the window runs on Apple's systems, where Command is the shortcut modifier. */
export const IS_MAC = /Mac|iPhone|iPad/.test(navigator.platform);

/**
 * What an element is made with: its classes, attributes, text, and children.
 *
 * Text is always set as text, never parsed as HTML, so nothing an AI or a
 * file wrote can become markup in the window.
 */
export interface ElementOptions {
  className?: string;
  text?: string;
  title?: string;
  attributes?: Record<string, string>;
  children?: (Node | null | undefined | false)[];
}

/**
 * Make an element.
 */
export function h<K extends keyof HTMLElementTagNameMap>(tag: K, options: ElementOptions = {}): HTMLElementTagNameMap[K] {
  const node = document.createElement(tag);
  if (options.className !== undefined) {
    node.className = options.className;
  }

  if (options.text !== undefined) {
    node.textContent = options.text;
  }

  if (options.title !== undefined) {
    node.title = options.title;
  }

  for (const [name, value] of Object.entries(options.attributes ?? {})) {
    node.setAttribute(name, value);
  }

  for (const child of options.children ?? []) {
    if (child) {
      node.append(child);
    }
  }

  return node;
}
