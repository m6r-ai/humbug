import { imageSource } from "./address.ts";
import { colourLine } from "./highlight.ts";
import { t } from "./i18n.ts";
import type { CodeSpan, MarkdownNode, PreviewBlock, PreviewMessage } from "./protocol.ts";

/**
 * What drawn Markdown does when the user follows a link in it.
 */
export interface PreviewActions {
  /** The backend's WebSocket address, which images are fetched relative to. */
  socketUrl: string;
  /** Follow a link: to a path, relative to the previewed file or absolute, or to the web. */
  openLink(url: string): void;
  /** Bring the heading with this anchor into view. */
  scrollToAnchor(anchor: string): void;
}

const BLOCK_TAGS: Record<string, keyof HTMLElementTagNameMap> = {
  document: "div",
  paragraph: "p",
  ordered_list: "ol",
  unordered_list: "ul",
  list_item: "li",
  bold: "strong",
  emphasis: "em",
  strikethrough: "s",
  line_break: "br",
  table: "table",
  table_header: "thead",
  table_body: "tbody",
  table_row: "tr",
  horizontal_rule: "hr",
  blockquote: "blockquote",
};

/**
 * Normalise an anchor the way heading anchors are made, so a link written by
 * hand finds its heading.
 */
export function normalizeAnchor(anchor: string): string {
  let normalized = anchor.toLowerCase().replaceAll(" ", "-").replace(/[^a-z0-9-]/g, "");
  if (/^[0-9]/.test(normalized)) {
    normalized = `h-${normalized}`;
  }

  return normalized;
}

function renderChildren(node: MarkdownNode, parent: Node, actions: PreviewActions): void {
  for (const child of node.children) {
    parent.appendChild(renderNode(child, actions));
  }
}

function renderLink(node: MarkdownNode, actions: PreviewActions): HTMLElement {
  const url = node.url ?? "";
  const link = document.createElement("a");
  link.href = "#";
  link.title = node.title ?? url;
  link.addEventListener("click", (event) => {
    event.preventDefault();
    if (url.startsWith("#")) {
      actions.scrollToAnchor(url.slice(1));
    } else if (url !== "") {
      actions.openLink(url);
    }
  });

  renderChildren(node, link, actions);
  return link;
}

function renderImage(node: MarkdownNode, actions: PreviewActions): HTMLElement {
  const source = imageSource(actions.socketUrl, node.url ?? "");
  if (source === null) {
    const placeholder = document.createElement("span");
    placeholder.className = "image-placeholder";
    placeholder.textContent = node.alt || node.url || t("image");
    placeholder.title = t("{url} (web images are not loaded)", { url: node.url ?? "" });
    return placeholder;
  }

  const image = document.createElement("img");
  image.src = source;
  image.alt = node.alt ?? "";
  if (node.title) {
    image.title = node.title;
  }

  return image;
}

/**
 * Draw a tree of Markdown nodes.
 */
export function renderNode(node: MarkdownNode, actions: PreviewActions): Node {
  let element: HTMLElement;
  switch (node.kind) {
    case "text":
      return document.createTextNode(node.text ?? "");

    case "inline_code":
      element = document.createElement("code");
      element.textContent = node.text ?? "";
      return element;

    case "link":
      return renderLink(node, actions);

    case "image":
      return renderImage(node, actions);

    case "heading":
      element = document.createElement(`h${node.level ?? 1}` as keyof HTMLElementTagNameMap);
      if (node.anchor) {
        element.dataset.anchor = node.anchor;
      }

      break;

    case "code_block": {
      element = document.createElement("pre");
      const code = document.createElement("code");
      appendCode(code, node.text ?? "", node.lines);
      element.append(code);
      if (node.language) {
        element.dataset.language = node.language;
      }

      break;
    }

    case "table_cell":
      element = document.createElement(node.header ? "th" : "td");
      if (node.align === "center" || node.align === "right") {
        element.style.textAlign = node.align;
      }

      break;

    default:
      element = document.createElement(BLOCK_TAGS[node.kind] ?? "div");
      if (node.kind === "document") {
        element.className = "markdown";
      }

      if (node.kind === "ordered_list" && node.start !== undefined && node.start !== 1) {
        (element as HTMLOListElement).start = node.start;
      }
  }

  if (node.line !== undefined) {
    element.dataset.line = String(node.line);
  }

  if (node.kind !== "code_block") {
    renderChildren(node, element, actions);
  }

  return element;
}

/**
 * Put a code block's text in an element, in Humbug's colours where it has them.
 *
 * A line whose colours do not fit its text is drawn plain, as an editor draws one.
 */
function appendCode(code: HTMLElement, text: string, colours: CodeSpan[][] | undefined): void {
  if (colours === undefined) {
    code.textContent = text;
    return;
  }

  text.split("\n").forEach((line, index) => {
    if (index > 0) {
      code.append("\n");
    }

    const runs = colourLine(line, colours[index]);
    if (runs === null) {
      code.append(line);
      return;
    }

    for (const [run, style] of runs) {
      const span = document.createElement("span");
      span.className = `syntax-${style}`;
      span.textContent = run;
      code.append(span);
    }
  });
}

function renderFile(text: string): HTMLElement {
  const pre = document.createElement("pre");
  pre.className = "preview-file";
  const lines = text.endsWith("\n") ? text.slice(0, -1).split("\n") : text.split("\n");
  lines.forEach((line, index) => {
    const row = document.createElement("div");
    row.dataset.line = String(index);
    row.textContent = line === "" ? "\n" : line;
    pre.append(row);
  });
  return pre;
}

function renderBlock(block: PreviewBlock, index: number, actions: PreviewActions): HTMLElement {
  const element = document.createElement("div");
  element.className = "preview-block";
  element.dataset.block = String(index);
  if (block.source) {
    element.dataset.source = "true";
  }

  element.append(block.kind === "file" ? renderFile(block.text) : renderNode(block.tree, actions));
  return element;
}

/**
 * Draw a preview's content: its blocks, or the message it has instead.
 */
export function renderPreview(message: PreviewMessage, actions: PreviewActions): HTMLElement {
  const container = document.createElement("div");
  container.className = "preview";
  if (message.message !== null) {
    container.classList.add("preview-message");
    container.textContent = message.message;
    return container;
  }

  container.append(...message.blocks.map((block, index) => renderBlock(block, index, actions)));
  return container;
}
