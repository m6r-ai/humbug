import { SearchRequests } from "./panels.ts";
import type { SearchGroup, SearchMatch, SearchResultsMessage } from "./protocol.ts";
import { fileIcon } from "./ui/file-icon.ts";
import { fileIconFor } from "./file-icons.ts";
import { icon } from "./ui/icons.ts";
import { plural, t } from "./i18n.ts";

/**
 * What the Search panel asks of Humbug.
 */
export interface SearchPanelActions {
  search(requestId: number, query: string, options: Record<string, boolean>): void;
  /** Open a match, with the search that found it, so the match can be shown. */
  open(group: SearchGroup, match: SearchMatch, ephemeral: boolean, query: string, options: Record<string, boolean>): void;
}

const TYPING_PAUSE_MS = 200;

/**
 * The Search panel: finds text and file names across the mindspace and its conversations.
 *
 * The search runs once the user pauses typing.  A click opens the match in a
 * tab the next one opened replaces, at its line or message, and a double click
 * opens it to stay.
 */
export class SearchPanel {
  readonly element: HTMLElement;
  private readonly input: HTMLInputElement;
  private readonly status: HTMLElement;
  private readonly list: HTMLElement;
  private readonly options = new Map<string, HTMLInputElement>();
  private readonly requests = new SearchRequests();
  private readonly actions: SearchPanelActions;
  private timer: number | undefined;
  private searched: { query: string; options: Record<string, boolean> } = { query: "", options: {} };

  constructor(actions: SearchPanelActions) {
    this.actions = actions;
    this.element = document.createElement("div");
    this.element.className = "panel search";
    this.input = document.createElement("input");
    this.input.type = "search";
    this.input.placeholder = t("Search the mindspace");
    this.input.setAttribute("aria-label", t("Search the mindspace"));
    this.input.addEventListener("input", () => this.searchSoon());
    const options = document.createElement("div");
    options.className = "search-options";
    for (const [name, label] of [
      ["case_sensitive", t("Match case")],
      ["whole_word", t("Whole word")],
      ["regexp", t("Regular expression")],
      ["include_hidden", t("Hidden files")],
    ]) {
      const option = document.createElement("label");
      const box = document.createElement("input");
      box.type = "checkbox";
      box.addEventListener("change", () => this.search());
      this.options.set(name, box);
      option.append(box, document.createTextNode(` ${label}`));
      options.append(option);
    }

    this.status = document.createElement("div");
    this.status.className = "search-status";
    this.list = document.createElement("div");
    this.list.className = "panel-list";
    this.element.append(this.input, options, this.status, this.list);
  }

  /** Put the cursor in the search box. */
  focus(): void {
    this.input.focus();
  }

  receive(message: SearchResultsMessage): void {
    if (!this.requests.isCurrent(message.request_id)) {
      return;
    }

    if (message.problem !== null) {
      this.status.textContent = message.problem;
      this.list.replaceChildren();
      return;
    }

    const count = message.results.reduce((total, group) => total + group.matches.length, 0);
    const found = { results: plural(count, "{count} result", "{count} results"), files: plural(message.results.length, "{count} file", "{count} files") };
    this.status.textContent =
      count === 0
        ? t("Nothing found.")
        : message.truncated
          ? t("{results} in {files} (only the first are shown)", found)
          : t("{results} in {files}", found);
    this.list.replaceChildren(...message.results.flatMap((group) => this.drawGroup(group)));
  }

  /** Forget the results from the mindspace that was open. */
  reset(): void {
    this.requests.next();
    this.status.textContent = "";
    this.list.replaceChildren();
  }

  private searchSoon(): void {
    window.clearTimeout(this.timer);
    this.timer = window.setTimeout(() => this.search(), TYPING_PAUSE_MS);
  }

  private search(): void {
    window.clearTimeout(this.timer);
    const requestId = this.requests.next();
    const query = this.input.value;
    if (query.trim() === "") {
      this.status.textContent = "";
      this.list.replaceChildren();
      return;
    }

    this.status.textContent = t("Searching…");
    const options: Record<string, boolean> = {};
    for (const [name, box] of this.options) {
      options[name] = box.checked;
    }

    this.searched = { query, options };
    this.actions.search(requestId, query, options);
  }

  private drawGroup(group: SearchGroup): HTMLElement[] {
    const heading = document.createElement("div");
    heading.className = "panel-heading search-file";
    heading.append(group.kind === "file" ? fileIcon(fileIconFor(group.path.split("/").pop() ?? "")) : icon("conversations", 14));
    heading.append(group.label);
    heading.title = group.label;
    const rows = group.matches.map((match) => {
      const row = document.createElement("div");
      row.className = "file-row search-match";
      row.style.paddingLeft = "16px";
      const text = document.createElement("span");
      text.className = "file-name";
      text.textContent = match.is_path_match
        ? t("File name matches")
        : match.line === null
          ? match.text
          : `${match.line}: ${match.text.trim()}`;
      row.append(text);
      row.title = text.textContent;
      const { query, options } = this.searched;
      row.addEventListener("click", () => this.actions.open(group, match, true, query, options));
      row.addEventListener("dblclick", () => this.actions.open(group, match, false, query, options));
      return row;
    });
    return [heading, ...rows];
  }
}
