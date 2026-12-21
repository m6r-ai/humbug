import { IS_MAC, h } from "./dom.ts";
import { shortcutGroups } from "./commands.ts";
import { t } from "./i18n.ts";
import { openModal } from "./ui/modal.ts";

/**
 * Show every command's shortcut, by menu, with a box that narrows them to those whose name or keys hold what is typed.
 */
export function showShortcutSheet(): void {
  const search = h("input", {
    className: "hb-input shortcut-search",
    attributes: { type: "search", placeholder: t("Search shortcuts"), "aria-label": t("Search shortcuts"), spellcheck: "false" },
  });
  const list = h("div", { className: "shortcut-sheet-groups" });
  const draw = (): void => {
    const groups = shortcutGroups(IS_MAC, search.value);
    list.replaceChildren(
      ...(groups.length === 0
        ? [h("p", { className: "shortcut-sheet-empty", text: t("No shortcut matches.") })]
        : groups.map((group) =>
            h("section", {
              className: "shortcut-group",
              children: [
                h("h3", { text: group.title }),
                h("dl", {
                  children: group.shortcuts.flatMap((shortcut) => [
                    h("dt", { text: shortcut.label }),
                    h("dd", { children: [h("kbd", { text: shortcut.keys })] }),
                  ]),
                }),
              ],
            }),
          )),
    );
  };
  search.addEventListener("input", draw);
  draw();
  openModal({ title: t("Keyboard Shortcuts"), icon: "tools", size: "wide", body: h("div", { className: "shortcut-sheet", children: [search, list] }) });
  search.focus();
}
