import { FILE_ICON_SHAPES } from "../file-icon-data.ts";
import type { FileIconChoice } from "../file-icons.ts";

const SVG = "http://www.w3.org/2000/svg";

/** What each colour name in the icon pack is drawn in. */
const COLOURS: Record<string, string> = {
  currentColor: "currentColor",
  folderColor: "var(--hb-file-folder)",
};

/**
 * Draw an icon from the file icon pack, for a file tree's row.
 *
 * A file type's own accent colour is the one colour drawn that does not come
 * from the theme: it says what the file is, as a language's colour does.
 */
export function fileIcon(choice: FileIconChoice, size = 16, folderColour = "var(--hb-file-folder)"): SVGSVGElement {
  const svg = document.createElementNS(SVG, "svg");
  svg.setAttribute("viewBox", "0 0 100 100");
  svg.setAttribute("width", String(size));
  svg.setAttribute("height", String(size));
  svg.setAttribute("aria-hidden", "true");
  svg.setAttribute("class", `hb-file-icon hb-file-icon-${choice.icon}`);
  const colours: Record<string, string> = { ...COLOURS, folderColor: folderColour, accentColor: choice.accent ?? "var(--hb-file-accent)" };
  for (const [tag, attributes] of FILE_ICON_SHAPES[choice.icon] ?? FILE_ICON_SHAPES.file) {
    const shape = document.createElementNS(SVG, tag);
    for (const [name, value] of Object.entries(attributes)) {
      if (name === "#text") {
        shape.textContent = value;
      } else if ((name === "fill" || name === "stroke") && value in colours) {
        // A theme's colour is a custom property, which only a style can use.
        shape.style.setProperty(name, colours[value]);
      } else {
        shape.setAttribute(name, value);
      }
    }

    svg.append(shape);
  }

  return svg;
}
