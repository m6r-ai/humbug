import { FILE_ICON_SHAPES } from "../file-icon-data.ts";
import { BADGE_ICON } from "../file-icons.ts";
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
  if (choice.icon === BADGE_ICON) {
    drawBadge(svg, choice.label ?? "", colours.accentColor);
    return svg;
  }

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

/**
 * Draw a page with a folded corner and a band across it in the document's colour, labelled with its kind.
 *
 * The page is the theme's, so it sits in a light or a dark tree alike; the
 * band's colour and label are what tell one kind of document from another.
 */
function drawBadge(svg: SVGSVGElement, label: string, colour: string): void {
  const shape = (tag: string, attributes: Record<string, string>, styles: Record<string, string> = {}): SVGElement => {
    const element = document.createElementNS(SVG, tag);
    for (const [name, value] of Object.entries(attributes)) {
      element.setAttribute(name, value);
    }

    for (const [name, value] of Object.entries(styles)) {
      element.style.setProperty(name, value);
    }

    svg.append(element);
    return element;
  };
  shape(
    "path",
    { d: "M24 5 H60 L84 29 V89 A6 6 0 0 1 78 95 H24 A6 6 0 0 1 18 89 V11 A6 6 0 0 1 24 5 Z", "stroke-width": "5", "stroke-linejoin": "round" },
    { fill: "var(--hb-file-page)", stroke: "var(--hb-file-page-edge)" },
  );
  shape("path", { d: "M60 5 V23 A6 6 0 0 0 66 29 H84", fill: "none", "stroke-width": "5", "stroke-linejoin": "round" }, { stroke: "var(--hb-file-page-edge)" });
  shape("rect", { x: "4", y: "44", width: "76", height: "42", rx: "8" }, { fill: colour });
  // A long label is squeezed to the band's width rather than spilling past it.
  const text = shape(
    "text",
    {
      x: "42",
      y: "66",
      "text-anchor": "middle",
      "dominant-baseline": "central",
      "font-size": label.length > 2 ? "30" : "38",
      "font-weight": "800",
      "font-family": "system-ui, -apple-system, 'Segoe UI', sans-serif",
      ...(label.length > 2 ? { textLength: "64", lengthAdjust: "spacingAndGlyphs" } : {}),
    },
    { fill: "#ffffff" },
  );
  text.textContent = label;
}
