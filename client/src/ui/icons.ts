/**
 * Humbug's icons: line drawings on a 16-unit grid, drawn with the current text colour.
 *
 * Each is a list of SVG path commands, so an icon is built from DOM calls and
 * never from markup.
 */
const PATHS = {
  files: ["M3 2.5h6l3.5 3.5v7.5H3z", "M9 2.5V6h3.5"],
  conversations: ["M2.5 3.5h11v7h-6l-3 2.5v-2.5h-2z", "M5 6.5h6", "M5 8.5h4"],
  branch: ["M5 3v10", "M11 3v3.5c0 2-2 2.5-6 4", "M5 3.2a1.3 1.3 0 1 0 0 .1", "M11 3.2a1.3 1.3 0 1 0 0 .1", "M5 13a1.3 1.3 0 1 0 0 .1"],
  journal: ["M8 4.5V8l2.5 1.5", "M3.2 5.5A5.5 5.5 0 1 1 2.5 8", "M2.5 3v2.5H5"],
  trash: ["M3 4.5h10", "M6 4.5V3h4v1.5", "M4.5 4.5l.7 9h5.6l.7-9", "M6.8 7v4.5", "M9.2 7v4.5"],
  search: ["M7 3a4 4 0 1 1 0 8a4 4 0 1 1 0-8z", "M10 10l3.5 3.5"],
  settings: [
    "M8 5.6a2.4 2.4 0 1 1 0 4.8a2.4 2.4 0 1 1 0-4.8z",
    "M8 1.8v1.7M8 12.5v1.7M1.8 8h1.7M12.5 8h1.7M3.6 3.6l1.2 1.2M11.2 11.2l1.2 1.2M3.6 12.4l1.2-1.2M11.2 4.8l1.2-1.2",
  ],
  close: ["M4 4l8 8", "M12 4l-8 8"],
  chevronRight: ["M6 3.5L10.5 8L6 12.5"],
  chevronDown: ["M3.5 6L8 10.5L12.5 6"],
  plus: ["M8 3v10", "M3 8h10"],
  more: ["M3.5 8h.1", "M8 8h.1", "M12.5 8h.1"],
  check: ["M3 8.5l3 3l7-7"],
  info: ["M8 2.5a5.5 5.5 0 1 1 0 11a5.5 5.5 0 1 1 0-11z", "M8 7.2v3.8", "M8 5h.1"],
  warning: ["M8 2.5l6 10.5H2z", "M8 6.5v3", "M8 11.3h.1"],
  error: ["M8 2.5a5.5 5.5 0 1 1 0 11a5.5 5.5 0 1 1 0-11z", "M5.8 5.8l4.4 4.4", "M10.2 5.8l-4.4 4.4"],
  terminal: ["M2.5 3.5h11v9h-11z", "M5 6.5l2 1.5l-2 1.5", "M8.5 10h2.5"],
  editor: ["M3 2.5h6l3.5 3.5v7.5H3z", "M5.5 8h5", "M5.5 10.5h3.5"],
  preview: ["M1.8 8c1.6-2.8 3.7-4.2 6.2-4.2s4.6 1.4 6.2 4.2c-1.6 2.8-3.7 4.2-6.2 4.2S3.4 10.8 1.8 8z", "M8 6.3a1.7 1.7 0 1 1 0 3.4a1.7 1.7 0 1 1 0-3.4z"],
  diff: ["M4.5 2.5v6", "M1.5 5.5h6", "M8.5 12h6", "M11.5 2.5l-3 11"],
  send: ["M2.5 8L13.5 3l-3.5 10.5l-2.5-4z", "M7.5 9.5l6-6.5"],
  stop: ["M4.5 4.5h7v7h-7z"],
  sparkle: ["M8 2l1.5 4.5L14 8l-4.5 1.5L8 14l-1.5-4.5L2 8l4.5-1.5z"],
  folder: ["M2.5 4.5h4l1.2 1.5h5.8v6.5h-11z"],
  folderOpen: ["M2.5 12.5V4.5h4l1.2 1.5h4.8v1.5", "M2.5 12.5l1.5-5h10l-1.5 5z"],
  pin: ["M9.5 2.5l4 4", "M11.5 4.5l-3.5 3.5", "M6 6l4 4", "M8 8l-5 5"],
} as const;

export type IconName = keyof typeof PATHS;

const SVG = "http://www.w3.org/2000/svg";

/**
 * Make an icon, hidden from screen readers, which read the label of what holds it.
 */
export function icon(name: IconName, size = 16): SVGSVGElement {
  const svg = document.createElementNS(SVG, "svg");
  svg.setAttribute("viewBox", "0 0 16 16");
  svg.setAttribute("width", String(size));
  svg.setAttribute("height", String(size));
  svg.setAttribute("fill", "none");
  svg.setAttribute("stroke", "currentColor");
  svg.setAttribute("stroke-width", "1.3");
  svg.setAttribute("stroke-linecap", "round");
  svg.setAttribute("stroke-linejoin", "round");
  svg.setAttribute("aria-hidden", "true");
  svg.setAttribute("class", `hb-icon hb-icon-${name}`);
  for (const d of PATHS[name]) {
    const path = document.createElementNS(SVG, "path");
    path.setAttribute("d", d);
    svg.append(path);
  }

  return svg;
}
