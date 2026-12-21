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
    "M12.64 6.77L14.21 6.93L14.21 9.07L12.64 9.23L12.15 10.41L13.14 11.64L11.64 13.14L10.41 12.15L9.23 12.64L9.07 14.21L6.93 14.21L6.77 12.64L5.59 12.15L4.36 13.14L2.86 11.64L3.85 10.41L3.36 9.23L1.79 9.07L1.79 6.93L3.36 6.77L3.85 5.59L2.86 4.36L4.36 2.86L5.59 3.85L6.77 3.36L6.93 1.79L9.07 1.79L9.23 3.36L10.41 3.85L11.64 2.86L13.14 4.36L12.15 5.59z",
    "M8 6a2 2 0 1 1 0 4a2 2 0 1 1 0-4z",
  ],
  palette: [
    "M8 2.5a5.5 5.5 0 1 0 0 11c1 0 1.2-.8.8-1.5c-.5-.8 0-1.8 1-1.8h1.4a2.3 2.3 0 0 0 2.3-2.3C13.5 4.9 11.1 2.5 8 2.5z",
    "M5.2 7.4h.1",
    "M7 5h.1",
    "M10.1 5.6h.1",
  ],
  plug: ["M6 2.5v3", "M10 2.5v3", "M4.5 5.5h7v2.2a3.5 3.5 0 0 1-7 0z", "M8 11.2v2.3"],
  shield: ["M8 2.2l5 1.8v3.6c0 3-2.1 5.2-5 6.2c-2.9-1-5-3.2-5-6.2V4z", "M6 8l1.5 1.5L10.3 6.7"],
  globe: [
    "M8 2.5a5.5 5.5 0 1 1 0 11a5.5 5.5 0 1 1 0-11z",
    "M2.5 8h11",
    "M8 2.5c1.6 1.6 2.3 3.4 2.3 5.5S9.6 11.9 8 13.5",
    "M8 2.5C6.4 4.1 5.7 5.9 5.7 8s.7 3.9 2.3 5.5",
  ],
  tools: ["M10.5 2.8a3 3 0 0 0-3.2 4L2.8 11.3a1.3 1.3 0 0 0 1.9 1.9l4.5-4.5a3 3 0 0 0 4-3.2l-1.8 1.8l-1.7-.4l-.4-1.7z"],
  columns: ["M2.5 3h11v10h-11z", "M8 3v10"],
  close: ["M4 4l8 8", "M12 4l-8 8"],
  chevronLeft: ["M10 3.5L5.5 8L10 12.5"],
  chevronRight: ["M6 3.5L10.5 8L6 12.5"],
  chevronDown: ["M3.5 6L8 10.5L12.5 6"],
  chevronUp: ["M3.5 10L8 5.5L12.5 10"],
  tabs: ["M2.5 5.5h8.5v8h-8.5z", "M5 3h8.5v8"],
  gotoLine: ["M3 4h10", "M3 12h10", "M6 8h7", "M3 6.5L4.8 8L3 9.5"],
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
  paperclip: ["M10.5 5L6 9.5a1.2 1.2 0 0 0 1.7 1.7l5-5a2.6 2.6 0 0 0-3.7-3.7l-5.2 5.2a4 4 0 0 0 5.7 5.7L13.5 9"],
  copy: ["M5.5 5.5h7v8h-7z", "M3.5 10.5v-8h6"],
  pencil: ["M10.5 3l2.5 2.5l-7 7H3.5V10z", "M9 4.5l2.5 2.5"],
  refresh: ["M12.8 6.5A5 5 0 1 0 13 9", "M13 3v3.5H9.5"],
  share: ["M8 2.5v8", "M5 5.5l3-3l3 3", "M4.5 8H3.5v5.5h9V8h-1"],
  download: ["M8 2.5v8", "M5 7.5l3 3l3-3", "M3 13.5h10"],
  arrowDown: ["M8 3v10", "M4 9l4 4l4-4"],
  sparkle: ["M8 2l1.5 4.5L14 8l-4.5 1.5L8 14l-1.5-4.5L2 8l4.5-1.5z"],
  folder: ["M2.5 4.5h4l1.2 1.5h5.8v6.5h-11z"],
  folderOpen: ["M2.5 12.5V4.5h4l1.2 1.5h4.8v1.5", "M2.5 12.5l1.5-5h10l-1.5 5z"],
  pin: ["M9.5 2.5l4 4", "M11.5 4.5l-3.5 3.5", "M6 6l4 4", "M8 8l-5 5"],
  newFile: ["M8.5 13.5H3v-11h5.5l3.5 3.5V8", "M12 10.5v4", "M10 12.5h4"],
  newFolder: ["M9 12.5H1.5v-8h4l1.2 1.5h6.8v3", "M12 9.5v5", "M9.5 12h5"],
  newConversation: ["M9 11.5H5.5L3 13.5v-2H2.5v-8h11v4.5", "M12 9.5v5", "M9.5 12h5"],
  overview: ["M2.5 2.5h4.5v4.5h-4.5z", "M9 2.5h4.5v4.5H9z", "M2.5 9h4.5v4.5h-4.5z", "M9 9h4.5v4.5H9z"],
  carousel: ["M5 3h6v10H5z", "M2.5 4.5v7", "M13.5 4.5v7"],
  back: ["M13 8H3", "M7 4L3 8l4 4"],
  forward: ["M3 8h10", "M9 4l4 4l-4 4"],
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
