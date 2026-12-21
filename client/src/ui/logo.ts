import logoUrl from "../../icons/128x128@2x.png";

/**
 * Humbug's logo, as the app's icon shows it, at a size in pixels.
 *
 * It is decorative wherever it appears beside Humbug's name, so it is hidden
 * from screen readers.
 */
export function humbugLogo(size: number): HTMLImageElement {
  const image = document.createElement("img");
  image.src = logoUrl;
  image.width = size;
  image.height = size;
  image.alt = "";
  image.className = "hb-logo";
  image.draggable = false;
  return image;
}
