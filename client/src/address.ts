/**
 * Return where the window loads an image from, or null if it does not load it.
 *
 * A file is fetched from the backend, with the same token as the WebSocket.  An
 * image embedded in the Markdown is used as it is.  An image on the web is not
 * fetched, so a preview never reaches out to the network by itself.
 */
export function imageSource(socketUrl: string, url: string): string | null {
  if (/^data:image\//i.test(url)) {
    return url;
  }

  if (/^[a-z][a-z0-9+.-]*:/i.test(url) && !/^[a-z]:[\\/]/i.test(url)) {
    return null;
  }

  const address = new URL(socketUrl);
  address.protocol = address.protocol === "wss:" ? "https:" : "http:";
  address.pathname = "/image";
  address.searchParams.set("path", url);
  return address.toString();
}

/**
 * Return the index of the greatest value that is at most target, or -1 if every value is greater.
 *
 * The values must be in ascending order.
 */
export function lastAtOrBefore(values: readonly number[], target: number): number {
  let found = -1;
  for (let index = 0; index < values.length; index++) {
    if (values[index] > target) {
      break;
    }

    found = index;
  }

  return found;
}
