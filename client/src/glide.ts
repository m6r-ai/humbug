/** Whether the system asks for as little motion as possible. */
export function prefersReducedMotion(): boolean {
  return window.matchMedia("(prefers-reduced-motion: reduce)").matches;
}

/**
 * Scroll a view smoothly to a position, then call `settle` once it is there.
 *
 * With reduced motion asked for, the view is put there at once.  The user
 * scrolling or pressing in the view stops the glide where it is, and `settle`
 * is then not called, so the view is never pulled from where they took it.
 * Returns a function that stops the glide.
 */
export function glide(scroller: HTMLElement, top: number, settle?: () => void): () => void {
  if (prefersReducedMotion()) {
    scroller.scrollTop = top;
    settle?.();
    return () => undefined;
  }

  const stop = (): void => {
    clearTimeout(fallback);
    scroller.removeEventListener("scrollend", finish);
    scroller.removeEventListener("wheel", stop);
    scroller.removeEventListener("pointerdown", stop);
    scroller.removeEventListener("touchstart", stop);
  };
  const finish = (): void => {
    stop();
    settle?.();
  };
  // A scroll that is already where it is going ends without a scrollend.
  const fallback = window.setTimeout(finish, 1500);
  scroller.addEventListener("scrollend", finish);
  scroller.addEventListener("wheel", stop, { passive: true });
  scroller.addEventListener("pointerdown", stop);
  scroller.addEventListener("touchstart", stop, { passive: true });
  scroller.scrollTo({ top, behavior: "smooth" });
  return stop;
}
