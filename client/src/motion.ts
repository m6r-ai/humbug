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

  let fallback = 0;
  // A scroll that is already where it is going ends without a scrollend, so a glide also ends once the view
  // has been still for a moment; a slow machine's glide that is still moving is not cut short.
  const wait = (): void => {
    clearTimeout(fallback);
    fallback = window.setTimeout(finish, 300);
  };
  const stop = (): void => {
    clearTimeout(fallback);
    scroller.removeEventListener("scroll", wait);
    scroller.removeEventListener("scrollend", finish);
    scroller.removeEventListener("wheel", stop);
    scroller.removeEventListener("pointerdown", stop);
    scroller.removeEventListener("touchstart", stop);
  };
  const finish = (): void => {
    stop();
    settle?.();
  };
  wait();
  scroller.addEventListener("scroll", wait, { passive: true });
  scroller.addEventListener("scrollend", finish);
  scroller.addEventListener("wheel", stop, { passive: true });
  scroller.addEventListener("pointerdown", stop);
  scroller.addEventListener("touchstart", stop, { passive: true });
  scroller.scrollTo({ top, behavior: "smooth" });
  return stop;
}

/**
 * Play an element's entrance, the `hb-enter` animation, as it is shown in place of something else.
 *
 * The class is taken off once the animation ends, so the next entrance plays
 * again.  Under reduced motion the animation's duration is 0, and nothing moves.
 */
export function playEntrance(node: HTMLElement): void {
  node.classList.remove("hb-enter");
  // Reading the layout makes the browser see the class as gone, so adding it again restarts the animation.
  void node.offsetWidth;
  node.classList.add("hb-enter");
  // An entrance cut short, by the element leaving the page, ends too, or it would play again each time the element came back.
  const done = (): void => {
    node.classList.remove("hb-enter");
    node.removeEventListener("animationend", done);
    node.removeEventListener("animationcancel", done);
  };
  node.addEventListener("animationend", done);
  node.addEventListener("animationcancel", done);
}
