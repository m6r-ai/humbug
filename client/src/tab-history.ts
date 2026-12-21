/**
 * The tabs the user has focused, in order, so the title bar can go back and forward through them.
 *
 * The history follows the layout: each focus the server reports is a step,
 * unless it is the step Back or Forward asked for, and a tab that closes
 * leaves the history.
 */
export class TabHistory {
  private entries: string[] = [];
  private index = -1;
  private pending: number | null = null;
  private readonly limit: number;

  constructor(limit = 50) {
    this.limit = limit;
  }

  /**
   * Take the focused tab and the tabs that are open from a layout.
   */
  update(focused: string | null, open: ReadonlySet<string>): void {
    const kept: string[] = [];
    let index = -1;
    let pending: number | null = null;
    this.entries.forEach((id, at) => {
      if (open.has(id) && kept[kept.length - 1] !== id) {
        kept.push(id);
      }

      if (at <= this.index) {
        index = kept.length - 1;
      }

      if (at === this.pending && kept[kept.length - 1] === id) {
        pending = kept.length - 1;
      }
    });
    this.entries = kept;
    this.index = index;
    const asked = pending;
    this.pending = null;
    if (asked !== null && this.entries[asked] === focused) {
      this.index = asked;
      return;
    }

    if (focused === null || this.entries[this.index] === focused) {
      return;
    }

    this.entries = [...this.entries.slice(0, this.index + 1), focused].slice(-this.limit);
    this.index = this.entries.length - 1;
  }

  /** Whether there is a tab to go back to. */
  canGoBack(): boolean {
    return this.index > 0;
  }

  /** Whether there is a tab to go forward to. */
  canGoForward(): boolean {
    return this.index < this.entries.length - 1;
  }

  /**
   * Return the tab to focus to go back, or null if there is none.
   */
  back(): string | null {
    return this.step(-1);
  }

  /**
   * Return the tab to focus to go forward, or null if there is none.
   */
  forward(): string | null {
    return this.step(1);
  }

  private step(by: number): string | null {
    const target = this.index + by;
    if (target < 0 || target >= this.entries.length) {
      return null;
    }

    this.pending = target;
    return this.entries[target];
  }
}
