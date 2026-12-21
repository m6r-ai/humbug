import { h } from "./dom.ts";
import { plural, t } from "./i18n.ts";
import type { LogEntry, LogMessage, ModelUsage, UsageMessage } from "./protocol.ts";
import { providerName } from "./settings.ts";
import { makeButton } from "./ui/button.ts";
import { openModal } from "./ui/modal.ts";
import type { Modal } from "./ui/modal.ts";

/**
 * What the reports ask of Humbug.
 */
export interface ReportActions {
  /** Ask for the newest log entries, or those before a sequence number. */
  getLog(before: number | null): void;
  getUsage(): void;
  resetUsage(): void;
}

/** Return the time of a log entry as the user's clock shows it. */
function localTime(timestamp: string): string {
  const time = new Date(timestamp);
  return Number.isNaN(time.getTime()) ? timestamp : time.toLocaleString();
}

/** Return a count of tokens as the user reads numbers. */
function count(value: number): string {
  return value.toLocaleString();
}

/** Return the total tokens a model has used: what it was given and what it gave. */
function totalOf(model: ModelUsage): number {
  return model.input_tokens + model.output_tokens;
}

/**
 * The Mindspace Log and Token Usage, as the Qt desktop's Mindspace menu shows them.
 *
 * Each opens in a modal, from what Humbug sends.  The log is read a page at a
 * time, newest first, as far back as the user asks; the usage can be reset,
 * after the user confirms.
 */
export class MindspaceReports {
  private readonly actions: ReportActions;
  private logModal: Modal | null = null;
  private readonly logList = h("ol", { className: "report-log", attributes: { "aria-label": t("Log entries") } });
  private readonly logMore = h("div", { className: "report-more" });
  private usageModal: Modal | null = null;
  private readonly usageBody = h("div", { className: "report-usage" });

  constructor(actions: ReportActions) {
    this.actions = actions;
  }

  /** Open the Mindspace Log at its newest entries. */
  showLog(): void {
    this.logList.replaceChildren();
    this.logMore.replaceChildren();
    if (this.logModal === null) {
      this.logModal = openModal({
        title: t("Mindspace Log"),
        icon: "journal",
        size: "wide",
        body: h("div", { className: "report", children: [this.logList, this.logMore] }),
        footer: [
          makeButton({ label: t("Refresh"), kind: "ghost", onClick: () => this.showLog() }),
          makeButton({ label: t("Close"), kind: "primary", onClick: () => this.logModal?.close() }),
        ],
        onClose: () => {
          this.logModal = null;
        },
      });
    }

    this.actions.getLog(null);
  }

  /** Show a page of the log Humbug sent. */
  receiveLog(message: LogMessage): void {
    if (this.logModal === null) {
      return;
    }

    if (message.before === null) {
      this.logList.replaceChildren();
    }

    this.logList.append(...message.entries.map((entry) => this.logEntry(entry)));
    if (this.logList.childElementCount === 0) {
      this.logList.append(h("li", { className: "report-empty", text: t("Nothing has been logged in this mindspace yet.") }));
    }

    const oldest = message.entries.at(-1)?.sequence;
    this.logMore.replaceChildren(
      message.has_older && oldest !== undefined
        ? makeButton({ label: t("Show Older Entries"), kind: "secondary", size: "sm", onClick: () => this.actions.getLog(oldest) })
        : h("span", { className: "report-note", text: this.logList.childElementCount > 0 ? t("This is the start of the log.") : "" }),
    );
  }

  private logEntry(entry: LogEntry): HTMLElement {
    return h("li", {
      className: `report-log-entry level-${entry.level}`,
      children: [
        h("div", {
          className: "report-log-meta",
          children: [
            h("span", { className: `hb-badge report-level`, text: entry.level.toUpperCase() }),
            h("time", { text: localTime(entry.timestamp), attributes: { datetime: entry.timestamp } }),
            entry.conversation === "" ? null : h("span", { className: "report-log-conversation", text: entry.conversation }),
            h("span", { className: "report-log-sequence", text: `#${entry.sequence}` }),
          ],
        }),
        h("div", { className: "report-log-content", text: entry.content }),
      ],
    });
  }

  /** Open Token Usage. */
  showUsage(): void {
    if (this.usageModal === null) {
      this.usageModal = openModal({
        title: t("Token Usage"),
        icon: "sparkle",
        size: "wide",
        body: h("div", { className: "report", children: [this.usageBody] }),
        footer: [
          makeButton({ label: t("Reset Usage…"), kind: "danger", onClick: () => this.confirmReset() }),
          h("span", { className: "settings-footer-note" }),
          makeButton({ label: t("Refresh"), kind: "ghost", onClick: () => this.actions.getUsage() }),
          makeButton({ label: t("Close"), kind: "primary", onClick: () => this.usageModal?.close() }),
        ],
        onClose: () => {
          this.usageModal = null;
        },
      });
    }

    this.actions.getUsage();
  }

  private confirmReset(): void {
    const note = this.usageModal?.element.querySelector(".settings-footer-note");
    if (note === null || note === undefined) {
      return;
    }

    note.replaceChildren(
      h("span", { text: `${t("Forget all usage in this mindspace?")} ` }),
      makeButton({
        label: t("Reset"),
        kind: "danger",
        size: "sm",
        onClick: () => {
          note.replaceChildren();
          this.actions.resetUsage();
        },
      }),
      makeButton({ label: t("Keep"), kind: "ghost", size: "sm", onClick: () => note.replaceChildren() }),
    );
  }

  /** Show the usage Humbug sent. */
  receiveUsage(message: UsageMessage): void {
    if (this.usageModal === null) {
      return;
    }

    if (message.models.length === 0) {
      this.usageBody.replaceChildren(
        h("div", {
          className: "report-empty",
          children: [h("strong", { text: t("No usage yet") }), h("p", { text: t("Tokens appear here as the AI answers in this mindspace's conversations.") })],
        }),
      );
      return;
    }

    const sum = (key: keyof ModelUsage): number => message.models.reduce((total, model) => total + (model[key] as number), 0);
    const input = sum("input_tokens");
    const output = sum("output_tokens");
    const stat = (label: string, value: number, note: string): HTMLElement =>
      h("div", {
        className: "report-stat",
        children: [
          h("span", { className: "report-stat-label", text: label }),
          h("span", { className: "report-stat-value", text: count(value) }),
          h("span", { className: "report-stat-note", text: note }),
        ],
      });
    const providers = [...new Set(message.models.map((model) => model.provider))];
    this.usageBody.replaceChildren(
      h("div", {
        className: "report-hero",
        children: [
          h("span", { className: "report-stat-label", text: t("Total Tokens") }),
          h("span", { className: "report-hero-value", text: count(input + output) }),
          h("span", {
            className: "report-stat-note",
            text: t("{models} across {providers}", {
              models: plural(message.models.length, "{count} model", "{count} models"),
              providers: plural(providers.length, "{count} provider", "{count} providers"),
            }),
          }),
        ],
      }),
      h("div", {
        className: "report-stats",
        children: [
          stat(t("Input"), input, t("Sent to the models")),
          stat(t("Output"), output, t("Written by the models")),
          stat(t("Cache Write"), sum("cache_write_tokens"), t("Stored in a provider's cache")),
          stat(t("Cache Read"), sum("cache_read_tokens"), t("Read from a provider's cache")),
        ],
      }),
      h("h4", { className: "settings-section", text: t("By Model") }),
      ...providers.map((provider) => this.providerSection(provider, message.models.filter((model) => model.provider === provider), input + output)),
    );
  }

  private providerSection(provider: string, models: ModelUsage[], total: number): HTMLElement {
    const used = models.reduce((sum, model) => sum + totalOf(model), 0);
    return h("section", {
      className: "report-provider",
      children: [
        h("div", {
          className: "report-provider-header",
          children: [h("strong", { text: providerName(provider) }), h("span", { className: "report-stat-note", text: t("{count} tokens", { count: count(used) }) })],
        }),
        ...models.map((model) => {
          const bar = h("span", { className: "report-bar-fill" });
          bar.style.width = `${total === 0 ? 0 : Math.max(1, Math.round((totalOf(model) / total) * 100))}%`;
          const detail = [t("{count} in", { count: count(model.input_tokens) }), t("{count} out", { count: count(model.output_tokens) })];
          if (model.cache_write_tokens > 0 || model.cache_read_tokens > 0) {
            detail.push(
              t("{count} cache write", { count: count(model.cache_write_tokens) }),
              t("{count} cache read", { count: count(model.cache_read_tokens) }),
            );
          }

          return h("div", {
            className: "report-model",
            children: [
              h("span", { className: "report-model-name", text: model.name }),
              h("span", { className: "report-bar", children: [bar] }),
              h("span", { className: "report-model-tokens", text: count(totalOf(model)) }),
              h("span", { className: "report-model-detail", text: detail.join(" / ") }),
            ],
          });
        }),
      ],
    });
  }
}
