import { makeButton } from "./ui/button.ts";
import { h } from "./dom.ts";
import { t } from "./i18n.ts";
import { display, section, setting } from "./settings-rows.ts";
import type { ConversationSettings, ConversationSettingsMessage, ModelChoice } from "./protocol.ts";
import {
  chosenModel,
  effortName,
  providerName,
  providersOf,
  reasoningName,
  takesTemperature,
  tokens,
  withModel,
} from "./settings.ts";

/**
 * What the settings form does with the user's choice.
 */
export interface SettingsFormActions {
  /** Use the settings for this conversation, or for every open conversation and as the default. */
  apply(settings: ConversationSettings, all: boolean): void;
  /** Put the form away. */
  close(): void;
  /** Where the form's buttons go, if not at its end: a dialog's footer. */
  footer?: HTMLElement;
}

const ALL_PROVIDERS = "";

function option(value: string, text: string): HTMLOptionElement {
  const element = document.createElement("option");
  element.value = value;
  element.textContent = text;
  return element;
}

/**
 * A conversation's settings: its model, reasoning, effort and temperature.
 *
 * It offers what the Qt desktop's conversation settings offer, from the
 * choices Humbug sends, laid out as it lays them out: the model's settings,
 * and then what the model can take in and give out.  Which model supports
 * what is decided there, not here.  Given actions, it has its own buttons:
 * Apply keeps it open and OK puts it away, and the settings can be applied to
 * every open conversation and made the default.  Without actions it is part
 * of a larger form, such as the mindspace's settings, which reads its value.
 */
export class SettingsForm {
  readonly element: HTMLElement;
  private readonly models: ModelChoice[];
  private readonly actions: SettingsFormActions | undefined;
  private settings: ConversationSettings;
  private readonly provider: HTMLSelectElement;
  private readonly model: HTMLSelectElement;
  private readonly reasoning: HTMLSelectElement;
  private readonly effort: HTMLSelectElement;
  private readonly effortField: HTMLElement;
  private readonly temperature: HTMLInputElement;
  private readonly contextWindow: HTMLElement;
  private readonly maxOutput: HTMLElement;
  private readonly allRow: HTMLElement;
  private readonly okButton: HTMLButtonElement;
  private readonly applyButton: HTMLButtonElement;
  /** The settings as last applied, to tell whether Apply has anything to do. */
  private applied: string;

  constructor(message: Pick<ConversationSettingsMessage, "settings" | "models">, actions?: SettingsFormActions) {
    this.models = message.models;
    this.actions = actions;
    this.settings = message.settings;

    this.element = document.createElement("div");
    this.element.className = "settings-form";

    this.provider = h("select", { className: "hb-select" });
    this.model = h("select", { className: "hb-select" });
    this.reasoning = h("select", { className: "hb-select" });
    this.effort = h("select", { className: "hb-select" });
    this.temperature = h("input", { className: "hb-input hb-input-number" });
    this.temperature.type = "number";
    this.temperature.min = "0";
    this.temperature.max = "1";
    this.temperature.step = "0.1";
    this.temperature.value = String(this.settings.temperature);
    this.contextWindow = h("span", { className: "settings-value" });
    this.maxOutput = h("span", { className: "settings-value" });
    this.effortField = setting(t("Reasoning Effort"), this.effort);
    this.allRow = h("div", { className: "settings-row-control settings-all" });
    this.okButton = makeButton({ label: t("OK"), kind: "primary", onClick: () => this.apply(true) });
    this.applyButton = makeButton({ label: t("Apply"), kind: "secondary", disabled: true, onClick: () => this.apply(false) });
    this.applied = JSON.stringify(this.settings);

    if (this.models.length === 0) {
      const none = document.createElement("p");
      none.className = "settings-none";
      none.textContent = t("No AI backend is configured, so there are no models to choose from.");
      this.element.append(none);
      if (actions !== undefined) {
        (actions.footer ?? this.element).append(...this.buttons(actions));
      }

      return;
    }

    this.provider.append(option(ALL_PROVIDERS, t("All Providers")));
    for (const provider of providersOf(this.models)) {
      this.provider.append(option(provider, providerName(provider)));
    }

    this.provider.value = chosenModel(this.models, this.settings) !== undefined ? this.settings.provider : ALL_PROVIDERS;
    this.provider.addEventListener("change", () => this.fillModels());
    this.model.addEventListener("change", () => this.onModelChosen());
    this.reasoning.addEventListener("change", () => {
      this.settings = { ...this.settings, reasoning: this.reasoning.value };
    });
    this.effort.addEventListener("change", () => {
      this.settings = { ...this.settings, reasoning_effort: this.effort.value };
      this.fillModelChoices();
    });

    this.element.append(
      section(t("Model Settings")),
      setting(t("Provider"), this.provider),
      setting(t("AI Model"), this.model),
      setting(t("Reasoning Capabilities"), this.reasoning),
      this.effortField,
      setting(t("Temperature"), this.temperature),
    );
    if (actions !== undefined) {
      this.element.append(
        h("div", {
          className: "settings-row",
          children: [
            h("div", {
              className: "settings-row-text",
              children: [
                h("span", { className: "settings-row-label", text: t("Apply to All Open Conversations") }),
                h("p", { className: "settings-row-description", text: t("Use these settings in every open conversation, and for new ones.") }),
              ],
            }),
            this.allRow,
          ],
        }),
      );
      this.showApplyToAll();
    }

    this.element.append(
      section(t("Model Information")),
      display(t("Context Window"), this.contextWindow),
      display(t("Max Output Tokens"), this.maxOutput),
    );
    if (actions !== undefined) {
      (actions.footer ?? this.element).append(...this.buttons(actions));
    }

    for (const control of [this.provider, this.model, this.reasoning, this.effort, this.temperature]) {
      control.addEventListener("change", () => this.noteChange());
      control.addEventListener("input", () => this.noteChange());
    }

    this.fillModels();
  }

  /**
   * Return the settings chosen, or null if there is no model to choose or the temperature is out of range.
   */
  value(): ConversationSettings | null {
    if (this.selected() === undefined) {
      return null;
    }

    const temperature = Number(this.temperature.value);
    if (!Number.isFinite(temperature) || temperature < 0 || temperature > 1) {
      this.temperature.setCustomValidity(t("The temperature must be between 0 and 1"));
      this.temperature.reportValidity();
      return null;
    }

    this.temperature.setCustomValidity("");
    return { ...this.settings, temperature };
  }

  private buttons(actions: SettingsFormActions): HTMLElement[] {
    const cancel = makeButton({ label: t("Cancel"), kind: "ghost", onClick: () => actions.close() });
    return this.models.length > 0 ? [cancel, this.applyButton, this.okButton] : [cancel];
  }

  /** Enable Apply when the settings differ from those last applied. */
  private noteChange(): void {
    const current = this.selected() === undefined ? null : { ...this.settings, temperature: Number(this.temperature.value) };
    this.applyButton.disabled = current === null || JSON.stringify(current) === this.applied;
  }

  private fillModels(): void {
    const provider = this.provider.value;
    const offered = this.models.filter((model) => provider === ALL_PROVIDERS || model.provider === provider);
    this.model.replaceChildren();
    if (provider === ALL_PROVIDERS) {
      for (const group of providersOf(offered)) {
        const optgroup = document.createElement("optgroup");
        optgroup.label = providerName(group);
        for (const model of offered.filter((choice) => choice.provider === group)) {
          optgroup.append(option(this.models.indexOf(model).toString(), model.name));
        }

        this.model.append(optgroup);
      }
    } else {
      for (const model of offered) {
        this.model.append(option(this.models.indexOf(model).toString(), model.name));
      }
    }

    const current = chosenModel(offered, this.settings);
    if (current !== undefined) {
      this.model.value = this.models.indexOf(current).toString();
      this.fillModelChoices();
    } else {
      this.onModelChosen();
    }
  }

  private selected(): ModelChoice | undefined {
    return this.models[Number(this.model.value)];
  }

  private onModelChosen(): void {
    const model = this.selected();
    if (model !== undefined) {
      this.settings = withModel(this.settings, model);
    }

    this.fillModelChoices();
  }

  private fillModelChoices(): void {
    const model = this.selected();
    this.okButton.disabled = model === undefined;
    if (model === undefined) {
      return;
    }

    this.reasoning.replaceChildren(...model.reasoning.map((reasoning) => option(reasoning, reasoningName(reasoning))));
    this.reasoning.value = this.settings.reasoning;
    this.reasoning.disabled = model.reasoning.length < 2;
    this.effort.replaceChildren(...model.efforts.map((effort) => option(effort, effortName(effort))));
    this.effort.value = this.settings.reasoning_effort ?? "";
    this.effort.disabled = model.efforts.length < 2;
    this.effortField.hidden = model.efforts.length === 0;
    this.temperature.disabled = !takesTemperature(model, this.settings);
    this.contextWindow.textContent = tokens(model.context_window);
    this.maxOutput.textContent = tokens(model.max_output_tokens);
    this.noteChange();
  }

  private showApplyToAll(status = ""): void {
    this.allRow.replaceChildren(
      ...(status === "" ? [] : [h("span", { className: "settings-status", text: status })]),
      makeButton({ label: t("Apply to All…"), kind: "secondary", disabled: this.models.length === 0, onClick: () => this.confirmApplyToAll() }),
    );
  }

  private confirmApplyToAll(): void {
    this.allRow.replaceChildren(
      h("span", { className: "settings-status", text: t("Apply to every open conversation, and make the default?") }),
      makeButton({ label: t("Yes"), kind: "primary", onClick: () => this.applyToAll() }),
      makeButton({ label: t("No"), kind: "ghost", onClick: () => this.showApplyToAll() }),
    );
  }

  private applyToAll(): void {
    const settings = this.value();
    if (settings === null || this.actions === undefined) {
      this.showApplyToAll();
      return;
    }

    this.actions.apply(settings, true);
    this.applied = JSON.stringify(settings);
    this.noteChange();
    this.showApplyToAll(t("Applied to all open conversations."));
  }

  /** Use the settings for this conversation, and put the form away if asked. */
  private apply(close: boolean): void {
    const settings = this.value();
    if (settings === null || this.actions === undefined) {
      return;
    }

    if (JSON.stringify(settings) !== this.applied) {
      this.actions.apply(settings, false);
      this.applied = JSON.stringify(settings);
    }

    this.noteChange();
    if (close) {
      this.actions.close();
    }
  }
}
