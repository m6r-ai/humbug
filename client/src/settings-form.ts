import { button } from "./dom.ts";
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
}

const ALL_PROVIDERS = "";

function option(value: string, text: string): HTMLOptionElement {
  const element = document.createElement("option");
  element.value = value;
  element.textContent = text;
  return element;
}

function field(label: string, control: HTMLElement): HTMLLabelElement {
  const row = document.createElement("label");
  row.className = "settings-field";
  const name = document.createElement("span");
  name.textContent = label;
  row.append(name, control);
  return row;
}

/**
 * A conversation's settings: its model, reasoning, effort and temperature.
 *
 * It offers what the Qt desktop's conversation settings offer, from the
 * choices Humbug sends; which model supports what is decided there, not here.
 */
export class SettingsForm {
  readonly element: HTMLElement;
  private readonly models: ModelChoice[];
  private readonly actions: SettingsFormActions;
  private settings: ConversationSettings;
  private readonly provider: HTMLSelectElement;
  private readonly model: HTMLSelectElement;
  private readonly reasoning: HTMLSelectElement;
  private readonly effort: HTMLSelectElement;
  private readonly effortField: HTMLElement;
  private readonly temperature: HTMLInputElement;
  private readonly limits: HTMLElement;
  private readonly allRow: HTMLElement;
  private readonly okButton: HTMLButtonElement;

  constructor(message: ConversationSettingsMessage, actions: SettingsFormActions) {
    this.models = message.models;
    this.actions = actions;
    this.settings = message.settings;

    this.element = document.createElement("div");
    this.element.className = "settings-form";
    const heading = document.createElement("div");
    heading.className = "settings-heading";
    heading.textContent = "Conversation Settings";
    this.element.append(heading);

    this.provider = document.createElement("select");
    this.model = document.createElement("select");
    this.reasoning = document.createElement("select");
    this.effort = document.createElement("select");
    this.temperature = document.createElement("input");
    this.temperature.type = "number";
    this.temperature.min = "0";
    this.temperature.max = "1";
    this.temperature.step = "0.1";
    this.temperature.value = String(this.settings.temperature);
    this.limits = document.createElement("div");
    this.limits.className = "settings-limits";
    this.effortField = field("Reasoning Effort", this.effort);
    this.allRow = document.createElement("div");
    this.allRow.className = "settings-all";
    this.okButton = button("OK", "primary", () => this.apply(false));

    if (this.models.length === 0) {
      const none = document.createElement("p");
      none.textContent = "No AI backend is configured, so there are no models to choose from.";
      this.element.append(none, this.buttonRow());
      return;
    }

    this.provider.append(option(ALL_PROVIDERS, "All Providers"));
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
      field("Provider", this.provider),
      field("AI Model", this.model),
      field("Reasoning Capabilities", this.reasoning),
      this.effortField,
      field("Temperature", this.temperature),
      this.limits,
      this.allRow,
      this.buttonRow(),
    );
    this.fillModels();
    this.showApplyToAll();
  }

  private buttonRow(): HTMLElement {
    const row = document.createElement("div");
    row.className = "settings-buttons";
    row.append(button("Cancel", "", () => this.actions.close()));
    if (this.models.length > 0) {
      row.append(this.okButton);
    }

    return row;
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
    this.limits.textContent =
      `Context Window: ${tokens(model.context_window)}  ·  Max Output Tokens: ${tokens(model.max_output_tokens)}`;
  }

  private showApplyToAll(): void {
    this.allRow.replaceChildren(
      button("Set as default for this and all open conversations", "", () => this.confirmApplyToAll()),
    );
  }

  private confirmApplyToAll(): void {
    const question = document.createElement("span");
    question.textContent = "Apply these settings to every open conversation, and make them the default? ";
    this.allRow.replaceChildren(
      question,
      button("Yes", "primary", () => this.apply(true)),
      button("No", "", () => this.showApplyToAll()),
    );
  }

  private apply(all: boolean): void {
    const temperature = Number(this.temperature.value);
    if (!Number.isFinite(temperature) || temperature < 0 || temperature > 1) {
      this.temperature.setCustomValidity("The temperature must be between 0 and 1");
      this.temperature.reportValidity();
      return;
    }

    this.temperature.setCustomValidity("");
    this.actions.apply({ ...this.settings, temperature }, all);
    this.actions.close();
  }
}
