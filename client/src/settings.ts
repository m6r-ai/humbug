import { t } from "./i18n.ts";
import type { ConversationSettings, ModelChoice } from "./protocol.ts";

// The names the Qt desktop gives each AI backend, reasoning choice and effort level; the reasoning
// choices and effort levels are shown in the window's language.
const PROVIDER_NAMES: Record<string, string> = {
  anthropic: "Anthropic",
  deepseek: "DeepSeek",
  google: "Google",
  mistral: "Mistral",
  ollama: "Ollama",
  "ollama-cloud": "Ollama Cloud",
  openai: "OpenAI",
  vllm: "vLLM",
  xai: "xAI",
  zai: "Zai",
};

const REASONING_NAMES: Record<string, string> = {
  NO_REASONING: t("No Reasoning"),
  HIDDEN_REASONING: t("Hidden Reasoning"),
  VISIBLE_REASONING: t("Visible Reasoning"),
};

const EFFORT_NAMES: Record<string, string> = {
  none: t("None"),
  minimal: t("Minimal"),
  low: t("Low"),
  medium: t("Medium"),
  high: t("High"),
  xhigh: t("Extra High"),
  max: t("Maximum"),
};

/**
 * Return the name to show for an AI backend, reasoning choice or effort level.
 */
export function providerName(provider: string): string {
  return PROVIDER_NAMES[provider] ?? provider;
}

export function reasoningName(reasoning: string): string {
  return REASONING_NAMES[reasoning] ?? reasoning;
}

export function effortName(effort: string): string {
  return EFFORT_NAMES[effort] ?? effort;
}

/**
 * Return the providers the models belong to, each once, in the order they are first offered.
 */
export function providersOf(models: ModelChoice[]): string[] {
  return [...new Set(models.map((model) => model.provider))];
}

/**
 * Return the model a conversation's settings name, if it is one that can be chosen.
 */
export function chosenModel(models: ModelChoice[], settings: ConversationSettings): ModelChoice | undefined {
  return models.find((model) => model.model === settings.model && model.provider === settings.provider);
}

/**
 * Return settings for a newly chosen model, keeping each other choice where the model supports it.
 *
 * A reasoning choice or effort level the model does not offer becomes its
 * first one, as in the Qt desktop's settings.
 */
export function withModel(settings: ConversationSettings, model: ModelChoice): ConversationSettings {
  const effort = settings.reasoning_effort;
  return {
    ...settings,
    model: model.model,
    provider: model.provider,
    reasoning: model.reasoning.includes(settings.reasoning) ? settings.reasoning : model.reasoning[0],
    reasoning_effort:
      model.efforts.length === 0 ? null : effort !== null && model.efforts.includes(effort) ? effort : model.efforts[0],
  };
}

/**
 * Return true if a model takes a temperature at the chosen effort level.
 */
export function takesTemperature(model: ModelChoice, settings: ConversationSettings): boolean {
  return model.temperature.includes(model.efforts.length === 0 ? null : settings.reasoning_effort);
}

/**
 * Return a number of tokens as it is shown.
 */
export function tokens(count: number): string {
  return t("{count} tokens", { count: count.toLocaleString("en-US") });
}
