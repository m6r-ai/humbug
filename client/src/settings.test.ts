import assert from "node:assert/strict";
import { describe, test } from "node:test";

import type { ConversationSettings, ModelChoice } from "./protocol.ts";
import { chosenModel, effortName, providerName, providersOf, takesTemperature, tokens, withModel } from "./settings.ts";

function model(fields: Partial<ModelChoice>): ModelChoice {
  return {
    model: "m",
    provider: "p",
    name: "M",
    reasoning: ["NO_REASONING"],
    efforts: [],
    temperature: [null],
    context_window: 1000,
    max_output_tokens: 100,
    ...fields,
  };
}

const settings: ConversationSettings = {
  model: "a",
  provider: "anthropic",
  temperature: 0.4,
  reasoning: "VISIBLE_REASONING",
  reasoning_effort: "high",
};

describe("names", () => {
  test("known names are shown, and unknown ones as they are", () => {
    assert.equal(providerName("openai"), "OpenAI");
    assert.equal(providerName("newcomer"), "newcomer");
    assert.equal(effortName("xhigh"), "Extra High");
  });

  test("tokens are counted with separators", () => {
    assert.equal(tokens(200000), "200,000 tokens");
  });
});

describe("models", () => {
  test("each provider is listed once, in order", () => {
    assert.deepEqual(providersOf([model({ provider: "b" }), model({ provider: "a" }), model({ provider: "b" })]), ["b", "a"]);
  });

  test("the chosen model is found by its name and provider", () => {
    const models = [model({ model: "a", provider: "openai" }), model({ model: "a", provider: "anthropic" })];
    assert.equal(chosenModel(models, settings), models[1]);
    assert.equal(chosenModel([], settings), undefined);
  });
});

describe("withModel", () => {
  test("choices the new model supports are kept", () => {
    const next = withModel(settings, model({ model: "b", provider: "x", reasoning: ["NO_REASONING", "VISIBLE_REASONING"], efforts: ["low", "high"] }));
    assert.deepEqual(next, { ...settings, model: "b", provider: "x" });
  });

  test("choices it does not support become its first", () => {
    const next = withModel(settings, model({ reasoning: ["NO_REASONING"], efforts: ["low", "medium"] }));
    assert.equal(next.reasoning, "NO_REASONING");
    assert.equal(next.reasoning_effort, "low");
  });

  test("a model without effort levels has none chosen", () => {
    assert.equal(withModel(settings, model({})).reasoning_effort, null);
  });
});

describe("takesTemperature", () => {
  test("a model takes a temperature at the efforts it lists", () => {
    const choice = model({ efforts: ["none", "high"], temperature: ["none"] });
    assert.equal(takesTemperature(choice, { ...settings, reasoning_effort: "none" }), true);
    assert.equal(takesTemperature(choice, settings), false);
  });

  test("a model without efforts takes one if it lists null", () => {
    assert.equal(takesTemperature(model({}), { ...settings, reasoning_effort: null }), true);
    assert.equal(takesTemperature(model({ temperature: [] }), settings), false);
  });
});
