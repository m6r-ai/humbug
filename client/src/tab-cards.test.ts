import assert from "node:assert/strict";
import { describe, test } from "node:test";
import type { ContextSummary } from "./protocol.ts";
import { CAROUSEL_REACH, carouselPlace, gridStep, tabCards } from "./tab-cards.ts";

function context(context_id: string, column: number, position: number, extra: Partial<ContextSummary> = {}): ContextSummary {
  return {
    context_id, context_type: "editor", path: "", file: "", conversation: "", title: context_id,
    is_modified: false, is_ephemeral: false, activity: "", read_only: false, column, position, ...extra,
  };
}

describe("tabCards", () => {
  test("lists the tabs column by column, in order, marking the focused one", () => {
    const cards = tabCards([context("c", 1, 0), context("b", 0, 1), context("a", 0, 0)], "b");
    assert.deepEqual(cards.map((card) => [card.contextId, card.current]), [["a", false], ["b", true], ["c", false]]);
  });

  test("says where each tab's file is, or else its title", () => {
    const cards = tabCards([
      context("e", 0, 0, { file: "src/app.py", is_modified: true }),
      context("v", 0, 1, { conversation: "chat.conv" }),
      context("t", 0, 2, { title: "Terminal" }),
    ], null);
    assert.deepEqual(cards.map((card) => [card.where, card.modified]), [["src/app.py", true], ["chat.conv", false], ["Terminal", false]]);
  });
});

describe("gridStep", () => {
  test("moves across every card, wrapping at the ends", () => {
    assert.equal(gridStep(4, "ArrowRight", 5, 3), 0);
    assert.equal(gridStep(0, "ArrowLeft", 5, 3), 4);
    assert.equal(gridStep(1, "Tab", 5, 3), 2);
    assert.equal(gridStep(0, "ShiftTab", 5, 3), 4);
  });

  test("moves a row up or down, staying put at the edges", () => {
    assert.equal(gridStep(1, "ArrowDown", 5, 3), 4);
    assert.equal(gridStep(2, "ArrowDown", 5, 3), 2);
    assert.equal(gridStep(4, "ArrowUp", 5, 3), 1);
    assert.equal(gridStep(1, "ArrowUp", 5, 3), 1);
  });

  test("goes to the first and last cards, and has nothing to select with no cards", () => {
    assert.equal(gridStep(2, "Home", 5, 3), 0);
    assert.equal(gridStep(2, "End", 5, 3), 4);
    assert.equal(gridStep(0, "ArrowRight", 0, 3), -1);
  });
});

describe("carouselPlace", () => {
  test("draws the card in front whole, square on and over the others", () => {
    const front = carouselPlace(0);
    assert.deepEqual([front.across, front.scale, front.turn, front.opacity], [0, 1, 0, 1]);
    assert.ok(front.depth > carouselPlace(1).depth);
  });

  test("draws the cards either side as mirror images, smaller and turned away", () => {
    const left = carouselPlace(-1);
    const right = carouselPlace(1);
    assert.equal(left.across, -right.across);
    assert.equal(left.turn, -right.turn);
    assert.ok(right.scale < 1 && right.across > 0);
  });

  test("fades cards further away, and draws none beyond its reach", () => {
    assert.ok(carouselPlace(2).opacity < carouselPlace(1).opacity);
    assert.equal(carouselPlace(CAROUSEL_REACH + 1).opacity, 0);
  });

  test("moves smoothly between places", () => {
    const halfway = carouselPlace(0.5);
    assert.ok(halfway.across > 0 && halfway.across < carouselPlace(1).across);
  });
});
