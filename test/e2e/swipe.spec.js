"use strict";
const { test, expect } = require("@playwright/test");
const { open, swipe, finger, drag, expectAt } = require("./helpers");

const text = (page, id) => page.locator(`#${id}`);

test.beforeEach(({ page }) => open(page, "swipe"));

test("the element goes to its final position", async ({ page }) => {
  await swipe(page, [200, 50], [115, 50]);
  await expectAt(page, "#swipeable", { x: -100 });
  await swipe(page, [100, 50], [140, 50]);
  await expectAt(page, "#swipeable", { x: -100 });
  await swipe(page, [100, 50], [190, 50]);
  await expectAt(page, "#swipeable", { x: 0 });
  await expect(text(page, "starts")).toHaveText("3");
  await expect(text(page, "ends")).toHaveText("3");
  await expect(page.locator("#swipeable")).not.toHaveClass(/ot-swiping/);
  await expect(text(page, "pos")).toHaveText("0");
});

test("a tap or a vertical move does nothing", async ({ page }) => {
  await swipe(page, [200, 50], [200, 50]);
  await swipe(page, [200, 20], [190, 90]);
  await expectAt(page, "#swipeable", { x: 0 });
  await expect(text(page, "starts")).toHaveText("0");
  await expect(text(page, "ends")).toHaveText("0");
});

test("beyond its limit, the carousel around it moves", async ({ page }) => {
  await swipe(page, [290, 50], [10, 50], { steps: 20 });
  await expectAt(page, "#page1", { x: 0 });
  await expect(text(page, "pos")).toHaveText("1");
});

test("the finger comes back to the element", async ({ page }) => {
  const f = await finger(page);
  await f.down(290, 50);
  await drag(f, [290, 50], [100, 50], { steps: 20 });
  await drag(f, [100, 50], [250, 50], { steps: 20 });
  await expectAt(page, "#page0", { x: 0 });
  await f.wait(200);
  await f.up();
  await expectAt(page, "#swipeable", { x: 0 });
  await expect(text(page, "pos")).toHaveText("0");
});
