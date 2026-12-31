"use strict";
const { test, expect, open, swipe, finger, drag, expectAt, box } = require("./helpers");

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

test("a swipe cancelled by the browser", async ({ page }) => {
  const f = await finger(page);
  await f.down(200, 50);
  await drag(f, [200, 50], [115, 50]);
  await f.cancel();
  await expectAt(page, "#swipeable", { x: 0 });
  await expect(text(page, "ends")).toHaveText("1");
  await expect(page.locator("#swipeable")).not.toHaveClass(/ot-swiping/);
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

test("the program moves the element", async ({ page }) => {
  await swipe(page, [200, 50], [115, 50]);
  await expectAt(page, "#swipeable", { x: -100 });
  await page.click("#back");
  await expectAt(page, "#swipeable", { x: 0 });
  await expect(text(page, "ends")).toHaveText("1");
});

test("mouse", async ({ page }) => {
  await open(page, "mouse");
  await page.click("#inside");
  await expect(text(page, "clicks")).toHaveText("1");
  const { x, y } = await box(page, "#inside");
  await page.mouse.move(x + 5, y + 5);
  await page.mouse.down();
  await page.mouse.move(x + 5, y + 15);
  await page.mouse.move(x + 5, y + 65, { steps: 5 });
  await page.mouse.up();
  await expectAt(page, "#swipeable", { y: 50 });
  await expect(text(page, "clicks")).toHaveText("1");
  await page.click("#inside");
  await expect(text(page, "clicks")).toHaveText("2");
});

test("a widget made with gesture and move", async ({ page }) => {
  await open(page, "panel");
  await swipe(page, [200, 450], [200, 510]);
  await expectAt(page, "#panel", { y: 400 });
  await expect(text(page, "closed")).toHaveText("0");
  await swipe(page, [200, 450], [200, 590]);
  await expectAt(page, "#panel", { y: 600 });
  await expect(text(page, "closed")).toHaveText("1");
});

test("a panel cannot be caught when it leaves", async ({ page }) => {
  await open(page, "panel");
  const f = await finger(page);
  await f.down(200, 450);
  await drag(f, [200, 450], [200, 580]);
  await f.wait(200);
  await f.up();
  await f.down(200, 585);
  await drag(f, [200, 585], [200, 597], { steps: 2 });
  await f.wait(200);
  await f.up();
  await expect(text(page, "closed")).toHaveText("1");
  await expectAt(page, "#panel", { y: 600 });
});

test("a function that raises an exception", async ({ page, errors }) => {
  await open(page, "raising");
  await swipe(page, [200, 50], [100, 50]);
  await expectAt(page, "#swipeable", { x: 0 });
  // Playwright reports it twice with Firefox and Wasm
  expect(errors.splice(0)).not.toHaveLength(0);
  await swipe(page, [100, 50], [200, 50]);
  await page.waitForTimeout(400);
  expect((await box(page, "#swipeable")).x).toBeGreaterThan(50);
});
