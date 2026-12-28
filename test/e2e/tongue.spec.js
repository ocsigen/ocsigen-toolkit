"use strict";
const { test, expect } = require("@playwright/test");
const { open, swipe, finger, drag, expectAt, box } = require("./helpers");

// Screen: 400x600, stops at 70px, 300px and at the full content (570px)
test.beforeEach(async ({ page }) => {
  await open(page, "tongue");
  await expectAt(page, "#tongue", { y: 530 });
});

const after = (page) => page.locator("#after");

test("the tongue follows the finger", async ({ page }) => {
  const f = await finger(page);
  await f.down(200, 560);
  await drag(f, [200, 560], [200, 460]);
  const { y } = await box(page, "#tongue");
  expect(y).toBeGreaterThan(425);
  expect(y).toBeLessThan(450);
  await expect(page.locator("#swipe_pos")).toHaveText(/^1[5-7]\d$/);
  await f.up();
});

test("a swipe goes to the next stop", async ({ page }) => {
  await swipe(page, [200, 560], [200, 460]);
  await expectAt(page, "#tongue", { y: 300 });
  await expect(after(page)).toHaveText("300px");
  await swipe(page, [200, 320], [200, 420]);
  await expectAt(page, "#tongue", { y: 530 });
  await expect(after(page)).toHaveText("70px");
});

test("a swipe up to the end", async ({ page }) => {
  await swipe(page, [200, 560], [200, 10], { steps: 20 });
  await expectAt(page, "#tongue", { y: 30 });
});

test("events move the tongue", async ({ page }) => {
  await page.evaluate(() => document.getElementById("px300").click());
  await expect(page.locator("#before")).toHaveText("300px");
  await expectAt(page, "#tongue", { y: 300 });
  await expect(after(page)).toHaveText("300px");
});
