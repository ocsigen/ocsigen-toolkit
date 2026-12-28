"use strict";
const { test, expect } = require("@playwright/test");
const { open, swipe, finger, drag, expectAt, box } = require("./helpers");

let rest;
test.beforeEach(async ({ page }) => {
  await open(page, "pull");
  rest = (await box(page, "#content")).y;
});

const refreshed = (page) => page.locator("#refreshed");

test("pulling the page refreshes it", async ({ page }) => {
  await swipe(page, [200, 100], [200, 300]);
  await expect(refreshed(page)).toHaveText("1");
  await expectAt(page, "#content", { y: rest });
});

test("the page follows the finger", async ({ page }) => {
  const f = await finger(page);
  await f.down(200, 100);
  await drag(f, [200, 100], [200, 300]);
  expect((await box(page, "#content")).y).toBeGreaterThan(rest + 40);
  await f.up();
});

test("a short pull does not refresh", async ({ page }) => {
  await swipe(page, [200, 100], [200, 106]);
  await expectAt(page, "#content", { y: rest });
  await expect(refreshed(page)).toHaveText("0");
});

test("the page still scrolls", async ({ page }) => {
  await swipe(page, [200, 400], [200, 200]);
  await expect(refreshed(page)).toHaveText("0");
  expect(await page.evaluate(() => window.scrollY)).toBeGreaterThan(100);
});
