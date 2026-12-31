"use strict";
const { test, expect, open, finger } = require("./helpers");

const menu = (page) => page.locator(".ot-dropdown-menu");

test("the menu opens under the mouse", async ({ page }) => {
  await open(page, "buttons");
  // The mouse of Chromium begins at the top left corner, on the menu
  await page.mouse.move(200, 400);
  await expect(menu(page)).toBeHidden();
  await page.locator(".ot-dropdown-button").hover();
  await expect(menu(page)).toBeVisible();
  await page.mouse.move(200, 400);
  await expect(menu(page)).toBeHidden();
});

test("one touch outside closes the menu", async ({ page, browserName }) => {
  test.skip(browserName !== "chromium", "needs real touch events");
  await open(page, "buttons");
  const touch = await finger(page);
  await touch.down(50, 5);
  await touch.up();
  await expect(menu(page)).toBeVisible();
  await touch.down(200, 400);
  await touch.up();
  await expect(menu(page)).toBeHidden();
});
