"use strict";
const { test, expect, open } = require("./helpers");

test("a number has no upper bound by default", async ({ page }) => {
  await open(page, "form");
  await page.locator("#no-bound input").fill("1000000");
  await expect(page.locator("#no-bound-value")).toHaveText("1000000");
  await page.locator("#no-bound button").last().click();
  await expect(page.locator("#no-bound-value")).toHaveText("1000001");
  // Nothing after the largest number of the client
  await page.locator("#no-bound input").fill("2147483647");
  await expect(page.locator("#no-bound button").last()).toBeDisabled();
});
