"use strict";
const { test, expect, open } = require("./helpers");

test("the text is the one of the value, with a lower bound", async ({ page }) => {
  await open(page, "range");
  const expectValue = async (n) => {
    await expect(page.locator("#value")).toHaveText(String(n));
    await expect(page.locator(".ot-r-value")).toHaveText(`item ${n}`);
  };
  await expectValue(3);
  for (const n of [4, 5, 3]) {
    await page.click(".ot-r-up");
    await expectValue(n);
  }
  await page.click(".ot-r-down");
  await expectValue(5);
});
