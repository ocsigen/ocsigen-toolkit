"use strict";
const { test, expect, open } = require("./helpers");

// A click on the outer ring of the dial, at this angle in degrees from the top
async function choose(page, id, degrees) {
  const dial = page.locator(`#${id} svg:visible`);
  const { width } = await dial.boundingBox();
  const angle = (degrees * Math.PI) / 180;
  await dial.click({
    position: {
      x: width * (0.5 + 0.4 * Math.sin(angle)),
      y: width * (0.5 - 0.4 * Math.cos(angle)),
    },
  });
}

test("choose the hour, then the minutes", async ({ page }) => {
  await open(page, "time-picker");
  await choose(page, "second", 90);
  await expect(page.locator("#second-time")).toHaveText("15:30");
  await choose(page, "second", 270);
  await expect(page.locator("#second-time")).toHaveText("15:45");
  await expect(page.locator("#first-time")).toHaveText("10:30");
});

test("each dial has its own identifier", async ({ page }) => {
  await open(page, "time-picker");
  const ids = await page
    .locator("clipPath")
    .evaluateAll((paths) => paths.map((path) => path.id));
  expect(ids).toHaveLength(4);
  expect(new Set(ids).size).toBe(4);
});

test("with the keyboard", async ({ page }) => {
  await open(page, "time-picker");
  const time = page.locator("#first-time");
  await page.locator("#first [role=slider]").focus();
  // Numpad2 is an arrow, without NumLock
  for (const [key, expected] of [
    ["ArrowUp", "11:30"],
    ["Numpad8", "12:30"],
    ["ArrowLeft", "11:30"],
    ["Numpad2", "10:30"],
    ["Control+ArrowUp", "10:30"],
    ["NumpadEnter", "10:30"],
    ["ArrowRight", "10:35"],
    ["Enter", "10:35"],
  ]) {
    await page.keyboard.press(key);
    await expect(time).toHaveText(expected);
  }
});
