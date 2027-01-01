"use strict";
const { test, expect, open, expectFocusVisible } = require("./helpers");

const hue = ".ot-color-picker-hue-picker-cell";
const color = ".ot-color-picker-sl-picker-cell";
const chosen = ".ot-color-picker-selected-cell";

test("the current color has a mark", async ({ page }) => {
  await open(page, "color-picker");
  const expectMarks = async () => {
    await expect(page.locator(hue + chosen)).toHaveCount(1);
    await expect(page.locator(color + chosen)).toHaveCount(1);
  };
  const background = () =>
    page.locator(color + chosen).evaluate((e) => getComputedStyle(e).backgroundColor);
  await expectMarks();
  await expect(page.locator("#color")).toHaveText("210 0.80 0.80");
  // The nearest cell, whose saturation is 41/51 and its value 41/51
  expect(await background()).toBe("rgb(40, 122, 205)");
  await page.click("#red");
  await expectMarks();
  await page.click("#black");
  await expectMarks();
  expect(await background()).toBe("rgb(5, 5, 5)");
});

test("the mark is on the cell that the user chooses", async ({ page }) => {
  await open(page, "color-picker");
  await page.locator(hue).nth(37).click();
  await expect(page.locator(hue).nth(37)).toHaveClass(new RegExp(chosen.slice(1)));
  await page.locator(color).nth(1000).click();
  await expect(page.locator(color).nth(1000)).toHaveClass(new RegExp(chosen.slice(1)));
});

test("the square has the colors of the chosen hue", async ({ page }) => {
  await open(page, "color-picker");
  const last = page.locator(color).last();
  await expect(last).toHaveCSS("background-color", "rgb(5, 130, 255)");
  await page.locator(hue).nth(0).click();
  await expect(page.locator("#color")).toHaveText("0 0.80 0.80");
  await expect(last).toHaveCSS("background-color", "rgb(255, 5, 5)");
});

test.describe("with the keyboard", () => {
  const bar = (page) => page.getByRole("slider", { name: "Hue" });
  const square = (page) => page.getByRole("slider", { name: "Saturation, Value" });

  // The color after each key
  async function press(page, keys) {
    for (const [key, expected] of keys) {
      await page.keyboard.press(key);
      await expect(page.locator("#color")).toHaveText(expected);
    }
  }

  test("the hue", async ({ page }) => {
    await open(page, "color-picker");
    await page.locator("#before").focus();
    await page.keyboard.press("Tab");
    await expect(bar(page)).toBeFocused();
    await expectFocusVisible(page);
    await expect(bar(page)).toHaveAttribute("aria-valuenow", "210");
    await press(page, [
      ["ArrowRight", "214 0.80 0.80"],
      ["ArrowLeft", "210 0.80 0.80"],
      ["ArrowUp", "214 0.80 0.80"],
      ["ArrowDown", "210 0.80 0.80"],
      ["Shift+ArrowRight", "243 0.80 0.80"],
      ["PageDown", "210 0.80 0.80"],
      ["PageUp", "243 0.80 0.80"],
      ["Control+ArrowRight", "243 0.80 0.80"],
      ["End", "356 0.80 0.80"],
      // The hues are on a circle
      ["ArrowRight", "0 0.80 0.80"],
      ["ArrowLeft", "356 0.80 0.80"],
      ["Home", "0 0.80 0.80"],
    ]);
    await expect(page.locator(hue).nth(0)).toHaveClass(new RegExp(chosen.slice(1)));
    await expect(page.locator(chosen)).toHaveCount(2);
    await expect(bar(page)).toHaveAttribute("aria-valuetext", "0°");
    await expect(bar(page)).toBeFocused();
  });

  test("the saturation and the value", async ({ page }) => {
    await open(page, "color-picker");
    await bar(page).focus();
    await page.keyboard.press("Tab");
    await expect(square(page)).toBeFocused();
    await expectFocusVisible(page);
    const mark = () => page.locator(color + chosen).boundingBox();
    const before = await mark();
    await press(page, [["ArrowRight", "210 0.80 0.82"]]);
    expect((await mark()).x).toBeGreaterThan(before.x);
    await press(page, [["ArrowDown", "210 0.82 0.82"]]);
    expect((await mark()).y).toBeGreaterThan(before.y);
    await expect(square(page)).toHaveAttribute("aria-valuenow", "82");
    await expect(square(page)).toHaveAttribute("aria-valuetext", "Saturation 82%, Value 82%");
    await press(page, [
      ["ArrowLeft", "210 0.82 0.80"],
      ["ArrowUp", "210 0.80 0.80"],
      ["Shift+ArrowLeft", "210 0.80 0.61"],
      ["PageUp", "210 0.61 0.61"],
      ["PageDown", "210 0.80 0.61"],
      ["End", "210 0.80 1.00"],
      ["ArrowRight", "210 0.80 1.00"],
      ["Home", "210 0.80 0.02"],
      ["ArrowLeft", "210 0.80 0.02"],
      ["PageDown", "210 0.98 0.02"],
    ]);
    await page.keyboard.press("Tab");
    await expect(page.locator("#after")).toBeFocused();
  });

  test("a hue out of the bounds", async ({ page }) => {
    await open(page, "color-picker");
    await page.click("#negative");
    await expect(page.locator("#color")).toHaveText("-3 1.00 1.00");
    await expect(page.locator(chosen)).toHaveCount(2);
    await expect(bar(page)).toHaveAttribute("aria-valuenow", "357");
    await bar(page).focus();
    await press(page, [["ArrowRight", "0 1.00 1.00"]]);
  });

  test("the arrows follow the screen in a right-to-left page", async ({ page }) => {
    await open(page, "color-picker");
    await page.evaluate(() => (document.documentElement.dir = "rtl"));
    await bar(page).focus();
    const mark = () => page.locator(hue + chosen).boundingBox();
    const before = await mark();
    await press(page, [["ArrowRight", "207 0.80 0.80"]]);
    expect((await mark()).x).toBeGreaterThan(before.x);
    await square(page).focus();
    await press(page, [["ArrowRight", "207 0.80 0.78"]]);
  });
});
