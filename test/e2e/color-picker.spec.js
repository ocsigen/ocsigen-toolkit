"use strict";
const { test, expect, open } = require("./helpers");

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
