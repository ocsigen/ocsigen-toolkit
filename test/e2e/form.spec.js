"use strict";
const { test, expect, open } = require("./helpers");

test("the bounds of a number apply to the keyboard too", async ({ page }) => {
  await open(page, "form");
  const input = page.locator("#bounds input");
  const value = page.locator("#bounds-value");
  await expect(value).toHaveText("5");
  for (const [text, result] of [
    ["10", "10"],
    ["11", "error"],
    ["1", "1"],
    ["0", "error"],
    ["-3", "error"],
    ["", "error"],
    ["7", "7"],
  ]) {
    await input.fill(text);
    await expect(value).toHaveText(result);
    // An empty input is not shown as invalid: the user is about to type
    if (result === "error" && text !== "") await expect(input).toHaveClass(/ot-invalid/);
    else await expect(input).not.toHaveClass(/ot-invalid/);
  }
});

test("the buttons bring a number back to its bounds", async ({ page }) => {
  await open(page, "form");
  const input = page.locator("#bounds input");
  const [less, more] = [0, 1].map((n) => page.locator("#bounds button").nth(n));
  for (const [text, button, other, result] of [
    ["50", less, more, "10"],
    ["-3", more, less, "1"],
  ]) {
    await input.fill(text);
    await expect(other).toBeDisabled();
    await button.click();
    await expect(input).toHaveValue(result);
    await expect(page.locator("#bounds-value")).toHaveText(result);
  }
});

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

test("debounced_input: the program changes both signals", async ({ page }) => {
  await open(page, "form");
  await page.locator("#search input").fill("typed");
  await expect(page.locator("#raw")).toHaveText("typed");
  await expect(page.locator("#debounced")).toHaveText("");
  await page.click("#set");
  await expect(page.locator("#search input")).toHaveValue("from the program");
  await expect(page.locator("#raw")).toHaveText("from the program");
  await expect(page.locator("#debounced")).toHaveText("from the program", { timeout: 500 });
});

test("the focus of a checkbox is visible", async ({ page }) => {
  await open(page, "form");
  const outline = () =>
    page
      .locator(".ot-checkbox-decoration")
      .evaluate((e) => getComputedStyle(e).outlineStyle);
  expect(await outline()).toBe("none");
  await page.locator("#set").focus();
  await page.keyboard.press("Tab");
  await expect(page.locator(".ot-checkbox-input")).toBeFocused();
  expect(await outline()).toBe("solid");
});
