"use strict";
const { test, expect, open, expectFocusVisible } = require("./helpers");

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

test("with the keyboard", async ({ page }) => {
  await open(page, "range");
  const value = page.getByRole("spinbutton", { name: "Item" });
  const press = async (keys) => {
    for (const [key, n] of keys) {
      await page.keyboard.press(key);
      await expect(page.locator("#value")).toHaveText(String(n));
      await expect(value).toHaveText(`item ${n}`);
      await expect(value).toHaveAttribute("aria-valuenow", String(n));
      await expect(value).toHaveAttribute("aria-valuetext", `item ${n}`);
    }
  };
  await expect(value).toHaveAttribute("aria-valuemin", "3");
  await expect(value).toHaveAttribute("aria-valuemax", "5");
  await page.locator("#before").focus();
  await page.keyboard.press("Tab");
  await expect(value).toBeFocused();
  await expectFocusVisible(page);
  await press([
    ["ArrowUp", 4],
    ["ArrowUp", 5],
    ["ArrowUp", 3],
    ["ArrowDown", 5],
    ["Home", 3],
    ["End", 5],
    ["Alt+ArrowUp", 5],
  ]);
  await expect(value).toBeFocused();
  // The buttons are not in the order of Tab, but they work after a click
  await page.keyboard.press("Tab");
  await expect(page.locator("#after")).toBeFocused();
  const previous = page.getByRole("button", { name: "Previous item" });
  await previous.click();
  await expect(previous).toBeFocused();
  await press([
    ["Space", 3],
    ["Enter", 5],
    ["ArrowUp", 3],
  ]);
  await expect(page.getByRole("button", { name: "Next item" })).toHaveClass("ot-r-up");
});
