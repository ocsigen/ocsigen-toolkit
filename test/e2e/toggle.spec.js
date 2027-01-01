"use strict";
const { test, expect, open, expectFocusVisible } = require("./helpers");

const radio = (page, name) => page.getByRole("radio", { name });

async function expectUp(page, up) {
  await expect(page.locator("#up")).toHaveText(String(up));
  await expect(page.locator(".ot-active")).toHaveText(up ? "On" : "Off");
  await expect(page.locator(".ot-inactive")).toHaveText(up ? "Off" : "On");
  await expect(radio(page, "On")).toBeChecked({ checked: up });
  await expect(radio(page, "Off")).toBeChecked({ checked: !up });
}

test("a click on a position chooses it", async ({ page }) => {
  await open(page, "toggle");
  await expectUp(page, false);
  await page.click("div.ot-toggle > div.ot-inactive.ot-up");
  await expectUp(page, true);
  // Nothing changes with a click on the current position
  await page.click("div.ot-toggle > div.ot-active.ot-up");
  await expectUp(page, true);
  await page.click("div.ot-toggle > div.ot-inactive.ot-down");
  await expectUp(page, false);
});

test("with the keyboard", async ({ page }) => {
  await open(page, "toggle");
  await expect(page.getByRole("radiogroup", { name: "Light" })).toBeVisible();
  await page.locator("#before").focus();
  await page.keyboard.press("Tab");
  await expect(radio(page, "Off")).toBeFocused();
  await expectFocusVisible(page);
  let up = false;
  for (const key of ["ArrowUp", "ArrowRight", "ArrowDown", "ArrowLeft", "ArrowUp"]) {
    await page.keyboard.press(key);
    up = !up;
    await expectUp(page, up);
    await expect(radio(page, up ? "On" : "Off")).toBeFocused();
  }
  await page.keyboard.press("Control+ArrowUp");
  await expectUp(page, true);
  // Tab only goes to one position, in both directions
  await page.keyboard.press("Tab");
  await expect(page.locator("#after")).toBeFocused();
  await page.keyboard.press("Shift+Tab");
  await expect(radio(page, "On")).toBeFocused();
  await page.keyboard.press("Shift+Tab");
  await expect(page.locator("#before")).toBeFocused();
});

test("the program changes the position that has the focus", async ({ page }) => {
  await open(page, "toggle");
  await radio(page, "Off").focus();
  await page.locator("#set-up").dispatchEvent("click");
  await expectUp(page, true);
  await expect(radio(page, "Off")).toBeFocused();
  await page.keyboard.press("Space");
  await expectUp(page, false);
});
