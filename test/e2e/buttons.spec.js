"use strict";
const { test, expect, open, finger, expectFocusVisible } = require("./helpers");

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

test("a click on the button does not keep the menu open", async ({ page }) => {
  await open(page, "dropdown");
  await page.locator(".ot-dropdown-button").click();
  await expect(menu(page)).toBeVisible();
  await page.mouse.move(200, 400);
  await expect(menu(page)).toBeHidden();
  await page.locator(".ot-dropdown-button").hover();
  await page.click("#delete");
  await expect(page.locator("#chosen")).toHaveText("delete");
  await expect(menu(page)).toBeVisible();
});

test.describe("with the keyboard", () => {
  const button = (page) => page.getByRole("button", { name: "File" });

  async function expectOpen(page, isOpen) {
    await expect(button(page)).toHaveAttribute("aria-expanded", String(isOpen));
    await expect(menu(page)).toBeVisible({ visible: isOpen });
  }

  // The element that has the focus after each key
  async function press(page, keys) {
    for (const [key, id] of keys) {
      await page.keyboard.press(key);
      await expect(page.locator(id)).toBeFocused();
    }
  }

  test.beforeEach(async ({ page }) => {
    // The mouse stays somewhere in the page
    await page.mouse.move(200, 400);
  });

  test("open and close the menu", async ({ page }) => {
    await open(page, "dropdown");
    await page.locator("#before").focus();
    await page.keyboard.press("Tab");
    await expect(button(page)).toBeFocused();
    await expectFocusVisible(page);
    await expectOpen(page, false);
    for (const key of ["Enter", "Space", "ArrowDown"]) {
      await page.keyboard.press(key);
      await expectOpen(page, true);
      // The mouse does not close it
      await page.waitForTimeout(250);
      await expectOpen(page, true);
      await expect(button(page)).toBeFocused();
      await page.keyboard.press(key === "ArrowDown" ? "Escape" : key);
      await expectOpen(page, false);
    }
    await page.keyboard.press("Alt+ArrowDown");
    await expectOpen(page, false);
    await press(page, [["Tab", "#after"]]);
  });

  test("move in the menu", async ({ page }) => {
    await open(page, "dropdown");
    await button(page).focus();
    await page.keyboard.press("Enter");
    await expectOpen(page, true);
    await press(page, [
      ["ArrowDown", "#open"],
      ["ArrowDown", "#search"],
      // The arrows are for the text
      ["ArrowDown", "#search"],
      ["Tab", "#delete"],
      ["ArrowDown", "#rename"],
      ["ArrowDown", "#open"],
      ["ArrowUp", "#rename"],
      ["ArrowUp", "#delete"],
      ["Home", "#open"],
      ["End", "#rename"],
    ]);
    await expectFocusVisible(page);
    await expectOpen(page, true);
    await page.keyboard.press("Escape");
    await expect(button(page)).toBeFocused();
    // Right away: the menu does not take the focus while it disappears
    await press(page, [["Tab", "#after"]]);
    await expectOpen(page, false);
  });

  test("a menu without any button", async ({ page }) => {
    await open(page, "buttons");
    const empty = page.locator(".ot-dropdown-button");
    await empty.focus();
    for (const key of ["Enter", "ArrowDown", "ArrowUp", "Home", "End"])
      await page.keyboard.press(key);
    await expect(menu(page)).toBeVisible();
    await expect(empty).toBeFocused();
  });

  test("a choice can disappear", async ({ page }) => {
    await open(page, "dropdown");
    await page.evaluate(() => {
      const item = document.querySelector("#delete");
      item.addEventListener("click", () => item.remove());
    });
    await button(page).focus();
    await page.keyboard.press("Enter");
    await expectOpen(page, true);
    await press(page, [
      ["ArrowUp", "#rename"],
      ["ArrowUp", "#delete"],
    ]);
    await page.keyboard.press("Enter");
    await expect(page.locator("#delete")).toHaveCount(0);
    await expectOpen(page, false);
    await expect(button(page)).toBeFocused();
  });

  test("a click on the button closes the menu", async ({ page }) => {
    await open(page, "dropdown");
    await button(page).focus();
    await page.keyboard.press("Enter");
    await expectOpen(page, true);
    await button(page).click();
    await page.mouse.move(200, 400);
    await expectOpen(page, false);
  });

  test("the menu closes when the focus leaves it", async ({ page }) => {
    await open(page, "dropdown");
    await button(page).focus();
    await page.keyboard.press("Enter");
    await expectOpen(page, true);
    await press(page, [
      ["ArrowUp", "#rename"],
      ["Tab", "#after"],
    ]);
    await expectOpen(page, false);
    await button(page).focus();
    await page.keyboard.press("Enter");
    await expectOpen(page, true);
    await press(page, [["Shift+Tab", "#before"]]);
    await expectOpen(page, false);
    await button(page).focus();
    await page.keyboard.press("Enter");
    await expectOpen(page, true);
    await page.mouse.click(200, 400);
    await expectOpen(page, false);
  });

  test("a choice closes the menu", async ({ page }) => {
    await open(page, "dropdown");
    await button(page).focus();
    await page.keyboard.press("Enter");
    await expectOpen(page, true);
    await press(page, [
      ["ArrowDown", "#open"],
      ["Home", "#open"],
    ]);
    await page.keyboard.press("Enter");
    await expect(page.locator("#chosen")).toHaveText("open");
    await expectOpen(page, false);
    await expect(button(page)).toBeFocused();
  });

  test("a choice can take the focus", async ({ page }) => {
    await open(page, "dropdown");
    await button(page).focus();
    await page.keyboard.press("Enter");
    await expectOpen(page, true);
    await press(page, [["End", "#rename"]]);
    await page.keyboard.press("Enter");
    await expect(page.locator(".ot-popup-prompt input")).toBeFocused();
    await expectOpen(page, false);
  });

  test("in a popup, Escape closes the menu first", async ({ page }) => {
    await open(page, "dropdown-popup");
    await page.click("#popup");
    await page.mouse.move(390, 590);
    await button(page).focus();
    await page.keyboard.press("Enter");
    await expectOpen(page, true);
    // The key stays down
    await page.keyboard.down("Escape");
    await page.keyboard.down("Escape");
    await page.keyboard.up("Escape");
    await expectOpen(page, false);
    await expect(page.locator(".ot-popup")).toHaveCount(1);
    await page.keyboard.press("Escape");
    await expect(page.locator(".ot-popup")).toHaveCount(0);
  });

  test("the click of a screen reader opens the menu", async ({ page }) => {
    await open(page, "dropdown");
    await button(page).evaluate((e) => e.click());
    await expectOpen(page, true);
    await expect(button(page)).toBeFocused();
    // Firefox: then the background could keep :hover for ever
    await page.waitForTimeout(600);
    await button(page).evaluate((e) => e.click());
    await expectOpen(page, false);
    await page.waitForTimeout(600);
    await expect(page.locator(".ot-dropdown")).not.toHaveCSS(
      "background-color",
      "rgb(128, 128, 128)",
    );
    await button(page).evaluate((e) => e.click());
    await expectOpen(page, true);
  });

  // In Chromium, the hidden background keeps :hover
  test("open the menu after the mouse", async ({ page }) => {
    await open(page, "dropdown");
    await page.locator(".ot-dropdown-button").hover();
    await expect(menu(page)).toBeVisible();
    await page.mouse.move(200, 400, { steps: 5 });
    await expect(menu(page)).toBeHidden();
    await button(page).focus();
    await page.keyboard.press("Enter");
    await expectOpen(page, true);
    await page.keyboard.press("Escape");
    await expectOpen(page, false);
    await button(page).evaluate((e) => e.click());
    await expectOpen(page, true);
  });

  test("open the menu after a touch outside", async ({ page, browserName }) => {
    test.skip(browserName !== "chromium", "needs real touch events");
    await open(page, "dropdown");
    const { x, y } = await button(page).boundingBox();
    const touch = await finger(page);
    await touch.down(x + 10, y + 5);
    await touch.up();
    await expect(menu(page)).toBeVisible();
    await touch.down(200, 400);
    await touch.up();
    await expect(menu(page)).toBeHidden();
    await button(page).focus();
    await page.keyboard.press("Enter");
    await expectOpen(page, true);
  });

  test("the focus comes back while the menu disappears", async ({ page }) => {
    await open(page, "dropdown");
    await button(page).focus();
    await page.keyboard.press("Enter");
    await page.keyboard.press("End");
    await page.keyboard.press("Tab");
    await page.keyboard.press("Shift+Tab");
    // On a slow machine, the menu has already disappeared: the button has the focus
    await page.waitForTimeout(400);
    await expect(page.locator(".ot-dropdown :focus")).toBeVisible();
  });
});
