"use strict";
const { test, expect, open, box, expectAt } = require("./helpers");

// Screen: 400x600, and the popups are at the center
const background = [5, 590];
const popup = (page) => page.locator("#popup");
const prompt = (page) => page.locator("#prompt");
const input = (page) => page.getByRole("textbox", { name: "Your name?" });
const choose = (page, name) => page.getByRole("button", { name, exact: true }).click();
const expectAnswers = (page, answers) => expect(page.locator("#answers")).toHaveText(answers);
// To check that something does not happen
const pause = (page) => page.waitForTimeout(150);

// No popup is open, the page can be scrolled, and no form was submitted
async function expectClosed(page) {
  await expect(page.locator(".ot-popup")).toHaveCount(0);
  await expect(page.locator("html")).not.toHaveClass(/ot-with-popup/);
  expect(page.url()).toBe("http://toolkit.test/#popup");
}

// Presses the button of the mouse on an element, and releases it on the background
async function dragOut(page, selector) {
  const { x, y } = await box(page, selector);
  await page.mouse.move(x + 5, y + 5);
  await page.mouse.down();
  await page.mouse.move(...background, { steps: 4 });
  await page.mouse.up();
}

test.beforeEach(({ page }) => open(page, "popup"));

test.describe("prompt", () => {
  test("the initial value is selected, and OK returns the text", async ({ page }) => {
    await page.click("#ask");
    await expect(input(page)).toBeFocused();
    await expect(input(page)).toHaveValue("Ada");
    await expect(prompt(page)).toHaveClass(/ot-popup-prompt/);
    await expect(prompt(page)).toHaveClass(/mine/);
    await page.keyboard.type("Zoé");
    await choose(page, "OK");
    await expectAnswers(page, "[Zoé]");
    await expectClosed(page);
  });

  test("the page keeps its scroll position", async ({ page }) => {
    await page.evaluate(() => window.scrollTo(0, 50));
    const { y } = await box(page, "#ask");
    // [page.click] would scroll to the button
    await page.dispatchEvent("#ask", "click");
    await expect(input(page)).toBeFocused();
    await expectAt(page, "#ask", { y });
    await choose(page, "OK");
    await expectClosed(page);
    expect(await page.evaluate(() => window.scrollY)).toBe(50);
  });

  test("Enter validates, Escape and Cancel do not", async ({ page }) => {
    await page.click("#ask");
    await input(page).press("Enter");
    await expectAnswers(page, "[Ada]");
    await expectClosed(page);
    await page.click("#ask");
    await input(page).press("Escape");
    await expectAnswers(page, "[Ada],none");
    await expectClosed(page);
    await page.click("#ask");
    await choose(page, "Cancel");
    await expectAnswers(page, "[Ada],none,none");
    await expectClosed(page);
  });

  test("the constraints of the input are checked", async ({ page }) => {
    await page.click("#ask-required");
    await choose(page, "OK");
    await input(page).press("Enter");
    await pause(page);
    await expect(prompt(page)).toHaveCount(1);
    await expectAnswers(page, "");
    await input(page).fill("x");
    await input(page).press("Enter");
    await expectAnswers(page, "[x]");
    await expectClosed(page);
  });

  test("a click on the background does not close it", async ({ page }) => {
    await page.click("#ask");
    await expect(input(page)).toBeFocused();
    await page.mouse.click(...background);
    await pause(page);
    await expect(prompt(page)).toHaveCount(1);
  });
});

test.describe("Escape", () => {
  test("in a prompt opened from a popup, closes only the prompt", async ({ page }) => {
    await page.click("#open");
    await page.click("#inner-prompt");
    await expect(input(page)).toBeFocused();
    await page.keyboard.press("Escape");
    await expectAnswers(page, "none");
    await expect(prompt(page)).toHaveCount(0);
    await pause(page);
    await expect(popup(page)).toHaveCount(1);
    await expect(page.locator("html")).toHaveClass(/ot-with-popup/);
    await page.keyboard.press("Escape");
    await expectClosed(page);
  });

  test("does not close a popup under a question", async ({ page }) => {
    await page.click("#open");
    await page.click("#inner-confirm");
    await expect(page.locator("#confirm")).toHaveCount(1);
    await page.keyboard.press("Escape");
    await pause(page);
    await expect(page.locator("#confirm")).toHaveCount(1);
    await expect(popup(page)).toHaveCount(1);
    await choose(page, "No");
    await expect(page.locator("#confirm")).toHaveCount(0);
    await page.keyboard.press("Escape");
    await expectClosed(page);
  });

  test("asks for only one confirmation", async ({ page }) => {
    await page.click("#open-confirm");
    await expect(popup(page)).toHaveCount(1);
    await page.keyboard.press("Escape");
    await expect(page.locator("#confirm")).toHaveCount(1);
    await page.keyboard.press("Escape");
    await pause(page);
    await expect(page.locator("#confirm")).toHaveCount(1);
    await choose(page, "Yes");
    await expectClosed(page);
  });

  // The same key press must not close the message and open another one
  test("closes a message opened by confirmation_onclose", async ({ page }) => {
    await page.click("#open-refuse");
    await expect(popup(page)).toHaveCount(1);
    for (let i = 0; i < 2; i++) {
      await page.keyboard.press("Escape");
      await expect(page.locator("#message")).toHaveCount(1);
      await pause(page);
      await page.keyboard.press("Escape");
      await pause(page);
      await expect(page.locator("#message")).toHaveCount(0);
    }
    await expect(popup(page)).toHaveCount(1);
  });
});

test("the popup stays open until the confirmation is accepted", async ({ page }) => {
  await page.click("#open-confirm");
  await choose(page, "x");
  await expect(page.locator("#confirm")).toHaveCount(1);
  await choose(page, "No");
  await expect(page.locator("#confirm")).toHaveCount(0);
  await pause(page);
  await expect(popup(page)).toHaveCount(1);
  await page.mouse.click(...background);
  await expect(page.locator("#confirm")).toHaveCount(1);
  await choose(page, "Yes");
  await expectClosed(page);
});

test.describe("click on the background", () => {
  test.beforeEach(async ({ page }) => {
    await page.click("#open-background");
    await expect(popup(page)).toHaveCount(1);
  });

  test("closes the popup, also after a click inside", async ({ page }) => {
    await page.click("#text");
    await pause(page);
    await expect(popup(page)).toHaveCount(1);
    await page.mouse.click(...background);
    await expectClosed(page);
  });

  for (const [name, selector] of [
    ["inside", "#text"],
    ["on an element that stops mousedown", "#stops"],
  ])
    test(`the mouse pressed ${name} and released outside does not close the popup`, async ({ page }) => {
      await dragOut(page, selector);
      await pause(page);
      await expect(popup(page)).toHaveCount(1);
      await page.mouse.click(...background);
      await expectClosed(page);
    });
});
