"use strict";
const { test, expect, open } = require("./helpers");

// Left side and right side of an element, even if it is empty
const sides = (page, selector) =>
  page.locator(selector).evaluate((e) => {
    const { left, right } = e.getBoundingClientRect();
    return { left, right };
  });

// The default container has the class ot-tip-container
for (const [id, side] of [
  ["left", "right"],
  ["right", "left"],
]) {
  test(`${id}: the tip and its arrow are at the ${side} of the element`, async ({ page }) => {
    await open(page, "tip");
    await page.click(`#${id}`);
    const origin = await sides(page, `#${id}`);
    const tip = await sides(page, ".ot-tip-container");
    const arrow = await sides(page, ".ot-tip-src");
    expect(tip[side]).toBeCloseTo(origin[side], 0);
    expect(arrow[side]).toBeCloseTo(origin[side], 0);
    // The tip is as large as its text, and not as the page
    expect(tip.right - tip.left).toBeLessThan(300);
  });
}

test("center: the tip is in the middle of the element", async ({ page }) => {
  await open(page, "tip");
  await page.click("#center");
  const middle = ({ left, right }) => (left + right) / 2;
  const origin = middle(await sides(page, "#center"));
  await expect
    .poll(async () => Math.abs(middle(await sides(page, ".ot-tip-container")) - origin))
    .toBeLessThan(2);
});
