"use strict";
const { test, expect } = require("@playwright/test");
const { open, swipe, finger, drag, expectAt, box } = require("./helpers");

// Screen: 400x600; the drawer leaves 50px. For each position: where the drawer
// is when it is open, and a swipe towards its side of the screen
const positions = {
  left: { rest: { x: 0 }, from: [300, 300], to: [100, 300], short: [240, 300], off: [300, 100] },
  right: { rest: { x: 50 }, from: [100, 300], to: [300, 300], short: [160, 300], off: [100, 100] },
  top: { rest: { y: 0 }, from: [200, 500], to: [200, 200], short: [200, 440], off: [350, 500] },
  bottom: { rest: { y: 50 }, from: [200, 100], to: [200, 400], short: [200, 160], off: [350, 100] },
};
const background = "#background";

async function openDrawer(page) {
  await page.click("#open");
  await expect(page.locator(background)).toHaveClass(/ot-dr-open/);
  await expect(page.locator(background)).not.toHaveClass(/ot-dr-opening/);
}

async function expectClosed(page, calls = "1") {
  await expect(page.locator(background)).not.toHaveClass(/ot-dr-(open|closing)|ot-swiping/);
  await expect(page.locator("#closed")).toHaveText(calls);
}

for (const [position, { rest, from, to, short, off }] of Object.entries(positions)) {
  test.describe(position, () => {
    test.beforeEach(async ({ page }) => {
      await open(page, `drawer-${position}`);
      await openDrawer(page);
      await expectAt(page, ".ot-drawer", rest);
    });

    test("a swipe closes the drawer", async ({ page }) => {
      await swipe(page, from, to);
      await expectClosed(page);
      await openDrawer(page);
      await expectAt(page, ".ot-drawer", rest);
      await expect(page.locator("#opened")).toHaveText("2");
    });

    test("a short swipe does not close it", async ({ page }) => {
      await swipe(page, from, short);
      await expectAt(page, ".ot-drawer", rest);
      await expect(page.locator(background)).toHaveClass(/ot-dr-open/);
      await expect(page.locator(background)).not.toHaveClass(/ot-swiping/);
      await expect(page.locator("#closed")).toHaveText("0");
    });

    test("a move along the other axis does nothing", async ({ page }) => {
      await swipe(page, from, off);
      await expectAt(page, ".ot-drawer", rest);
      await expect(page.locator(background)).toHaveClass(/ot-dr-open/);
    });

    test("it does not go beyond its open position", async ({ page }) => {
      const f = await finger(page);
      await f.down(...from);
      await drag(f, from, short);
      await drag(f, short, from);
      const beyond = from.map((c, i) => c + (c - short[i]));
      await drag(f, from, beyond);
      await expectAt(page, ".ot-drawer", rest);
      await f.up();
    });
  });
}

test.describe("left", () => {
  test.beforeEach(async ({ page }) => {
    await open(page, "drawer-left");
    await openDrawer(page);
  });

  test("the drawer follows the finger", async ({ page }) => {
    const f = await finger(page);
    await f.down(300, 300);
    await drag(f, [300, 300], [200, 300]);
    const { x } = await box(page, ".ot-drawer");
    expect(x).toBeLessThan(-80);
    expect(x).toBeGreaterThan(-105);
    await f.up();
  });

  test("a click outside closes it", async ({ page }) => {
    await page.mouse.click(390, 300);
    await expectClosed(page);
  });

  test("closed by the program during a swipe", async ({ page }) => {
    const f = await finger(page);
    await f.down(300, 300);
    await drag(f, [300, 300], [250, 300]);
    await page.evaluate(() => document.getElementById("close").click());
    await expectClosed(page);
    await f.up();
    await expectClosed(page);
  });
});
