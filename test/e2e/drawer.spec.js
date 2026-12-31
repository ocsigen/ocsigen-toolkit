"use strict";
const { test, expect, open, swipe, fast, flick, finger, drag, expectAt, box } = require("./helpers");

// Screen: 400x600; the drawer leaves 50px. For each position: where the drawer
// is when it is open, and a swipe towards its side of the screen
const positions = {
  left: { rest: { x: 0 }, from: [300, 300], to: [100, 300], short: [240, 300], off: [250, 100] },
  right: { rest: { x: 50 }, from: [100, 300], to: [300, 300], short: [160, 300], off: [150, 100] },
  top: { rest: { y: 0 }, from: [200, 500], to: [200, 200], short: [200, 440], off: [350, 460] },
  bottom: { rest: { y: 50 }, from: [200, 100], to: [200, 400], short: [200, 160], off: [350, 140] },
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
      const f = await finger(page);
      await f.down(...from);
      await drag(f, from, off);
      await expect(page.locator(background)).not.toHaveClass(/ot-swiping/);
      await expectAt(page, ".ot-drawer", rest);
      await f.up();
      await expect(page.locator(background)).toHaveClass(/ot-dr-open/);
    });

    test("a tiny slow flick does not close it", async ({ page, browserName }) => {
      test.skip(browserName !== "chromium", "needs real touch events");
      // 20px at 300 px/s
      const speed = from.map((c, i) => 0.3 * Math.sign(to[i] - c));
      await flick(page, from, speed, 4);
      await expectAt(page, ".ot-drawer", rest);
      await expect(page.locator(background)).not.toHaveClass(/ot-swiping/);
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

  test("a swipe cancelled by the browser does not close it", async ({ page }) => {
    const f = await finger(page);
    await f.down(300, 300);
    await drag(f, [300, 300], [100, 300]);
    await f.cancel();
    await expectAt(page, ".ot-drawer", { x: 0 });
    await expect(page.locator(background)).toHaveClass(/ot-dr-open/);
    await expect(page.locator(background)).not.toHaveClass(/ot-swiping/);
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

test("a short fast swipe closes the drawer", async ({ page }) => {
  await open(page, "drawer-left");
  await openDrawer(page);
  await swipe(page, [250, 300], [150, 300], fast);
  await expectClosed(page);
});

test.describe("a drawer opened from the beginning", () => {
  test.beforeEach(async ({ page }) => {
    await open(page, "drawer-opened");
    await expect(page.locator("html")).toHaveClass("ot-drawer-open");
  });
  test.afterEach(async ({ page }) => {
    await expectClosed(page);
    await expect(page.locator("html")).not.toHaveClass(/ot-drawer/);
  });

  test("is closed by a swipe", ({ page }) => swipe(page, [300, 300], [100, 300]));

  test("is closed by a click outside", ({ page }) => page.mouse.click(390, 300));
});

test("the page is where it was after the drawer is closed", async ({ page }) => {
  await open(page, "drawer-left");
  await page.evaluate(() => {
    document.body.style.height = "2000px";
    window.scrollTo(0, 300);
    // Opening an open drawer changes nothing
    document.getElementById("open").click();
    document.getElementById("open").click();
  });
  expect(await page.evaluate(() => window.scrollY)).toBe(0);
  await expectAt(page, "#open", { y: -100 });
  await page.evaluate(() => document.getElementById("close").click());
  await expectClosed(page);
  expect(await page.evaluate(() => window.scrollY)).toBe(300);
});

test("wrap_close can keep the drawer open", async ({ page }) => {
  await open(page, "drawer-locked");
  await openDrawer(page);
  await swipe(page, [300, 300], [100, 300]);
  await expectAt(page, ".ot-drawer", { x: 0 });
  await expect(page.locator(background)).toHaveClass(/ot-dr-open/);
  await expect(page.locator(background)).not.toHaveClass(/ot-swiping/);
});

test("a drawer cannot be caught while it closes", async ({ page }) => {
  await open(page, "drawer-left");
  await openDrawer(page);
  const f = await finger(page);
  await page.evaluate(() => document.getElementById("close").click());
  await f.down(300, 300);
  await drag(f, [300, 300], [280, 300], { steps: 3 });
  await f.wait(200);
  await f.up();
  await expectClosed(page);
});

test("a drawer caught while it opens", async ({ page }) => {
  await open(page, "drawer-slow");
  await page.evaluate(() => document.getElementById("open").click());
  await expect.poll(async () => (await box(page, ".ot-drawer")).x).toBeGreaterThan(-300);
  const f = await finger(page);
  await f.down(380, 300);
  expect((await box(page, ".ot-drawer")).x).toBeLessThan(-1);
  await drag(f, [380, 300], [360, 300], { steps: 3 });
  await expect(page.locator(background)).toHaveClass(/ot-swiping/);
  await f.wait(200);
  await f.up();
  await expect(page.locator(background)).not.toHaveClass(/ot-dr-opening|ot-swiping/);
});

test("the content of a closed drawer does not take the focus", async ({ page }) => {
  await open(page, "drawer-focus");
  const toggle = page.locator(`${background} > .ot-drawer > .ot-dr-toggle-button`);
  await page.locator("body").press("Tab");
  await expect(toggle).toBeFocused();
  expect(await toggle.evaluate((e) => getComputedStyle(e).outlineStyle)).not.toBe("none");
  // Neither the first button of the drawer, nor the button of the inner one
  await page.keyboard.press("Tab");
  await expect(page.locator("#open")).toBeFocused();
  await page.keyboard.press("Enter");
  await expect(page.locator("#first")).toBeFocused();
  // The inner drawer is closed: only its button takes the focus
  await page.keyboard.press("Tab");
  await expect(page.locator("#inner .ot-dr-toggle-button")).toBeFocused();
  await page.keyboard.press("Tab");
  await expect(page.locator("#open")).toBeFocused();
});

test("a style sheet can show an element of a closed drawer", async ({ page }) => {
  await open(page, "drawer-focus");
  await expect(page.locator("#first")).toBeHidden();
  await page.addStyleTag({ content: ".first { visibility: visible; }" });
  await expect(page.locator("#first")).toBeVisible();
  await expect(page.locator("#background > .ot-drawer > p")).toBeHidden();
});

test("the content is visible until the end of the closing", async ({ page }) => {
  await open(page, "drawer-slow");
  const content = page.locator(".ot-drawer > p");
  await expect(content).toBeHidden();
  await page.click("#open");
  await expect(content).toBeVisible();
  await expect(page.locator(background)).not.toHaveClass(/ot-dr-opening/);
  await page.locator(".ot-dr-toggle-button").click();
  await expect(page.locator(background)).toHaveClass(/ot-dr-closing/);
  await expect(content).toBeVisible();
  await expect(page.locator(background)).not.toHaveClass(/ot-dr-closing/);
  await expect(content).toBeHidden();
});
