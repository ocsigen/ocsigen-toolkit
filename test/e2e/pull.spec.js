"use strict";
const { test, expect, open, swipe, finger, drag, expectAt, box } = require("./helpers");

let rest;
test.beforeEach(async ({ page }) => {
  await open(page, "pull");
  rest = (await box(page, "#content")).y;
});

const refreshed = (page) => page.locator("#refreshed");

test("pulling the page refreshes it", async ({ page }) => {
  await swipe(page, [200, 100], [200, 300]);
  await expect(refreshed(page)).toHaveText("1");
  await expectAt(page, "#content", { y: rest });
});

test("a touch cancelled by the browser does not refresh", async ({ page }) => {
  const f = await finger(page);
  await f.down(200, 100);
  await drag(f, [200, 100], [200, 300]);
  await f.cancel();
  await expectAt(page, "#content", { y: rest });
  await expect(refreshed(page)).toHaveText("0");
});

test("a second finger does not refresh", async ({ page, browserName }) => {
  test.skip(browserName !== "chromium", "needs real touch events");
  const touch = await page.context().newCDPSession(page);
  const send = (type, ...touchPoints) =>
    touch.send("Input.dispatchTouchEvent", { type, touchPoints });
  const first = (y) => ({ x: 200, y, id: 0 });
  const second = { x: 300, y: 300, id: 1 };
  await send("touchStart", first(100));
  for (let y = 110; y <= 300; y += 10) await send("touchMove", first(y));
  await send("touchStart", first(300), second);
  // The finger that goes up
  await send("touchEnd", second);
  await expect(refreshed(page)).toHaveText("0");
  expect((await box(page, "#content")).y).toBeGreaterThan(rest + 40);
  await send("touchEnd");
  await expect(refreshed(page)).toHaveText("1");
  await expectAt(page, "#content", { y: rest });
});

for (const [name, hash] of [
  ["a refresh can fail", "pull-failing"],
  ["an exception in the header does not block the widget", "pull-header-failing"],
]) {
  test(name, async ({ page }) => {
    await open(page, hash);
    for (const calls of ["1", "2"]) {
      await swipe(page, [200, 100], [200, 300]);
      await expect(refreshed(page)).toHaveText(calls);
      await expectAt(page, "#content", { y: rest });
      await expect.poll(() => page.evaluate(() => document.getAnimations().length)).toBe(0);
    }
  });
}

test("the page follows the finger", async ({ page }) => {
  const f = await finger(page);
  await f.down(200, 100);
  await drag(f, [200, 100], [200, 300]);
  expect((await box(page, "#content")).y).toBeGreaterThan(rest + 40);
  await f.up();
});

test("a short pull does not refresh", async ({ page }) => {
  await swipe(page, [200, 100], [200, 106]);
  await expectAt(page, "#content", { y: rest });
  await expect(refreshed(page)).toHaveText("0");
});

test("the page still scrolls", async ({ page, browserName }) => {
  test.skip(browserName !== "chromium", "needs real touch events");
  await swipe(page, [200, 400], [200, 200]);
  await expect(refreshed(page)).toHaveText("0");
  expect(await page.evaluate(() => window.scrollY)).toBeGreaterThan(100);
});

test("the default space above the content is hidden", async ({ page }) => {
  const head = await page
    .locator(".ot-pull-refresh-head-container")
    .evaluate((e) => e.getBoundingClientRect().bottom);
  expect(head).toBeLessThanOrEqual(0);
});
