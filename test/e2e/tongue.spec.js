"use strict";
const { test, expect, open, swipe, finger, drag, expectAt, box } = require("./helpers");

// Screen: 400x600, stops at 70px, 300px and at the full content (570px)
test.beforeEach(async ({ page }) => {
  await open(page, "tongue");
  await expectAt(page, "#tongue", { y: 530 });
});

const after = (page) => page.locator("#after");

test("the tongue follows the finger", async ({ page }) => {
  const f = await finger(page);
  await f.down(200, 560);
  await drag(f, [200, 560], [200, 460]);
  const { y } = await box(page, "#tongue");
  expect(y).toBeGreaterThan(425);
  expect(y).toBeLessThan(450);
  await expect(page.locator("#swipe_pos")).toHaveText(/^1[5-7]\d$/);
  await f.up();
});

test("a swipe goes to the next stop", async ({ page }) => {
  await swipe(page, [200, 560], [200, 460]);
  await expectAt(page, "#tongue", { y: 300 });
  await expect(after(page)).toHaveText("300px");
  await swipe(page, [200, 320], [200, 420]);
  await expectAt(page, "#tongue", { y: 530 });
  await expect(after(page)).toHaveText("70px");
});

test("a swipe up to the end", async ({ page }) => {
  await swipe(page, [200, 560], [200, 10], { steps: 20 });
  await expectAt(page, "#tongue", { y: 30 });
});

test("a swipe cancelled by the browser", async ({ page }) => {
  const f = await finger(page);
  await f.down(200, 560);
  await drag(f, [200, 560], [200, 400]);
  await f.cancel();
  await expectAt(page, "#tongue", { y: 530 });
  await expect(page.locator("#before")).toHaveText("70px");
  await expect(after(page)).toHaveText("70px");
});

test("events move the tongue", async ({ page }) => {
  await page.evaluate(() => document.getElementById("px300").click());
  await expect(page.locator("#before")).toHaveText("300px");
  await expectAt(page, "#tongue", { y: 300 });
  await expect(after(page)).toHaveText("300px");
});

// The visible size of the tongue, and a swipe that makes it bigger
const sides = {
  top: { size: (b) => b.y + b.height, from: [200, 50], to: [200, 150] },
  left: { size: (b) => b.x + b.width, from: [50, 200], to: [150, 200] },
  right: { size: (b) => 400 - b.x, from: [350, 200], to: [250, 200] },
};
for (const [side, { size, from, to }] of Object.entries(sides))
  test(`on the side ${side}`, async ({ page }) => {
    await open(page, `tongue-${side}`);
    const visible = async () => Math.round(size(await box(page, "#tongue")));
    await expect.poll(visible).toBe(70);
    await swipe(page, from, to);
    await expect.poll(visible).toBe(300);
    await expect(after(page)).toHaveText("300px");
    await swipe(page, to, from);
    await expect.poll(visible).toBe(70);
  });

test("in an interval, it stays where it is released", async ({ page }) => {
  await open(page, "tongue-interval");
  await expectAt(page, "#tongue", { y: 530 });
  const f = await finger(page);
  await f.down(200, 560);
  await drag(f, [200, 560], [200, 300]);
  await f.wait(200);
  const { y } = await box(page, "#tongue");
  expect(y).toBeGreaterThan(280);
  expect(y).toBeLessThan(310);
  await f.up();
  // The size is a whole number of pixels
  const difference = async () =>
    Math.abs(parseInt(await after(page).textContent()) - (600 - y));
  await expect.poll(difference).toBeLessThan(1.5);
  await expectAt(page, "#tongue", { y });
});
