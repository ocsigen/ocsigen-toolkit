"use strict";
const { test, expect } = require("@playwright/test");
const { open, swipe, finger, drag, expectAt, box } = require("./helpers");

const text = (page, id) => page.locator(`#${id}`);

test.describe("horizontal", () => {
  test.beforeEach(({ page }) => open(page, "carousel"));

  test("the page follows the finger", async ({ page }) => {
    const f = await finger(page);
    await f.down(200, 75);
    await drag(f, [200, 75], [110, 75]);
    const { x } = await box(page, "#page0");
    expect(x).toBeLessThan(-70);
    expect(x).toBeGreaterThan(-95);
    await expect(page.locator(".ot-car2")).toHaveClass(/ot-swiping/);
    await expect(text(page, "swipe_pos")).toHaveText(/0\.(2[5-9]|3)/);
    await f.up();
  });

  test("a long swipe goes to the next page", async ({ page }) => {
    await swipe(page, [250, 75], [50, 75]);
    await expect(text(page, "pos_post")).toHaveText("1");
    await expect(text(page, "pos")).toHaveText("1");
    await expect(text(page, "swipe_pos")).toHaveText("0.00");
    await expectAt(page, "#page1", { x: 0 });
    await expect(page.locator(".ot-car2")).not.toHaveClass(/ot-swiping/);
    await swipe(page, [50, 75], [250, 75]);
    await expectAt(page, "#page0", { x: 0 });
    await expect(text(page, "pos_post")).toHaveText("0");
  });

  test("a short swipe comes back", async ({ page }) => {
    await swipe(page, [200, 75], [140, 75]);
    await expectAt(page, "#page0", { x: 0 });
    await expect(text(page, "pos")).toHaveText("0");
  });

  test("a short fast swipe goes to the next page", async ({ page }) => {
    await swipe(page, [200, 75], [110, 75], { steps: 5, hold: 0 });
    await expectAt(page, "#page1", { x: 0 });
  });

  test("the first page does not go to the right", async ({ page }) => {
    const f = await finger(page);
    await f.down(50, 75);
    await drag(f, [50, 75], [250, 75]);
    await expectAt(page, "#page0", { x: 0 });
    await f.up();
    await expect(text(page, "pos")).toHaveText("0");
  });

  test("a vertical move does nothing", async ({ page }) => {
    await swipe(page, [150, 20], [130, 140]);
    await expectAt(page, "#page0", { x: 0 });
    await expect(page.locator(".ot-car2")).not.toHaveClass(/ot-swiping/);
  });

  test("a disabled carousel does not move", async ({ page }) => {
    await page.click("#disable");
    await swipe(page, [250, 75], [50, 75]);
    await expectAt(page, "#page0", { x: 0 });
    await expect(text(page, "pos")).toHaveText("0");
  });

  test("events move the carousel", async ({ page }) => {
    await page.click("#last");
    await expect(text(page, "pos")).toHaveText("3");
    await expect(text(page, "pos_post")).toHaveText("0");
    await expect(text(page, "pos_post")).toHaveText("3");
    await expectAt(page, "#page3", { x: 0 });
  });
});

test("vertical carousel", async ({ page }) => {
  await open(page, "vertical");
  await swipe(page, [150, 130], [150, 20]);
  await expectAt(page, "#page1", { y: 0 });
  await swipe(page, [50, 75], [250, 75]);
  await expect(text(page, "pos")).toHaveText("1");
});

test.describe("ribbon", () => {
  test.beforeEach(({ page }) => open(page, "ribbon"));
  const last = ".ot-car-ribbon-list-item:last-child";

  test("the active title follows several moves", async ({ page }) => {
    const titles = page.locator(".ot-car-ribbon-list-item");
    for (const i of [1, 2, 3, 0]) {
      await titles.nth(i).dispatchEvent("click");
      await expect(text(page, "pos")).toHaveText(String(i));
      await expect(titles.nth(i)).toHaveClass(/ot-active/);
      await expect(page.locator(".ot-car-ribbon-list-item.ot-active")).toHaveCount(1);
    }
  });

  test("the ribbon follows the finger, up to its end", async ({ page }) => {
    const { x, y } = await box(page, ".ot-car-ribbon-list");
    const f = await finger(page);
    await f.down(200, y + 20);
    await drag(f, [200, y + 20], [110, y + 20]);
    const moved = (await box(page, ".ot-car-ribbon-list")).x;
    expect(moved).toBeLessThan(x - 70);
    expect(moved).toBeGreaterThan(x - 95);
    await f.up();
    for (let i = 0; i < 4; i++) await swipe(page, [280, y + 20], [10, y + 20]);
    await expect(async () => {
      const b = await box(page, last);
      expect(Math.abs(b.x + b.width - 300)).toBeLessThan(2);
    }).toPass();
  });

  test("the ribbon follows the carousel", async ({ page }) => {
    await page.click("#last");
    await expect(async () => {
      const b = await box(page, last);
      expect(Math.abs(b.x + b.width - 300)).toBeLessThan(2);
    }).toPass();
  });
});
