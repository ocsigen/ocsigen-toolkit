"use strict";
const { test, expect, open, swipe } = require("./helpers");

const text = (page, id) => page.locator(`#${id}`);

// The numbers of the faces on the screen, from top to bottom
const faces = (page) =>
  page.evaluate(() => {
    const found = [];
    const { x, width } = document.getElementById("carousel").getBoundingClientRect();
    for (let y = 0; y < window.innerHeight; y++) {
      const face = document.elementFromPoint(x + width / 2, y)?.closest(".ot-carpage");
      const number = face && Number(face.textContent.replace("face ", ""));
      if (face && found.at(-1) !== number) found.push(number);
    }
    return found;
  });

// The angle of the wheel, in degrees, without modulo
const angle = (page) =>
  page.evaluate(() =>
    Number(/rotateX\((.*)deg\)/.exec(document.querySelector(".ot-car2").style.transform)[1]),
  );

// Waits for the end of the animation. An event starts it a bit later.
async function stopped(page) {
  await page.waitForTimeout(100);
  await expect(page.locator(".ot-swiping")).toHaveCount(0);
}

test.beforeEach(({ page }) => page.setViewportSize({ width: 400, height: 700 }));

test.describe("a wheel that stops", () => {
  test("its two ends are not visible at the same time", async ({ page }) => {
    await open(page, "wheel");
    // Nothing above the first one
    expect((await faces(page)).slice(0, 3)).toEqual([0, 1, 2]);
    await page.click("#last");
    await expect(text(page, "pos")).toHaveText("29");
    await stopped(page);
    expect((await faces(page)).slice(-3)).toEqual([27, 28, 29]);
    // A quarter of 40 faces is empty
    expect(await angle(page)).toBeCloseTo(29 * 9, 2);
    await expect(page.locator(".ot-hidden-wheel-face")).toHaveCount(0);
  });

  test("it does not go beyond them", async ({ page }) => {
    await open(page, "wheel");
    await expect(text(page, "prev")).toHaveClass(/ot-blurred/);
    await page.click("#prev");
    await stopped(page);
    await expect(text(page, "pos")).toHaveText("0");
    await swipe(page, [200, 110], [200, 200]);
    await stopped(page);
    await expect(text(page, "pos")).toHaveText("0");
    await page.click("#last");
    await expect(text(page, "next")).toHaveClass(/ot-blurred/);
    await page.click("#next");
    await stopped(page);
    await expect(text(page, "pos")).toHaveText("29");
    await swipe(page, [200, 110], [200, 20]);
    await stopped(page);
    await expect(text(page, "pos")).toHaveText("29");
  });

  test("a short list has a minimum number of faces", async ({ page }) => {
    await open(page, "wheel-short");
    expect(await faces(page)).toEqual([0, 1, 2]);
    await page.click("#next");
    await stopped(page);
    expect(await angle(page)).toBeCloseTo(30, 2);
  });
});

test("fewer faces than elements", async ({ page }) => {
  await open(page, "wheel-faces");
  // 20 faces: the pages from -10 to 10 can be seen
  await expect(page.locator(".ot-hidden-wheel-face")).toHaveCount(29);
  await page.click("#last");
  await expect(text(page, "pos")).toHaveText("39");
  await stopped(page);
  expect(await angle(page)).toBeCloseTo(39 * 18, 2);
  await expect(page.locator(".ot-hidden-wheel-face")).toHaveCount(30);
});
