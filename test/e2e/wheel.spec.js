"use strict";
const { test, expect, open, swipe, fast, finger, drag } = require("./helpers");

const text = (page, id) => page.locator(`#${id}`);

// The numbers of the faces on the screen, from top to bottom
const faces = (page) =>
  page.evaluate(() => {
    const found = [];
    const { x, width } = document.getElementById("carousel").getBoundingClientRect();
    for (let y = 0; y < window.innerHeight; y++) {
      const face = document.elementFromPoint(x + width / 2, y)?.closest(".ot-carpage");
      const number = face && Number(face.textContent.replace("face ", ""));
      if (face && !found.includes(number)) found.push(number);
    }
    return found;
  });

// The angle of the wheel, in degrees, without modulo
const angle = (page) =>
  page.evaluate(() =>
    Number(/rotateX\((.*)deg\)/.exec(document.querySelector(".ot-car2").style.transform)[1]),
  );

// The number of calls of requestAnimationFrame in 200 ms: 12 for one per frame
const requests = (page) =>
  page.evaluate(async () => {
    const { requestAnimationFrame } = window;
    let count = 0;
    window.requestAnimationFrame = (f) => {
      count++;
      return requestAnimationFrame.call(window, f);
    };
    await new Promise((resolve) => setTimeout(resolve, 200));
    window.requestAnimationFrame = requestAnimationFrame;
    return count;
  });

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

  test("it does nothing in each frame", async ({ page }) => {
    await open(page, "wheel");
    await page.click("#last");
    await expect(text(page, "pos")).toHaveText("29");
    expect(await requests(page)).toBe(0);
    await stopped(page);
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

test.describe("a wheel that loops", () => {
  test.beforeEach(({ page }) => open(page, "wheel-loop"));

  test("the last face is before the first one", async ({ page }) => {
    const visible = await faces(page);
    const first = visible.indexOf(0);
    expect(visible.slice(first - 2, first + 3)).toEqual([28, 29, 0, 1, 2]);
    await expect(page.locator(".ot-hidden-wheel-face")).toHaveCount(0);
  });

  test("events go beyond the ends, by the shortest way", async ({ page }) => {
    await expect(text(page, "prev")).not.toHaveClass(/ot-blurred/);
    await page.click("#prev");
    await expect(text(page, "pos")).toHaveText("29");
    await stopped(page);
    expect(await angle(page)).toBeCloseTo(-12, 2);
    await expect(page.locator(".ot-active")).toHaveText("face 29");
    await expect(text(page, "next")).not.toHaveClass(/ot-blurred/);
    await page.click("#first");
    await expect(text(page, "pos")).toHaveText("0");
    expect(await angle(page)).toBeCloseTo(0, 2);
    await page.click("#last");
    await expect(text(page, "pos")).toHaveText("29");
    expect(await angle(page)).toBeCloseTo(-12, 2);
    await page.click("#next");
    await expect(text(page, "pos")).toHaveText("0");
  });

  test("a finger goes beyond the ends", async ({ page }) => {
    const f = await finger(page);
    await f.down(200, 110);
    await drag(f, [200, 110], [200, 165]);
    await expect(text(page, "swipe_pos")).toHaveText(/-(1\.[89]|2)/);
    await f.wait(200);
    await f.up();
    await expect(text(page, "pos")).toHaveText("28");
    await stopped(page);
    await swipe(page, [200, 110], [200, 30]);
    await expect(text(page, "pos")).toHaveText("1");
  });

  test("more than one turn", async ({ page }) => {
    for (let i = 0; i < 6; i++) await swipe(page, [200, 190], [200, 10], fast);
    await stopped(page);
    const turned = (await angle(page)) / 12;
    expect(turned).toBeGreaterThan(30);
    const pos = Math.round(turned) % 30;
    await expect(text(page, "pos")).toHaveText(String(pos));
    expect(await faces(page)).toContain(pos);
  });
});

test("a wheel with too few faces does not loop", async ({ page }) => {
  await open(page, "wheel-loop-short");
  expect(await faces(page)).toEqual([0, 1, 2]);
  await page.click("#prev");
  await stopped(page);
  await expect(text(page, "pos")).toHaveText("0");
});

test("the last face is not visible before the first one during an overswipe", async ({ page }) => {
  await open(page, "wheel-overswipe");
  const f = await finger(page);
  await f.down(200, 110);
  await drag(f, [200, 110], [200, 260]);
  // The first face is 6 faces below its place, and visible
  const visible = await faces(page);
  expect(visible[0]).toBe(0);
  await f.up();
  await stopped(page);
  await expect(text(page, "pos")).toHaveText("0");
});

// 40 elements and 20 faces: elements [i] and [i + 20] have the same place
test.describe("fewer faces than elements", () => {
  test.beforeEach(({ page }) => open(page, "wheel-faces"));

  // Clicks on [id], and returns the elements visible at the front of the wheel
  // before the move, every 16 ms of the animation, and after it
  const fronts = (page, id) =>
    page.evaluate(async (id) => {
      const wheel = document.querySelector(".ot-car2");
      const elements = [...document.querySelectorAll(".ot-carpage")];
      const frame = () => new Promise(requestAnimationFrame);
      const front = () => {
        const matrix = new DOMMatrix(getComputedStyle(wheel).transform);
        const angle = (Math.atan2(matrix.m23, matrix.m22) * 180) / Math.PI;
        const place = (Math.round(angle / 18) + 20) % 20;
        return [place, place + 20].filter((i) => {
          const { opacity, visibility } = getComputedStyle(elements[i]);
          return Number(opacity) > 0 && visibility === "visible";
        });
      };
      const moving = () => wheel.classList.contains("ot-swiping");
      const found = [front()];
      document.getElementById(id).click();
      // The event starts the move a bit later. Wait for it before the first frame:
      // then the wheel is up to date when [front] is called.
      while (!moving()) await new Promise((resolve) => setTimeout(resolve, 0));
      // The test sets the time of the animation itself: WebKit computes the style a
      // bit later than the widget, and the wheel turns fast
      const [animation] = wheel.getAnimations();
      const { endTime } = animation.effect.getComputedTiming();
      animation.pause();
      for (let time = 0; time < endTime; time += 16) {
        animation.currentTime = time;
        await frame();
        found.push(front());
      }
      animation.finish();
      while (moving()) await frame();
      found.push(front());
      return found;
    }, id);

  for (const [id, start, end] of [["last", 0, 39], ["first", 39, 0]])
    test(`one element at a time at each place, to the ${id} one`, async ({ page }) => {
      if (start) {
        await page.click("#last");
        await stopped(page);
      }
      const found = await fronts(page, id);
      expect(found.length).toBeGreaterThan(10);
      for (const front of found) expect(front).toHaveLength(1);
      const numbers = found.flat();
      expect(numbers[0]).toBe(start);
      expect(numbers.at(-1)).toBe(end);
      // In order: a wheel that turns the wrong way also has one element at a time
      const sorted = numbers.toSorted((a, b) => (start < end ? a - b : b - a));
      expect(numbers).toEqual(sorted);
    });

  test("a finger finds the visible elements", async ({ page }) => {
    expect((await faces(page)).slice(0, 3)).toEqual([0, 1, 2]);
    await page.click("#last");
    await stopped(page);
    expect((await faces(page)).slice(-3)).toEqual([37, 38, 39]);
    await swipe(page, [200, 110], [200, 190]);
    await stopped(page);
    await expect(text(page, "pos")).toHaveText("36");
    expect((await faces(page)).slice(-4)).toEqual([36, 37, 38, 39]);
  });

  test("the position is followed once per frame", async ({ page }) => {
    // In one frame: moves to the current position, which end at once, then a real
    // one
    await page.evaluate(async () => {
      await new Promise(requestAnimationFrame);
      for (const id of ["first", "first", "first", "last"]) {
        document.getElementById(id).click();
        await new Promise((resolve) => setTimeout(resolve, 0));
      }
    });
    await expect(text(page, "pos")).toHaveText("39");
    const count = await requests(page);
    expect(count).toBeGreaterThan(0);
    expect(count).toBeLessThan(20);
    await stopped(page);
    expect(await requests(page)).toBe(0);
    await expect(page.locator(".ot-hidden-wheel-face")).toHaveCount(30);
  });

  test("the hidden elements are the ones after half a turn", async ({ page }) => {
    // The elements from -10 to 10 can be seen
    await expect(page.locator(".ot-hidden-wheel-face")).toHaveCount(29);
    await page.click("#last");
    await expect(text(page, "pos")).toHaveText("39");
    await stopped(page);
    expect(await angle(page)).toBeCloseTo(39 * 18, 2);
    await expect(page.locator(".ot-hidden-wheel-face")).toHaveCount(30);
  });
});
