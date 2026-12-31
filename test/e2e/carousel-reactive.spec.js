// Ot.Carousel.Reactive: pages added and removed while the carousel is used
"use strict";
const { test, expect, open, swipe, finger, drag, expectAt, box } = require("./helpers");

const text = (page, id) => page.locator(`#${id}`);
const change = (page, name, ...args) =>
  page.evaluate(([name, args]) => window[name](...args), [name, args]);

// Changes the list, and returns the positions of an element just before, just
// after, and then in each frame during [duration] ms
const watch = (page, selector, [name, ...args], { duration = 800, side = "left" } = {}) =>
  page.evaluate(
    async ([selector, name, args, duration, side]) => {
      const position = () =>
        document.querySelector(selector).getBoundingClientRect()[side];
      // The animations must not go on between the two measures: WebKit computes
      // the second one a few milliseconds later. Setting the time makes the
      // pause immediate.
      const animations = document.getAnimations();
      for (const animation of animations) {
        animation.pause();
        animation.currentTime = animation.currentTime;
      }
      const positions = [position()];
      window[name](...args);
      positions.push(position());
      // Not the ones that the change replaced
      for (const animation of animations)
        if (animation.playState === "paused") animation.play();
      const start = performance.now();
      while (performance.now() - start < duration) {
        await new Promise(requestAnimationFrame);
        positions.push(position());
      }
      return positions;
    },
    [selector, name, args, duration, side],
  );

const expectStill = (positions, expected = positions[0]) => {
  expect(Math.min(...positions)).toBeGreaterThan(expected - 0.6);
  expect(Math.max(...positions)).toBeLessThan(expected + 0.6);
};

// The element goes from [from] to [to], without a jump at the beginning nor a
// move in the other direction
const expectSlide = (positions, from, to) => {
  expect(Math.abs(positions[1] - from)).toBeLessThan(1);
  expect(Math.abs(positions.at(-1) - to)).toBeLessThan(1);
  const direction = Math.sign(to - from);
  positions.slice(1).reduce((previous, position) => {
    expect((position - previous) * direction).toBeGreaterThan(-0.6);
    return position;
  });
  const middle = positions.filter((x) => Math.abs(x - from) > 5 && Math.abs(x - to) > 5);
  expect(middle.length).toBeGreaterThan(2);
};

const titles = (page) => page.locator("#ribbon li").allInnerTexts();
const pages = (page) =>
  page.locator("#carousel .ot-carpage > div").evaluateAll((l) => l.map((e) => e.id));

test.describe("changes of the list at rest", () => {
  test.beforeEach(({ page }) => open(page, "reactive"));

  test("a page is added before the current one", async ({ page }) => {
    await change(page, "goto", 1);
    await expect(text(page, "pos_post")).toHaveText("1");
    expectStill(await watch(page, "#gold", ["insert", "purple", 0]), 0);
    await expect(text(page, "pos")).toHaveText("2");
    await expect(text(page, "pos_post")).toHaveText("2");
    expect(await pages(page)).toEqual(["purple", "tomato", "gold", "mediumseagreen", "steelblue"]);
    // Never another page, even during the change
    await expect(text(page, "history")).toHaveText("tomato gold");
    await expect(page.locator(".ot-carpage.ot-active > div")).toHaveAttribute("id", "gold");
    await page.click("#prev");
    await expectAt(page, "#tomato", { x: 0 });
  });

  test("a page is removed before the current one", async ({ page }) => {
    await change(page, "goto", 2);
    await expect(text(page, "pos_post")).toHaveText("2");
    expectStill(await watch(page, "#mediumseagreen", ["remove", "tomato"]), 0);
    await expect(text(page, "pos")).toHaveText("1");
    await expect(text(page, "history")).toHaveText("tomato mediumseagreen");
  });

  test("the current page is removed", async ({ page }) => {
    await change(page, "goto", 1);
    await expect(text(page, "pos_post")).toHaveText("1");
    expectSlide(await watch(page, "#mediumseagreen", ["remove", "gold"]), 300, 0);
    await expect(text(page, "pos")).toHaveText("1");
    await expect(text(page, "history")).toHaveText("tomato gold mediumseagreen");
  });

  test("the current page is removed, and it is the last one", async ({ page }) => {
    await change(page, "goto", 3);
    await expect(text(page, "pos_post")).toHaveText("3");
    expectSlide(await watch(page, "#mediumseagreen", ["remove", "steelblue"]), -300, 0);
    await expect(text(page, "pos")).toHaveText("2");
    await expect(text(page, "pos_post")).toHaveText("2");
    await expect(text(page, "history")).toHaveText("tomato steelblue mediumseagreen");
  });

  test("a page moves", async ({ page }) => {
    expectStill(await watch(page, "#tomato", ["move", "tomato", 2]), 0);
    await expect(text(page, "pos")).toHaveText("2");
    expect(await pages(page)).toEqual(["gold", "mediumseagreen", "tomato", "steelblue"]);
    await expect(text(page, "history")).toHaveText("tomato");
  });

  test("a page is replaced", async ({ page }) => {
    await change(page, "goto", 1);
    await expect(text(page, "pos_post")).toHaveText("1");
    await change(page, "replace", "gold", "purple");
    await expectAt(page, "#purple", { x: 0 });
    await expect(text(page, "pos")).toHaveText("1");
    await change(page, "replace", "tomato", "pink");
    await expectAt(page, "#purple", { x: 0 });
  });

  test("all the list is replaced", async ({ page }) => {
    await change(page, "goto", 1);
    await expect(text(page, "pos_post")).toHaveText("1");
    await change(page, "setList", "purple pink");
    await expectAt(page, "#pink", { x: 0 });
    await change(page, "setList", "orange");
    await expectAt(page, "#orange", { x: 0 });
    await expect(text(page, "pos")).toHaveText("0");
  });

  test("the program adds a page and goes to it", async ({ page }) => {
    await page.evaluate(() => {
      window.insert("purple", -1);
      window.goto(4);
    });
    await expectAt(page, "#purple", { x: 0 });
    await expect(text(page, "pos_post")).toHaveText("4");
  });

  test("all the pages are removed, then others are added", async ({ page }) => {
    for (const colour of ["gold", "tomato", "steelblue", "mediumseagreen"])
      await change(page, "remove", colour);
    await expect(text(page, "pos")).toHaveText("0");
    await expect(page.locator("#carousel .ot-carpage")).toHaveCount(0);
    await change(page, "insert", "purple", 0);
    await expectAt(page, "#purple", { x: 0 });
    await change(page, "insert", "pink", 1);
    await page.click("#next");
    await expectAt(page, "#pink", { x: 0 });
    await expect(text(page, "pos")).toHaveText("1");
  });

  test("the other widgets follow the list", async ({ page }) => {
    const bullets = page.locator("#bullets li");
    await change(page, "goto", 3);
    await expect(page.locator("#next")).toHaveClass(/ot-blurred/);
    await change(page, "insert", "purple", 4);
    await expect(page.locator("#next")).not.toHaveClass(/ot-blurred/);
    await expect(bullets).toHaveCount(5);
    await expect(bullets.nth(3)).toHaveClass(/ot-active/);
    await change(page, "remove", "tomato");
    await expect(bullets).toHaveCount(4);
    await expect(bullets.nth(2)).toHaveClass(/ot-active/);
    await expect(page.locator("#bullets .ot-active")).toHaveCount(1);
    expect(await titles(page)).toEqual(["gold", "mediumseagreen", "steelblue", "purple"]);
    await expect(page.locator("#ribbon li.ot-active")).toHaveText("steelblue");
    await page.click("#title-purple");
    await expectAt(page, "#purple", { x: 0 });
    await expect(page.locator("#ribbon li.ot-active")).toHaveText("purple");
    await bullets.first().click();
    await expectAt(page, "#gold", { x: 0 });
    // The cursor is under the title
    await expect(async () => {
      const cursor = await box(page, ".ot-car-cursor");
      const title = await box(page, "#ribbon li.ot-active");
      expect(Math.abs(cursor.x - title.x)).toBeLessThan(2);
      expect(Math.abs(cursor.width - title.width)).toBeLessThan(2);
    }).toPass();
  });
});

test("a page asked just before a change of the list", async ({ page }) => {
  await open(page, "reactive");
  await page.evaluate(() => {
    window.goto(2);
    window.remove("tomato");
  });
  await expectAt(page, "#mediumseagreen", { x: 0 });
  await expect(text(page, "pos")).toHaveText("1");
  // Just after: with the new positions
  await page.evaluate(() => {
    window.remove("gold");
    window.goto(1);
  });
  await expectAt(page, "#steelblue", { x: 0 });
});

test.describe("changes of the list during a move", () => {
  test.beforeEach(({ page }) => open(page, "reactive"));

  test("during an animation", async ({ page }) => {
    await change(page, "goto", 3);
    await page.waitForTimeout(100);
    const positions = await watch(page, "#steelblue", ["insert", "purple", 1]);
    expect(Math.abs(positions[1] - positions[0])).toBeLessThan(1);
    expectSlide(positions, positions[0], 0);
    await expect(text(page, "pos")).toHaveText("4");
    await expect(text(page, "pos_post")).toHaveText("4");
    await expect(text(page, "history")).toHaveText("tomato steelblue");
  });

  test("the destination is removed during the animation", async ({ page }) => {
    await change(page, "goto", 1);
    await page.waitForTimeout(100);
    await change(page, "remove", "gold");
    await expectAt(page, "#mediumseagreen", { x: 0 });
    await expect(text(page, "pos_post")).toHaveText("1");
  });

  test("two changes, the second one during the slide", async ({ page }) => {
    await change(page, "remove", "tomato");
    await page.waitForTimeout(100);
    // It continues from where it is
    const positions = await watch(page, "#gold", ["insert", "purple", 0]);
    expectSlide(positions, positions[0], 0);
    expect(positions[0]).toBeGreaterThan(5);
    await expect(text(page, "current")).toHaveText("gold");
  });

  test("during a swipe", async ({ page }) => {
    const { y } = await box(page, "#carousel");
    const f = await finger(page);
    await f.down(200, y + 75);
    await drag(f, [200, y + 75], [120, y + 75]);
    const { x } = await box(page, "#tomato");
    expect(x).toBeLessThan(-60);
    expectStill(await watch(page, "#tomato", ["insert", "purple", 0], { duration: 200 }), x);
    await expect(text(page, "pos")).toHaveText("1");
    await expect(text(page, "swipe_pos")).toHaveText(/0\.(2|3)/);
    // The page still follows the finger, now also to the new page
    await drag(f, [120, y + 75], [260, y + 75]);
    expect((await box(page, "#tomato")).x).toBeGreaterThan(x + 100);
    await drag(f, [260, y + 75], [30, y + 75]);
    // No speed at the release: a fast swipe can go further
    await f.wait(200);
    await f.up();
    await expectAt(page, "#gold", { x: 0 });
    await expect(text(page, "pos_post")).toHaveText("2");
  });

  test("the page under the finger is removed", async ({ page }) => {
    const { y } = await box(page, "#carousel");
    const f = await finger(page);
    await f.down(250, y + 75);
    await drag(f, [250, y + 75], [190, y + 75]);
    await change(page, "remove", "tomato");
    await drag(f, [190, y + 75], [40, y + 75]);
    await f.up();
    await expect(page.locator(".ot-car2")).not.toHaveClass(/ot-swiping/);
    const current = await text(page, "current").innerText();
    await expectAt(page, `#${current}`, { x: 0 });
    // The next swipe works
    await swipe(page, [250, y + 75], [50, y + 75]);
    await expectAt(page, `#${await text(page, "current").innerText()}`, { x: 0 });
    expect(await text(page, "current").innerText()).not.toBe(current);
  });
});

test.describe("several visible pages", () => {
  test.beforeEach(({ page }) => open(page, "reactive-half"));

  test("the visible pages slide", async ({ page }) => {
    await expect(text(page, "vis_elts")).toHaveText("2");
    expectSlide(await watch(page, "#gold", ["insert", "purple", 1]), 150, 300);
    await expectAt(page, "#purple", { x: 150 });
    await expectAt(page, "#tomato", { x: 0 });
    await expect(page.locator(".ot-carpage.ot-active")).toHaveCount(2);
    expectSlide(await watch(page, "#gold", ["remove", "purple"]), 300, 150);
  });

  test("no empty space after the last page", async ({ page }) => {
    await change(page, "goto", 3);
    await expect(text(page, "pos_post")).toHaveText("2");
    expectSlide(await watch(page, "#mediumseagreen", ["remove", "steelblue"]), 0, 150);
    await expectAt(page, "#gold", { x: 0 });
    await expect(text(page, "pos")).toHaveText("1");
    // The user did not ask for this one
    expectStill(await watch(page, "#gold", ["insert", "purple", 3]), 0);
    await expect(text(page, "pos")).toHaveText("1");
  });
});

test.describe("pages of variable size", () => {
  test.beforeEach(({ page }) => open(page, "reactive-variable"));

  test("changes at rest", async ({ page }) => {
    await expect(text(page, "vis_elts")).toHaveText("1");
    expectSlide(await watch(page, "#gold", ["insert", "purple", 1]), 120, 190);
    await expect(text(page, "vis_elts")).toHaveText("2");
    await change(page, "goto", 2);
    await expectAt(page, "#gold", { x: 0 });
    await expect(text(page, "pos_post")).toHaveText("2");
    expectStill(await watch(page, "#gold", ["remove", "tomato"]), 0);
    await expect(text(page, "pos")).toHaveText("1");
  });

  test("the last page stays at the end", async ({ page }) => {
    await change(page, "goto", 3);
    // 90 + 150 < 300: the end of the last page is at the end of the carousel
    await expectAt(page, "#steelblue", { x: 150 });
    // The current page is the first visible one
    await expect(text(page, "pos")).toHaveText("2");
    expectSlide(await watch(page, "#steelblue", ["insert", "purple", 4]), 150, 90);
    await expectAt(page, "#mediumseagreen", { x: 0 });
    await expectAt(page, "#purple", { x: 240 });
    expectSlide(await watch(page, "#steelblue", ["remove", "purple"]), 90, 150);
    await expect(text(page, "pos")).toHaveText("2");
  });

  test("a new page is measured when its size changes", async ({ page }) => {
    await change(page, "insert", "purple", 0);
    await expect(text(page, "pos")).toHaveText("1");
    await page.evaluate(() => (document.querySelector("#purple").style.width = "200px"));
    await page.waitForTimeout(50);
    await expectAt(page, "#tomato", { x: 0 });
    await page.click("#prev");
    await expectAt(page, "#purple", { x: 0 });
    await expectAt(page, "#tomato", { x: 200 });
  });

  test("a change during a swipe", async ({ page }) => {
    const { y } = await box(page, "#carousel");
    const f = await finger(page);
    await f.down(200, y + 75);
    await drag(f, [200, y + 75], [140, y + 75]);
    const { x } = await box(page, "#tomato");
    expectStill(await watch(page, "#tomato", ["insert", "purple", 0], { duration: 200 }), x);
    await drag(f, [140, y + 75], [60, y + 75]);
    await f.wait(200);
    await f.up();
    await expectAt(page, "#gold", { x: 0 });
  });
});

test("a vertical carousel", async ({ page }) => {
  await open(page, "reactive-vertical");
  const { y } = await box(page, "#carousel");
  await change(page, "goto", 1);
  await expect(text(page, "pos_post")).toHaveText("1");
  expectStill(await watch(page, "#gold", ["remove", "tomato"], { side: "top" }), y);
  expectSlide(
    await watch(page, "#mediumseagreen", ["remove", "gold"], { side: "top" }),
    y + 150,
    y,
  );
});

test("each page has its own scroll position", async ({ page }) => {
  await open(page, "reactive-full-height");
  const scroll = () => page.evaluate(() => Math.round(window.scrollY));
  await page.evaluate(() => window.scrollTo(0, 500));
  await change(page, "goto", 3);
  await expect(text(page, "pos_post")).toHaveText("3");
  const top = await scroll();
  expect(top).toBeLessThan(500);
  await change(page, "remove", "gold");
  await change(page, "remove", "mediumseagreen");
  expect(await scroll()).toBe(top);
  await change(page, "remove", "steelblue");
  await expectAt(page, "#tomato", { x: 0 });
  expect(await scroll()).toBe(500);
});

test("a page added during a move is at the top of the screen", async ({ page }) => {
  await open(page, "reactive-full-height");
  await page.evaluate(() => window.scrollTo(0, 500));
  await change(page, "goto", 1);
  await page.waitForTimeout(100);
  // Before the end of the move, which removes the margins
  const top = await page.evaluate(() => {
    window.insert("purple", 1);
    return document.querySelector("#purple").getBoundingClientRect().top;
  });
  expect(Math.abs(top)).toBeLessThan(1.5);
  await expectAt(page, "#gold", { x: 0, y: 0 });
  await expect(text(page, "pos_post")).toHaveText("2");
});

test("a change of the list while the carousel is not displayed", async ({ page }) => {
  await open(page, "reactive-half");
  await change(page, "goto", 3);
  await expect(text(page, "pos_post")).toHaveText("2");
  const display = (value) =>
    page.evaluate((v) => (document.querySelector("#carousel").style.display = v), value);
  await display("none");
  await page.waitForTimeout(100);
  await change(page, "remove", "steelblue");
  await display("");
  await expectAt(page, "#gold", { x: 0 });
  await expectAt(page, "#mediumseagreen", { x: 150 });
  await expect(text(page, "pos")).toHaveText("1");
});

test("an empty list at the beginning", async ({ page }) => {
  await open(page, "reactive-empty");
  await expect(text(page, "current")).toHaveText("none");
  await page.click("#next");
  await change(page, "insert", "purple", 0);
  await change(page, "insert", "pink", 0);
  await expectAt(page, "#purple", { x: 0 });
  await expect(text(page, "pos")).toHaveText("1");
  await expect(page.locator("#ribbon li.ot-active")).toHaveText("purple");
});

test("an element that stays in the list keeps its page", async ({ page }) => {
  await open(page, "reactive-elements");
  await page.evaluate(() => (document.querySelector("#page0").parentNode.kept = true));
  const kept = () =>
    page.evaluate(() => document.querySelector("#page0").parentNode.kept);
  await page.click("#reverse");
  await expect(text(page, "pos")).toHaveText("3");
  await expectAt(page, "#page0", { x: 0 });
  await page.click("#remove-first");
  await expect(text(page, "pos")).toHaveText("2");
  await expectAt(page, "#page0", { x: 0 });
  expect(await kept()).toBe(true);
});
