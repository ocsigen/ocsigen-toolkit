// Helpers of the browser tests
"use strict";
const path = require("path");
const { test, expect } = require("@playwright/test");

const root = path.resolve(__dirname, "..", "..");
// DUNE_BUILD_DIR is relative to the root of the repository, as for dune
const app = path.join(
  path.resolve(root, process.env.DUNE_BUILD_DIR || "_build"),
  "default/test/e2e/app",
);

// Opens the page of [widget] (see app/main.ml)
async function open(page, widget) {
  const { program } = test.info().project.metadata;
  await page.route("http://toolkit.test/**", (route) => {
    const file = new URL(route.request().url()).pathname.slice(1);
    return route.fulfill({
      path: file.startsWith("css/")
        ? path.join(root, file)
        : path.join(app, file === "main.js" ? program : file || "index.html"),
    });
  });
  const errors = [];
  page.on("pageerror", (e) => errors.push(e));
  await page.goto(`http://toolkit.test/#${widget}`);
  await page.locator("body > *").first().waitFor({ state: "attached" });
  // The widgets are initialized when they are in the page
  await page.evaluate(
    () => new Promise((r) => requestAnimationFrame(() => setTimeout(r, 50))),
  );
  expect(errors).toEqual([]);
}

// A finger on the screen: real touch events in Chromium, simulated ones in
// the other browsers
async function finger(page, id = 0) {
  const wait = (ms) => (ms ? page.waitForTimeout(ms) : undefined);
  if (page.context().browser().browserType().name() === "chromium") {
    const cdp = await page.context().newCDPSession(page);
    const send = (type, touchPoints) =>
      cdp.send("Input.dispatchTouchEvent", { type, touchPoints });
    return {
      down: (x, y) => send("touchStart", [{ x, y, id }]),
      move: (x, y) => send("touchMove", [{ x, y, id }]),
      up: () => send("touchEnd", []),
      cancel: () => send("touchCancel", []),
      wait,
    };
  }
  let last;
  const send = (type, x, y) => {
    last = [x, y];
    return page.evaluate(
      ([type, x, y, id]) => {
        if (type === "pointerdown")
          window.touched = document.elementFromPoint(x, y);
        window.touched.dispatchEvent(
          new PointerEvent(type, {
            bubbles: true,
            cancelable: true,
            composed: true,
            pointerId: id + 10,
            pointerType: "touch",
            isPrimary: id === 0,
            buttons: type === "pointerup" ? 0 : 1,
            clientX: x,
            clientY: y,
          }),
        );
      },
      [type, x, y, id],
    );
  };
  return {
    down: (x, y) => send("pointerdown", x, y),
    move: (x, y) => send("pointermove", x, y),
    up: () => send("pointerup", ...last),
    cancel: () => send("pointercancel", ...last),
    wait,
  };
}

// Moves the finger from its position, in [steps] moves separated by [every] ms
async function drag(finger, [x0, y0], [x1, y1], { steps = 10, every = 16 } = {}) {
  for (let i = 1; i <= steps; i++) {
    await finger.move(x0 + ((x1 - x0) * i) / steps, y0 + ((y1 - y0) * i) / steps);
    await finger.wait(every);
  }
}

// A whole swipe. [hold] is the time in ms before the release: long enough by
// default for the speed of the finger to be zero.
async function swipe(page, from, to, { hold = 200, ...options } = {}) {
  const f = await finger(page);
  await f.down(...from);
  await drag(f, from, to, options);
  await f.wait(hold);
  await f.up();
}

const box = (page, selector) => page.locator(selector).boundingBox();

// Checks the position on the screen, when the element does not move any more
async function expectAt(page, selector, expected) {
  await expect(async () => {
    const b = await box(page, selector);
    for (const [name, value] of Object.entries(expected))
      expect(Math.abs(b[name] - value), `${name}: ${b[name]}, not ${value}`).toBeLessThan(1.5);
  }).toPass({ timeout: 3000 });
}

module.exports = { open, finger, drag, swipe, box, expectAt };
