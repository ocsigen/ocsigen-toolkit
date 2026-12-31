// Helpers of the browser tests
"use strict";
const path = require("path");
const { test: base, expect } = require("@playwright/test");

const root = path.resolve(__dirname, "..", "..");
// DUNE_BUILD_DIR is relative to the root of the repository, as for dune
const app = path.join(
  path.resolve(root, process.env.DUNE_BUILD_DIR || "_build"),
  "default/test/e2e/app",
);

// [errors] contains the exceptions of the page: there must be none at the end
const test = base.extend({
  errors: [
    async ({ page }, use) => {
      const errors = [];
      page.on("pageerror", (e) => errors.push(e.message));
      await use(errors);
      expect(errors).toEqual([]);
    },
    { auto: true },
  ],
});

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
  // A change of the hash alone does not load the page again
  await page.goto("about:blank");
  await page.goto(`http://toolkit.test/#${widget}`);
  await page.locator("body > *").first().waitFor({ state: "attached" });
  // The widgets are initialized when they are in the page
  await page.evaluate(
    () => new Promise((r) => requestAnimationFrame(() => setTimeout(r, 50))),
  );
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
        // As in the browsers, if the element is removed from the page, the next
        // events go to the one that is under the finger
        if (type === "pointerdown" || !window.touched.isConnected)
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
    // Simulated events are much faster than the ones of a finger
    wait: (ms) => wait(Math.max(ms, 15)),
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

// Options of [swipe] for a fast one
const fast = { steps: 5, every: 0, hold: 0 };

// A swipe with exact times: [points] are [time in ms, x, y], and [up] is the time
// of the release. Only in Chromium.
async function timed(page, points, up) {
  const cdp = await page.context().newCDPSession(page);
  const start = Date.now();
  const send = async (type, time, touchPoints) => {
    await page.waitForTimeout(Math.max(0, start + time - Date.now()));
    const timestamp = (start + time) / 1000;
    await cdp.send("Input.dispatchTouchEvent", { type, timestamp, touchPoints });
  };
  for (const [i, [time, x, y]] of points.entries())
    await send(i ? "touchMove" : "touchStart", time, [{ x, y, id: 0 }]);
  await send("touchEnd", up, []);
}

// A swipe at an exact speed, in px/ms: one move every 16 ms, and the release 4 ms
// after the last one. The finger stops during [pause] ms after the move
// [pauseAfter]. Only in Chromium.
function flick(page, [x, y], [dx, dy], moves, { pause = 0, pauseAfter = 1 } = {}) {
  const points = [];
  for (let i = 0; i <= moves; i++) {
    const time = 16 * i;
    points.push([time + (i > pauseAfter ? pause : 0), x + dx * time, y + dy * time]);
  }
  return timed(page, points, 16 * moves + 4 + pause);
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

module.exports = { test, expect, open, finger, drag, swipe, fast, timed, flick, box, expectAt };
