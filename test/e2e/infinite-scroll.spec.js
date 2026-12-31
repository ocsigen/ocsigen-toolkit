// Ot.Infinite_scroll. The pages contain the numbers from 1 to 100, 50px each. By
// default, 30 are there from the beginning, and each call loads 20 more.
"use strict";
const { test, expect, open } = require("./helpers");

const end = (page) => page.locator(".ot-infinite-scroll-bottom");
const numbers = (page) => page.locator(".number");
const calls = (page) => page.locator("#calls");
// [page.click] would scroll to the button
const press = (page, id) => page.dispatchEvent(`#${id}`, "click");
// To check that something does not happen
const pause = (page) => page.waitForTimeout(300);

// Scrolls until the end of the list is [distance] px below the visible part of the
// page, or of the element [selector]
const scroll = (page, distance, selector) =>
  page.evaluate(
    ([distance, selector]) => {
      const scroller = document.querySelector(selector || "html");
      const limit = selector ? scroller.getBoundingClientRect().bottom : innerHeight;
      const element = document.querySelector(".ot-infinite-scroll-bottom");
      if (element) scroller.scrollTop += element.getBoundingClientRect().top - limit - distance;
    },
    [distance, selector],
  );

async function leaveAndReturn(page) {
  await scroll(page, 1000);
  await pause(page);
  await scroll(page, 0);
}

// Scrolls until everything is loaded: each number once, in the right order
async function loadAll(page, selector) {
  await expect(async () => {
    // The end is visible: it is needed in an element that scrolls, without
    // scrollMargin
    await scroll(page, -1, selector);
    await expect(end(page)).toHaveCount(0, { timeout: 50 });
  }).toPass({ timeout: 9000, intervals: [20] });
  const expected = Array.from({ length: 100 }, (_, i) => String(i + 1));
  expect(await numbers(page).allTextContents()).toEqual(expected);
}

// The number of calls is still [expected] after a while
async function expectCalls(page, expected) {
  await pause(page);
  await expect(calls(page)).toHaveText(String(expected));
}

// As in the browsers older than Chrome 120, Firefox 141 and Safari 26
const removeScrollMargin = (page) =>
  page.addInitScript(() => {
    delete IntersectionObserver.prototype.scrollMargin;
  });

test("nothing is loaded while the end is far", async ({ page }) => {
  await open(page, "infinite");
  await expect(end(page)).toHaveCount(1);
  await expectCalls(page, 0);
  await expect(numbers(page)).toHaveCount(30);
});

test("the list is loaded until its end", async ({ page }) => {
  await open(page, "infinite");
  await loadAll(page);
  // The last one returns an empty list
  await expect(calls(page)).toHaveText("5");
});

test("only one call for each scroll to the end", async ({ page }) => {
  await open(page, "infinite");
  await scroll(page, 0);
  await expect(numbers(page)).toHaveCount(50);
  await expectCalls(page, 1);
});

for (const [name, prepare] of [
  ["the elements are loaded 200px before the end", () => {}],
  ["the elements are loaded 200px before the end, without scrollMargin", removeScrollMargin],
])
  test(name, async ({ page }) => {
    await prepare(page);
    await open(page, "infinite");
    await scroll(page, 220);
    await expectCalls(page, 0);
    await scroll(page, 180);
    await expect(numbers(page)).toHaveCount(50);
    await loadAll(page);
  });

for (const [name, hash] of [
  ["an empty list is filled without scroll", "infinite-empty"],
  ["an empty list is filled when the elements are returned immediately", "infinite-immediate"],
])
  test(name, async ({ page }) => {
    await open(page, hash);
    const top = () => end(page).evaluate((e) => e.getBoundingClientRect().top);
    // The height of the screen (600px), and the distance
    await expect.poll(top).toBeGreaterThanOrEqual(800);
    const count = await calls(page).textContent();
    await expectCalls(page, count);
    // Not more than one call too far: 5 elements
    expect(await top()).toBeLessThan(800 + 250);
    await scroll(page, 0);
    await expect(calls(page)).not.toHaveText(count);
  });

test("the elements can be added to a list ul", async ({ page }) => {
  await open(page, "infinite-ul");
  await expect(page.locator("ul + .ot-infinite-scroll-bottom")).toHaveCount(1);
  await expect(page.locator("ul > :not(li)")).toHaveCount(0);
  await loadAll(page);
});

test("the elements can be added to a reactive list", async ({ page }) => {
  await open(page, "infinite-reactive");
  await loadAll(page);
});

test.describe("a list in an element that scrolls", () => {
  test("the elements are loaded before the end", async ({ page }) => {
    await open(page, "infinite-scroller");
    await expect(end(page)).toHaveCount(1);
    await expectCalls(page, 0);
    // The distance of this list is 100px
    await scroll(page, 120, "#scroller");
    await expectCalls(page, 0);
    await scroll(page, 80, "#scroller");
    await expect(numbers(page)).toHaveCount(50);
    await loadAll(page, "#scroller");
  });

  test("the elements are loaded at the end, without scrollMargin", async ({ page }) => {
    await removeScrollMargin(page);
    await open(page, "infinite-scroller");
    await scroll(page, 20, "#scroller");
    await expectCalls(page, 0);
    await loadAll(page, "#scroller");
  });
});

test.describe("nothing is loaded while the list is not displayed", () => {
  test("in a hidden element", async ({ page }) => {
    await open(page, "infinite-hidden");
    await expect(end(page)).toHaveCount(1);
    await expectCalls(page, 0);
    await page.evaluate(() => {
      document.getElementById("hidden").style.display = "";
    });
    await expect(numbers(page)).not.toHaveCount(0);
    await loadAll(page);
  });

  for (const [name, hash, selector] of [
    ["in the next page of a carousel", "infinite-carousel"],
    ["in the next page of a carousel, which scrolls", "infinite-carousel-scroller", "#scroller"],
  ])
    test(name, async ({ page }) => {
      await open(page, hash);
      await expect(end(page)).toHaveCount(1);
      await expectCalls(page, 0);
      await press(page, "next");
      await expect(numbers(page)).not.toHaveCount(0);
      await loadAll(page, selector);
    });
});

test("a spinner is displayed during the call", async ({ page }) => {
  await open(page, "infinite-manual");
  await expect(end(page)).toBeEmpty();
  await scroll(page, 0);
  await expect(end(page).locator(".ot-icon-animation-spinning")).toHaveCount(1);
  // No other call before the end of this one
  await leaveAndReturn(page);
  await expectCalls(page, 1);
  await press(page, "answer");
  await expect(numbers(page)).toHaveCount(50);
  await expect(end(page)).toBeEmpty();
});

test("after an error, a button calls the function again", async ({ page }) => {
  const messages = [];
  page.on("console", (m) => m.type() === "error" && messages.push(m.text()));
  await open(page, "infinite-manual");
  await scroll(page, 0);
  const retry = page.getByRole("status").getByRole("button", { name: "Retry", exact: true });
  for (const count of [1, 2]) {
    await expect(calls(page)).toHaveText(String(count));
    await press(page, "fail");
    await expect(retry).toHaveCount(1);
    // Not without the button
    await leaveAndReturn(page);
    await expectCalls(page, count);
    await expect(numbers(page)).toHaveCount(30);
    expect(messages).toHaveLength(count);
    expect(messages.at(-1)).toContain("On purpose");
    await retry.click();
  }
  await expect(calls(page)).toHaveText("3");
  await expect(retry).toHaveCount(0);
  await press(page, "answer");
  await expect(numbers(page)).toHaveCount(50);
  await scroll(page, 0);
  await expect(calls(page)).toHaveText("4");
});

test.describe("with ~a, ~spinner and ~fail", () => {
  test.beforeEach(async ({ page }) => {
    await open(page, "infinite-custom");
    await scroll(page, 0);
    await expect(end(page).locator("#spinner")).toHaveCount(1);
  });

  test("the elements of the application are displayed", async ({ page }) => {
    const contents = "#custom.ot-infinite-scroll > .ot-infinite-scroll-contents";
    await expect(page.locator(`${contents} + .ot-infinite-scroll-bottom`)).toHaveCount(1);
    await expect(page.locator(".ot-icon-animation-spinning")).toHaveCount(0);
    await press(page, "fail");
    await expect(page.locator("#error")).toContainText("On purpose");
    await expect(page.locator(".ot-infinite-scroll-retry")).toHaveCount(0);
    // It calls [retry] twice
    await press(page, "retry");
    await expect(page.locator("#error")).toHaveCount(0);
    await expectCalls(page, 2);
    await press(page, "answer");
    await expect(numbers(page)).toHaveCount(50);
  });

  // The browser must not keep the end of the list at the same place on the screen
  test("a spinner that fills the screen does not load everything", async ({ page }) => {
    await scroll(page, -650);
    await press(page, "answer");
    await expect(numbers(page)).toHaveCount(50);
    await expectCalls(page, 1);
  });
});

test("the page is left during a call, and comes back", async ({ page }) => {
  await open(page, "infinite-history");
  await scroll(page, 0);
  await expect(calls(page)).toHaveText("1");
  await press(page, "leave");
  await expect(numbers(page)).toHaveCount(0);
  await press(page, "answer");
  await pause(page);
  await press(page, "back");
  await expect(numbers(page)).toHaveCount(50);
  await scroll(page, 1000);
  await expectCalls(page, 1);
  await scroll(page, 0);
  await expect(calls(page)).toHaveText("2");
  await press(page, "answer");
  await expect(numbers(page)).toHaveCount(70);
});

test("a new list replaces the list during a call", async ({ page }) => {
  await open(page, "infinite-restart");
  await scroll(page, 0);
  await expect(calls(page)).toHaveText("1");
  await press(page, "replace");
  await expect(numbers(page)).not.toHaveCount(0);
  await press(page, "answer");
  await loadAll(page);
  await expectCalls(page, 1);
});

test("a list whose container is replaced is not loaded any more", async ({ page }) => {
  await open(page, "infinite-replace");
  await expect(end(page)).toHaveCount(1);
  await press(page, "replace");
  await scroll(page, 0);
  await expect(page.locator("#new_calls")).toHaveText("1");
  await expect(end(page)).toHaveCount(0);
  await expectCalls(page, 0);
});
