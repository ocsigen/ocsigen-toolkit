"use strict";
const { test, expect, open, swipe, fast, timed, flick, finger, drag, expectAt, box } = require("./helpers");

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
    await swipe(page, [250, 75], [110, 75], fast);
    await expectAt(page, "#page1", { x: 0 });
  });

  for (const moves of [2, 3, 6])
    test(`the speed after ${moves} moves`, async ({ page, browserName }) => {
      test.skip(browserName !== "chromium", "needs real touch events");
      // 1000 px/s: about one page
      await flick(page, [280, 75], [-1, 0], moves);
      await expect(text(page, "pos_post")).toHaveText("1");
      await expect(text(page, "pos")).toHaveText("1");
    });

  for (const pauseAfter of [1, 2])
    test(`the speed after a pause, move ${pauseAfter}`, async ({ page, browserName }) => {
      test.skip(browserName !== "chromium", "needs real touch events");
      await flick(page, [280, 75], [-1, 0], 6, { pause: 800, pauseAfter });
      await expect(text(page, "pos_post")).toHaveText("1");
    });

  test("a swipe cancelled by the browser", async ({ page }) => {
    const f = await finger(page);
    await f.down(280, 75);
    await drag(f, [280, 75], [60, 75]);
    await f.cancel();
    await expectAt(page, "#page0", { x: 0 });
    await expect(text(page, "pos")).toHaveText("0");
    await expect(page.locator(".ot-car2")).not.toHaveClass(/ot-swiping/);
  });

  for (const [event, move, pos] of [
    ["a swipe", (page) => swipe(page, [250, 75], [50, 75]), "1"],
    ["an event", (page) => page.click("#last"), "3"],
  ])
    test(`the number of visible pages changes before ${event}`, async ({ page }) => {
      const width = (w) => page.addStyleTag({ content: `.ot-car2 { width: ${w} !important }` });
      await width("25%");
      await page.setViewportSize({ width: 401, height: 600 });
      await page.waitForTimeout(100);
      await width("100%");
      await move(page);
      await expect(text(page, "pos")).toHaveText(pos);
    });

  test("the active pages after a resize", async ({ page }) => {
    await page.addStyleTag({ content: ".ot-car2 { width: 50% !important }" });
    await page.setViewportSize({ width: 401, height: 600 });
    await expect(text(page, "vis_elts")).toHaveText("2");
    await expect(page.locator(".ot-carpage.ot-active")).toHaveCount(2);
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
    const f = await finger(page);
    await f.down(150, 20);
    await drag(f, [150, 20], [110, 140]);
    await expect(page.locator(".ot-car2")).not.toHaveClass(/ot-swiping/);
    expect((await box(page, "#page0")).x).toBe(0);
    await f.up();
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

test("an event before the carousel is in the page", async ({ page }) => {
  await open(page, "early");
  await expectAt(page, "#page2", { x: 0 });
  await expect(text(page, "pos")).toHaveText("2");
  await expect(text(page, "pos_post")).toHaveText("2");
});

test.describe("pages of variable size", () => {
  // 300px for these widths: the last page is at the right end at position 4
  const widths = [120, 260, 90, 200, 60, 100];
  const active = (page) =>
    page.evaluate(() =>
      [...document.querySelectorAll(".ot-carpage")].flatMap((p, i) =>
        p.classList.contains("ot-active") ? [i] : [],
      ),
    );
  const resize = (page, id, width) =>
    page.evaluate(([id, width]) => {
      document.getElementById(id).style.width = `${width}px`;
    }, [id, width]);
  const frames = (page) =>
    page.evaluate(
      () => new Promise((r) => requestAnimationFrame(() => requestAnimationFrame(r))),
    );
  const x = async (page, id) => (await box(page, `#${id}`)).x;

  test.describe("horizontal", () => {
    test.beforeEach(({ page }) => open(page, "variable"));

    test("all the positions", async ({ page }) => {
      const visible = [1, 1, 2, 2, 2];
      for (const [pos, visibleHere] of visible.entries()) {
        await expect(text(page, "pos_post")).toHaveText(String(pos));
        await expect(text(page, "vis_elts")).toHaveText(String(visibleHere));
        if (pos < 4) await expectAt(page, `#page${pos}`, { x: 0 });
        else await expectAt(page, "#page5", { x: 200 });
        expect(await active(page)).toEqual(
          Array.from({ length: visibleHere }, (_, i) => pos + i),
        );
        await page.click("#next");
      }
      // There is no position after the last page
      await expect(text(page, "pos")).toHaveText("4");
      await page.click("#prev");
      await expectAt(page, "#page3", { x: 0 });
    });

    test("a swipe needs half of the page", async ({ page }) => {
      await swipe(page, [200, 75], [145, 75]);
      await expectAt(page, "#page0", { x: 0 });
      await expect(text(page, "pos")).toHaveText("0");
      await swipe(page, [200, 75], [125, 75]);
      await expectAt(page, "#page1", { x: 0 });
      await swipe(page, [200, 75], [90, 75]);
      await expectAt(page, "#page1", { x: 0 });
      await expect(text(page, "pos")).toHaveText("1");
      // Two pages: 260px, then more than half of 90px
      await swipe(page, [299, 75], [1, 75]);
      await expectAt(page, "#page2", { x: 0 });
      await swipe(page, [10, 75], [290, 75]);
      await expectAt(page, "#page1", { x: 0 });
    });

    test("swipe_pos is a part of the next or previous page", async ({ page }) => {
      await page.click("#goto1");
      await expect(text(page, "pos_post")).toHaveText("1");
      const f = await finger(page);
      await f.down(150, 75);
      await f.move(144, 75);
      await f.move(14, 75);
      await expect(text(page, "swipe_pos")).toHaveText("0.50");
      await f.move(204, 75);
      await expect(text(page, "swipe_pos")).toHaveText("-0.50");
      await f.up();
    });

    test("the carousel stops at its two ends", async ({ page }) => {
      const f = await finger(page);
      await f.down(50, 75);
      await drag(f, [50, 75], [250, 75]);
      await expectAt(page, "#page0", { x: 0 });
      await f.up();
      await page.click("#last");
      await expect(text(page, "pos_post")).toHaveText("4");
      await swipe(page, [250, 75], [50, 75]);
      await expectAt(page, "#page5", { x: 200 });
    });

    test("the size of a previous page changes", async ({ page }) => {
      await page.click("#goto2");
      await expect(text(page, "pos_post")).toHaveText("2");
      await expectAt(page, "#page2", { x: 0 });
      await resize(page, "page0", 290);
      await frames(page);
      expect(await x(page, "page2")).toBeCloseTo(0, 0);
      expect(await x(page, "page0")).toBeCloseTo(-550, 0);
      await page.click("#prev");
      await expectAt(page, "#page1", { x: 0 });
    });

    test("the size of a previous page changes during a swipe", async ({ page }) => {
      await page.click("#goto2");
      await expect(text(page, "pos_post")).toHaveText("2");
      const f = await finger(page);
      await f.down(100, 75);
      await f.move(110, 75);
      await f.move(160, 75);
      await frames(page);
      expect(await x(page, "page2")).toBeCloseTo(50, 0);
      await resize(page, "page1", 100);
      await frames(page);
      expect(await x(page, "page2")).toBeCloseTo(50, 0);
      // The swipe goes on, with the new limits: 220px before page 2
      await f.move(190, 75);
      await frames(page);
      expect(await x(page, "page2")).toBeCloseTo(80, 0);
      await f.move(395, 75);
      await frames(page);
      expect(await x(page, "page2")).toBeCloseTo(220, 0);
      await f.wait(200);
      await f.up();
      await expect(text(page, "pos_post")).toHaveText("0");
      await expectAt(page, "#page0", { x: 0 });
    });

    test("the size of a previous page changes during an animation", async ({ page }) => {
      // The place of the page at each frame: it only goes to the left
      const places = await page.evaluate(
        () =>
          new Promise((resolve) => {
            const target = document.getElementById("page3");
            const previous = document.getElementById("page0");
            const places = [];
            let start;
            const frame = (time) => {
              start ??= time;
              const { x } = target.getBoundingClientRect();
              places.push(x);
              if (time - start > 100) previous.style.width = "290px";
              if (time - start > 800) resolve(places);
              else requestAnimationFrame(frame);
            };
            document.getElementById("goto3").click();
            requestAnimationFrame(frame);
          }),
      );
      for (let i = 1; i < places.length; i++)
        expect(places[i]).toBeLessThan(places[i - 1] + 1);
      expect(places.at(-1)).toBeCloseTo(0, 0);
      await expect(text(page, "pos_post")).toHaveText("3");
    });

    test("the size of the carousel changes", async ({ page }) => {
      await page.click("#goto4");
      await expect(text(page, "pos_post")).toHaveText("4");
      const width = (w) =>
        page.evaluate((w) => {
          document.getElementById("carousel").style.width = w;
        }, w);
      // The last pages stay at the right end, and the position is always valid
      await width("400px");
      await expectAt(page, "#page5", { x: 300 });
      await expect(text(page, "pos")).toHaveText("3");
      await expect(text(page, "pos_post")).toHaveText("3");
      expect(await active(page)).toEqual([3, 4, 5]);
      await width("300px");
      await expectAt(page, "#page5", { x: 200 });
      await expect(text(page, "pos")).toHaveText("4");
    });

    const display = (page, d, selector = "#carousel") =>
      page.evaluate(([d, selector]) => {
        document.querySelector(selector).style.display = d;
      }, [d, selector]);

    test("nothing changes when the carousel is hidden", async ({ page }) => {
      // Page 5 is asked: the position is 4
      await page.click("#last");
      await expect(text(page, "pos_post")).toHaveText("4");
      await display(page, "none");
      await frames(page);
      await expect(text(page, "pos")).toHaveText("4");
      await expect(text(page, "pos_post")).toHaveText("4");
      await expect(text(page, "vis_elts")).toHaveText("2");
      await display(page, "block");
      await frames(page);
      await expectAt(page, "#page5", { x: 200 });
      await expect(text(page, "pos")).toHaveText("4");
    });

    test("the carousel is hidden during a swipe", async ({ page }) => {
      const f = await finger(page);
      await f.down(200, 75);
      await drag(f, [200, 75], [150, 75]);
      await display(page, "none");
      await frames(page);
      await f.wait(200);
      await f.up();
      await display(page, "block");
      await expectAt(page, "#page0", { x: 0 });
      await expect(text(page, "pos")).toHaveText("0");
    });

    test("a hidden page takes no place", async ({ page }) => {
      await display(page, "none", ".ot-carpage:nth-child(3)");
      await display(page, "none", ".ot-carpage:last-child");
      await page.click("#goto1");
      await expectAt(page, "#page1", { x: 0 });
      // From 0 to 640px: 120, 260, 200 and 60
      await swipe(page, [200, 75], [50, 75]);
      await expect(text(page, "swipe_pos")).toHaveText("0.00");
      await expectAt(page, "#page4", { x: 240 });
      // A short swipe does not change the position
      const pos = await text(page, "pos").textContent();
      await swipe(page, [100, 75], [120, 75]);
      await expect(page.locator(".ot-swiping")).toHaveCount(0);
      await expect(text(page, "pos")).toHaveText(pos);
      await page.click("#goto0");
      await expectAt(page, "#page0", { x: 0 });
    });

    test("the size of the pages is not known at the beginning", async ({ page }) => {
      await page.click("#goto2");
      await expect(text(page, "pos_post")).toHaveText("2");
      for (const i of widths.keys()) await resize(page, `page${i}`, 10);
      await expect(text(page, "pos")).toHaveText("0");
      for (const [i, w] of widths.entries()) await resize(page, `page${i}`, w);
      await expect(text(page, "pos")).toHaveText("2");
      await expect(text(page, "pos_post")).toHaveText("2");
      await expectAt(page, "#page2", { x: 0 });
    });

    test("sizes as percentages", async ({ page }) => {
      await page.addStyleTag({ content: ".ot-carpage { flex-basis: 40% }" });
      await expect(text(page, "vis_elts")).toHaveText("2");
      await page.click("#last");
      await expect(text(page, "pos")).toHaveText("4");
      await expect(async () => {
        const { x, width } = await box(page, ".ot-carpage:last-child");
        expect(width).toBeCloseTo(120, 0);
        expect(x).toBeCloseTo(180, 0);
      }).toPass();
    });
  });

  test("an initial position", async ({ page }) => {
    await open(page, "variable-position");
    await expectAt(page, "#page2", { x: 0 });
    await expect(text(page, "pos")).toHaveText("2");
    await page.click("#prev");
    await expectAt(page, "#page1", { x: 0 });
  });

  test("an initial position after the last page", async ({ page }) => {
    await open(page, "variable-too-far");
    await expect(text(page, "pos")).toHaveText("4");
    await expectAt(page, "#page5", { x: 200 });
  });

  test("a negative initial position", async ({ page }) => {
    await open(page, "variable-negative");
    await expect(text(page, "pos")).toHaveText("0");
    await page.click("#next");
    await expectAt(page, "#page1", { x: 0 });
  });

  test("two carousels following each other", async ({ page }) => {
    await open(page, "variable-synchronized");
    const carousels = page.locator(".ot-carousel");
    const width = (w) =>
      page.evaluate((w) => {
        for (const c of document.querySelectorAll(".ot-carousel")) c.style.width = w;
      }, w);
    const places = () =>
      carousels.evaluateAll((l) =>
        l.map((c) => c.querySelector("#page2").getBoundingClientRect().x),
      );
    await expect(text(page, "pos")).toHaveText("2");
    // All the pages are visible, then not
    await width("900px");
    await expect(text(page, "pos")).toHaveText("0");
    await frames(page);
    await width("300px");
    await expect(text(page, "pos")).toHaveText("2");
    await expect.poll(places).toEqual([0, 0]);
  });

  test("a lazy carousel loads the partly visible pages", async ({ page }) => {
    // 120px for each page: the third one is partly visible
    await open(page, "variable-lazy");
    await expect(page.locator("#page2")).toHaveCount(1);
    await expect(page.locator("#page3")).toHaveCount(0);
    await page.click("#next");
    await expect(page.locator("#page3")).toBeVisible();
  });

  test("make_transform is refused", async ({ page }) => {
    await open(page, "variable-transform");
    await expect(text(page, "message")).toHaveText("Invalid_argument");
  });

  test("an initial position, before the program starts", async ({ page }) => {
    await open(page, "variable-static");
    expect(await x(page, "page2")).toBe(0);
    await expect(page.locator("#page0")).toBeHidden();
  });

  test("vertical", async ({ page }) => {
    await open(page, "variable-vertical");
    await swipe(page, [150, 100], [150, 60]);
    await expectAt(page, "#page1", { y: 0 });
    await expect(text(page, "vis_elts")).toHaveText("2");
    await page.click("#last");
    await expectAt(page, "#page4", { y: 70 });
    await expect(text(page, "pos")).toHaveText("4");
  });

  test("no page", async ({ page }) => {
    await open(page, "variable-empty");
    await page.click("#next");
    await swipe(page, [250, 75], [50, 75]);
    await expect(text(page, "pos")).toHaveText("0");
  });
});

test("the visible pages of a lazy carousel are loaded", async ({ page }) => {
  await open(page, "lazy");
  await expect(page.locator("#page1")).toBeVisible();
  await expect(page.locator("#page2")).toHaveCount(0);
  await page.click("#next");
  await expect(page.locator("#page2")).toBeVisible();
  await expect(page.locator("#page3")).toHaveCount(0);
});

test("vertical carousel", async ({ page }) => {
  await open(page, "vertical");
  await swipe(page, [150, 130], [150, 20]);
  await expectAt(page, "#page1", { y: 0 });
  await swipe(page, [50, 75], [250, 75]);
  await expect(text(page, "pos")).toHaveText("1");
});

for (const [name, [prev, next], otherKeys, nextDay] of [
  ["arrow-keys", ["ArrowLeft", "ArrowRight"], ["ArrowUp", "ArrowDown"], "21"],
  ["arrow-keys-vertical", ["ArrowUp", "ArrowDown"], ["ArrowLeft", "ArrowRight"], "27"],
])
  test.describe(name, () => {
    // What happened to each arrow key
    const keys = (page) =>
      page.evaluate(() =>
        window.keys.map(({ ev, stopped }) => ({ prevented: ev.defaultPrevented, stopped })),
      );
    const taken = { prevented: true, stopped: true };
    const ignored = { prevented: false, stopped: false };

    test.beforeEach(async ({ page }) => {
      await open(page, name);
      await page.evaluate(() => {
        window.keys = [];
        const capture = (ev) => {
          if (ev.key.startsWith("Arrow")) window.keys.push({ ev, stopped: true });
        };
        const bubble = (ev) => {
          for (const key of window.keys) if (key.ev === ev) key.stopped = false;
        };
        window.addEventListener("keydown", capture, true);
        window.addEventListener("keydown", bubble);
      });
      await page.locator("#box").focus();
    });

    test("the keys alone move the carousel", async ({ page }) => {
      await page.keyboard.press(next);
      await expect(text(page, "pos")).toHaveText("1");
      await page.keyboard.press(next);
      await expect(text(page, "pos")).toHaveText("2");
      await page.keyboard.press(prev);
      await expect(text(page, "pos")).toHaveText("1");
      await expect(text(page, "changes")).toHaveText("3");
      expect(await keys(page)).toEqual([taken, taken, taken]);
    });

    for (const modifier of ["Alt", "Control", "Meta"])
      test(`the keys with ${modifier} are left to the browser`, async ({ page }) => {
        await page.keyboard.press(`${modifier}+${next}`);
        await page.keyboard.press(`${modifier}+${prev}`);
        expect(await keys(page)).toEqual([ignored, ignored]);
        await expect(text(page, "changes")).toHaveText("0");
      });

    test("the keys of the other direction do nothing", async ({ page }) => {
      for (const key of otherKeys) await page.keyboard.press(key);
      expect(await keys(page)).toEqual([ignored, ignored]);
      await expect(text(page, "changes")).toHaveText("0");
    });

    for (const control of ["input", "select"])
      test(`the keys in <${control}> do nothing`, async ({ page }) => {
        await page.locator(`#${control}`).focus();
        await page.keyboard.press(next);
        expect(await keys(page)).toEqual([ignored]);
        await expect(text(page, "changes")).toHaveText("0");
      });

    test("the keys in the list of a customizable select do nothing", async ({ page, browserName }) => {
      test.skip(browserName !== "chromium", "needs appearance: base-select");
      await page.addStyleTag({
        content: "#select, #select::picker(select) { appearance: base-select }",
      });
      await page.locator("#select").focus();
      await page.keyboard.press("Space");
      await expect(page.locator("#select option").first()).toBeFocused();
      await page.keyboard.press(next);
      expect(await keys(page)).toEqual([ignored]);
      await expect(text(page, "changes")).toHaveText("0");
    });

    test("the keys in a calendar move only the calendar", async ({ page }) => {
      const day = page.locator(".ot-c-table td > [tabindex='0']");
      await expect(day).toHaveText("20");
      await day.focus();
      await page.keyboard.press(next);
      await expect(day).toHaveText(nextDay);
      await expect(day).toBeFocused();
      await expect(text(page, "changes")).toHaveText("0");
      expect(await keys(page)).toEqual([{ prevented: true, stopped: false }]);
    });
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

  test("the page scrolls under a moved ribbon", async ({ page, browserName }) => {
    test.skip(browserName !== "chromium", "needs real touch events");
    await page.addStyleTag({ content: "body { padding-top: 300px; height: 2000px }" });
    const { x } = await box(page, ".ot-car-ribbon-list");
    await swipe(page, [280, 310], [80, 310]);
    const moved = (await box(page, ".ot-car-ribbon-list")).x;
    expect(moved).toBeLessThan(x - 150);
    await swipe(page, [100, 310], [110, 110]);
    expect(await page.evaluate(() => window.scrollY)).toBeGreaterThan(100);
    await expectAt(page, ".ot-car-ribbon-list", { x: moved });
  });

  test("the ribbon follows the carousel", async ({ page }) => {
    await page.click("#last");
    await expect(async () => {
      const b = await box(page, last);
      expect(Math.abs(b.x + b.width - 300)).toBeLessThan(2);
    }).toPass();
  });
});

test("a ribbon, with a negative initial position", async ({ page }) => {
  // The exceptions of Lwt.async are only in the console
  const exceptions = [];
  page.on("console", (message) => {
    if (message.text().startsWith("Lwt.async")) exceptions.push(message.text());
  });
  await open(page, "ribbon-negative-position");
  const titles = page.locator(".ot-car-ribbon-list-item");
  await expect(text(page, "pos")).toHaveText("0");
  await expect(titles.first()).toHaveClass(/ot-active/);
  const x = async () => (await box(page, ".ot-car-ribbon-list")).x;
  const initial = await x();
  await page.click("#last");
  await expect(titles.last()).toHaveClass(/ot-active/);
  await expect(async () => expect(await x()).toBeLessThan(initial - 100)).toPass();
  expect(exceptions).toEqual([]);
});

test("widgets created when the signals change", async ({ page }) => {
  await open(page, "created-widgets");
  for (const i of [1, 2]) {
    await page.click("#next");
    await expect(text(page, "pos_post")).toHaveText(String(i));
  }
  await expect(page.locator("#next")).toHaveClass(/ot-blurred/);
  await expect(page.locator("#bullets2 li").nth(2)).toHaveClass(/ot-active/);
  await page.evaluate(() => (document.querySelector(".ot-car2").style.width = "100%"));
  await page.setViewportSize({ width: 500, height: 600 });
  await expect(page.locator("#bullets1 li").nth(2)).toHaveClass(/ot-active/);
  await expect(page.locator("#next")).not.toHaveClass(/ot-blurred/);
});

test.describe("moving carousel", () => {
  test.beforeEach(async ({ page }) => {
    await open(page, "carousel");
    await page.evaluate(() => document.getElementById("last").click());
    await page.waitForTimeout(100);
  });
  const x = async (page) => (await box(page, "#page3")).x;

  test("a finger stops it, then it goes on", async ({ page }) => {
    const f = await finger(page);
    await f.down(200, 75);
    await f.wait(50);
    const stopped = await x(page);
    expect(stopped).toBeGreaterThan(5);
    await f.wait(700);
    expect(await x(page)).toBeCloseTo(stopped, 0);
    await f.up();
    await expectAt(page, "#page3", { x: 0 });
    await expect(text(page, "pos_post")).toHaveText("3");
  });

  test("a finger takes it where it is", async ({ page }) => {
    const f = await finger(page);
    await f.down(200, 75);
    await f.wait(50);
    const stopped = await x(page);
    await f.move(208, 75);
    await f.move(218, 75);
    await f.wait(50);
    expect(Math.abs((await x(page)) - stopped - 10)).toBeLessThan(2);
    await expect(text(page, "pos_post")).toHaveText("0");
    await f.up();
  });
});

test("a second finger does nothing", async ({ page, browserName }) => {
  test.skip(browserName !== "chromium", "needs real touch events");
  await open(page, "carousel");
  const cdp = await page.context().newCDPSession(page);
  const send = (type, ...touchPoints) =>
    cdp.send("Input.dispatchTouchEvent", {
      type,
      touchPoints: touchPoints.map(([x, id]) => ({ x, y: 75, id })),
    });
  await send("touchStart", [200, 0]);
  await send("touchMove", [180, 0]);
  await send("touchMove", [160, 0]);
  await send("touchStart", [160, 0], [50, 1]);
  await send("touchMove", [160, 0], [20, 1]);
  await page.waitForTimeout(50);
  expect((await box(page, "#page0")).x).toBeCloseTo(-20, 0);
  await send("touchEnd");
  await expectAt(page, "#page0", { x: 0 });
});

test("an old style sheet with a transition changes nothing", async ({ page }) => {
  await open(page, "carousel");
  await page.addStyleTag({ content: ".ot-car2 { transition: transform 2s; }" });
  const f = await finger(page);
  await f.down(200, 75);
  await f.move(190, 75);
  await f.move(20, 75);
  await f.wait(200);
  expect((await box(page, "#page0")).x).toBeCloseTo(-170, 0);
  await f.up();
  await expect(text(page, "pos")).toHaveText("1");
  await expect(text(page, "pos_post")).toHaveText("1", { timeout: 1000 });
  await expectAt(page, "#page1", { x: 0 });
});

test("reduced motion", async ({ page }) => {
  await page.emulateMedia({ reducedMotion: "reduce" });
  await open(page, "carousel");
  await page.click("#last");
  await expect(text(page, "pos")).toHaveText("3");
  expect(await page.evaluate(() => document.getElementById("page3").getBoundingClientRect().x)).toBe(0);
  await expect(text(page, "pos_post")).toHaveText("3");
});

test("a scrollable element in a page scrolls first", async ({ page, browserName }) => {
  test.skip(browserName !== "chromium", "needs real touch events");
  await open(page, "scroll");
  const scrolled = () =>
    page.evaluate(() => document.getElementById("scrollable").scrollLeft);
  await swipe(page, [250, 50], [50, 50]);
  await expect.poll(scrolled).toBeGreaterThan(95);
  await expect(text(page, "pos")).toHaveText("0");
  await swipe(page, [250, 50], [50, 50]);
  await expect(text(page, "pos")).toHaveText("1");
});

test("a scrollable element with an SVG image", async ({ page, browserName }) => {
  test.skip(browserName !== "chromium", "needs real touch events");
  await open(page, "scroll");
  await page.evaluate(() => {
    document.getElementById("scrollable").firstChild.innerHTML =
      '<svg width="400" height="90"><rect width="400" height="90"/></svg>';
  });
  await swipe(page, [250, 50], [50, 50]);
  await expect
    .poll(() => page.evaluate(() => document.getElementById("scrollable").scrollLeft))
    .toBeGreaterThan(95);
  await expect(text(page, "pos")).toHaveText("0");
});

for (const style of ["direction: rtl", "display: flex; flex-direction: row-reverse"])
  test(`a scrollable element with ${style}`, async ({ page, browserName }) => {
    test.skip(browserName !== "chromium", "needs real touch events");
    await open(page, "scroll");
    await page.addStyleTag({ content: `#scrollable { ${style} } #scrollable > * { flex-shrink: 0 }` });
    const scrolled = () =>
      page.evaluate(() => document.getElementById("scrollable").scrollLeft);
    // It is at its right end
    await swipe(page, [50, 50], [250, 50]);
    await expect.poll(scrolled).toBeLessThan(-95);
    await swipe(page, [250, 50], [50, 50]);
    await expect.poll(scrolled).toBe(0);
    await expect(text(page, "pos")).toHaveText("0");
    await swipe(page, [250, 50], [50, 50]);
    await expect(text(page, "pos")).toHaveText("1");
  });

test.describe("two carousels following each other", () => {
  test.beforeEach(async ({ page }) => {
    await open(page, "synchronized");
    await page.evaluate(() => {
      window.animations = 0;
      const { animate } = Element.prototype;
      Element.prototype.animate = function (...args) {
        window.animations++;
        return animate.apply(this, args);
      };
    });
  });
  test.afterEach(async ({ page }) => {
    await expect(text(page, "pos_post")).toHaveText("1");
    await expect(page.locator(".ot-swiping")).toHaveCount(0);
    expect((await box(page, "#carousel #page1")).x).toBeCloseTo(0, 0);
    // One for each carousel: the second one does not restart the first one
    expect(await page.evaluate(() => window.animations)).toBe(2);
  });

  test("an event", async ({ page }) => {
    await page.click("#next");
    await expect(text(page, "pos")).toHaveText("1");
    await page.waitForTimeout(100);
    await expect(page.locator(".ot-car2").first()).toHaveClass(/ot-swiping/);
    expect(await text(page, "pos_post").textContent()).toBe("0");
  });

  test("a swipe", ({ page }) => swipe(page, [250, 75], [50, 75]));

  test("two events at the same time", ({ page }) =>
    page.evaluate(() => {
      document.getElementById("next").click();
      document.getElementById("next").click();
    }));
});

test.describe("a carousel in another one", () => {
  const inner = (page) => text(page, "inner_pos");
  test.beforeEach(async ({ page }) => {
    await open(page, "nested");
    await page.click("#next");
    await expect(text(page, "pos_post")).toHaveText("1");
  });

  test("beyond the last page of the inner one", async ({ page }) => {
    await swipe(page, [250, 75], [50, 75]);
    await expect(inner(page)).toHaveText("1");
    await expect(text(page, "pos")).toHaveText("1");
    await expect(page.locator(".ot-swiping")).toHaveCount(0);
    await swipe(page, [250, 75], [50, 75]);
    await expect(text(page, "pos")).toHaveText("2");
    await expect(inner(page)).toHaveText("1");
  });

  test("beyond the first page of the inner one", async ({ page }) => {
    await swipe(page, [50, 75], [250, 75]);
    await expect(text(page, "pos")).toHaveText("0");
    await expect(inner(page)).toHaveText("0");
  });

  test("a finger that comes back moves only the inner one", async ({ page, browserName }) => {
    test.skip(browserName !== "chromium", "needs real touch events");
    await swipe(page, [250, 75], [50, 75]);
    await expect(inner(page)).toHaveText("1");
    await expect(page.locator(".ot-swiping")).toHaveCount(0);
    // To the left, a pause, then quickly to the right, beyond the start point
    const left = [200, 180, 160, 140, 120, 100].map((x, i) => [16 * i, x, 75]);
    const right = [135, 170, 205, 240].map((x, i) => [300 + 16 * i, x, 75]);
    await timed(page, [...left, ...right], 360);
    await expect(inner(page)).toHaveText("0");
    await expect(page.locator(".ot-swiping")).toHaveCount(0);
    await expect(text(page, "pos")).toHaveText("1");
  });
});
