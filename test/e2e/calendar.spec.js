"use strict";
const { test, expect, open } = require("./helpers");

const day = (page, n) => page.locator(".ot-c-table td", { hasText: new RegExp(`^${n}$`) });
const button = (page, name) => page.locator(`.ot-c-${name}-button`);
const month = (page) => page.locator(".ot-c-select-month");
const year = (page) => page.locator(".ot-c-select-year");
const chosen = (page) => page.locator(".ot-c-current");
const date = (page) => page.locator("#date");

// The month is given by its number, because names can be the same
async function expectMonth(page, y, m) {
  await expect(year(page)).toHaveValue(String(y));
  await expect(month(page)).toHaveJSProperty("selectedIndex", m - 1);
}

// The years of the list
const years = (page) =>
  year(page).evaluate((list) => Array.from(list.options, (o) => Number(o.value)));

test.beforeEach(async ({ page }) => {
  await page.clock.setFixedTime(new Date("2026-12-30T12:00:00Z"));
});

test("choose a day", async ({ page }) => {
  await open(page, "calendar");
  await expect(chosen(page)).toHaveText("20");
  await expect(page.locator(".ot-c-today")).toHaveText("30");
  await day(page, 15).click();
  await expect(chosen(page)).toHaveText("15");
  await expect(date(page)).toHaveText("2026-12-15");
});

test("the arrows change the month and the year", async ({ page }) => {
  await open(page, "calendar");
  await button(page, "next").click();
  await expectMonth(page, 2027, 1);
  // January 1st, 2027 is a Friday
  await expect(page.locator(".ot-c-table tbody tr").first().locator("td").nth(5)).toHaveText("1");
  await button(page, "prev").click();
  await expectMonth(page, 2026, 12);
  await button(page, "prev-year").click();
  await expectMonth(page, 2025, 12);
  await button(page, "next-year").click();
  await button(page, "next-year").click();
  await expectMonth(page, 2027, 12);
});

test("the chosen day stays when the month changes", async ({ page }) => {
  await open(page, "calendar");
  await day(page, 15).click();
  await button(page, "next").click();
  await expect(chosen(page)).toHaveCount(0);
  await button(page, "prev").click();
  await expect(chosen(page)).toHaveText("15");
});

test("the update event shows the day as chosen", async ({ page }) => {
  await open(page, "calendar");
  await page.click("#update");
  await expectMonth(page, 2030, 2);
  await expect(chosen(page)).toHaveText("14");
  await expect(date(page)).toHaveText("2030-02-14");
});

test("the list of years is the one of the browser", async ({ page }) => {
  await open(page, "calendar");
  const { x, y, width, height } = await year(page).boundingBox();
  await page.mouse.move(x + width / 2, y + height / 2);
  await page.mouse.down();
  await page.mouse.up();
  expect((await year(page).boundingBox()).height).toBe(height);
});

test("the list of years without a period", async ({ page }) => {
  await open(page, "calendar");
  const first = await years(page);
  expect([first[0], first.at(-1), first.length]).toEqual([1926, 2046, 121]);
  // The other years can be reached, and the current one is always there
  await year(page).selectOption("1926");
  await expectMonth(page, 1926, 12);
  const next = await years(page);
  expect([next[0], next.at(-1)]).toEqual([1826, 2046]);
});

test("the first and the last months of a period", async ({ page }) => {
  await open(page, "calendar-period");
  expect(await years(page)).toEqual([2026, 2027]);
  await button(page, "prev").click();
  await button(page, "prev").click();
  await expectMonth(page, 2026, 10);
  await expect(button(page, "prev")).toBeDisabled();
  await expect(button(page, "prev-year")).toBeDisabled();
  await expect(day(page, 14)).toHaveClass(/ot-c-out-period/);
  // Also without the style sheet
  await day(page, 14).dispatchEvent("click");
  await expect(date(page)).toHaveText("2026-12-20");
  await day(page, 15).click();
  await expect(date(page)).toHaveText("2026-10-15");
  // No month after the end: October 2027 is replaced by March
  await button(page, "next-year").click();
  await expectMonth(page, 2027, 3);
  await expect(button(page, "next")).toBeDisabled();
  await expect(button(page, "next-year")).toBeDisabled();
});

test("the lists stay in the period", async ({ page }) => {
  await open(page, "calendar-period");
  const disabled = () =>
    month(page).evaluate((list) =>
      Array.from(list.options).flatMap((o, i) => (o.disabled ? [i + 1] : [])),
    );
  expect(await disabled()).toEqual([1, 2, 3, 4, 5, 6, 7, 8, 9]);
  await year(page).selectOption("2027");
  await expectMonth(page, 2027, 3);
  expect(await disabled()).toEqual([4, 5, 6, 7, 8, 9, 10, 11, 12]);
  await month(page).selectOption({ index: 0 });
  await expectMonth(page, 2027, 1);
  await year(page).selectOption("2026");
  await expectMonth(page, 2026, 10);
});

test("only the highlighted days can be chosen", async ({ page }) => {
  await open(page, "calendar-highlight");
  await expect(page.locator(".ot-c-highlight")).toHaveText(["4", "11", "18"]);
  await day(page, 5).click();
  await expect(date(page)).toHaveText("0000-00-00");
  await day(page, 18).click();
  await expect(date(page)).toHaveText("2026-12-18");
  await button(page, "next").click();
  await expect(page.locator(".ot-c-highlight")).toHaveText(["8"]);
});

test("the highlighted days arrive after a change of month", async ({ page }) => {
  await open(page, "calendar-late");
  await button(page, "next").click();
  await expect(page.locator(".ot-c-highlight")).toHaveText(["8"]);
  await page.click("#answer");
  await expect(page.locator(".ot-c-highlight")).toHaveText(["8"]);
  await day(page, 11).click();
  await expect(date(page)).toHaveText("0000-00-00");
  await button(page, "prev").click();
  await expect(page.locator(".ot-c-highlight")).toHaveText(["4", "11", "18"]);
});

test("a calendar without any choice", async ({ page }) => {
  await open(page, "calendar-plain");
  await day(page, 15).click();
  await expect(chosen(page)).toHaveText("20");
  await expect(page.locator("tbody [tabindex], tbody [role]")).toHaveCount(0);
});

test("the days that do not exist in October 1582", async ({ page }) => {
  await open(page, "calendar-1582");
  await button(page, "prev").click();
  await expectMonth(page, 1582, 10);
  const days = (await page.locator(".ot-c-table td > div").allInnerTexts()).map(Number);
  expect(days).toEqual([1, 2, 3, 4, ...Array.from({ length: 17 }, (_, i) => 15 + i)]);
  await day(page, 15).click();
  await expect(date(page)).toHaveText("1582-10-15");
  await page.keyboard.press("ArrowLeft");
  await page.keyboard.press("Enter");
  await expect(date(page)).toHaveText("1582-10-04");
});

test("the calendar fits in its container", async ({ page }) => {
  for (const name of ["calendar", "calendar-french"]) {
    await open(page, name);
    for (const width of [400, 280]) {
      await page.evaluate((w) => (document.body.style.width = `${w}px`), width);
      const table = await page.locator(".ot-c-table").boundingBox();
      expect(table.width).toBe(Math.min(width, 320));
      // From left to right, without any overlap. 12px of padding, 1px of border.
      // The last two buttons are on a second line if there is not enough room.
      const left = table.x + 13;
      let line = (await button(page, "prev-year").boundingBox()).y;
      let right = left;
      let lines = 1;
      for (const element of [
        button(page, "prev-year"), button(page, "prev"), month(page),
        year(page), button(page, "next"), button(page, "next-year"),
      ]) {
        const { x, y, width, height } = await element.boundingBox();
        if (y >= line + height) {
          line = y;
          right = left;
          lines++;
        }
        expect(x).toBeGreaterThanOrEqual(right - 0.5);
        right = x + width;
        expect(right).toBeLessThanOrEqual(table.x + table.width - 12.5);
      }
      expect(lines).toBe(name === "calendar-french" && width === 280 ? 2 : 1);
      expect(right).toBeCloseTo(table.x + table.width - 13, 0);
      // The year is not cut: 34px around it
      const text = await year(page).evaluate((list) => {
        const context = document.createElement("canvas").getContext("2d");
        context.font = getComputedStyle(list).font;
        return context.measureText(list.value).width;
      });
      expect((await year(page).boundingBox()).width).toBeGreaterThanOrEqual(text + 34);
    }
  }
  // The second line is on the other side in a right-to-left page
  await page.evaluate(() => (document.documentElement.dir = "rtl"));
  const table = await page.locator(".ot-c-table").boundingBox();
  const { x } = await button(page, "next-year").boundingBox();
  expect(x).toBeCloseTo(table.x + 13, 0);
});

test("names of the months and labels of the buttons", async ({ page }) => {
  await open(page, "calendar-french");
  await expect(page.locator(".ot-c-table th:not(.ot-c-header)")).toHaveText([
    "L", "M", "M", "J", "V", "S", "D",
  ]);
  await expect(button(page, "next")).toHaveText("Mois +");
  // June and July have the same name
  await month(page).selectOption({ index: 6 });
  await expectMonth(page, 2026, 7);
  // July 1st, 2026 is a Wednesday
  await expect(page.locator(".ot-c-table tbody tr").first().locator("td").nth(2)).toHaveText("1");
});

test.describe("in Los Angeles", () => {
  test.use({ timezoneId: "America/Los_Angeles" });

  test("today is the local day", async ({ page }) => {
    await page.clock.setFixedTime(new Date("2026-12-30T04:00:00Z"));
    await open(page, "calendar-today");
    await expect(page.locator(".ot-c-today")).toHaveText("29");
    await expect(date(page)).toHaveText("2026-12-29");
  });
});

const focused = (page) => page.locator(".ot-c-table td > div:focus");

test.describe("with the keyboard", () => {
  test("choose a day", async ({ page }) => {
    await open(page, "calendar");
    await button(page, "next-year").focus();
    await page.keyboard.press("Tab");
    await expect(focused(page)).toHaveText("20");
    await expect(focused(page)).toHaveAttribute("aria-label", "20 Dec 2026");
    // The keys and the day that they reach. December 20th, 2026 is a Sunday.
    for (const [key, n] of [
      ["ArrowRight", 21],
      ["ArrowDown", 28],
      ["ArrowLeft", 27],
      ["ArrowUp", 20],
      ["End", 26],
      ["Home", 20],
    ]) {
      await page.keyboard.press(key);
      await expect(focused(page)).toHaveText(String(n));
    }
    await expect(date(page)).toHaveText("2026-12-20");
    await page.keyboard.press("ArrowRight");
    await page.keyboard.press("Enter");
    await expect(date(page)).toHaveText("2026-12-21");
    await expect(chosen(page)).toHaveText("21");
    await expect(focused(page)).toHaveAttribute("aria-pressed", "true");
    await page.keyboard.press("ArrowRight");
    await page.keyboard.press("Space");
    await expect(date(page)).toHaveText("2026-12-22");
    await expect(page.locator(".ot-c-table [aria-pressed=true]")).toHaveText("22");
  });

  test("change the month", async ({ page }) => {
    await open(page, "calendar");
    await day(page, 31).click();
    // The last day of a shorter month, and the leap years
    for (const [key, y, m, n] of [
      ["ArrowRight", 2027, 1, 1],
      ["ArrowLeft", 2026, 12, 31],
      ["PageDown", 2027, 1, 31],
      ["PageDown", 2027, 2, 28],
      ["Shift+PageDown", 2028, 2, 28],
      ["ArrowRight", 2028, 2, 29],
      ["Shift+PageUp", 2027, 2, 28],
      ["PageUp", 2027, 1, 28],
    ]) {
      await page.keyboard.press(key);
      await expectMonth(page, y, m);
      await expect(focused(page)).toHaveText(String(n));
    }
    await expect(date(page)).toHaveText("2026-12-31");
  });

  test("stay in the period", async ({ page }) => {
    await open(page, "calendar-period");
    await day(page, 20).click();
    await page.keyboard.press("Shift+PageUp");
    await expectMonth(page, 2026, 10);
    await expect(focused(page)).toHaveText("15");
    await page.keyboard.press("ArrowLeft");
    await expect(focused(page)).toHaveText("15");
    await page.keyboard.press("Shift+PageDown");
    await expectMonth(page, 2027, 3);
    await expect(focused(page)).toHaveText("10");
  });

  test("the arrows keep the focus, and Tab goes to one day", async ({ page }) => {
    await open(page, "calendar");
    await button(page, "next").focus();
    await page.keyboard.press("Enter");
    await page.keyboard.press("Enter");
    await expectMonth(page, 2027, 2);
    await expect(button(page, "next")).toBeFocused();
    await expect(page.locator(".ot-c-table td > [tabindex='0']")).toHaveText("1");
    await button(page, "prev").focus();
    await page.keyboard.press("Enter");
    await page.keyboard.press("Enter");
    await expect(page.locator(".ot-c-table td > [tabindex='0']")).toHaveText("20");
  });

  test("the arrows keep the focus at the end of the period", async ({ page }) => {
    await open(page, "calendar-period");
    await button(page, "prev").focus();
    for (let i = 0; i < 3; i++) await page.keyboard.press("Enter");
    await expectMonth(page, 2026, 10);
    await expect(button(page, "prev")).toBeDisabled();
    await expect(button(page, "prev")).toBeFocused();
  });

  test("in a right-to-left page", async ({ page }) => {
    await open(page, "calendar");
    await page.evaluate(() => (document.documentElement.dir = "rtl"));
    await day(page, 15).click();
    const { x } = await focused(page).boundingBox();
    await page.keyboard.press("ArrowLeft");
    await expect(focused(page)).toHaveText("16");
    expect((await focused(page).boundingBox()).x).toBeLessThan(x);
  });

  test("the days that cannot be chosen", async ({ page }) => {
    await open(page, "calendar-highlight");
    await day(page, 11).click();
    await expect(date(page)).toHaveText("2026-12-11");
    await page.keyboard.press("ArrowRight");
    await expect(focused(page)).toHaveAttribute("aria-disabled", "true");
    await page.keyboard.press("Enter");
    await page.keyboard.press("End");
    await page.keyboard.press("PageDown");
    await expect(date(page)).toHaveText("2026-12-11");
  });

  test("the keys with a modifier are for the browser", async ({ page }) => {
    await open(page, "calendar");
    await day(page, 15).click();
    await page.keyboard.press("Control+ArrowRight");
    await expect(focused(page)).toHaveText("15");
  });
});
