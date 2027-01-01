"use strict";
const { test, expect, open, finger, drag, box, expectFocusVisible } = require("./helpers");

const svg = (width, height) => ({
  name: "picture.svg",
  mimeType: "image/svg+xml",
  buffer: Buffer.from(
    `<svg xmlns="http://www.w3.org/2000/svg" width="${width}" height="${height}"><rect width="${width}" height="${height}" fill="teal"/></svg>`,
  ),
});

// Displayed with this size
const picture = svg(200, 100);

const area = ".ot-pup-ctrls";
const send = (page) => page.getByRole("button", { name: "Send" });

async function openWithPicture(page, widget = "picture-uploader", file = picture) {
  await open(page, widget);
  await page.locator(".ot-pup-input").setInputFiles(file);
  await expect.poll(async () => (await box(page, area)).height).toBeGreaterThan(90);
}

// What is sent: the part to remove on each side (top, right, bottom, left), in
// percent
async function expectSent(page, expected) {
  await send(page).click();
  await expect(page.locator("#sent")).toHaveText(expected);
}

async function dragMouse(page, [x, y], [dx, dy]) {
  const { x: left, y: top } = await box(page, ".ot-pup-preview");
  await page.mouse.move(left + x, top + y);
  await page.mouse.down();
  await page.mouse.move(left + x + dx, top + y + dy, { steps: 5 });
  await page.mouse.up();
}

test("with the mouse", async ({ page }) => {
  await openWithPicture(page);
  await expectSent(page, "0 0 0 0");
  await dragMouse(page, [195, 50], [-40, 30]);
  await expectSent(page, "0 20 0 0");
  await dragMouse(page, [5, 5], [20, 30]);
  await expectSent(page, "30 20 0 10");
  await dragMouse(page, [90, 60], [20, -10]);
  await expectSent(page, "20 10 10 20");
  await dragMouse(page, [90, 60], [-100, -75]);
  await expectSent(page, "0 30 30 0");
});

test("with the mouse and a ratio", async ({ page }) => {
  await openWithPicture(page, "picture-uploader-square");
  await expectSent(page, "0 25 0 25");
  await dragMouse(page, [145, 95], [-20, -20]);
  await expectSent(page, "0 35 20 25");
  await dragMouse(page, [90, 40], [50, 10]);
  await expectSent(page, "10 10 10 50");
  await dragMouse(page, [175, 50], [-20, 0]);
  await expectSent(page, "20 20 20 50");
});

// With the ratio of a square. The size of the picture, the top left corner of the
// area at the start, and what is sent at the start, after a move of this corner by
// 20 pixels, then after 20 percent less on the right.
const shapes = [
  ["landscape", [200, 100], [50, 0], "0 25 0 25", "20 25 0 35", "40 45 20 35"],
  ["portrait", [100, 200], [0, 100], "25 0 25 0", "30 0 25 10", "35 20 30 10"],
  ["square", [100, 100], [0, 0], "0 0 0 0", "10 0 0 10", "20 20 10 10"],
];
for (const [shape, size, [x, y], start, corner, right] of shapes)
  test(`with a ratio, ${shape} picture: the area starts in the middle`, async ({ page }) => {
    await openWithPicture(page, "picture-uploader-square", svg(...size));
    await expectSent(page, start);
    await dragMouse(page, [x + 5, y + 5], [20, 20]);
    await expectSent(page, corner);
    await page.getByRole("slider", { name: "Right edge" }).focus();
    await page.keyboard.press("Shift+ArrowLeft");
    await page.keyboard.press("Shift+ArrowLeft");
    await expectSent(page, right);
  });

for (const [widget, expected] of [
  ["picture-uploader", "0 0 0 0"],
  ["picture-uploader-square", "0 25 0 25"],
])
  test(`${widget}: a picture loaded in a hidden form`, async ({ page }) => {
    await open(page, widget);
    await page.evaluate(() => (document.body.style.display = "none"));
    await page.locator(".ot-pup-input").setInputFiles(picture);
    await expect(page.locator(area)).toHaveAttribute("tabindex", "0");
    await page.evaluate(() => (document.body.style.display = ""));
    await expectSent(page, expected);
  });

test("the size of the picture changes after its loading", async ({ page }) => {
  await openWithPicture(page);
  await page.evaluate(() => (document.body.firstElementChild.style.width = "100px"));
  await dragMouse(page, [97, 25], [-20, 0]);
  await expectSent(page, "0 20 0 0");
});

test("an edge stops before the opposite one", async ({ page }) => {
  await openWithPicture(page);
  await dragMouse(page, [195, 50], [-210, 0]);
  await expectSent(page, "0 99 0 0");
});

test("with a ratio, a fast move goes as far as possible", async ({ page }) => {
  await openWithPicture(page, "picture-uploader-square");
  await dragMouse(page, [145, 95], [-20, -20]);
  await expectSent(page, "0 35 20 25");
  await dragMouse(page, [125, 75], [200, 200]);
  await expectSent(page, "0 25 0 25");
  await dragMouse(page, [145, 95], [-160, -150]);
  await expectSent(page, "0 74 98 25");
});

test("a file that is not a picture", async ({ page }) => {
  await openWithPicture(page, "picture-uploader-square");
  await expectSent(page, "0 25 0 25");
  await page.locator(".ot-pup-input").setInputFiles({
    name: "text.txt",
    mimeType: "text/plain",
    buffer: Buffer.from("text"),
  });
  // Nothing is over the button
  await expect(page.locator(area)).toBeHidden();
  await expectSent(page, "0 0 0 0");
  await page.locator(".ot-pup-input").setInputFiles(picture);
  await expect(page.locator(area)).toBeVisible();
  await expectSent(page, "0 25 0 25");
});

// An application can display the picture in another way, with the image over it.
// When this image is put in the page again, Safari sends an error.
test("an image without source", async ({ page }) => {
  await open(page, "picture-uploader-square");
  await page.evaluate(async () => {
    const image = document.querySelector(".ot-pup-preview");
    document.querySelector(".ot-no-file").classList.remove("ot-no-file");
    image.style.cssText = "width: 200px; height: 100px";
    image.parentNode.prepend(image);
    // Calls reset
    image.dispatchEvent(new Event("load"));
    await new Promise((r) => setTimeout(r, 100));
    image.dispatchEvent(new Event("error"));
  });
  await expect(page.locator(area)).toBeVisible();
  const { width, height } = await box(page, area);
  expect([width, height]).toEqual([100, 100]);
});

test.describe("with a finger", () => {
  test.skip(({ browserName }) => browserName !== "chromium", "needs real touch events");

  async function dragFinger(page, [x, y], [dx, dy]) {
    const { x: left, y: top } = await box(page, ".ot-pup-preview");
    const from = [left + x, top + y];
    const touch = await finger(page);
    await touch.down(...from);
    await drag(touch, from, [from[0] + dx, from[1] + dy]);
    await touch.up();
  }

  test("the edges are wide, inside and outside of the area", async ({ page }) => {
    await openWithPicture(page);
    await dragFinger(page, [160, 50], [-60, 0]);
    await expectSent(page, "0 30 0 0");
    await dragFinger(page, [190, 50], [20, 0]);
    await expectSent(page, "0 20 0 0");
  });

  // What is sent after a move of the corner, then of the area
  const moved = { landscape: "10 15 10 45", portrait: "35 5 20 5", square: "0 5 10 5" };
  const moves = { landscape: [20, -10], portrait: [-10, 20], square: [-10, -20] };
  for (const [shape, size, [x, y], , corner] of shapes)
    test(`with a ratio, ${shape} picture`, async ({ page }) => {
      await openWithPicture(page, "picture-uploader-square", svg(...size));
      await dragFinger(page, [x + 20, y + 20], [20, 20]);
      await expectSent(page, corner);
      const preview = await box(page, ".ot-pup-preview");
      const { x: left, y: top, width, height } = await box(page, area);
      // Not at its center: the middle of the area is large
      const middle = [left - preview.x + width * 0.4, top - preview.y + height * 0.6];
      await dragFinger(page, middle, moves[shape]);
      await expectSent(page, moved[shape]);
    });

  test("the middle of a small area moves it", async ({ page }) => {
    await openWithPicture(page, "picture-uploader-square");
    await page.getByRole("slider", { name: "Right edge" }).focus();
    for (let i = 0; i < 3; i++) await page.keyboard.press("Shift+ArrowLeft");
    await expectSent(page, "30 55 30 25");
    // 40 pixels wide
    await dragFinger(page, [66, 46], [30, 20]);
    await expectSent(page, "50 40 10 40");
  });
});

test.describe("with the keyboard", () => {
  const edge = (page, name) => page.getByRole("slider", { name });
  const names = ["Top edge", "Right edge", "Bottom edge", "Left edge"];

  // The positions of the edges after each key, from the bottom or the left
  async function press(page, keys) {
    const values = (attribute) =>
      page
        .getByRole("slider")
        .evaluateAll((l, name) => l.map((e) => e.getAttribute(name)), attribute);
    for (const [key, ...expected] of keys) {
      await page.keyboard.press(key);
      await expect.poll(() => values("aria-valuenow"), key).toEqual(expected.map(String));
    }
    const percents = (await values("aria-valuenow")).map((n) => `${n}%`);
    expect(await values("aria-valuetext")).toEqual(percents);
  }

  test("Tab goes to the area, then to its edges", async ({ page }) => {
    await open(page, "picture-uploader");
    const input = page.locator(".ot-pup-input");
    await input.focus();
    await page.keyboard.press("Tab");
    await expect(send(page)).toBeFocused();
    await input.setInputFiles(picture);
    await expect(edge(page, "Top edge")).toHaveAttribute("tabindex", "0");
    await input.focus();
    for (const element of [
      page.getByRole("group", { name: "Crop area" }),
      ...names.map((name) => edge(page, name)),
    ]) {
      await page.keyboard.press("Tab");
      await expect(element).toBeFocused();
      await expectFocusVisible(page);
    }
    await page.keyboard.press("Tab");
    await expect(send(page)).toBeFocused();
  });

  test("Tab does not go to the edges when the picture is removed", async ({ page }) => {
    await openWithPicture(page);
    await page.locator(".ot-pup-input").setInputFiles([]);
    await expect(page.locator(area)).toBeHidden();
    // Also with an old style sheet
    await expect(page.locator(area)).toHaveAttribute("tabindex", "-1");
    await page.locator(".ot-pup-input").focus();
    await page.keyboard.press("Tab");
    await expect(send(page)).toBeFocused();
  });

  test("move the edges and the area", async ({ page }) => {
    await openWithPicture(page);
    await edge(page, "Top edge").focus();
    await press(page, [
      ["ArrowUp", 100, 100, 0, 0],
      ["ArrowDown", 99, 100, 0, 0],
      ["Shift+ArrowDown", 89, 100, 0, 0],
      ["PageUp", 99, 100, 0, 0],
      ["Home", 1, 100, 0, 0],
      ["End", 100, 100, 0, 0],
      ["PageDown", 90, 100, 0, 0],
      ["Alt+ArrowDown", 90, 100, 0, 0],
    ]);
    await edge(page, "Right edge").focus();
    await press(page, [
      ["Shift+ArrowLeft", 90, 90, 0, 0],
      ["ArrowRight", 90, 91, 0, 0],
    ]);
    await edge(page, "Bottom edge").focus();
    await press(page, [
      ["ArrowDown", 90, 91, 0, 0],
      ["ArrowUp", 90, 91, 1, 0],
    ]);
    await edge(page, "Left edge").focus();
    await press(page, [
      ["Shift+ArrowRight", 90, 91, 1, 10],
      ["ArrowLeft", 90, 91, 1, 9],
    ]);
    await expectSent(page, "10 9 1 9");
    await page.locator(area).focus();
    await press(page, [
      ["ArrowRight", 90, 92, 1, 10],
      ["ArrowLeft", 90, 91, 1, 9],
      ["ArrowUp", 91, 91, 2, 9],
      ["ArrowDown", 90, 91, 1, 9],
      ["Shift+ArrowRight", 90, 100, 1, 18],
      ["Shift+ArrowDown", 89, 100, 0, 18],
    ]);
    await expect(page.locator(area)).toBeFocused();
    await expectSent(page, "11 0 0 18");
  });

  // Each side was limited by the old position of the other one
  test("a small area keeps its size when it moves", async ({ page }) => {
    await openWithPicture(page);
    await edge(page, "Left edge").focus();
    await press(page, [["End", 100, 100, 0, 99]]);
    await edge(page, "Bottom edge").focus();
    await press(page, [["End", 100, 100, 99, 99]]);
    await page.locator(area).focus();
    await press(page, [
      ["Shift+ArrowLeft", 100, 90, 99, 89],
      ["Shift+ArrowDown", 90, 90, 89, 89],
      ["Shift+ArrowRight", 90, 100, 89, 99],
      ["Shift+ArrowUp", 100, 100, 99, 99],
    ]);
  });

  test("the ratio is kept", async ({ page }) => {
    await openWithPicture(page, "picture-uploader-square");
    const expectSquare = () =>
      expect(async () => {
        const { width, height } = await box(page, area);
        expect(Math.abs(width - height)).toBeLessThan(1);
      }).toPass();
    await edge(page, "Right edge").focus();
    // The area is as high as the picture: it cannot grow
    await press(page, [
      ["ArrowRight", 100, 75, 0, 25],
      ["Shift+ArrowLeft", 90, 65, 10, 25],
    ]);
    await expectSquare();
    await press(page, [["ArrowRight", 91, 66, 9, 25]]);
    await page.locator(area).focus();
    await press(page, [
      ["Shift+ArrowLeft", 91, 56, 9, 15],
      ["Shift+ArrowLeft", 91, 46, 9, 5],
      ["Shift+ArrowLeft", 91, 41, 9, 0],
    ]);
    await edge(page, "Top edge").focus();
    // Also on the left and on the right, but the left edge is at its end
    await press(page, [["ArrowUp", 91, 41, 9, 0]]);
    await press(page, [["Shift+ArrowDown", 81, 39, 9, 3]]);
    await expectSquare();
    await press(page, [["End", 91, 41, 9, 0]]);
    await expectSquare();
    await press(page, [["Home", 11, 21, 9, 20]]);
    await expectSquare();
  });
});
