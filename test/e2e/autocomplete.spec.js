"use strict";
const { test, expect, open, box } = require("./helpers");

const input = (page) => page.locator("#input");
const widget = (page) => page.locator(".ot-autocomplete");
const text = (page, id) => page.locator(`#${id}`);

// The visible suggestions
const options = (page) => page.getByRole("option");
const highlighted = (page) => page.getByRole("option", { selected: true });
const expectOpen = (page, suggestions) => expect(options(page)).toHaveText(suggestions);
const expectClosed = (page) => expect(options(page)).toHaveCount(0);
const pa = ["Paris FR", "Pau FR", "Palermo IT", "Parma IT"];

// Uses a button outside the widget without taking the focus
const press = (page, id) => page.dispatchEvent(`#${id}`, "click");
const leave = (page) => page.focus("#submit");
// To check that something does not happen
const pause = (page) => page.waitForTimeout(150);

test.describe("choice of a suggestion", () => {
  test.beforeEach(({ page }) => open(page, "autocomplete"));

  test("with the mouse", async ({ page }) => {
    await expect(input(page)).toHaveAttribute("aria-expanded", "false");
    await input(page).fill("pa");
    await expectOpen(page, pa);
    await expect(page.getByRole("listbox", { name: "Suggestions" })).toBeVisible();
    await expect(input(page)).toHaveAttribute("aria-expanded", "true");
    await expect(text(page, "value")).toHaveText("none");
    await options(page).nth(1).click();
    await expect(text(page, "value")).toHaveText("Pau FR");
    await expect(input(page)).toHaveValue("Pau");
    await expect(input(page)).toHaveAttribute("aria-expanded", "false");
    await expect(input(page)).toBeFocused();
    await pause(page);
    await expectClosed(page);
    await expect(text(page, "searches")).toHaveText("pa");
  });

  test("a click on a suggestion is not outside the widget", async ({ page }) => {
    await input(page).fill("pa");
    await options(page).first().click();
    await expect(text(page, "value")).toHaveText("Paris FR");
    await expect(text(page, "outside")).toHaveText("0");
    await page.click("#value");
    await expect(text(page, "outside")).toHaveText("1");
  });

  test("with the arrow keys and Enter", async ({ page }) => {
    await input(page).fill("pa");
    await expectOpen(page, pa);
    await expect(highlighted(page)).toHaveCount(0);
    for (const [key, suggestion] of [
      ["ArrowDown", "Paris FR"],
      ["ArrowDown", "Pau FR"],
      ["ArrowUp", "Paris FR"],
      ["ArrowUp", "Parma IT"],
      ["ArrowDown", "Paris FR"],
    ]) {
      await page.keyboard.press(key);
      await expect(highlighted(page)).toHaveText([suggestion]);
      await expect(highlighted(page)).toHaveClass(/ot-autocomplete-highlighted/);
      const id = await highlighted(page).getAttribute("id");
      expect(id).toBeTruthy();
      await expect(input(page)).toHaveAttribute("aria-activedescendant", id);
    }
    await page.keyboard.press("Enter");
    await expect(text(page, "value")).toHaveText("Paris FR");
    await expectClosed(page);
    await expect(input(page)).toHaveAttribute("aria-activedescendant", "");
    await expect(text(page, "submitted")).toHaveText("0");
    await page.keyboard.press("Enter");
    await expect(text(page, "submitted")).toHaveText("1");
  });

  test("with Tab", async ({ page }) => {
    await input(page).fill("pa");
    await expectOpen(page, pa);
    await page.keyboard.press("ArrowDown");
    await page.keyboard.press("Tab");
    await expect(text(page, "value")).toHaveText("Paris FR");
    await expect(input(page)).not.toBeFocused();
  });

  test("the list follows the highlighted suggestion", async ({ page }) => {
    await input(page).fill("p");
    await expect(options(page)).toHaveCount(15);
    await expect(options(page).last()).not.toBeInViewport();
    await page.keyboard.press("ArrowUp");
    await expect(options(page).last()).toBeInViewport({ ratio: 0.9 });
  });

  test("two suggestions with the same text", async ({ page }) => {
    await input(page).fill("Valencia");
    await expectOpen(page, ["Valencia ES", "Valencia VE"]);
    await leave(page);
    await expect(input(page)).toHaveValue("");
    await expect(text(page, "value")).toHaveText("none");
    await input(page).fill("Valencia");
    await options(page).nth(1).click();
    await expect(text(page, "value")).toHaveText("Valencia VE");
  });

  test("Escape closes the list", async ({ page }) => {
    await input(page).fill("Pau");
    await expectOpen(page, ["Pau FR"]);
    await page.keyboard.press("Escape");
    await expectClosed(page);
    await expect(input(page)).toHaveValue("Pau");
    await page.keyboard.press("ArrowDown");
    await expectOpen(page, ["Pau FR"]);
    await expect(highlighted(page)).toHaveCount(0);
    // The suggestions of a closed list are not used
    await page.keyboard.press("Escape");
    await leave(page);
    await expect(input(page)).toHaveValue("");
    await expect(text(page, "value")).toHaveText("none");
  });

  test("the value is changed by the application", async ({ page }) => {
    await input(page).fill("pa");
    await expectOpen(page, pa);
    await press(page, "set");
    await expect(input(page)).toHaveValue("London");
    await expectClosed(page);
    await press(page, "clear");
    await expect(input(page)).toHaveValue("");
    await expect(text(page, "value")).toHaveText("none");
  });
});

test.describe("text typed by the user", () => {
  test("a text that is not a suggestion is refused", async ({ page }) => {
    await open(page, "autocomplete-value");
    await expect(input(page)).toHaveValue("Paris");
    // The case must be the same
    for (const [i, refused] of ["London", "pau"].entries()) {
      await input(page).fill(refused);
      await expect(text(page, "searches")).toHaveText(["London", "London,pau"][i]);
      await page.keyboard.press("Enter");
      await expect(input(page)).toHaveValue(refused);
      await leave(page);
      await expect(input(page)).toHaveValue("Paris");
      await expect(text(page, "value")).toHaveText("Paris FR");
    }
    await expect(text(page, "submitted")).toHaveText("0");
  });

  test("the text of a suggestion chooses it", async ({ page }) => {
    await open(page, "autocomplete");
    await input(page).fill("Pau");
    await expectOpen(page, ["Pau FR"]);
    await leave(page);
    await expect(text(page, "value")).toHaveText("Pau FR");
    await expectClosed(page);
  });

  for (const [name, action] of [
    ["leaving the field", leave],
    ["Enter", (page) => page.keyboard.press("Enter")],
  ])
    test(`an empty text removes the value: ${name}`, async ({ page }) => {
      await open(page, "autocomplete-value");
      await input(page).fill("");
      await expect(text(page, "value")).toHaveText("Paris FR");
      await action(page);
      await expect(text(page, "value")).toHaveText("none");
      await expect(text(page, "submitted")).toHaveText("0");
    });

  test("the current value is chosen again", async ({ page }) => {
    await open(page, "autocomplete-value");
    await input(page).fill("pa");
    await options(page).first().click();
    await expect(input(page)).toHaveValue("Paris");
    await page.keyboard.press("Enter");
    await expect(text(page, "submitted")).toHaveText("1");
  });

  test("other texts are accepted by of_string", async ({ page }) => {
    await open(page, "autocomplete-email");
    await input(page).fill("a@b");
    await page.keyboard.press("Enter");
    await expect(text(page, "value")).toHaveText("a@b -");
    await expect(text(page, "submitted")).toHaveText("0");
    await input(page).fill("nothing");
    await leave(page);
    await expect(input(page)).toHaveValue("a@b");
    await input(page).fill("c@d");
    await leave(page);
    await expect(text(page, "value")).toHaveText("c@d -");
  });

  test("of_string raises an exception", async ({ page }) => {
    await open(page, "autocomplete-email");
    await input(page).fill("pa");
    await expectOpen(page, pa);
    await leave(page);
    await expectClosed(page);
    await expect(input(page)).toHaveValue("");
    await input(page).fill("a@b");
    await leave(page);
    await expect(text(page, "value")).toHaveText("a@b -");
  });

  test("Enter does not use the text while an input method is composing it", async ({ page }) => {
    await open(page, "autocomplete-email");
    await input(page).fill("a@b");
    await input(page).evaluate((elt) =>
      elt.dispatchEvent(
        new KeyboardEvent("keydown", {
          key: "Enter",
          keyCode: 229,
          isComposing: true,
          bubbles: true,
        }),
      ),
    );
    await pause(page);
    await expect(text(page, "value")).toHaveText("none");
    await page.keyboard.press("Enter");
    await expect(text(page, "value")).toHaveText("a@b -");
  });

  test("the application moves the focus when the value changes", async ({ page }) => {
    await open(page, "autocomplete-focus");
    await input(page).fill("pa");
    await expectOpen(page, pa);
    await page.keyboard.press("ArrowDown");
    await page.keyboard.press("Enter");
    await expect(page.locator("#submit")).toBeFocused();
    await pause(page);
    await expect(text(page, "value")).toHaveText("Paris FR");
    await expect(input(page)).toHaveValue("Paris");
  });
});

test.describe("searches", () => {
  test("one search after the delay", async ({ page }) => {
    await open(page, "autocomplete-delay");
    await input(page).pressSequentially("par");
    await expectOpen(page, ["Paris FR", "Parma IT"]);
    await expect(text(page, "searches")).toHaveText("par");
  });

  test("leaving the field does not wait for the end of the delay", async ({ page }) => {
    await open(page, "autocomplete-long-delay");
    await input(page).fill("Pau");
    await pause(page);
    await expect(text(page, "searches")).toHaveText("");
    await leave(page);
    await expect(text(page, "value")).toHaveText("Pau FR");
    await expect(text(page, "searches")).toHaveText("Pau");
    await expectClosed(page);
  });

  test("the arrow keys do not wait for the end of the delay", async ({ page }) => {
    await open(page, "autocomplete-long-delay");
    await input(page).fill("pa");
    await pause(page);
    await expect(widget(page)).not.toHaveClass(/ot-autocomplete-loading/);
    await page.keyboard.press("ArrowDown");
    await expectOpen(page, pa);
  });

  test("Escape during the delay", async ({ page }) => {
    await open(page, "autocomplete-long-delay");
    await input(page).fill("Pau");
    await page.keyboard.press("Escape");
    await leave(page);
    await expect(input(page)).toHaveValue("");
    await expect(text(page, "searches")).toHaveText("");
  });

  test("the text is too short", async ({ page }) => {
    await open(page, "autocomplete-min3");
    await input(page).fill("pa");
    await page.keyboard.press("ArrowDown");
    await pause(page);
    await expect(text(page, "searches")).toHaveText("");
    await page.keyboard.type("r");
    await expectOpen(page, ["Paris FR", "Parma IT"]);
    await page.keyboard.press("Backspace");
    await expectClosed(page);
  });

  test("suggestions for an empty text", async ({ page }) => {
    await open(page, "autocomplete-min0");
    await pause(page);
    await expectClosed(page);
    await input(page).focus();
    await expect(options(page)).toHaveCount(18);
    await options(page).first().click();
    await expect(text(page, "value")).toHaveText("Paris FR");
    await leave(page);
    await input(page).focus();
    await pause(page);
    await expectClosed(page);
  });

  test("a read-only input", async ({ page }) => {
    await open(page, "autocomplete-readonly");
    await input(page).focus();
    await page.keyboard.press("ArrowDown");
    await pause(page);
    await expect(text(page, "searches")).toHaveText("");
  });

  test("values with functions", async ({ page }) => {
    await open(page, "autocomplete-functions");
    // The first value is chosen twice, to compare it with itself. The browser
    // removes the newlines.
    const one = [0, "2", "oneline"];
    const two = [1, "0", "twolines"];
    for (const [i, value, name] of [one, one, two]) {
      await input(page).fill("x");
      await options(page).nth(i).click();
      await expect(text(page, "value")).toHaveText(value);
      await expect(input(page)).toHaveValue(name);
    }
    await page.keyboard.press("Enter");
    await expect(text(page, "submitted")).toHaveText("1");
  });
});

// The results come when the test uses the button "answer"
test.describe("slow searches", () => {
  const loading = /ot-autocomplete-loading/;

  async function search(page, typed, searches = typed) {
    await input(page).fill(typed);
    await expect(text(page, "searches")).toHaveText(searches);
    await expect(widget(page)).toHaveClass(loading);
  }

  test.beforeEach(({ page }) => open(page, "autocomplete-manual"));

  test("the user leaves the field before the result", async ({ page }) => {
    await search(page, "Pau");
    await leave(page);
    await pause(page);
    await expect(input(page)).toHaveValue("Pau");
    await expect(text(page, "value")).toHaveText("none");
    await press(page, "answer");
    await expect(text(page, "value")).toHaveText("Pau FR");
    await expectClosed(page);
    await expect(widget(page)).not.toHaveClass(loading);
    await expect(text(page, "searches")).toHaveText("Pau");
  });

  test("Enter does not wait for the result", async ({ page }) => {
    await search(page, "Pau");
    await page.keyboard.press("Enter");
    await press(page, "answer");
    await expectOpen(page, ["Pau FR"]);
    await expect(text(page, "value")).toHaveText("none");
    await page.keyboard.press("Enter");
    await expect(text(page, "value")).toHaveText("Pau FR");
    await expect(text(page, "submitted")).toHaveText("0");
  });

  test("the user comes back before the result", async ({ page }) => {
    await search(page, "pa");
    await leave(page);
    await input(page).focus();
    await expect(text(page, "searches")).toHaveText("pa,pa");
    await press(page, "answer");
    await expectOpen(page, pa);
    await expect(input(page)).toHaveValue("pa");
  });

  test("a late result is ignored", async ({ page }) => {
    await search(page, "p");
    await search(page, "pa", "p,pa");
    await press(page, "answer");
    await expectOpen(page, pa);
    await pause(page);
    await expectOpen(page, pa);
    await expect(widget(page)).not.toHaveClass(loading);
  });

  test("the previous suggestions stay during a search", async ({ page }) => {
    await search(page, "pa");
    await press(page, "answer");
    await expectOpen(page, pa);
    await search(page, "par", "pa,par");
    await expectOpen(page, pa);
    await press(page, "answer");
    await expectOpen(page, ["Paris FR", "Parma IT"]);
  });

  test("the list does not change while the user moves in it", async ({ page }) => {
    await search(page, "pa");
    await press(page, "answer");
    await expectOpen(page, pa);
    await search(page, "par", "pa,par");
    await page.keyboard.press("ArrowDown");
    await press(page, "answer");
    await pause(page);
    await expectOpen(page, pa);
    await expect(highlighted(page)).toHaveText(["Paris FR"]);
    await expect(widget(page)).not.toHaveClass(loading);
  });

  test("the list does not change during a click", async ({ page }) => {
    await search(page, "pa");
    await press(page, "answer");
    await options(page).nth(1).hover();
    await search(page, "par", "pa,par");
    await page.mouse.down();
    await press(page, "answer");
    await pause(page);
    await page.mouse.up();
    await expect(text(page, "value")).toHaveText("Pau FR");
  });

  test("Escape stops the search", async ({ page }) => {
    await search(page, "pa");
    await page.keyboard.press("Escape");
    await expect(widget(page)).not.toHaveClass(loading);
    await press(page, "answer");
    await pause(page);
    await expectClosed(page);
    await expect(input(page)).toHaveValue("pa");
  });

  test("a search fails", async ({ page }) => {
    const error = /ot-autocomplete-error/;
    await search(page, "p");
    await press(page, "fail");
    await expect(widget(page)).toHaveClass(error);
    await expect(widget(page)).not.toHaveClass(loading);
    await search(page, "pa", "p,pa");
    await expect(widget(page)).not.toHaveClass(error);
    await press(page, "answer");
    await expectOpen(page, pa);
  });
});

test("Escape does not close the popup that contains the widget", async ({ page }) => {
  const popup = page.locator(".ot-popup");
  await open(page, "autocomplete-popup");
  await page.click("#open");
  // The list is open
  await input(page).fill("pa");
  await expect(text(page, "searches")).toHaveText("pa");
  await press(page, "answer");
  await expectOpen(page, pa);
  await page.keyboard.press("Escape");
  await expectClosed(page);
  // A search is running
  await input(page).fill("p");
  await expect(text(page, "searches")).toHaveText("pa,p");
  await page.keyboard.press("Escape");
  await pause(page);
  await expect(popup).toHaveCount(1);
  await page.keyboard.press("Escape");
  await expect(popup).toHaveCount(0);
});

test.describe("several values", () => {
  const values = (page) => page.locator(".ot-autocomplete-value");
  const removeButton = (page, name) => page.getByRole("button", { name });
  const expectValues = async (page, names) => {
    await expect(text(page, "value")).toHaveText(names.join(","));
    await expect(values(page)).toHaveText(names.map((name) => name + "×"));
  };

  test("the values are chosen one after the other", async ({ page }) => {
    await open(page, "multiple");
    await expectValues(page, []);
    await input(page).fill("pa");
    await expectOpen(page, ["Paris", "Pau", "Palermo", "Parma"]);
    await options(page).nth(1).click();
    await expectValues(page, ["Pau"]);
    await expect(input(page)).toHaveValue("");
    await expect(input(page)).toBeFocused();
    // A chosen value is not suggested any more
    await input(page).fill("pa");
    await expectOpen(page, ["Paris", "Palermo", "Parma"]);
    await page.keyboard.press("ArrowDown");
    await page.keyboard.press("Enter");
    await expectValues(page, ["Pau", "Paris"]);
    await expect(text(page, "submitted")).toHaveText("0");
    await page.keyboard.press("Enter");
    await expect(text(page, "submitted")).toHaveText("1");
  });

  test("a button removes a value", async ({ page }) => {
    await open(page, "multiple-max");
    await expectValues(page, ["Paris", "Oslo"]);
    await removeButton(page, "Enlever Paris").click();
    await expectValues(page, ["Oslo"]);
    await expect(input(page)).toBeFocused();
    await expect(text(page, "submitted")).toHaveText("0");
  });

  test("Backspace removes the last value", async ({ page }) => {
    await open(page, "multiple-max");
    await input(page).fill("xx");
    // The user erases the text with the key held down
    for (let i = 0; i < 5; i++) await page.keyboard.down("Backspace");
    await page.keyboard.up("Backspace");
    await expect(input(page)).toHaveValue("");
    await expectValues(page, ["Paris", "Oslo"]);
    await page.keyboard.press("Backspace");
    await expectValues(page, ["Paris"]);
    await page.keyboard.press("Backspace");
    await expectValues(page, []);
    await page.keyboard.press("Backspace");
    await expectValues(page, []);
  });

  test("the maximum is reached", async ({ page }) => {
    await open(page, "multiple-max");
    await expect(input(page)).toBeEditable();
    await input(page).fill("Pau");
    await options(page).first().click();
    await expectValues(page, ["Paris", "Oslo", "Pau"]);
    await expect(input(page)).not.toBeEditable();
    await expect(widget(page)).toHaveClass(/ot-autocomplete-full/);
    await page.keyboard.type("p");
    await page.keyboard.press("ArrowDown");
    await pause(page);
    await expectClosed(page);
    await page.keyboard.press("Backspace");
    await expectValues(page, ["Paris", "Oslo"]);
    await expect(input(page)).toBeEditable();
    await expect(widget(page)).not.toHaveClass(/ot-autocomplete-full/);
  });

  test("the values are changed by the application", async ({ page }) => {
    await open(page, "multiple-any");
    await press(page, "set3");
    await expectValues(page, ["Paris", "Pau", "Perpignan"]);
    await expect(input(page)).not.toBeEditable();
    await press(page, "set1");
    await expectValues(page, ["Paris"]);
    await input(page).fill("zz");
    await press(page, "set2");
    await expectValues(page, ["Paris", "Pau"]);
    await expect(input(page)).toHaveValue("zz");
    // The text would be one value too many
    await press(page, "set3");
    await expect(input(page)).toHaveValue("");
    await leave(page);
    await expectValues(page, ["Paris", "Pau", "Perpignan"]);
  });

  test("the application sets more values than the maximum", async ({ page }) => {
    await open(page, "multiple-min0");
    await press(page, "set3");
    await expectValues(page, ["Paris", "Pau", "Perpignan"]);
    await removeButton(page, "Remove Pau").click();
    await expectValues(page, ["Paris", "Perpignan"]);
    await expect(input(page)).not.toBeEditable();
    await removeButton(page, "Remove Paris").click();
    await expect(input(page)).toBeEditable();
  });

  test("a value equal to a chosen one is not suggested", async ({ page }) => {
    await open(page, "multiple-equal");
    await input(page).fill("Valencia");
    await options(page).nth(1).click();
    await expectValues(page, ["Valencia"]);
    await input(page).fill("Valencia");
    await expect(text(page, "searches")).toHaveText("Valencia,Valencia");
    await pause(page);
    await expectClosed(page);
  });

  test("the values change when the user has just left the field", async ({ page }) => {
    await open(page, "multiple-manual");
    await input(page).fill("Pau");
    await expect(text(page, "searches")).toHaveText("Pau");
    await leave(page);
    await press(page, "set1");
    await expect(text(page, "searches")).toHaveText("Pau,Pau");
    await press(page, "answer");
    await expectValues(page, ["Paris", "Pau"]);
    await expect(input(page)).toHaveValue("");
  });

  test("suggestions for an empty text", async ({ page }) => {
    await open(page, "multiple-min0");
    await input(page).focus();
    await expect(options(page)).toHaveCount(18);
    await options(page).first().click();
    await expectValues(page, ["Paris"]);
    await expect(options(page)).toHaveCount(17);
    await options(page).first().click();
    await expectValues(page, ["Paris", "Pau"]);
    await pause(page);
    await expectClosed(page);
    await removeButton(page, "Remove Paris").click();
    await expect(options(page)).toHaveCount(17);
    await leave(page);
    await expectClosed(page);
  });

  test("a text that is not a suggestion is refused", async ({ page }) => {
    await open(page, "multiple");
    await input(page).fill("London");
    await page.keyboard.press("Enter");
    await expect(input(page)).toHaveValue("London");
    await leave(page);
    await expect(input(page)).toHaveValue("");
    await expectValues(page, []);
  });

  test("other texts are accepted by of_string", async ({ page }) => {
    await open(page, "multiple-any");
    await removeButton(page, "Remove Oslo").click();
    await expectValues(page, ["Paris"]);
    for (let i = 0; i < 2; i++) {
      // The second time, it is already chosen
      await input(page).fill("London");
      await page.keyboard.press("Enter");
      await expectValues(page, ["Paris", "London"]);
      await expect(input(page)).toHaveValue("");
    }
  });

  // When the user leaves the field, the text is added to the values: the button
  // must stay in the page
  test("a click on a button adds the text first", async ({ page }) => {
    await open(page, "multiple-any");
    await input(page).fill("London");
    await expect(text(page, "searches")).toHaveText("London");
    await removeButton(page, "Remove Paris").click();
    await expectValues(page, ["Oslo", "London"]);
  });

  test("a button keeps the focus when the text is added", async ({ page }) => {
    await open(page, "multiple-any");
    await input(page).fill("London");
    await expect(text(page, "searches")).toHaveText("London");
    await removeButton(page, "Remove Oslo").focus();
    await expectValues(page, ["Paris", "Oslo", "London"]);
    await expect(removeButton(page, "Remove Oslo")).toBeFocused();
    await page.keyboard.press("Enter");
    await expectValues(page, ["Paris", "London"]);
    await expect(input(page)).toBeFocused();
  });

  test("a read-only input", async ({ page }) => {
    await open(page, "multiple-readonly");
    await expect(input(page)).not.toBeEditable();
    await removeButton(page, "Remove Paris").click();
    await expectValues(page, ["Oslo"]);
    await expect(input(page)).not.toBeEditable();
  });

  test("the values and the input are on the same line", async ({ page }) => {
    await open(page, "multiple-max");
    const middle = ({ y, height }) => y + height / 2;
    const value = await box(page, ".ot-autocomplete-value >> nth=1");
    const field = await box(page, "#input");
    expect(Math.abs(middle(value) - middle(field))).toBeLessThan(6);
    expect(field.x).toBeGreaterThan(value.x + value.width);
    await input(page).fill("pa");
    await expect(options(page)).toHaveCount(3);
    const list = await box(page, ".ot-autocomplete-list");
    const whole = await box(page, "#widget");
    expect(list.y).toBeGreaterThanOrEqual(whole.y + whole.height - 1);
    expect(Math.abs(list.x - whole.x)).toBeLessThan(2);
  });
});
