// Browser tests of Ocsigen Toolkit. Build the page with
// `dune build @test/e2e/app/js @test/e2e/app/wasm`, then run
// `npx playwright test` here. E2E_BROWSERS lists the browsers (chromium by
// default; firefox, webkit). Each browser runs the tests with the JavaScript
// program, and with the WebAssembly one (project <browser>-wasm).
"use strict";
const { defineConfig, devices } = require("@playwright/test");

const browsers = {
  chromium: { ...devices["Desktop Chrome"], hasTouch: true },
  firefox: devices["Desktop Firefox"],
  webkit: devices["Desktop Safari"],
};
const programs = { "": "main.bc.js", "-wasm": "main.bc.wasm.js" };

module.exports = defineConfig({
  testDir: ".",
  fullyParallel: true,
  timeout: 12000,
  expect: { timeout: 3000 },
  forbidOnly: !!process.env.CI,
  // In the CI, a test that fails runs once more. If it then passes, the job
  // does not fail, but the page of the run shows the test as flaky (reporter
  // "github").
  retries: process.env.CI ? 1 : 0,
  reporter: process.env.CI ? [["dot"], ["github"]] : "list",
  // When the page is broken, each test waits until its timeout
  maxFailures: process.env.CI ? 50 : 0,
  projects: (process.env.E2E_BROWSERS || "chromium").split(",").flatMap((name) => {
    if (!Object.hasOwn(browsers, name))
      throw new Error(`E2E_BROWSERS: unknown browser ${name}`);
    return Object.entries(programs).map(([suffix, program]) => ({
      name: name + suffix,
      use: { ...browsers[name], viewport: { width: 400, height: 600 } },
      metadata: { program },
    }));
  }),
});
