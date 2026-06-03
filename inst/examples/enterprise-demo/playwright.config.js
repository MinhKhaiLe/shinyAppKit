import { defineConfig, devices } from "@playwright/test";

const externalBaseUrl = process.env.SHINYAPPKIT_BASE_URL || "";
const port = Number(process.env.SHINYAPPKIT_PORT || 3838);
const baseURL = externalBaseUrl || `http://127.0.0.1:${port}`;

export default defineConfig({
  testDir: "./tests/visual",
  timeout: 45_000,
  fullyParallel: false,
  forbidOnly: Boolean(process.env.CI),
  reporter: [
    ["list"],
    ["html", { outputFolder: "release/visual/playwright-report", open: "never" }]
  ],
  use: {
    baseURL,
    trace: "retain-on-failure",
    screenshot: "only-on-failure"
  },
  webServer: externalBaseUrl
    ? undefined
    : {
        command: `Rscript -e "shiny::runApp('.', host = '127.0.0.1', port = ${port})"`,
        url: baseURL,
        reuseExistingServer: true,
        timeout: 120_000,
        env: {
          APP_ENV: process.env.APP_ENV || "quality",
          SHINYAPPKIT_ROLE: process.env.SHINYAPPKIT_ROLE || "operator"
        }
      },
  projects: [
    {
      name: "chromium",
      use: { ...devices["Desktop Chrome"] }
    }
  ]
});
