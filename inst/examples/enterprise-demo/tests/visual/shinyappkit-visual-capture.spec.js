import { expect, test } from "@playwright/test";
import crypto from "node:crypto";
import fs from "node:fs";
import path from "node:path";
import { parse, stringify } from "yaml";

const root = process.cwd();
const reviewPath = path.join(root, "ux", "shinyappkit-visual-review.yml");
const review = parse(fs.readFileSync(reviewPath, "utf8"));
const scenarios = Object.entries(review.scenarios || {});
const artifactDir = path.join(root, review.evidence?.artifact_dir || "release/visual");
const captured = [];

function scenarioViewport(name) {
  const viewport = review.viewports?.[name];
  if (!viewport) {
    throw new Error(`Missing visual review viewport: ${name}`);
  }
  return {
    width: Number(viewport.width),
    height: Number(viewport.height)
  };
}

function screenshotFile(id, scenario) {
  const declared = scenario.screenshot || `${id}.png`;
  return path.join(artifactDir, path.basename(declared));
}

function relativePath(file) {
  return path.relative(root, file).replaceAll(path.sep, "/");
}

function sha256(file) {
  return crypto.createHash("sha256").update(fs.readFileSync(file)).digest("hex");
}

test.describe("ShinyAppKit visual review capture", () => {
  for (const [id, scenario] of scenarios) {
    test(`${id} captures ${scenario.viewport}`, async ({ page }) => {
      const viewport = scenarioViewport(scenario.viewport);
      await page.setViewportSize(viewport);
      await page.goto(`/#${scenario.route || ""}`);
      await page.waitForLoadState("networkidle");

      await expect(page.locator("body")).toBeVisible();
      await expect(page.locator("[data-sak-router='true'], body")).toBeVisible();

      if (scenario.state === "command_search") {
        const search = page.locator("[data-sak-command-palette] input, input[type='search']").first();
        if (await search.count()) {
          await search.fill("overview");
        }
      }

      const target = screenshotFile(id, scenario);
      fs.mkdirSync(path.dirname(target), { recursive: true });
      await page.screenshot({ path: target, fullPage: true });

      const size = fs.statSync(target).size;
      expect(size).toBeGreaterThan(1000);

      captured.push({
        id,
        route: scenario.route || "",
        viewport: scenario.viewport || "",
        state: scenario.state || "",
        contract_screenshot: scenario.screenshot || "",
        file: relativePath(target),
        relative_path: relativePath(target),
        width: viewport.width,
        height: viewport.height,
        action: "captured",
        source: "browser_capture_playwright",
        exists: true,
        size,
        sha256: sha256(target)
      });
    });
  }

  test.afterAll(() => {
    fs.mkdirSync(artifactDir, { recursive: true });
    const manifestFile = path.join(artifactDir, "shinyappkit-visual-artifacts.yml");
    fs.writeFileSync(
      manifestFile,
      stringify({
        schema_version: "shinyappkit.visual_artifacts.v1",
        generated_at: new Date().toISOString(),
        app: review.app || "ShinyAppKit Enterprise Demo",
        review_file: "ux/shinyappkit-visual-review.yml",
        artifact_dir: relativePath(artifactDir),
        artifacts: captured
      })
    );
  });
});
