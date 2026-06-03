console.log("lp-sidebar.js loaded");

document.addEventListener("DOMContentLoaded", function () {
  if (!window.location.pathname.includes("/articles/")) return;

  const file = window.location.pathname.split("/").pop();
  if (!file) return;

  const level2Files = new Set([
    "01-shinyAppKit-module-architecture.html",
    "02-do-and-dont-by-file.html",
    "03-workflow-how-to-build-a-module.html",
    "04-testing-strategy.html",
    "05-scaffolding-and-templates.html",
    "level_02_modular_thinking.html"
  ]);

  if (!level2Files.has(file)) return;

  document.body.classList.add("lp-level-2");

  const sidebarCol =
    document.querySelector(".container.template-article .col-md-3") ||
    document.querySelector(".template-article .col-md-3");

  if (!sidebarCol) return;

  const side = document.createElement("nav");
  side.className = "lp-side";
  side.setAttribute("aria-label", "Learning Path");

  side.innerHTML = `
    <div class="lp-side-title">Learning Path</div>

    <div class="lp-side-group">
      <div class="lp-side-group-title">Level 2 — Modular Thinking</div>

      <a class="lp-side-link" href="level_02_modular_thinking.html">
        <span class="lp-side-kicker">Level 2 overview</span>
        <span class="lp-side-desc">Make change safe. Make ownership clear.</span>
      </a>

      <a class="lp-side-link" href="01-shinyAppKit-module-architecture.html">
        <span class="lp-side-kicker">Module Architecture</span>
        <span class="lp-side-desc">Split responsibilities across UI, server, derive, apply, and dev apps.</span>
      </a>

      <a class="lp-side-link" href="02-do-and-dont-by-file.html">
        <span class="lp-side-kicker">Do & Don’t by File</span>
        <span class="lp-side-desc">Guardrails and review checklist by code location.</span>
      </a>

      <a class="lp-side-link" href="03-workflow-how-to-build-a-module.html">
        <span class="lp-side-kicker">Workflow: How to Build a Module</span>
        <span class="lp-side-desc">Scaffold → iterate → validate → integrate.</span>
      </a>

      <a class="lp-side-link" href="04-testing-strategy.html">
        <span class="lp-side-kicker">Testing Strategy</span>
        <span class="lp-side-desc">Refactor safely with confidence.</span>
      </a>

      <a class="lp-side-link" href="05-scaffolding-and-templates.html">
        <span class="lp-side-kicker">Scaffolding & Templates</span>
        <span class="lp-side-desc">Make structure the default. Reduce style debates.</span>
      </a>
    </div>

    <div class="lp-side-group">
      <div class="lp-side-group-title">Context</div>

      <a class="lp-side-link" href="index.html">
        <span class="lp-side-kicker">Back to Learning Path overview</span>
        <span class="lp-side-desc">All levels at a glance.</span>
      </a>

      <a class="lp-side-link" href="level_01_foundations.html">
        <span class="lp-side-kicker">Back to Level 1 — Foundations</span>
        <span class="lp-side-desc">Structure first. Then modularity.</span>
      </a>

      <a class="lp-side-link" href="level_03_architecture_automation.html">
        <span class="lp-side-kicker">Jump to Level 3 — Architecture</span>
        <span class="lp-side-desc">Enforce consistency. Automate repetition.</span>
      </a>
    </div>

    <div class="lp-side-foot">
      Recommended order: Level 1 → 4. Jump when you need a specific topic.
    </div>
  `;

  sidebarCol.innerHTML = "";
  sidebarCol.appendChild(side);

  side.querySelectorAll("a.lp-side-link").forEach(function (a) {
    const hrefFile = (a.getAttribute("href") || "").split("#")[0];
    a.classList.toggle("is-active", hrefFile === file);
  });
});
