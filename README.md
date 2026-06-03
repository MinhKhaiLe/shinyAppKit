
<!-- README.md is generated from README.Rmd. Please edit that file -->

# **ShinyAppKit / shinyAppKit**

<img src="man/figures/shinyAppKit_badges_transparent.png" alt="ShinyAppKit Badges" align="right" width="150" height="150"/>

**ShinyAppKit** (package: **shinyAppKit**) is an enterprise framework
for developing modular, observable, tested, and production-ready Shiny
applications. It combines Shiny-native development with framework
conventions for architecture, quality gates, deployment evidence, and a
polished bslib-based UX foundation.

<!-- ## Table of Contents -->
<!-- 1. [Overview](#overview) -->
<!-- 2. [Installation Guide](#installation) -->
<!-- 3. [Features](#features) -->

## Overview <a name="overview"></a>

**shinyAppKit** is a robust and modular toolkit designed to streamline
the development of Shiny applications at Internal Organization. The
package provides a standardized framework that promotes efficiency,
scalability, and maintainability in building Shiny apps. It includes
pre-built components, templates, and utility functions that minimize
repetitive tasks, allowing developers to focus on application logic and
user experience.

Key features:

-   **Modular Framework**: Develop Shiny modules with minimal
    configuration and maximize code reusability.
-   **Bug Reporting Integration**: Easily integrate a bug-reporting
    system to handle user feedback and track issues within Shiny apps.
-   **Project Structure Templates**: Automatically generate a
    standardized project layout for clean separation of concerns (UI,
    server, modules, etc.).
-   **ReadMe and Documentation Generator**: Create README files and
    comprehensive documentation with ease, including *pkgdown* support
    for automated website creation.
-   **Customization and Flexibility**: Tailored for Internal
    Semiconductor’s internal workflows, with flexibility to extend and
    adapt to various project needs.
-   **Seamless Integration**: Leverage internal Internal libraries and data
    systems with built-in support for custom configurations.

**ShinyAppKit** accelerates Shiny development by providing all the
necessary building blocks to create professional, maintainable, and
scalable applications, customized for Internal’ internal requirements.

## ShinyAppKit Enterprise Standard

ShinyAppKit is designed to make enterprise readiness visible and
repeatable:

``` r
enterprise_blueprint()

create_shinyappkit_app(
  path = "quality-dashboard",
  title = "Quality Dashboard"
)

use_enterprise_stack(
  path = ".",
  ci = "github",
  tests = TRUE,
  config = TRUE,
  observability = TRUE,
  theme = TRUE
)

validate_enterprise_readiness(".")

benchmark_enterprise_frameworks()

run_enterprise_quality_gates(".")

build_deployment_manifest(".")

use_operations_slo(".")

use_performance_budget(".")

build_dependency_inventory(".")

use_data_governance(".")

use_security_controls(".")

use_license_strategy(".")

use_workflow_contract(".")

use_design_tokens(".")

use_experience_contract(".")

use_visual_review(".")

build_visual_review_artifacts(".")

use_visual_capture_pipeline(".")

use_feature_flags(".")

use_i18n_catalog(".")

shinyappkit_router(list(
  shinyappkit_route(
    id = "overview",
    title = "Overview",
    default = TRUE,
    shinyappkit_screen("Overview")
  )
))

actions <- shinyappkit_actions(list(
  shinyappkit_action("go-overview", "Overview", route = "overview")
))

shinyappkit_command_palette(actions)

shinyappkit_ops_snapshot(".")

build_release_evidence(".")

build_release_candidate_bundle(".")

build_enterprise_showcase_evidence(
  output_dir = "governance",
  app_dir = file.path(tempdir(), "shinyappkit-enterprise-showcase")
)

build_enterprise_demo_app()

validate_enterprise_demo_app()
```

The fastest proof path is `create_shinyappkit_app()` followed by
`build_enterprise_showcase_evidence()`. It creates a runnable enterprise
showcase app, validates readiness and quality gates, records the current
Golem/Rhino benchmark position, checks reproducibility, and writes YAML
plus Markdown evidence that can be attached to a PR or release. For
an installed maintained example, `build_enterprise_demo_app()` writes
`inst/examples/enterprise-demo` and
`validate_enterprise_demo_app()` checks its manifest, routes, governance
artifacts, visual evidence, and CI artifact publishing hook. For
release communication, use
`vignettes/articles/enterprise_positioning.Rmd` and
`governance/shinyappkit-enterprise-positioning.md` as the
evidence-backed positioning narrative.
For the final release gate, `build_release_candidate_bundle()` writes
`governance/shinyappkit-release-candidate.yml` and `.md` with embedded
release evidence, readiness, gates, benchmark, pkgdown, visual, demo-app,
Git, version, production-flag, and license-channel checks.

The enterprise stack adds CI quality gates, testthat bootstrap files,
environment config, deployment manifests, observability helpers, runtime
governance hooks, a bslib theme entrypoint, and an ADR for delivery
governance. The readiness validator scores projects across architecture,
renv reproducibility, module contracts, tests, E2E hooks, CI,
deployment, promotion manifest evidence, logging, runtime policy/audit
hooks, documentation, security controls, secret hygiene, and UX
foundation. The framework benchmark turns the comparison with golem and
Rhino into a weighted matrix, including explicit gap actions for
capabilities that still need hardening. The quality-gate runner executes
parse, test, readiness, benchmark, and frontend checks as one structured
CI result. The generated frontend pipeline adds esbuild, Sass, ESLint,
Prettier, Playwright visual capture, source folders, and
production-ready `www/dist` assets. The UX layer adds a reusable
enterprise screen shell with accessible headers, action bars, status
badges, and metric grids so generated Shiny apps start with a coherent
production interface instead of a blank demo scaffold. The design-token
layer adds `use_design_tokens()`, `shinyappkit_design_tokens()`, and
`validate_design_tokens()` so semantic colors, contrast ratios,
typography, radius, component sizing, and interaction states become
versioned UI governance. The experience contract layer adds
`use_experience_contract()` and `validate_experience_contract()` so
primary users, critical workflows, accessibility expectations,
interaction states, and usability signals become CI-gated UX evidence.
The visual-review layer adds `use_visual_review()`,
`build_visual_review_artifacts()`, `use_visual_capture_pipeline()`,
`validate_visual_capture_pipeline()`,
`validate_visual_review_artifacts()`, and `validate_visual_review()` so
desktop, tablet, and mobile screenshot artifacts, browser-captured
replacements, layout assertions, focus visibility, checksums, and visual
regression thresholds become release-blocking UI evidence. The routing
layer adds `shinyappkit_route()`, `shinyappkit_router()`, and
`shinyappkit_router_ui()` so screens become governed, testable route
artifacts with deep links, active state, and permission metadata. The
action layer adds `shinyappkit_action()`, `shinyappkit_actions()`, and
`shinyappkit_command_palette()` so governed workflows become searchable
commands with route, Shiny input, permission, and keyword metadata. The
feature-flag layer adds `use_feature_flags()`,
`shinyappkit_feature_flags()`, `shinyappkit_feature_enabled()`, and
`validate_feature_flags()` so route rollout can be controlled by
environment, role, and percentage before release. The operations layer
adds `use_operations_slo()`, `shinyappkit_slo()`, and
`validate_operations_slo()` so availability, latency, error-rate
targets, escalation, and incident runbooks become release evidence. The
performance-budget layer adds `use_performance_budget()`,
`shinyappkit_performance_budget()`, and `validate_performance_budget()`
so latency, startup, memory, session capacity, load-test evidence, and
regression tolerance become release-blocking operations evidence. The
dependency inventory layer adds `build_dependency_inventory()` and
`validate_dependency_inventory()` so DESCRIPTION dependencies, installed
versions, licenses, and lockfile evidence become reviewable supply-chain
artifacts. The data governance layer adds `use_data_governance()`,
`shinyappkit_data_governance()`, and `validate_data_governance()` so
data sources, classifications, owners, access roles, retention, export
review, and privacy review become production gates. The
security-controls layer adds `use_security_controls()`,
`shinyappkit_security_controls()`, and `validate_security_controls()` so
identity provider assumptions, RBAC, session hardening, secret handling,
audit retention, and review ownership become release gates. The
license-strategy layer adds `use_license_strategy()`,
`shinyappkit_license_strategy()`, and `validate_license_strategy()` so
internal licenses, expected `R CMD check` license notes, distribution
audience, obligations, and legal approval blocks become release gates.
The workflow-contract layer adds `use_workflow_contract()`,
`shinyappkit_workflow_contract()`, and `validate_workflow_contract()` so
routes, command actions, permissions, actors, data sources, audit
events, workflow SLOs, approvals, and rollback become governed
business-flow evidence. The internationalization layer adds
`use_i18n_catalog()`, `shinyappkit_i18n_catalog()`, and
`shinyappkit_i18n_translate()` so app labels are locale-aware,
fallback-safe, and reviewable in CSV form. Runtime governance adds
`shinyappkit_policy()`, `shinyappkit_can()`, permission assertions, and
JSONL audit events so production actions can be authorized, logged,
tailed, and archived. `build_deployment_manifest()` and
`validate_deployment_manifest()` make environment promotion, image
coordinates, health checks, secret names, quality evidence, and rollback
policy explicit before deployment. `shinyappkit_ops_snapshot()` and
`shinyappkit_ops_panel()` turn readiness, quality gates, runtime
metadata, and audit-tail evidence into an operations health surface for
support dashboards and admin tabs. `build_release_evidence()` turns the
current project state into release-ready YAML and Markdown evidence with
Git metadata, readiness checks, benchmark results, source links, and
required quality gates. `build_release_candidate_bundle()` and
`validate_release_candidate_bundle()` turn that evidence into a final
release-candidate go/no-go bundle, including explicit blockers for
missing 2.0 versioning, production flags, clean Git state, pkgdown
publication, demo-app evidence, and external license approval.
`build_enterprise_showcase_evidence()` turns the
default app path into a reproducible product proof with a generated
showcase app, readiness 100, enterprise gates 100, benchmark evidence,
reproducibility evidence, and manifest-backed visual review artifacts.
`build_enterprise_demo_app()` and `validate_enterprise_demo_app()` keep
the packaged enterprise demo app under
`inst/examples/enterprise-demo` runnable, manifest-backed,
visually evidenced, and release-gated.

# Cheat Sheet <a name="sheet"></a>

<style>
/* Two-column responsive layout */
.container { display: flex; flex-wrap: wrap; margin: -10px; }
.column { flex: 1 1 28%; box-sizing: border-box; padding: 10px; min-width: 300px; }

/* Project-Setup Card */
.card.project-setup {
  background: #FFFFFF;        /* #FFFFFF */
  border-radius: 12px;
  box-shadow: 0 4px 12px rgba(0,0,0,0.08);
  margin-bottom: 30px;
  border: 1px solid #cfcfcf;
  overflow: hidden;
}
.card-header {
  color: #A9003D;
  background: #fbfcfb;        /* #FFFFFF */
  font-size: 1.2em;
    padding: 20px 5px 5px 15px;
  line-height: 0;
  border-bottom: 1px solid #ececec;
}

/* Step-Icons */
.card-body.steps {
  display: flex;
  justify-content: space-around;
  align-items: center;
}
.step {
   padding:16px;
  text-align: center;
  flex: 1;
}
.icon-wrapper {
  position: relative;
  display: inline-block;
}
.icon {
  width: 48px;
  height: 48px;
  display: block;
}
.badge {
  position: absolute;
  top: -7px; right: -9px;
  width: 20px; height: 20px;
    display: flex;          
  align-items: center;    
  justify-content: center;
  background : #FFFFFF;
  color: #A9003D;
  border-radius: 50%;
  border: 1px solid #A9003D;
  font-size: 0.75em;
  font-weight: bold;
  box-shadow: 0 1px 2px rgba(0,0,0,0.2);
}
.step .label {
  display: block;
    margin-bottom : 5px;
  line-height: 1.1;
  font-size: 1em;
}
</style>

<div class="container">

<div class="column">

<!-- ===== Karte: Project Setup ===== -->

<div class="card project-setup">

<div class="card-header">

Project Setup

</div>

<div class="step">

<div class="icon-wrapper">

<div class="label">

Installation “

</div>

<span class="badge">1</span>

</div>

``` r
renv::install("git@git.example.invalid:pi_pkgs/shinyAppKit.git@2.0.0")
```

</div>

<div class="card-body steps">

<div class="step" style="padding:0;margin-left:-15px;">

<div class="label">

New<br>Project

</div>

<div class="icon-wrapper">

<img src="man/figures/R_logo-removebg-preview.png" class="icon" alt="Folder Icon">
<span class="badge">2</span>

</div>

</div>

<div class="step" style="padding:0;margin-left:-15px;">

<div class="label">

New<br>Directory

</div>

<div class="icon-wrapper">

<img src="man/figures/folder-removebg-preview.png" class="icon" alt="Folder Icon">
<span class="badge">3</span>

</div>

</div>

<div class="step" style="padding:0;margin-left:-15px;">

<div class="label">

Select<br>Template

</div>

<div class="icon-wrapper">

<img src="man/figures/file-removebg-preview.png" class="icon" alt="Folder Icon">
<span class="badge">4</span>

</div>

</div>

<div class="step" style="padding:0;margin-left:-15px;">

<div class="label">

Configure<br>& Create

</div>

<div class="icon-wrapper">

<img src="man/figures/config-removebg-preview.png" class="icon" alt="Folder Icon">
<span class="badge">5</span>

</div>

</div>

</div>

</div>

<!-- ===== Karte: Project Setup Ende ===== -->

<!-- BOX Documentation-->

<div class="card project-setup">

<div class="card-header">

Documentation

</div>

<div class="step" style="text-align: left;">

**Pkgdown**

``` r
build()
```

**Dependency Map**

``` r
map_dependency(app = TRUE)  # Interactive visNetwork
map_dependency(app = FALSE) # Static DiagrammeR
```

**Show Project Structure**

``` r
show_dir_tree()
```

</div>

</div>

<!-- BOX Documentation Ende-->
<!-- BOX SQL & Git-->

<div class="card project-setup">

<div class="card-header">

SQL & Git

</div>

<div class="step" style="text-align: left;">

**Extract SQL Table References**

``` r
extractSqlTableReferences(
  sqlScript = "SELECT * FROM schema.my_table",
  output    = "print"
)
```

**Version Control**

``` r
git_push_version(
  commit_msg        = "Feature implementation",
  branch            = "develop",
  tag_commit        = TRUE,
  remote            = "origin",
  rollback_on_error = TRUE,
  verbose           = TRUE
)
```

</div>

</div>

<!-- BOX SQL & Git Ende-->

</div>

<!-- column 1 Ende-->

<div class="column">

<!-- column 2-->

<div class="card project-setup">

<!-- BOX Assign Keyboard Shorcuts-->

<div class="card-header">

Assign Keyboard Shorcuts for Addins

</div>

<div class="card-body steps">

<div class="step" style="padding-right:0;">

<div class="label">

Open Tools →<br>Modify Keyboard Shortcuts

</div>

<div class="icon-wrapper">

<img src="man/figures/shortcut_tool.png"  alt="Folder Icon"   width="220" height="140.8">
<span class="badge">1</span>

</div>

</div>

<div class="step">

<div class="label">

Filter “addin”

</div>

<div class="icon-wrapper">

<img src="man/figures/shortcut_filter.png"  alt="Folder Icon" > <span
class="badge">2</span>

</div>

</div>

</div>

<div class="step">

<div class="label">

Assign keys

</div>

<div class="icon-wrapper">

<img src="man/figures/shortcut_fct.png"  alt="Folder Icon" width="350" height="103.0822">
<span class="badge">3</span>

</div>

</div>

</div>

<!-- BOX Assign Keyboard Shorcuts Ende-->
<!-- BOX Module-->

<div class="card project-setup">

<div class="card-header">

Module

</div>

<div class="step" style="text-align: left;">

**Create New Shiny Module**

``` r
add_shiny_mod(
  name          = "example_module",
  path          = "R/modules",
  example       = TRUE,
  include_tests = TRUE
)
```

**Update `box::use()`**

``` r
update_box_use_statements_in_script(
  file_path   = "R/script.R",
  output.text = TRUE
)
```

**Import Module**

``` r
box_module_connection(
  module_pathname = "R/modules/example_module_mod",
  destination     = c("server.R","ui.R"),
  alias_name      = "modExample",
  app             = FALSE
)
```

**Jump to R Script**

``` r
browse_project_scripts_tree()
```

</div>

</div>

<!-- BOX Module Ende-->

</div>

<!-- column2 Ende-->

</div>

<!-- container Ende-->
<!-- BOX Tipps-->

<div class="card project-setup">

<div class="card-header">

Tipps

</div>

<div class="step" style="text-align: left;">

-   Use `{box}` for modular code organization.
-   Regenerate docs regularly: `roxygen2::roxygenise()`.
-   Structure: `R/modules`, `R/layout`, `R/data`.
-   Browse scripts: `browse_project_scripts_tree()`.
-   Maintain `_pkgdown.yml` via `set_pkgdown()`.

</div>

</div>

<!-- BOX Tipps Ende-->
