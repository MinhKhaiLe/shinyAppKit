# ShinyAppKit Enterprise Demo

Enterprise Shiny app generated with ShinyAppKit.

## Development

```r
shiny::runApp()
```

The generated app is immediately runnable. Use `renv::restore()` when you want
to materialize an isolated project library from `renv.lock`.

## Enterprise Readiness

```r
shinyAppKit::validate_enterprise_readiness(".")
```

Use `config/shinyappkit.yml` for environment-specific settings, keep module
contracts explicit, and let CI enforce tests and readiness gates.

Use `config/feature-flags.yml` to control route rollout by environment, role,
and release stage.

Use `shinyAppKit::shinyappkit_command_palette()` with
`shinyAppKit::shinyappkit_actions()` to keep high-value workflows searchable
and permission-aware.

Use `ops/shinyappkit-slo.yml` to keep support ownership, SLO targets, and
incident runbooks visible before release.

Use `ops/shinyappkit-performance.yml` to keep latency, startup, memory,
session capacity, load-test evidence, and regression tolerance release-ready.

Use `compliance/shinyappkit-dependencies.yml` as dependency inventory evidence
for package review, licenses, installed versions, and lockfile status.

Use `governance/shinyappkit-data-governance.yml` to review data sources,
classifications, owners, access roles, retention, export review, and privacy
review before production release.

Use `security/shinyappkit-security.yml` to review identity provider settings,
role permissions, session hardening, secret handling, audit retention, and
security review ownership before release.

Use `governance/shinyappkit-license-strategy.yml` to review internal license
policy, expected `R CMD check` license notes, distribution audience, release
obligations, and legal approval blocks before release.

Use `governance/shinyappkit-workflows.yml` to connect business workflows with
routes, command actions, permissions, data sources, audit events, workflow
SLOs, approvals, and rollback policy.

Use `ux/shinyappkit-design-tokens.yml` to keep semantic colors, contrast,
typography, radius, component sizing, and interaction states consistent across
the app.

Use `ux/shinyappkit-experience.yml` to review primary users, critical
workflows, accessibility expectations, interaction states, and usability
signals before release.

Use `ux/shinyappkit-visual-review.yml` to review desktop, tablet, and mobile
screenshots, layout assertions, focus visibility, and visual regression policy.
Run `npm run visual:capture` to replace generated contract previews with
browser-captured screenshots and refresh `release/visual/shinyappkit-visual-artifacts.yml`.
The generated CI workflow can upload `release/visual` PNGs, the manifest, and
the Playwright report as release evidence.

Use `config/i18n.csv` for reviewable UI copy and translate labels through
`shinyAppKit::shinyappkit_i18n_translate()`.
