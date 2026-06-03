# ShinyAppKit Enterprise Positioning

Stand: 2026-06-03
Branch: `automation/enterprise-framework`
Package: `shinyAppKit` 2.0.0
Produktname: ShinyAppKit

## Positionierung

ShinyAppKit ist die Enterprise-Framework-Schicht fuer Shiny-Teams, die nicht
nur App-Struktur, sondern pruefbare Produktionsreife brauchen.

Kurzform:

> ShinyAppKit macht Enterprise-Faehigkeit in Shiny generierbar, validierbar und
> releasefaehig: Scaffolding, Gates, Governance, Operations, Security,
> Workflows und UX-Evidence in einem integrierten Lifecycle.

## Evidence Snapshot

- Readiness am Repository-Root: `100`, Level `state_of_the_art_ready`
- Interner Release Candidate: `release_ready` fuer Zielversion `2.0.0`
- Enterprise Quality Gates: `100`, Status `passed`
- Benchmark: ShinyAppKit `100`, Rhino `70`, Golem `42`
- Benchmark-Gaps fuer ShinyAppKit: `0`
- Showcase Evidence:
  `governance/shinyappkit-showcase-evidence.yml` und
  `governance/shinyappkit-showcase-evidence.md`
- Gepflegte Demo-App:
  `inst/examples/enterprise-demo` mit `shinyappkit-demo.yml`,
  Overview-/Operations-Route, Readiness 100, Demo-Gates 100 und Jenkins-
  Artefakt-Publishing fuer `release/visual`
- Visual Evidence:
  `release/visual/shinyappkit-visual-artifacts.yml` plus Desktop-, Tablet- und
  Mobile-PNGs
- Browser Capture Readiness:
  Playwright-Konfiguration, Visual Spec, npm-Skripte, GitHub-Actions-Capture und
  CI-Upload von `release/visual`
- License Strategy:
  `governance/shinyappkit-license-strategy.yml` dokumentiert die interne
  Lizenzentscheidung, die erwartete `R CMD check`-Lizenz-NOTE und den Blocker
  fuer externe Distribution ohne Legal-Freigabe
- Release Candidate Bundle:
  `governance/shinyappkit-release-candidate.yml` und `.md` aggregieren
  finalen Go/No-Go-Status, Release Evidence, Version `2.0.0`, Prod-Flag,
  pkgdown, Demo-App, Visual Evidence, Benchmark und Lizenzpruefung
- Dokumentationssite:
  `docs/` aus der sandboxed offline pkgdown-Pipeline neu aufgebaut, inklusive
  Enterprise Quickstart, Positioning und neuen Reference-Seiten
- Paketcheck:
  `R CMD check --no-manual`, nur die bekannte interne Lizenz-NOTE

## Abgrenzung zu Golem und Rhino

Golem und Rhino sind starke Frameworks fuer Struktur und Engineering-Disziplin
in Shiny. ShinyAppKit geht in der aktuellen lokalen Evidence-Matrix darueber
hinaus, weil es Enterprise-Faehigkeit als zusammenhaengende Produktoberflaeche
behandelt:

- Readiness wird gemessen.
- Release Gates sind strukturiert und CI-faehig.
- Eine installierbare Enterprise-Demo-App ist manifestiert und validierbar.
- Governance-, Security-, Data-, License-, Workflow-, Operations- und
  UX-Artefakte werden generiert und validiert.
- Visual Evidence ist manifestiert und fuer Browser-Captures plus CI-Artefakt-
  Upload vorbereitet.
- Benchmark und Showcase Evidence sind maschinenlesbar und reviewbar.

## Release-Kommunikation

Empfohlener PR- oder Release-Text:

> ShinyAppKit 2.0 liefert einen evidence-backed Enterprise-Pfad fuer Shiny:
> One-command App-Erzeugung, Readiness 100, Enterprise Gates 100, Benchmark
> gegen Golem/Rhino, Governance-Artefakte, Visual Review Evidence und
> Playwright-basierte Browser-Capture-/CI-Artefakt-Vorbereitung.

## Launch-Hinweise

Vor einer externen GitHub- oder Release-Kommunikation sollten noch erledigt
werden:

1. Refreshed pkgdown-Website aus `docs/` fuer Release/PR publizieren oder
   verlinken.
2. Playwright-Captures in CI ausfuehren und den `release/visual`-Upload als
   Artefaktlauf belegen.
3. Externe Lizenzfreigabe oder DESCRIPTION-Standardisierung fuer oeffentliche
   Zielgruppen entscheiden.
4. Candidate Bundle an PR oder Release haengen.
