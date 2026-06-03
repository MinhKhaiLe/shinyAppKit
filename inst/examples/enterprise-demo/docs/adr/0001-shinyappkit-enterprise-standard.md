# ADR 0001: Adopt ShinyAppKit Enterprise Standard

## Status

Accepted

## Context

ShinyAppKit Enterprise Demo is delivered as an enterprise Shiny application. The project needs
repeatable structure, automated quality evidence, reproducible dependencies,
observable runtime behavior, and a consistent user experience.

## Decision

Use ShinyAppKit as the project standard for module contracts, bslib UI
foundation, readiness scoring, test scaffolding, CI quality gates, deployment
templates, and operational logging.

## Consequences

Every release should keep `validate_enterprise_readiness()` at or above the
enterprise threshold. Deviations must be documented in a follow-up ADR or in the
release evidence.
