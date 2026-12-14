## Issue

Closes #<!-- every change after 2.0 starts as an issue -->

## What and why

<!-- One paragraph. For a language, CLI or API change, link the dated intent page (docs/YYYY-MM-DD-NAME-INTENT.md) that links the issue. -->

## Checklist

- [ ] Addition only, or labelled `breaking` and targeted at 3.0
- [ ] Tests added or updated; `cabal test all` passes with `COSCAD_OPENSCAD=none`
- [ ] Sol checks pass: `sol scripts/sol-only-check.sol`, `sol scripts/check-docs.sol`, `sol models/lib/bed-check.sol`, `sol models/lib/sanity-check.sol`
- [ ] docs/REFERENCE.md, `man/coscad.1` and `coscad <command> --help` updated if the surface changed
- [ ] CHANGELOG.md entry under Unreleased
- [ ] Intent comments on non-obvious code (why this approach, not the obvious alternative)
