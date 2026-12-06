# Diagnostic probes

`cases.json` contains 212 curated cases, including 30 valid controls, malformed
inputs, and exploratory geometry/metadata cases. The audit also generated 250
deterministic single-character edits (seed `20261011`). Each probe used its own
temporary directory, never rendered, and never talked to a printer. The stress
cases stop at 256 nested parentheses, 512-character identifiers and 512-digit
numeric literals. This was a bounded diagnostic audit, not an exhaustive fuzzer
or a denial-of-service test.

The Python runner `scripts/probe-diagnostics.py` was removed in the Sol-only
cutover (2026-11-13) and is not coming back. The checks that were kept live in
`test/Tier/Diagnostics.hs` and run with `cabal test`. `cases.json` stays as the
corpus that audit recorded.

- `accept`: documented valid control, expected to exit successfully.
- `reject`: required rejection. `messages` optionally checks
  that the diagnostic explains the actual problem rather than a later symptom.
- `observe`: exploratory input. Acceptance alone does not indicate a bug; a
  character edit may still be valid, and negative scale is useful reflection.

The expanded corpus passed all 462 probes with oriented mating frames and
assembly constraints. The 19 new cases include 16 required rejections that
also assert no output artifacts were generated. Earlier results are in the
[follow-up fixes](../../docs/2026-10-12-DIAGNOSTIC-FIXES.md). The
[original audit](../../docs/2026-10-11-DIAGNOSTIC-AUDIT.md) preserves the
earlier failures and before/after responses. Those numbers are the October
audit, not a command you can re-run.

Reports include input, fixture files, arguments, expected outcome, exit code,
stdout, stderr, duration and generated filenames. Temporary paths are normalized.
The runtime-exception classification is a heuristic; inspect the actual response.
