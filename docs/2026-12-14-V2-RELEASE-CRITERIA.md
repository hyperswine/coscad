# What 2.0 requires: the freeze and the exit criteria

14 December 2026. Kind: **proposed**. Jack's 2.0 decisions are in
[V2-INTENT](2026-12-14-V2-INTENT.md). The rule in §1 and the criteria in §2 wait for his
acceptance, listed in §5. Read against `main` at `4346091`, with the 2.0 pull requests open.
Each status says when it was last checked.

This page says what "2.0 is released" means and what 2.0 promises after that. It follows
the format of FP-RISC's `docs/2026-12-03-V1-RELEASE-CRITERIA.md`.

## 1. The rule

**2.0 freezes the meaning of files that compile, the command line and the public Haskell
API.** After 2.0, the following holds for every 2.x:

- A `.coscad` or `.assemble` file that compiles under 2.0 compiles. It gives the same
  geometry up to the kernel's tolerance and the same exit status.
- Every command, option and exit status in [REFERENCE §1](REFERENCE.md#1-command-line)
  keeps its meaning.
- Every module and exported name in [REFERENCE §3](REFERENCE.md#3-public-haskell-api) is
  still there with the same type.

So:

- **Before 2.0 is tagged:** breaking changes still land through the open 2.0 pull requests.
- **After, in 2.x:** additions only, meaning anything no existing file, script or program
  could have used:
  - a new construct, command, option, analysis, JSON field, capabilities feature, module or
    function;
  - also fixes that make a wrong answer right, and changes that only affect speed, packing
    quality or image appearance.
- **After, in 3.0 only:** a breaking change found after the freeze.
  - Examples: removing or renaming a spelling, command, option or exported name; changing a
    default that alters what a command writes; changing an exit status.
- **Every change after 2.0 starts as a GitHub issue** (bug report or change proposal; see
  [CONTRIBUTING](../CONTRIBUTING.md)). A change to the language, CLI or API gets a dated
  intent page that links its issue, and the reference is updated in the same pull request.

Both spellings are covered by the freeze: glyphs, words and `!simple`. Experimental
surfaces are not frozen and may change in 2.x with a CHANGELOG entry. These are:

- the bonded assembly FEA (`stress model.assemble --bonded`);
- the internal library `coscad-internal`;
- `coscad-experiments`;
- the layout of report JSON beyond the fields the reference names.

## 2. Exit criteria

2.0 is tagged when all of these hold:

1. Every item in §3 is merged, or moved to §4 by Jack's decision.
2. **CI is green on `main`** after the last §3 merge. This covers the Linux suite, the Sol
   checks (sol-only-check, check-docs, bed-check, sanity-check) and the VS Code tests.
3. **The release workflow** builds macOS arm64, Linux x86-64 and Linux arm64 archives from
   the `v2.0.0.0` tag, with one SHA256SUMS file. Its install test passes on all three. The
   tag, the cabal version and `coscad --version` agree; the workflow checks this.
4. **Homebrew.** After the release, the tap pull request is updated with the real
   checksums and merged. `brew install hyperswine/tap/coscad` then installs, and
   `brew test coscad` passes, on all three platforms.
5. **The docs say what the code does:**
   - `scripts/check-docs.sol` passes: the man page, README and command table agree;
   - the reference covers every command and construct;
   - the CHANGELOG lists every breaking change with its migration.
6. **The site** builds from `main` through `pages.yml` and is published at
   https://hyperswine.github.io/coscad. This needs Pages set to "GitHub Actions" once.

## 3. Must land before 2.0 (they break 1.x users)

| Item | Pull request | Status (14 Dec) |
|---|---|---|
| Version 2.0.0.0 and the MIT licence | #39 | open, CI green |
| CLI: `design`, `export --openscad`, `analyze`, one `stress` grammar, shared parser, no `--backend`, doctor's OpenSCAD line, VS Code 0.8.0 | #40 | open |
| API: private `coscad-internal`, `Lib` removed, one entry point per command | #41 (depends on #40) | open |
| Reference, intent, these criteria, CHANGELOG 2.0, README quickstart | docs PR (depends on #41) | open |
| Release archives with versioned names and SHA256SUMS; an older glibc floor for Linux x86-64; stale in-repo formula removed | release PR | to open |
| Tap formula for v2.0.0.0 (MIT, GMP only, test block, caveats) | hyperswine/homebrew-tap PR | to open; merged after the release |
| GitHub Pages site and `pages.yml` | Pages PR | to open |
| Issue templates, PR template, CONTRIBUTING | process PR | to open |

## 4. Can follow in 2.x (additions, or not user-visible)

| Item | Why it can wait |
|---|---|
| macOS arm64 and Linux arm64 jobs in `ci.yml` for pull requests | `release.yml` already builds and install-tests all three at the tag; per-PR coverage is cost, not meaning |
| The OpenSCAD 2025.05 oracle in CI (Debian ships 2021.01, so CI skips it) | a test-only change; it runs locally |
| `check-docs.sol` fails when a capabilities feature is missing from the reference | additive tooling |
| More `export` formats (STEP, 3MF) | additive flags on an existing command |
| A Sol-free print driver for Linux (Bambu paths default to macOS) | repository tooling, not shipped |

## 5. Decisions this page asks for

1. **The rule in §1**, including what counts as experimental.
2. **The exit criteria in §2**, in particular whether criterion 4 (a brew install on all
   three platforms) must pass before the tag is announced, or may follow within days.
3. **The `.scad` sidecar** that `coscad stl` writes beside every STL. Should it be made
   opt-in before the freeze, for example `stl --scad`? After 2.0 the change would be 3.0
   material.
4. **Merge order and tag timing.** Suggested order: #39, #40, #41, docs, process, release,
   Pages. Then tag `v2.0.0.0` on `main`, let `release.yml` publish, and fill in and merge
   the tap pull request.
