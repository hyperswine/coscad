# CoScad release notes

[Downloads](https://github.com/hyperswine/coscad/releases) · [Full changelog](CHANGELOG.md) · [Maintainer guide](#changing-and-releasing-coscad)

## Unreleased

[Changes since 2.0.1.0](https://github.com/hyperswine/coscad/compare/v2.0.1.0...main)

- **Native 3MF export.** Use `coscad export --3mf part.coscad -o part.3mf`.
  An `.assemble` input keeps objects separate and carries filament and colour
  hints into the package. The [export tests](test/Tier/ThreeMF.hs) cover both input formats.
- **Print orientation.** The planner now considers hard-to-reach support
  under sloped roofs. Inspect `support_pocket_mm2` and `support_pocket_penalty`
  in the [manufacturing manifest](docs/REFERENCE.md) to see how that affected its choice.
- **Assembly stress.** The tests check sampled stiffness, cell size and reactions
  under gravity. In VS Code, use **COSCAD: Open Stress View** to inspect results.
- **Replaying geometry tests.** The default v2 corpus checks the direction
  of twist partway along a sweep. Use `--corpus v1` to reproduce older seeds.
  The repository's Sol scripts now use FP-RISC 0.24.0.

## [2.0.1.0](https://github.com/hyperswine/coscad/releases/tag/v2.0.1.0) · 22 December 2026

Existing 2.0 commands and Haskell calls keep their signatures. The main
changes affect how you model a part and inspect it before printing.

- Sweeps support closed paths, hollow sections, taper and twist. The same
  face split works for either direction of twist.
- `coscad analyze printcheck` flags narrow pockets under flat overhangs
  and suggests directions for removing support. These warnings are advisory.
- `coscad plan --png` adds a second view when the usual angle hides more
  than half the new parts and screw heads. Allow **2406 px** for these
  two-view images if you embed them in a fixed-width layout.
- `coscad site` can illustrate how to use a finished build. Add an optional
  `NAME.use.json` next to `NAME.assemble` to supply the views.
- Coupon calibration estimates effective stiffness from measured probe
  motion and reports measurement bounds.

## [2.0.0.0](https://github.com/hyperswine/coscad/releases/tag/v2.0.0.0) · 14 December 2026

The 2.0 release established the stable language, CLI and Haskell API and
changed the licence to MIT. Install with `brew install hyperswine/tap/coscad`.
Linux archives require glibc 2.36 or newer.

| If you used 1.x | Use in 2.x |
| --- | --- |
| `coscad spec.assemble` | `coscad design spec.assemble` |
| `coscad part.coscad -o part.scad` | `coscad export --openscad part.coscad -o part.scad` |
| `coscad printcheck` or `coscad gears` | `coscad analyze printcheck` or `coscad analyze gears` |
| `--backend=native` | Omit the flag. |
| `models/print.sol` | Use [CoFab](docs/2026-12-14-PRINT-TOOL-SPLIT.md) with the existing `print.json`. |

Haskell callers using `Lib`, `processNextTo` or `processCheckWith` can find
their replacements in the [2.0 migration table](CHANGELOG.md#2000---2026-12-14).

## Earlier releases

| Version | Highlight |
| --- | --- |
| [1.6.0.0](https://github.com/hyperswine/coscad/releases/tag/v1.6.0.0) | Native rendering for plans and sites. Includes the changes recorded under the unpublished 1.5.0.0. |
| [1.4.0.0](https://github.com/hyperswine/coscad/releases/tag/v1.4.0.0) | Prebuilt native geometry and stress tools for macOS ARM64 and Linux x86-64. |
| [1.3.0.0](https://github.com/hyperswine/coscad/releases/tag/v1.3.0.0) | JSON diagnostics and standard input for validation. |
| [1.2.0.0](https://github.com/hyperswine/coscad/releases/tag/v1.2.0.0) | File and line diagnostics for editors and pipelines. |

---

## Changing and releasing CoScad

How a change after 2.0 becomes a commit, and how commits become a release. The rules for
what may change at all are in [CONTRIBUTING.md](CONTRIBUTING.md); how the API comparison
works is in [docs/2026-12-17-RELEASE-CHECK.md](docs/2026-12-17-RELEASE-CHECK.md).

## Versions

CoScad follows the [Haskell PVP](https://pvp.haskell.org/). A version is `A.B.C.D`:

| Change since the last release | Bump | Example from 2.0.0.0 |
|---|---|---|
| a removal, a rename, or an export whose type or constructors changed | `A.B` (major) | 2.1.0.0 |
| additions only: a new module, function, type, command, option or JSON field | `C` (minor) | 2.0.1.0 |
| nothing in the API: a bug fix that keeps every signature, documentation, tests | `D`, or none | 2.0.0.1 |

The API is the command line (usage lines, options, exit statuses, `capabilities`) and every
module the `coscad` library exposes in `coscad.cabal`, with its signatures, constructors and
record fields. Adding a field to an exported record changes its constructor, so it is a
**major** change even though it looks like an addition.

The VS Code extension's major version matches the tool's (extension 2.0.0 with tool
2.0.x.x).

## Before changing an exported type, prefer an addition

A breaking change waits for 3.0 ([CONTRIBUTING §2](CONTRIBUTING.md)). Most can be made
additive instead:

- Leave the exported record, constructor or signature as it is. Add a new function or type
  beside it, and make the old function call the new one.
- Example, 2.0.1.0: step pictures needed to know which objects a step adds. Adding a field to
  `Coscad.Image.SceneObject` would have made the release 2.1.0.0. Instead
  `renderFocusedScenes` takes the flags beside each scene, `renderScenes` calls it with none,
  and `stepSceneFocused` sits beside `stepScene`.

## Making a change

1. **Start with an issue.** If the work came first, open the issue afterwards and say so in it,
   so every change can still be traced to one.
2. **Commit each change on its own where possible.** One issue, or one logical change, is one
   commit:
   - its subject names the issue: `Reference: what validate guarantees (#49)`;
   - a fix found along the way (a test warning, a typo elsewhere) is its own commit, not
     folded into the feature;
   - unrelated files in the working tree (models, print jobs, notes) stay out of it.

   Then each commit can be reviewed, reverted or cited on its own, and an issue can be closed
   with a comment naming exactly the commits that resolved it.
3. **Update the documents in the same commit** as the change: `docs/REFERENCE.md`,
   `man/coscad.1`, `site/language.html` if section 2 of the reference changed, and an entry
   in `CHANGELOG.md` under the unreleased heading, linking the issue.
4. **Bump the version as soon as the API changes**, in the same commit or the one right after.
   CI runs the release check on every push and fails while the version still matches the last
   release but the API does not. If the version already carries the right bump (an unreleased
   heading is open), leave it. Run the check before pushing:

   ```sh
   cabal build all --ghc-options=-Werror        # CI treats warnings as errors
   COSCAD_OPENSCAD=none cabal test all
   sol scripts/check-docs.sol
   sol scripts/release-check.sol check --coscad "$(cabal list-bin exe:coscad)"
   ```

   The docs check also fails when a tracked file outside `deploy/` names a home folder by its
   absolute path (a log or run record written on one machine). Write such paths from the
   repository root, or with `~`.

5. **Close the issue** once the commits are on `main`, with a comment naming each commit and
   what it changed.

## Releasing

1. Make sure `main` is green, and that the release check reports the bump you intend.
2. In one commit:
   - set `version` in `coscad.cabal`;
   - change the CHANGELOG heading from `unreleased` to the date;
   - if the major version changed, bump `vscode/package.json` and `vscode/package-lock.json`
     to match;
   - run `sol scripts/release-check.sol snapshot` and add `release/api/v<version>.txt`, so the
     next release is compared against this one.
3. Tag `v<version>` on that commit and push the tag. The release workflow runs every test
   tier (native geometry included, OpenSCAD oracle off), checks the tag against
   `coscad --version`, and runs the release check on the files it is about to publish.
4. The workflow packages the tested executable with `scripts/package-release.sol` as
   `coscad-<version>-<os>-<arch>.tar.gz` for macOS arm64, Linux x86-64 and Linux arm64, and
   publishes them with one `SHA256SUMS` and the extension's `.vsix`. The Linux binaries are
   built on Debian 12, so they need glibc 2.36 or newer; the workflow fails if that floor
   rises. Each `release.json` records `minimum_glibc`.
5. The Homebrew formula lives only in
   [hyperswine/homebrew-tap](https://github.com/hyperswine/homebrew-tap) (`Formula/coscad.rb`).
   After the release is published, update its version and the three `sha256` values from
   `SHA256SUMS`.
