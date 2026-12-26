# CoScad release notes

[Downloads](https://github.com/hyperswine/coscad/releases) · [Full changelog](CHANGELOG.md) · [Maintainer guide](#changing-and-releasing-coscad)

## [2.1.0.1](https://github.com/hyperswine/coscad/releases/tag/v2.1.0.1) · 26 December 2026

- **Thermal lines in the editor.** The extension shipped with 2.1.0.0 (2.0.2)
  underlined `hold`, `heat`, `convect` and `thermal` lines as errors, though
  the compiler accepted them. Extension 2.0.3 parses them, offers them as
  completions and colours them. The compiler is unchanged.

## [2.1.0.0](https://github.com/hyperswine/coscad/releases/tag/v2.1.0.0) · 26 December 2026

Additions only: every 2.0 file, command and Haskell call behaves as before.

- **Temperatures in a part.** Whether a part softens under a heat source, and
  how long it takes, had to be worked out by hand or in another tool.
  `coscad thermal` solves heat conduction from `hold`, `heat` and `convect`
  lines written beside the geometry, as a steady field or stepped in time,
  and exits 2 when the hottest point is over the material's softening
  temperature. It is checked against a slab, a pin fin and a cooling lump
  ([THERMAL-COMMAND](docs/2026-12-26-THERMAL-COMMAND.md)).
  ```coscad
  // 5 W into the underside, still air everywhere else
  heat bot 5
  convect everywhere 10 25
  thermal material=aluminium limit=85
  ```
- **Flat plates for a CNC router.** `coscad export --dxf plate.coscad` writes
  the outline and through holes on one layer and each pocket floor on a layer
  named by its depth, with true circles and arcs in place of the kernel's
  facets. `--tool` and `--stock` print what a bit cannot cut; a part with a
  sloped face or an undercut is refused
  ([DXF-EXPORT](docs/2026-12-26-DXF-EXPORT.md)).
  ```sh
  coscad export --dxf plate.coscad --tool 3.175 --stock 6
  ```
- **Narrow screens.** The generated site keeps its pages within the viewport
  on a phone and on the Examples page.

## [2.0.2.0](https://github.com/hyperswine/coscad/releases/tag/v2.0.2.0) · 26 December 2026

First release on Hackage: `cabal install coscad` (or add it as a
dependency) now works alongside the GitHub release archives.

- **Native 3MF export.** Exporting multi-part builds through STL flattened every
  part into one colourless mesh and dropped filament assignments, forcing manual
  re-splitting in the slicer. `coscad export --3mf` writes native 3MF packages
  directly; an `.assemble` input keeps objects separate and carries filament and
  colour hints. The [export tests](test/Tier/ThreeMF.hs) cover both input formats.
  ```sh
  # Single part or multi-object assembly with filament/colour metadata intact
  coscad export --3mf part.coscad -o part.3mf
  coscad export --3mf build.assemble -o build.3mf
  ```
- **Print orientation and sloped-roof pockets.** Print orientation previously
  only caught pockets under flat overhangs and could flag spurious pockets
  inside solid material, while section searches did redundant mesh queries when
  ranking candidate print faces. It now uses a shared mesh index, prunes
  section searches, detects narrow openings under sloped roofs, and records
  `support_pocket_mm2` and `support_pocket_penalty` in the
  [manufacturing manifest](docs/REFERENCE.md).
  ```json
  // Inspect how trapped support influenced orientation choice in next's manifest
  { "support_pocket_mm2": 42.5, "support_pocket_penalty": 12.8 }
  ```
- **Assembly stress.** Multi-part stress regressions were hard to catch without
  checking load transfer across joints and viewing results alongside the source.
  The tests now verify sampled stiffness, cell size and reactions under gravity,
  and VS Code adds **COSCAD: Open Stress View**.
- **Replaying geometry tests.** A twist bug could cancel out by the end of a
  sweep while still twisting the wrong way partway along. The default `v2`
  corpus now checks twist direction at an intermediate section; use
  `--corpus v1` to reproduce older seeds against 2.0.0.0. The repository's Sol
  scripts also moved to FP-RISC 0.24.0.
  ```sh
  # Compare against 2.0.0.0 using the original corpus, or run v2 (default)
  cabal run coscad-gen -- --corpus v1 100 42 /path/to/coscad-2.0.0.0
  ```

## [2.0.1.0](https://github.com/hyperswine/coscad/releases/tag/v2.0.1.0) · 22 December 2026

Existing 2.0 commands and Haskell calls keep their signatures. The main
changes affect how you model a part and inspect it before printing.

- **Sweep controls (closed, hollow, taper, twist).** Previously, twisted sweeps
  could produce asymmetric face splits depending on twist direction and lacked
  closed-loop or hollow-section support. Sweeps now support optional
  `{ closed taper k twist degrees }` clauses with a symmetric face split for
  either twist direction:
  ```coscad
  # Hollow tapered, twisted sweep along a 3D path
  profile |> sweep { closed taper 0.8 twist 90 } 0 0 0  0 0 40  20 0 60
  ```
- **Support-removal warnings.** Parts that looked printable on screen could
  still trap supports inside narrow cavities that pliers could not reach.
  `coscad analyze printcheck` now flags narrow pockets under flat overhangs
  and suggests escape directions (advisory).
- **Two-view assembly steps.** Single-angle step pictures often hid fasteners
  inserted on the back or side of an assembly, making build instructions hard
  to follow. `coscad plan --png` now adds a second view (chosen from 16
  candidates, never from below, with light following the camera) when the usual
  angle hides more than half the new parts and screw heads. Allow **2406 px**
  for these two-view images if you embed them in a fixed-width layout.
- **Build-in-use snapshots.** `coscad site` can illustrate how to use a
  finished build by reading an optional `NAME.use.json` next to `NAME.assemble`.
- **Coupon calibration.** Nominal datasheet moduli often disagreed with real
  printed parts; coupon calibration fits effective stiffness from measured
  probe motion and reports measurement bounds.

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
