# Release check

17 December 2026. Kind: **implemented** on `ari/release-check`, following Jack's
decisions of 17 December 2026: the VS Code extension's major version matches the
tool's major version, the extension is released with the tool, and after a
release the version follows the API under row-of-exports semantics.

`scripts/release-check.sol` is the one release check for this repository. CI
runs it on every push and pull request (`.github/workflows/ci.yml`), and the
release workflow runs it on the files that are about to be published, before
the `publish` job (`.github/workflows/release.yml`).

```sh
"$SOL" scripts/release-check.sol check
"$SOL" scripts/release-check.sol check --assets DIR --tag v2.0.0.0
"$SOL" scripts/release-check.sol snapshot          # record release/api/v<version>.txt
"$SOL" scripts/release-check.sol api               # print the current API snapshot
```

`--with-compiler ghc-9.8.2` selects the compiler when the default `ghc` is not
the one CI pins. `--coscad PATH` uses an already built executable.

## What it checks

1. **Extension version.** The first component of `vscode/package.json`'s version
   equals the first component of the version in `coscad.cabal`. VS Code versions
   have three parts, so extension 2.0.0 matches tool 2.0.0.0. Both version
   fields in `vscode/package-lock.json` must equal `package.json`.
2. **Release assets.** When `--assets DIR` is given, or the workflow runs on a
   tag push (GitHub sets `GITHUB_REF_TYPE=tag`), DIR must contain
   `coscad-lsp-<extension version>.vsix` and no other `coscad-lsp-*.vsix`.
   With `--tag`, the tag must be `v` followed by the cabal version.
3. **API against the last release.** The current API snapshot is compared with
   the newest snapshot in `release/api/` whose version is not above the current
   version. The baseline is `release/api/v2.0.0.0.txt`, recorded from the
   2.0.0.0 release (the library and CLI sources are unchanged since the tag,
   apart from comments).

## Version rule

CoScad follows the Haskell PVP ([CHANGELOG](../CHANGELOG.md),
[V2-INTENT](2026-12-14-V2-INTENT.md)): the first two components are the major
version, the third is the minor version, and the fourth is for changes that do
not touch the API.

The public API is treated as a row of exports:

| Change since the baseline | Required version change |
|---|---|
| none | any, including none |
| additions only | at least a minor bump (third component), or a major bump |
| a removal, or the same export with a different value | a major bump (first or second component) |

A rename appears as a removal plus an addition, so it needs a major bump.
While the version is still the last release's, any API change fails.

## How the snapshot is produced

Each line is `kind`, `key`, `value`, separated by tabs.

- **Command line.** From `coscad --help`: the command list and the
  "Exit status" paragraph. From each command's and each `analyze` analysis's
  `--help`: the usage line and the option spellings (flags and value names,
  not their descriptions).
- **Exit statuses.** A fixed set of invocations in a scratch directory
  (no command, unknown command, bare file, help and version spellings, missing
  file or argument, unknown option, `export` without `--openscad`, unknown
  analysis, `validate` on a valid file and on a syntax error, `stl`,
  `export --openscad`, `check` on an assembly with an overlap and on one
  without). Their exit codes are recorded.
- **Capabilities.** `coscad capabilities --json`: schema, backends, features
  and material names. The version field is left out.
- **Haskell API.** The modules the `coscad` library exposes, read from cabal's
  installed package description. For each module, GHCi `:browse` gives every
  exported declaration: functions and values with their signatures, and types
  with their constructors and record fields. GHCi `:info` on each exported
  type gives its instances.

Package qualifiers that GHC sometimes prints before a name
(`JuicyPixels-3.3.9:Codec.Picture.Types.Image`) are removed before comparing,
because whether they appear depends on which other packages are built, not on
the API. Every child process runs with `LC_ALL=C.UTF-8`, because under the C locale GHCi prints glyph operators as `?`.

A key present only now is an addition. A key missing now, or present with a
different value, is breaking.

## What is not covered

- **The meaning of `.coscad` and `.assemble` files.** Whether a file still
  compiles, and gives the same geometry and exit status, is not compared here.
  The test suite's goldens and diagnostics tiers guard it, but a golden can be
  updated together with a behaviour change, so that is a review matter.
- **Behaviour behind the command line.** Defaults, output file names, report
  contents and JSON fields are only seen where the help text, usage line or a
  probe's exit status shows them. A changed default that leaves the help alone
  is not detected.
- **Help descriptions.** Only usage lines, option spellings and the exit-status
  paragraph are compared, so rewording a description does not require a bump.
  Rewording the usage line or the exit-status paragraph does count as a change.
- **Exit status 2 for design errors** is not probed; the probes cover 0, 1 and
  the `check` overlap case of 2.
- **Haskell details beyond signatures.** Strictness, fixity, and instances of
  types that are not themselves exported data or newtype declarations are not
  compared. Changes to a type's meaning that keep its signature are not visible.
- **Experimental surfaces** ([V2-RELEASE-CRITERIA §1](2026-12-14-V2-RELEASE-CRITERIA.md)):
  changes under `Coscad.Stress.Bonded`, bonded capabilities and the
  `stress --bonded` option are reported but do not require a bump. The
  private `coscad-internal` library and `coscad-experiments` are not part of
  the snapshot.

## Releasing

Before tagging a new release, run `snapshot` and commit
`release/api/v<new version>.txt` together with the version bump, so the next
release compares against it. `check` fails if the recorded snapshot for the
current version differs from the current API only when that snapshot is the
baseline, which it is once the version equals the recorded one.
