# Changelog for the CoScad VS Code extension

## 2.0.4 - unreleased

- Parse the motion lines of `.assemble` files (`hinge`, `slide`, `drive`,
  `resist`, `allow-contact`), with completions, hover text and checks for a
  missing or unknown drive ([#80](https://github.com/hyperswine/coscad/issues/80)).

## 2.0.3 - 2026-12-26

- Parse the thermal lines of CoScad 2.1 (`hold`, `heat`, `convect`, `thermal`),
  which 2.0.2 marked as errors, and offer them as completions
  ([#72](https://github.com/hyperswine/coscad/issues/72)).

## 2.0.2 - 2026-12-24

- **Run Stress Analysis** asks the compiler for the viewer page, so it now needs a
  compiler that advertises `stress-view` (CoScad 2.0.1). An older one that has stress
  analysis is told to update; before, the command ran and stopped in the terminal on
  flags it did not know.
- **Open Stress View** is for parts only. Assembly stress writes JSON and no viewer
  page, so the command no longer looks for one beside a `.assemble` file, where it
  could only report that nothing was found; it says why instead, and the explorer
  menu offers it on `.coscad` files alone.

## 2.0.1 - 2026-12-22

- Support closed, hollow, tapered and twisted sweeps ([#64](https://github.com/hyperswine/coscad/issues/64)).

- Parse parametric shapes, shape-valued `let`, sweeps, edge and rim treatments,
  frame-local stages and loft sections. Provide navigation, hover and completion
  for parameters and scoped names ([#62](https://github.com/hyperswine/coscad/issues/62)).

## 2.0.0 - 2026-12-14

- Versioned 2.0.0 so the extension's major version matches CoScad 2.0; it was 0.8.0.

- Follow the CoScad 2.0 command line: **Export OpenSCAD Source** runs
  `coscad export --openscad part.coscad` (it was the bare `coscad part.coscad`),
  and the new **Design Stage** command runs `coscad design spec.assemble` (it was
  the bare `coscad spec.assemble`, reached through the same command). Both
  refuse to run against a 1.x compiler.
- Remove the `coscad.backend` setting and **Select Geometry Backend**: 2.0 has
  no `--backend` option. The status bar shows the compiler version and runs
  **Doctor** when clicked.
- Accept a capabilities document without the 1.x `backends` field.

## 0.7.3 - 2026-12-02

- Parse the numeric functions (`sqrt`, `sin`, `cos`, ... and `pi`), `repeat i n
  SHAPE`, `each i n { ... }` inside `poly` and `let NAME VALUE`, including lines
  that start with `each` or follow an open `{`; hover values use the functions, and the words are highlighted.

## 0.7.2 - 2026-11-22

- Package the current language server with support for polygon loft profiles and frustum primitives.

## Unreleased

- Accept the `solver=ssor|amg` setting on a `stress` line.
- Recognise `case NAME` load-case lines for `coscad stress` (parsing,
  completion, hover).
- Fix oversized inline SVGs by sizing the image itself to the editor font instead
  of only its decoration box. Refresh on font/line-height changes and add
  **COSCAD: Toggle Shape Icons** for quick disabling.
- Add native-mesh primitive illustrations inline, in the gutter, and in hovers.
  Axis cylinders have distinct X/Y/Z orientations. Decorations are configurable,
  update on edits, preserve source text, and require no renderer while editing.

## 0.7.0 - 2026-10-29

- CoScad 1.6 retires the OpenSCAD backend. On a compiler that advertises
  `openscad-retired`, an `openscad` backend setting is refused with the
  reason instead of an "unavailable" error, and `native-experimental` is
  passed as `native`, the backend's new name. Settings descriptions say to
  leave `coscad.backend` on `auto`.
- "Compile to OpenSCAD" is now "Export OpenSCAD Source (.scad)" and the
  Doctor command no longer mentions OpenSCAD or BOSL2.
- The language-server integration test waits for the server to exit instead
  of racing its closed pipe (an `EPIPE` that failed CI intermittently).

## 0.6.0 - 2026-10-28

- Planner image commands honor the selected backend; current CoScad kernel
  builds generate PNGs without OpenSCAD. Refuse explicit image backend
  selection when an older compiler does not advertise `image-backends`.
- Recognize analysis directives when a stale compiler rejects their syntax,
  suppress its false errors on those lines and explain how to update it.

## 0.5.0

- Add stress syntax, force/unit hovers, material completion and datum navigation.
- Add Run Stress Analysis and compiler-advertised backend selection/status.
- Validate complete unsaved project snapshots, track recursive dependencies,
  watch external files, cancel superseded checks and reject stale results.
- Save dirty dependencies before output commands; stop on a failed save.
- Refresh capability probes when the command, configuration or direct binary changes.

## Unreleased

- A compiler that predates `support`/`load`/`stress` no longer paints
  `unexpected 'b'; expecting '='` on those lines: the extension recognises the
  directives itself and drops the older compiler's errors on them, warning once
  that the compiler is older than the language support (the visible symptom of
  pointing `coscad.executableCommand` at a stale build).

- With a compiler that has `validate --json --stdin`, compiler diagnostics
  follow the buffer as you type (debounced) as well as open and save, and
  are read from JSON instead of parsed from stderr. While they are live the
  language server publishes no diagnostics of its own, so the compiler is
  the single source of language rules in the editor; with an older or
  missing compiler the server's diagnostics remain the fallback.

- Compiler warnings appear as warning diagnostics on save: `Warning:` lines
  from `coscad validate` are parsed like errors (positioned, file-level or
  unpositioned), and a valid file keeps its warnings instead of clearing
  every diagnostic. With a compiler that reports anchor positions, a
  floating anchor is underlined at its `at`/`on`/`cutat`/`anchor`.

- Frame references accept dotted instance paths (`@q.b`, `@s.q.b`).
- `.assemble` diagnostics accept numeric atoms in `fixed` poses and `mate`
  `roll=` / `gap=` (`w`, `-w`, `(w / 2)`), report undefined or shape names
  there, and know the `tolerance <mm> [<rotation>]` statement (keyword
  highlight, completion and hover).
- `.assemble` diagnostics accept `plate W D [margin [maxZ]] [brim=N|auto]`:
  the 4th max-height argument and the `brim=` option no longer show
  "Unexpected value in plate declaration".

## 0.4.0

- Lives in the compiler repository under `vscode/`, versioned with it.
- Compiler diagnostics probe `coscad --version` once per configuration: a
  missing compiler, a compiler without `validate` (older than 1.2.0.0) or a
  command that answers with something else produces one notice and no red
  error on every file.
- Reads the compiler's 1.1 diagnostics (`file:line:col: reason` with the
  excerpt after it, `file: design: reason`, file-level errors) and still the
  older layout. A leading blank line no longer hides a diagnostic; a validate
  that times out shows a warning instead of silently clearing; a failure with
  no parseable message shows its last lines.
- `coscad.workingDirectory` replaces `coscad.executablePath` (which was a
  working directory despite its name; still honoured when the new one is
  empty). The command is split like a shell command line and run without a
  shell for diagnostics.
- Terminal commands run in a terminal created in the right directory; no
  `cd ... &&`, so they work in PowerShell and cmd as well as POSIX shells.
- Commands: Validate and Build Plan with step images (`plan --png`).
- Requires VS Code 1.82 (the bundled language client's minimum). Publisher
  `hyperswine`, GPL-3.0 like the compiler, repository link, one 256 px icon;
  the package is about a tenth of its former size.

## 0.3.1 and earlier

See the compiler's CHANGELOG.md for the language features each version
tracked (mating frames, assembly constraints, contextual token hover,
numeric types, diagnostics and completion).
