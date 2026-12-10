# Parameterized shape definitions and local imports

**Status** Proposed against `main` at `f00642c`; **amended 2026-12-10** (next section). Stage 1, shape definitions in one file, was built that day: [SHAPE-DEFS-AND-SWEEP](2026-12-10-SHAPE-DEFS-AND-SWEEP.md). Imports are not built.

## Amendment, 2026-12-10

Three decisions by the owner replace parts of the text below. Where the two disagree, this section is right.

1. **Definition and call syntax.** A shape definition is written like every other line, name first: `stud = shape (depth) thread_male ...`. A call is written like a built-in shape, the name and then one atom for each parameter: `stud 8`, `rib 40 (w - 2)`. The original `shape stud(depth) = ...` and `stud(8)` are not accepted.
2. **No `export`.** Everything a file defines is public to a file that imports it: its numbers, its shapes and its shape definitions. `joint.pitch` is a number, `joint.blank` a shape, `joint.stud 8` a call.
3. **No `.coscadlib`.** Any `.coscad` file can be imported: `import "./joints.coscad" as joint`. There is no second file type.

The worked example under these decisions:

```coscad
// joints.coscad
pitch = 3
root_r = 4.05
major_r = 5
root_w = 2.2
crest_w = 0.2
facets = 24
radial_gap = 0.35
flank_gap = 0.18

stud = shape (depth) thread_male root_r major_r pitch depth root_w crest_w facets
socket_tool = shape (depth) thread_female root_r major_r pitch depth root_w crest_w facets radial_gap flank_gap
  |> frame root top bot bak 0 0 -0.4
```

```coscad
// screw-coupon.coscad
import "./joints.coscad" as joint
head = zcyl 9 3 |> anchor bot
main = head ⊕ joint.stud 8
```

What follows from the decisions, and is my reading of them, not the owner's words:

- **`main` in an imported file.** A `.coscad` file needs a `main` to be rendered. A file that is only imported should not need one, or a file of definitions would have to carry a dummy part. So `main` is required by the command that renders a file, not by the import. If the imported file has one, it is `joint.main`, a shape like any other; a part can then build on another part.
- **Analysis lines.** `support`, `load`, `stress` and `case` lines in an imported file are not carried into the importer. They describe that file's own part.
- **Names stay qualified.** An import adds one name, the alias. Nothing is brought in unqualified, so a file's own names never change meaning when a library adds a definition. Aliases do not pass through: a file that imports `joints.coscad` does not see what `joints.coscad` itself imports.
- **Private helpers.** There are none. A name a library would rather keep to itself is still reachable; by convention only.
- **Syntax mode.** Each file keeps its own `!simple` or `!glyph` line; a body is read in its own file's mode.

Unchanged from the original: lexical scope (a body sees its own file, never the caller's), relative quoted paths with an explicit extension, no absolute paths or URLs, cycle detection with the chain of import sites, one module identity for a diamond, the loader shared by the CLI and the editor with unsaved buffers first, transitive content in every hash that claims to identify a design, and the implementation sequence and acceptance gates, read with `.coscad` for `.coscadlib` and without the export checks.

The original text follows, unedited.


A designer should be able to define a fitting once, instantiate it with different dimensions, and use the same definition from two independently printable parts. Today CoScad already provides parameterized [thread constructors](../stdlib/README.md). The missing feature is the ability for a model author to give a particular family of fittings a name, share its dimensions, and preserve its mating frames without extending the compiler.

## Worked example: Tesseract III

Put the fitted joint in a source file beside its consumers. Keep the experimentally chosen radii, thread widths and clearances together. Expose engagement as the dimension the caller may vary. The socket function returns a positive tool for subtraction.

```coscad
// joints.coscadlib
pitch = 3
root_r = 4.05
major_r = 5
root_w = 2.2
crest_w = 0.2
facets = 24
radial_gap = 0.35
flank_gap = 0.18

export shape stud(depth) = thread_male root_r major_r pitch depth root_w crest_w facets
export shape socket_tool(depth) = thread_female root_r major_r pitch depth root_w crest_w facets radial_gap flank_gap
  |> frame root top bot bak 0 0 -0.4
```

```coscad
// screw-coupon.coscad
import "./joints.coscadlib" as joint
head = zcyl 9 3 |> anchor bot
main = head ⊕ joint.stud(8)
```

```coscad
// socket-coupon.coscad
import "./joints.coscadlib" as joint
blank = zcyl 9 10 |> anchor top
main = blank |> cut joint.socket_tool(8)
```

The example coupon bodies illustrate the interface. For regression tests, keep the actual [Tesseract design](../models/tesseract-v3-threaded/design.coscad) coupon bodies, origins and orientation. In particular, the hub uses the cutter’s named root in a mate. A volume comparison alone could miss a misplaced root.

## Language contract

| Construct | Proposed semantics |
|---|---|
| `shape rib(span, thickness) = box span thickness 8` | Defines a shape with finite numeric parameters. Its body is an ordinary shape expression with existing continuation, pipeline, repetition and datum rules. The same form works privately in a part or library. Zero parameters use `()`. |
| `rib(width - 2, 3)` | Arguments are full numeric expressions evaluated in caller scope, once per argument. The comma and closing parenthesis delimit each expression. The call is a shape atom and composes with booleans, pipes, anchors and mates. |
| `export shape …` | Makes a library shape callable by importers. Numeric bindings, ordinary shape bindings, and unexported definitions remain private. A library may call its own helpers and explicitly wrap shapes from its own imports. |
| `import "./joints.coscadlib" as joint` | Introduces one file-local alias. Qualified calls address direct exports, for example `joint.stud(8)`. Aliases do not propagate through imports. |
| `.coscadlib` | Holds definitions and imports. Validate and edit it directly. Geometry emission requires a part with a shape-valued `main`. Reject `main` and analysis directives in libraries so importing one cannot select a render target or introduce loads. |

Parenthesized calls distinguish user constructors from existing juxtaposed primitives and make argument boundaries visible in expressions such as `rib(width - 2, thickness / 2)`. Recognize declaration keywords contextually so existing bindings such as `shape = box 1 2 3` still parse. Keep all existing primitive calls and syntax modes working. Each file controls its own syntax mode.

Names resolve lexically in the defining file. Free names in a body refer to that file’s constants, shapes, constructors and imports. A caller’s binding named `pitch` cannot affect the library example. Apply the existing local-name collision policy to parameters and nested `let`, `repeat` and `each` binders. Reject duplicate parameters and collisions among file declarations and aliases. Collect declarations before checking bodies so forward references work. Reject direct and indirect recursive definitions, including cycles through ordinary bindings. Diagnose malformed bodies, unknown names, wrong arity and shape/number mismatches even in an unused export. Check value-dependent constraints, such as a negative thread depth, at instantiation.

Numeric parameters and a shape result cover the first use case. Shape-valued parameters, user-defined numeric functions, default or named arguments, remote packages and assembly-instance generators are deferred. The planner continues to derive identities and quantities from the assembly file.

## Loading, diagnostics and reproducibility

- Resolve quoted relative paths against the importing file. Require an explicit extension and alias. Allow sibling and parent-relative project layouts. Reject absolute paths and URLs. A diamond import shares one module identity within the request. Detect cycles by canonical identity, including alternate spellings and symlinks, and show the chain of import sites. Preserve user-facing paths for diagnostics.
- Share a source loader across the CLI and editor. For each resolved path use the matching unsaved project buffer first, then the filesystem. For a missing file, anchor the error at its import string and report the attempted path. Track that missing dependency so creating it clears the error. A pure in-memory caller supplies an explicit module map or receives a diagnostic when a dependency is unavailable.
- Retain source spans through resolution and expansion. For an invalid argument, point to the call in the part. For a bad primitive inside a library, point to its body and attach the call chain. A library edit should refresh diagnostics in every open dependent part and assembly, including edits made before saving.
- Include the transitive library contents in any cache key or provenance record that claims to identify the design. Use deterministic relative dependency identities and content hashes. Preserve existing hashes for import-free inputs where compatibility requires it. Test library-only edits through planner/site caches and stale analysis reports.

## Implementation sequence

1. **Local constructors.** Extend the declaration parser and expression grammar with an unresolved, source-located constructor body. Collect signatures, resolve dependencies and check lexical scopes before instantiation. Evaluate each call into the existing shape representation. Keep dimensions, anchors, frames and standard-library validation on the normal geometry path. Use a shared expansion budget across nested calls and repetitions, with a source-located error before excessive allocation. Measure a real repeated model before choosing a default limit.
2. **Module loading.** Add source resolution above the pure parser. Keep single-source parser entry points for existing callers. Route file-backed commands through the loader, auditing direct parser calls in part generation, assembly loading, validation, mass, stress, gears, float and words. Exercise plan, site and next through their assembly paths. For v1, specify `words` on a runnable part as standalone expanded output, consistent with its treatment of `repeat`.
3. **Editor and distribution.** Recognize library files in the VSIX. Provide signature help for local and qualified calls, completion of public members after an alias, and go-to-definition into the library. Advertise compiler support through capabilities and test the pairing with an older installed CLI. Include a runnable part and its imported library in release archives, then render it from a fresh extraction with a different working directory.
4. **Pilot migration.** Add source-only equivalents alongside the current Tesseract coupons and compare them before switching any generated model or recorded print input. Keep the established constructors as the reference implementation. A second fixture should define a new shape using only ordinary primitives, such as a variable-width shelf rib, to prove the feature works beyond wrappers around built-ins.

## Acceptance gates

| Check | Pass condition |
|---|---|
| Geometry and fit | At 8 mm engagement, compare the two wrappers to direct built-in calls, then compare the complete coupons to the existing references. Check bounds, volume, manifoldness, mating frame origin/axes and screw phase. For equivalent meshes compare symmetric-difference volume within the existing geometry tier’s tolerance. Change engagement to a second valid value and repeat the direct-call comparison. The earlier physical fit is evidence for the original dimensions. |
| Scope and errors | Forward references, nested calls, independent instances and a diamond import succeed. Invalid arity, duplicate names, inaccessible exports, cycles, missing files, invalid thread dimensions and over-budget expansion produce deterministic source diagnostics. A same-named constant in the caller leaves library geometry unchanged. |
| End-to-end dependencies | Edit only an imported library in an unsaved VS Code buffer. Validation observes the change, navigation opens the declaration, correction clears the error, and saving updates an assembly’s plan or bed and dependency hashes. A warm build agrees with a clean build. |
| Compatibility and packaging | Existing import-free models retain their results across all syntax modes. The installed CLI renders the bundled importing example outside the checkout. Expanded `words` output renders equivalently on its own. A built-in-only part still runs with just the executable. |

The first review decision is whether numeric-only parameters, explicit exports and relative qualified imports cover the intended reuse. The Tesseract pair tests shared engineering dimensions and frames. The shelf rib tests whether authoring a new primitive-shaped component feels as direct as using an existing one.
