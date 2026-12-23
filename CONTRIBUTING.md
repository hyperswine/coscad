# Contributing to CoScad

CoScad 2.0 froze the language, the command line and the public Haskell API
([release criteria](docs/2026-12-14-V2-RELEASE-CRITERIA.md)). The rule for changes after that:

## 1. Start with an issue

Every change starts as a GitHub issue. Use one of the two templates:

- **Bug report** for something wrong: a crash, a wrong answer, an error that should not happen.
- **Feature or change proposal** for something new or different.

Discuss the issue before you write the change. A pull request should say `Closes #N`.

## 2. Additions in 2.x, breaking changes in 3.0

In 2.x, these can land:

- a new construct, command, option, analysis, JSON field, module or function;
- a fix that makes a wrong answer right;
- a change that only affects speed or output quality.

Some changes alter what an existing file, script or program does. Examples:

- renaming or removing a spelling, command, option or exported name;
- changing a default or an exit status.

Such a change is labelled `breaking` and waits for 3.0. Both spellings, the glyphs and the
words, are part of the language and stay equal.

Whether a change is an addition or a break is decided by the API itself, not by how it
looks: adding a field to an exported record breaks code that builds it. [RELEASE.md](RELEASE.md)
says how to keep such a change additive, how to commit changes (one per commit, naming the
issue) and which version bump the release check expects.

## 3. Intent pages link their issue

A change to the language, the CLI or the API gets a dated page,
`docs/YYYY-MM-DD-NAME-INTENT.md`. The page:

- links the issue it answers in its first paragraph;
- says why this design was chosen over the alternatives;
- is added to the index in [docs/README.md](docs/README.md) (`scripts/check-docs.sol` fails
  otherwise).

The same pull request updates [docs/REFERENCE.md](docs/REFERENCE.md), `man/coscad.1` and the
CHANGELOG.

## 4. Building and testing

Use GHC 9.8 and cabal. The dependency set is pinned in `cabal.project.freeze`, and the
geometry kernel is vendored.

```sh
cabal build all
COSCAD_OPENSCAD=none cabal test all          # OpenSCAD is only an optional test oracle
sol scripts/sol-only-check.sol && sol scripts/check-docs.sol
(cd vscode && npm ci && npm test)            # if you touched the extension
```

Sol is the runner from FP-RISC 0.24.0, the version CI pins. Code comments should say *why*
when the reason isn't obvious.

## 5. Suggested labels

These labels are not created yet. A maintainer adds them in the repository settings.

| Label | Use |
|---|---|
| `bug` | something is wrong |
| `proposal` | a feature or change proposal |
| `needs-triage` | new, not yet looked at |
| `breaking` | changes existing behaviour; 3.0 only |
| `language` | `.coscad` / `.assemble` syntax or meaning |
| `cli` | commands, options, exit status |
| `api` | the public Haskell library |
| `analysis` | stress and the `analyze` reports |
| `manufacturing` | `design`, `next`, `plan`, `check` |
| `vscode` | the editor extension |
| `release` | packaging, Homebrew, release workflow |
| `docs` | documentation only |
| `good first issue` | small and well specified |

## Licence

Contributions are under the MIT licence in [LICENSE](LICENSE).
