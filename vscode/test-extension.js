// Tests parseCompilerErrors and the compiler probe helpers without VS Code:
// stub the `vscode` module.
const assert = require('assert/strict')
const Module = require('module')
const originalLoad = Module._load
Module._load = function (request, ...rest) {
  if (request === 'vscode') {
    return {
      Range: class { constructor(l0, c0, l1, c1) { Object.assign(this, { start: { line: l0, character: c0 }, end: { line: l1, character: c1 } }) } },
      Diagnostic: class { constructor(range, message, severity) { Object.assign(this, { range, message, severity }) } },
      DiagnosticSeverity: { Error: 0, Warning: 1, Information: 2 }
    }
  }
  if (request === 'vscode-languageclient/node') return { LanguageClient: class {}, TransportKind: {} }
  return originalLoad.call(this, request, ...rest)
}
const { parseCompilerErrors, diagnosticsFromJson, analysisLines, parseVersion, versionAtLeast, splitCommand, stressHtmlCandidates } = require('./extension')

// compiler 1.1: reason on the position line, excerpt after it
const block = `Error: /tmp/x/part.coscad:3:14: unexpected "▼ 3"; expecting a shape (glyph or word), a variable, or '(' or a transform
  |
3 | main = ● 5 ⊕ ▼ 3
  |              ^^^
`
let d = parseCompilerErrors(block, '/tmp/x/part.coscad')
assert.equal(d.length, 1)
assert.deepEqual([d[0].range.start.line, d[0].range.start.character], [2, 13])
assert.match(d[0].message, /^unexpected "▼ 3"; expecting a shape/)

// pre-1.1 layout (reason after the excerpt) still parses
const legacy = `Error: /tmp/x/part.coscad:3:14:
  |
3 | main = ● 5 ⊕ ▼ 3
  |              ^^^
unexpected "▼ 3"
expecting a shape
`
d = parseCompilerErrors(legacy, '/tmp/x/part.coscad')
assert.equal(d.length, 1)
assert.match(d[0].message, /^unexpected "▼ 3" expecting a shape/)

const inline = `Error: /tmp/x/part.coscad:2:8: in 'hole': cannot extrude a 3D solid: ⮕ / extrude needs a 2D profile\n`
d = parseCompilerErrors(inline, '/tmp/x/part.coscad')
assert.equal(d.length, 1)
assert.deepEqual([d[0].range.start.line, d[0].range.start.character], [1, 7])
assert.equal(d[0].message, "in 'hole': cannot extrude a 3D solid: ⮕ / extrude needs a 2D profile")

const two = `Error: /tmp/x/part.coscad:1:5: unexpected '▼'
  |
1 | a = ▼
  |     ^
Error: /tmp/x/part.coscad:4:9: unexpected end of input
  |
4 | main = (● 1
  |         ^
`
d = parseCompilerErrors(two, '/tmp/x/part.coscad')
assert.equal(d.length, 2)
assert.equal(d[1].range.start.line, 3)
assert.equal(d[1].message, 'unexpected end of input')

const circular = `Error: circular dependency: these definitions refer to each other and can never be resolved:
  a  (/tmp/x/part.coscad:1:5)
  b  (/tmp/x/part.coscad:2:5)
`
d = parseCompilerErrors(circular, '/tmp/x/part.coscad')
assert.equal(d.length, 1)
assert.equal(d[0].range.start.line, 0)
assert.match(d[0].message, /circular dependency.*a {2}\(\/tmp\/x\/part.coscad:1:5\)/)

// referenced part: shown at the top of the assembly with its own position
d = parseCompilerErrors('Error: /tmp/parts/b.coscad:7:9: unknown frame', '/tmp/test.assemble')
assert.equal(d.length, 1)
assert.equal(d[0].range.start.line, 0)
assert.match(d[0].message, /b.coscad:7:9: unknown frame/)
d = parseCompilerErrors('Error: /other/part.coscad:7:9: invalid solid', '/tmp/part.coscad')
assert.equal(d[0].range.start.line, 0)
assert.match(d[0].message, /other\/part.coscad:7:9/)

// fastener errors carry the assembly's own position (compiler 1.1)
d = parseCompilerErrors('Error: /tmp/test.assemble:8:1: fastener: head seat and host hole frames must be coaxial', '/tmp/test.assemble')
assert.equal(d.length, 1)
assert.equal(d[0].range.start.line, 7)
assert.match(d[0].message, /^fastener: .*must be coaxial/)

// design errors (exit 2) and file-level errors
d = parseCompilerErrors('Error: /tmp/test.assemble: design: screws collide: M5x10 into railA (top @ 360 mm) and M5x10 into railA share the same spot\n', '/tmp/test.assemble')
assert.equal(d.length, 1)
assert.equal(d[0].range.start.line, 0)
assert.match(d[0].message, /^design: screws collide/)
d = parseCompilerErrors('Error: /tmp/gone.coscad: part file not found (referenced from test.assemble)\n', '/tmp/test.assemble')
assert.equal(d.length, 1)
assert.match(d[0].message, /^\/tmp\/gone.coscad: part file not found/)

// a leading blank line or stray output must not hide the diagnostic
d = parseCompilerErrors('\n\nError: /tmp/x/part.coscad:2:8: in \'hole\': bad\n', '/tmp/x/part.coscad')
assert.equal(d.length, 1)
assert.equal(d[0].range.start.line, 1)
assert.deepEqual(parseCompilerErrors('', '/tmp/x/part.coscad'), [])

// a constraint loop conflict (exit 2): one diagnostic on the closing mate; the note lines are not separate errors
d = parseCompilerErrors(`Error: /tmp/ring.assemble:17:1: conflicting assembly constraints: the loop l1 l8 l2 does not close at 'l5' (position residual 2.0e-6 mm, orientation residual 0.0); check fixed poses, mating frames, roll and gap. Any of its 3 constraints may be the wrong one:
  note: /tmp/ring.assemble:10:1: mate l2 @a l1 @b
  note: /tmp/ring.assemble:16:1: mate l8 @a l7 @b
  note: /tmp/ring.assemble:17:1: mate l1 @a l8 @b
`, '/tmp/ring.assemble')
assert.equal(d.length, 1)
assert.equal(d[0].range.start.line, 16)
assert.match(d[0].message, /conflicting assembly constraints.*Any of its 3 constraints/)

// warnings: positioned, with Warning severity, alongside errors
d = parseCompilerErrors("Warning: /tmp/x/part.coscad:3:6: 'at top' is taken on a part turned by a non-right angle\n", '/tmp/x/part.coscad')
assert.equal(d.length, 1)
assert.equal(d[0].severity, 1)
assert.deepEqual([d[0].range.start.line, d[0].range.start.character], [2, 5])
assert.match(d[0].message, /^'at top' is taken on a part turned/)
d = parseCompilerErrors("Warning: /tmp/x/a.assemble:1:1: 'blk' is declared ×3 but asm places it 2 times\nError: /tmp/x/a.assemble:4:9: unknown fastener option 'nutt'\n  |\n4 | fastener M5x10 a b rt nutt=hex\n  |         ^\n", '/tmp/x/a.assemble')
assert.deepEqual(d.map(x => [x.severity, x.range.start.line]), [[1, 0], [0, 3]])
// a warning about a referenced part lands at the top of the assembly, named
d = parseCompilerErrors("Warning: /tmp/x/inner.coscad:5:3: 'at top' is taken on a face that lies wholly inside a cut\n", '/tmp/x/frame.assemble')
assert.equal(d.length, 1)
assert.equal(d[0].severity, 1)
assert.equal(d[0].range.start.line, 0)
assert.match(d[0].message, /^\/tmp\/x\/inner\.coscad:5:3: 'at top'/)
// unpositioned warnings (design-stage notes) keep Warning severity
d = parseCompilerErrors('Warning: post_bot: about 200 mm tall standing on ▽bot\n', '/tmp/x/tall.assemble')
assert.deepEqual(d.map(x => x.severity), [1])

// `coscad validate --json` documents
const doc = diags => JSON.stringify({ schema: 'coscad.validate/1', file: '/tmp/x/part.coscad', valid: false, exit: 1, diagnostics: diags })
d = diagnosticsFromJson(doc([
  { severity: 'warning', file: '/tmp/x/part.coscad', line: 3, column: 6, message: "'at top' is taken on a part turned", excerpt: [] },
  { severity: 'error', file: '/tmp/x/part.coscad', line: 1, column: 18, message: "unexpected 'j'", excerpt: ['  |', '1 | main', '  | ^'] },
  { severity: 'error', file: '/tmp/x/part.coscad', line: null, column: null, message: 'design: screws collide', excerpt: [] },
  { severity: 'warning', file: '/tmp/x/inner.coscad', line: 5, column: 3, message: 'floats', excerpt: [] },
  { severity: 'note', file: null, line: null, column: null, message: 'step images use the preview', excerpt: [] }
]), '/tmp/x/part.coscad')
assert.deepEqual(d.map(x => [x.severity, x.range.start.line, x.range.start.character]), [[1, 2, 5], [0, 0, 17], [0, 0, 0], [1, 0, 0], [2, 0, 0]])
assert.equal(d[1].message, "unexpected 'j'")
assert.equal(d[2].message, 'design: screws collide')
assert.equal(d[3].message, '/tmp/x/inner.coscad:5:3: floats')
assert.equal(d[4].message, 'step images use the preview')
assert.deepEqual(diagnosticsFromJson(doc([]), '/tmp/x/part.coscad'), [])
// not that document (an older compiler printing usage text): null, so the text path is used
assert.equal(diagnosticsFromJson('Error: validate needs one .coscad or .assemble file\n', '/tmp/x/part.coscad'), null)
assert.equal(diagnosticsFromJson(JSON.stringify({ schema: 'other/1', diagnostics: [] }), '/tmp/x/part.coscad'), null)

// analysis directives the language server owns when the compiler predates them
assert.deepEqual([...analysisLines('main = box 1 2 3\nsupport bot\nload @tip 0 0 -20\nstress material=pla\n')], [1, 2, 3])
assert.deepEqual([...analysisLines('support = box 1 2 3\nload = box 1 1 1\nstress = 2\n')], [])
assert.deepEqual([...analysisLines('main = box 1 2 3\nsupport bot\ncase close\nload top 0 0 -1\ncase = 2\n')], [1, 2, 3])
assert.deepEqual([...analysisLines('// support bot\nsupport\t@foot bot   // clamp\n  stress  safety=2\n')], [1, 2])
// a compiler older than support/load/stress reports a false error on those
// lines; the language server keeps the verdict there
const stale = doc([
  { severity: 'error', file: '/tmp/x/part.coscad', line: 2, column: 9, message: "unexpected 'b'; expecting '='", excerpt: [] },
  { severity: 'error', file: '/tmp/x/part.coscad', line: 1, column: 8, message: "unexpected '▼'", excerpt: [] }
])
d = diagnosticsFromJson(stale, '/tmp/x/part.coscad', analysisLines('main = ▼\nsupport bot\n'))
assert.deepEqual(d.map(x => [x.range.start.line, x.message]), [[0, "unexpected '▼'"]])
// every diagnostic survives when the compiler understands the directives
d = diagnosticsFromJson(stale, '/tmp/x/part.coscad', new Set())
assert.equal(d.length, 2)

// version probe helpers
assert.deepEqual(parseVersion('coscad 1.1.0.0\n'), [1, 1, 0, 0])
assert.equal(parseVersion('Error: expected a .coscad file, got --version'), null)
assert.equal(versionAtLeast([1, 2, 0, 0], [1, 2, 0, 0]), true)
assert.equal(versionAtLeast([1, 1, 9, 9], [1, 2, 0, 0]), false)
assert.equal(versionAtLeast([1, 3], [1, 2, 0, 0]), true)
assert.deepEqual(splitCommand('cabal run coscad --'), ['cabal', 'run', 'coscad', '--'])
assert.deepEqual(splitCommand('"/Applications/My Tools/coscad"'), ['/Applications/My Tools/coscad'])
assert.deepEqual(stressHtmlCandidates('/tmp/x/bracket.coscad'), [
  '/tmp/x/bracket_stress.html',
  '/tmp/x/bracket-stress.html',
  '/tmp/x/bracket_bonded_stress.html'
])

console.log('All extension tests passed')
