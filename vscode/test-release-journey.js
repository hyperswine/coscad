// Runs inside a real VS Code extension host against an installed candidate VSIX.
// Supply fresh, source-only assembly directories in COSCAD_JOURNEY_ASSEMBLIES.
const assert = require('node:assert/strict')
const fs = require('node:fs')
const path = require('node:path')
const vscode = require('vscode')

async function until(description, probe, timeout = 60000) {
  const deadline = Date.now() + timeout
  do {
    const value = probe()
    if (value) return value
    await new Promise(resolve => setTimeout(resolve, 250))
  } while (Date.now() < deadline)
  throw new Error('Timed out waiting for ' + description)
}

async function run() {
  const extension = vscode.extensions.getExtension('hyperswine.coscad-lsp')
  assert(extension, 'Install the candidate VSIX first')
  await extension.activate()
  const assemblies = JSON.parse(process.env.COSCAD_JOURNEY_ASSEMBLIES)
  assert(assemblies.length > 0)
  for (const file of assemblies) {
    const base = file.slice(0, -'.assemble'.length)
    const bed = base + '_bed1.stl'
    const plan = base + '_plan.json'
    assert([bed, plan, base + '_step1.png', base + '_manifest.json'].every(f => !fs.existsSync(f)),
      'Use a fresh, source-only fixture')
    const doc = await vscode.workspace.openTextDocument(file)
    const editor = await vscode.window.showTextDocument(doc)
    assert.equal(doc.languageId, 'coscad')
    const original = doc.getText()
    const part = original.match(/←\s+(\S+\.coscad)/u)
    assert(part, 'Fixture must reference a part file')
    const start = part.index + part[0].indexOf(part[1])
    const range = new vscode.Range(doc.positionAt(start), doc.positionAt(start + part[1].length))
    assert(await editor.edit(edit => edit.replace(range, 'missing-journey-part.coscad')))
    const errors = () => vscode.languages.getDiagnostics(doc.uri)
      .filter(diagnostic => diagnostic.severity === vscode.DiagnosticSeverity.Error)
    const missing = await until('missing part diagnostic', () => errors().find(d => d.message.includes('missing-journey-part')))
    console.log('Observed editor diagnostic:', missing.message)
    const fix = new vscode.WorkspaceEdit()
    const missingRange = new vscode.Range(doc.positionAt(start), doc.positionAt(start + 'missing-journey-part.coscad'.length))
    fix.replace(doc.uri, missingRange, part[1])
    assert(await vscode.workspace.applyEdit(fix))
    assert.equal(doc.getText(), original)
    await until('corrected assembly diagnostics', () => errors().length === 0)
    await vscode.commands.executeCommand('coscad.planPng')
    await until('illustrated plan', () => {
      if (!fs.existsSync(base + '_step1.png')) return false
      const {steps, design_errors} = JSON.parse(fs.readFileSync(plan))
      assert.deepEqual(design_errors, [])
      return steps.length > 0 && steps.every((_, i) => {
        const png = base + '_step' + (i + 1) + '.png'
        return fs.existsSync(png) && fs.readFileSync(png).subarray(-8, -4).toString() === 'IEND'
      })
    }, 600000)
    await vscode.window.showTextDocument(doc)
    await vscode.commands.executeCommand('coscad.next')
    await until('bed STL and manifest', () => fs.existsSync(bed) && fs.statSync(bed).size > 84 &&
      fs.existsSync(base + '_manifest.json'), 600000)
    console.log('Verified', file, plan, bed)
  }
}
module.exports = {run}
