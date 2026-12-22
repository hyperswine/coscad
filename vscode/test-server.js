// Exercise the actual stdio server, including UTF-16 ranges and cross-file frames.
const assert = require('assert/strict')
const {spawn} = require('child_process')
const fs = require('fs'), os = require('os'), path = require('path')
const {pathToFileURL} = require('url')
const {createMessageConnection, StreamMessageReader, StreamMessageWriter} = require('vscode-jsonrpc/node')

async function run() {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'coscad-lsp-protocol-'))
  const child = spawn(process.execPath, [path.join(__dirname,'coscad-lsp-server.js'),'--stdio'], {stdio:['pipe','pipe','pipe']})
  child.stdin.on('error', () => {}) // EPIPE after the server exits on `exit`
  let stderr = ''; child.stderr.on('data', chunk => stderr += chunk)
  const connection = createMessageConnection(new StreamMessageReader(child.stdout),new StreamMessageWriter(child.stdin))
  const timeout = setTimeout(() => { child.kill(); throw new Error('LSP protocol timeout: '+stderr) },15000)
  // the latest diagnostics the server published, per URI, and waiters for the next ones
  const published = new Map(), waiting = new Map()
  connection.onNotification('textDocument/publishDiagnostics', p => {
    published.set(p.uri, p.diagnostics)
    const w = waiting.get(p.uri); if (w) { waiting.delete(p.uri); w(p.diagnostics) }
  })
  const nextDiagnostics = uri => new Promise(resolve => waiting.set(uri, resolve))
  connection.listen()
  try {
    const init = await connection.sendRequest('initialize',{processId:process.pid,rootUri:pathToFileURL(dir).href,capabilities:{}})
    assert(init.capabilities.hoverProvider)
    assert(init.capabilities.completionProvider.triggerCharacters.includes('@'))
    connection.sendNotification('initialized',{})
    connection.sendNotification('$/setTrace',{value:'off'})
    const plateFile = path.resolve(__dirname, "../models/sg90-lift/edge/quad/plate.coscad")
    const plateUri = pathToFileURL(plateFile).href
    const plateDiagnostics = nextDiagnostics(plateUri)
    connection.sendNotification("textDocument/didOpen", {textDocument: {uri: plateUri, languageId: "coscad", version: 1, text: fs.readFileSync(plateFile, "utf8")}})
    assert.deepEqual(await plateDiagnostics, [])

    const part = 'main = box 20 30 4 |> frame socket top top bak\n'
    const file = path.join(dir,'part.coscad'),uri=pathToFileURL(file).href
    fs.writeFileSync(file,part)
    connection.sendNotification('textDocument/didOpen',{textDocument:{uri,languageId:'coscad',version:1,text:part}})
    const at = (text, needle,delta=0) => { const before=text.slice(0,text.indexOf(needle)+delta);const lines=before.split('\n');return {line:lines.length-1,character:lines.at(-1).length} }
    const hover = (uri,text,needle,delta=0)=>connection.sendRequest('textDocument/hover',{textDocument:{uri},position:at(text,needle,delta)})
    assert.match((await hover(uri,part,'=')).contents.value,/Solid3D/)
    assert.match((await hover(uri,part,'20')).contents.value,/Number/)
    const shapeUri = pathToFileURL(path.join(dir, 'shape.coscad')).href
    const shape = 'rib = shape (span) box span 2 2\nmain = let piece (rib 8) (piece |> chamfer top+rt 1)\n'
    const ready = nextDiagnostics(shapeUri)
    connection.sendNotification('textDocument/didOpen', {textDocument:{uri:shapeUri,languageId:'coscad',version:1,text:shape}})
    assert.deepEqual(await ready, [])
    const requestAt = (request, needle) => connection.sendRequest('textDocument/'+request,
      {textDocument:{uri:shapeUri},position:at(shape,needle,1)})
    for (const [use, definition, role] of [['span 2','span)','Shape parameter'], ['rib 8','rib =','rib span'], ['piece |>','piece (','Local shape']]) {
      assert.match((await hover(shapeUri,shape,use,1)).contents.value,new RegExp(role))
      assert.deepEqual((await requestAt('definition',use)).range.start,at(shape,definition))
    }
    const inside = await requestAt('completion','span 2')
    assert(inside.some(c=>c.label==='span'))
    const outside = await requestAt('completion','piece |>')
    assert(!outside.some(c=>c.label==='span'))
    assert(outside.some(c=>c.label==='rib' && c.detail==='rib span'))
    assert(outside.some(c=>c.label==='piece'))
    const changed = nextDiagnostics(shapeUri)
    connection.sendNotification('textDocument/didChange',{textDocument:{uri:shapeUri,version:2},
      contentChanges:[{text:shape.replace('shape (span)','shape (length)')}]})
    assert((await changed).some(d=>d.message.includes('span')))
    assert.equal(await requestAt('definition','span 2'),null)
    const assembly='base ← part.coscad ×1\nchild ← part.coscad ×1\nfixed base\nmate child @socket base @socket roll=90 gap=0\n'
    const asmUri=pathToFileURL(path.join(dir,'test.assemble')).href
    connection.sendNotification('textDocument/didOpen',{textDocument:{uri:asmUri,languageId:'coscad',version:1,text:assembly}})
    assert.match((await hover(asmUri,assembly,'@socket')).contents.value,/Mating frame/)
    assert.match((await hover(asmUri,assembly,'90')).contents.value,/degrees/)
    const definition=await connection.sendRequest('textDocument/definition',{textDocument:{uri:asmUri},position:at(assembly,'@socket',2)})
    assert.equal(definition.uri,uri)
    assert.equal(definition.range.start.character,part.indexOf('socket'))
    const completion=await connection.sendRequest('textDocument/completion',{textDocument:{uri:asmUri},position:at(assembly,'@socket',3)})
    const frame=completion.find(c=>c.label==='@socket')
    assert(frame)
    assert.equal(frame.textEdit.newText,'@socket')
    assert.equal(frame.textEdit.range.start.character,assembly.split('\n')[3].indexOf('@'))
    assert.equal(frame.textEdit.range.end.character,frame.textEdit.range.start.character+3)
    const semantic=await connection.sendRequest('textDocument/semanticTokens/full',{textDocument:{uri:asmUri}})
    assert(semantic.data.length>0 && semantic.data.length%5===0)
    // An unsaved part change must be visible to cross-file hover/definition.
    const revised=part.replace('socket','updated')
    connection.sendNotification('textDocument/didChange',{textDocument:{uri,version:2},contentChanges:[{text:revised}]})
    const revisedAsm=assembly.replaceAll('@socket','@updated')
    connection.sendNotification('textDocument/didChange',{textDocument:{uri:asmUri,version:2},contentChanges:[{text:revisedAsm}]})
    assert.match((await hover(asmUri,revisedAsm,'@updated')).contents.value,/Mating frame/)
    const updated=await connection.sendRequest('textDocument/definition',{textDocument:{uri:asmUri},position:at(revisedAsm,'@updated',2)})
    assert.equal(updated.uri,uri)
    const headFile=path.join(dir,'head.coscad'),headUri=pathToFileURL(headFile).href
    const headPart='main = box 20 20 4 |> frame head top top bak\n'
    fs.writeFileSync(headFile,headPart)
    const hw='base ← part.coscad ×1 preload=hand\nchild ← head.coscad ×1\nasm = base ⊕ child\nfastener M4x12 child base @updated seat=@head nut=hex pocket=@updated\n'
    connection.sendNotification('textDocument/didChange',{textDocument:{uri:asmUri,version:3},contentChanges:[{text:hw}]})
    for(const [needle,target,delta] of [['@updated',uri,2],['@head',headUri,2],['pocket=@updated',uri,9]]) {
      const def=await connection.sendRequest('textDocument/definition',{textDocument:{uri:asmUri},position:at(hw,needle,delta)})
      assert.equal(def.uri,target,needle)
    }
    assert.match((await hover(asmUri,hw,'seat=@head',6)).contents.value,/head.coscad/)
    const seats=await connection.sendRequest('textDocument/completion',{textDocument:{uri:asmUri},position:at(hw,'seat=@head',8)})
    assert(seats.some(c=>c.label==='@head'))
    assert(!seats.some(c=>c.label==='@updated'))
    // The compiler owns diagnostics while the extension says so: the server's
    // parser then publishes none, and resumes when switched back.
    const brokenUri = pathToFileURL(path.join(dir,'broken.coscad')).href
    let next = nextDiagnostics(brokenUri)
    connection.sendNotification('textDocument/didOpen',{textDocument:{uri:brokenUri,languageId:'coscad',version:1,text:'main = box 1 1 1 ⊕\n'}})
    assert((await next).length > 0, 'own diagnostics while the compiler is not live')
    next = nextDiagnostics(brokenUri)
    connection.sendNotification('coscad/compilerDiagnostics',{active:true})
    assert.deepEqual(await next, [], 'cleared once the compiler owns diagnostics')
    next = nextDiagnostics(brokenUri)
    connection.sendNotification('textDocument/didChange',{textDocument:{uri:brokenUri,version:2},contentChanges:[{text:'main = box 1 1 ⊕\n'}]})
    assert.deepEqual(await next, [], 'edits stay quiet while the compiler owns diagnostics')
    next = nextDiagnostics(brokenUri)
    connection.sendNotification('coscad/compilerDiagnostics',{active:false})
    assert((await next).length > 0, 'own diagnostics resume as the fallback')
    const analysis='main = box 10 10 10 |> datum tip top 0 0 0\nsupport bot\nload @tip top 0 0 -20\nstress material=pla safety=2 cell=1\n'
    connection.sendNotification('textDocument/didChange',{textDocument:{uri,version:3},contentChanges:[{text:analysis}]})
    assert.match((await hover(uri,analysis,'support')).contents.value,/clamp/i)
    assert.match((await hover(uri,analysis,'-20',1)).contents.value,/world|newton| N/)
    const materials=await connection.sendRequest('textDocument/completion',{textDocument:{uri},position:at(analysis,'material=pla',10)})
    assert(materials.some(c=>c.label==='pla'))
    const datum=await connection.sendRequest('textDocument/definition',{textDocument:{uri},position:at(analysis,'@tip',2)})
    assert.equal(datum.uri,uri)
    await connection.sendRequest('shutdown',null)
    // The server may close its pipe as soon as it sees `exit`; a write that
    // races that close is not a protocol failure, so wait for the process
    // to end instead of leaving the notification's promise unhandled.
    const exited=new Promise(resolve => child.once('exit', resolve))
    await connection.sendNotification('exit',null).catch(() => {})
    await Promise.race([exited, new Promise(resolve => setTimeout(resolve, 2000))])
    console.log('Stdio LSP integration passed (hover, definitions, completion edits, semantic tokens, unsaved frames, compiler-owned diagnostics)')
  } finally { clearTimeout(timeout); connection.dispose(); child.kill(); fs.rmSync(dir,{recursive:true,force:true}) }
}
run().catch(e=>{console.error(e);process.exitCode=1})
