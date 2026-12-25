// Exercise extension activation and commands with a minimal VS Code host.
const assert=require('assert/strict'), Module=require('module'), fs=require('fs'),os=require('os'),path=require('path')
const original=Module._load, commands=new Map(), errors=[], infos=[], terminals=[], notifications=[], checks=[]
const events={}, settings={executableCommand:'test-coscad',compilerDiagnostics:true}
const disposable=()=>({dispose(){}})
const listeners={}
const on=name=>fn=>{(listeners[name]??=[]).push(fn);events[name]=(...args)=>listeners[name].forEach(callback=>callback(...args));return disposable()}
const dir=fs.mkdtempSync(path.join(os.tmpdir(),'coscad-host-'))
const doc=(name,text)=>({uri:{scheme:'file',fsPath:path.join(dir,name)},fileName:path.join(dir,name),languageId:'coscad',isClosed:false,isDirty:true,getText:()=>text,save:async function(){this.isDirty=false;return true}})
const root=doc('root.assemble','part ← part.coscad ×1\nasm = part\n'),part=doc('part.coscad','main = box 1 2 3\n')
const diagnostics=new Map()
const vscode={
 Range:class {constructor(...args){this.args=args}}, Diagnostic:class {constructor(range,message,severity){Object.assign(this,{range,message,severity})}},
 DiagnosticSeverity:{Error:0,Warning:1,Information:2}, ConfigurationTarget:{Workspace:1,Global:2}, StatusBarAlignment:{Left:1},
 Uri:{file:file=>({fsPath:file})}, RelativePattern:class {},
 languages:{createDiagnosticCollection:()=>({set:(uri,ds)=>diagnostics.set(uri.fsPath,ds),delete:uri=>diagnostics.delete(uri.fsPath),dispose(){}})},
 commands:{registerCommand:(id,fn)=>{commands.set(id,fn);return disposable()},executeCommand:async()=>{}},
 workspace:{textDocuments:[root,part],getConfiguration:()=>({get:(key,def)=>settings[key]??def,update:async(k,v)=>{settings[k]=v}}),getWorkspaceFolder:()=>({}),
 createFileSystemWatcher:()=>({onDidCreate:()=>disposable(),onDidChange:()=>disposable(),onDidDelete:()=>disposable(),dispose(){}}),
 onDidOpenTextDocument:on('open'),onDidSaveTextDocument:on('save'),onDidCloseTextDocument:on('close'),onDidChangeTextDocument:on('change'),onDidChangeConfiguration:on('config')},
 window:{activeTextEditor:{document:root},visibleTextEditors:[],onDidChangeVisibleTextEditors:on('visible'),terminals:[],showErrorMessage:async text=>errors.push(text),showInformationMessage:async text=>{infos.push(text)},showWarningMessage:async text=>errors.push(text),
 createStatusBarItem:()=>({show(){},dispose(){}}),showQuickPick:async()=>undefined,
 createTerminal:options=>({creationOptions:options,show(){},sendText:text=>terminals.push(text)})}
}
const capabilities={schema:'coscad.capabilities/1',version:'1.3.0.0',default_backend:'native-experimental',backends:['openscad','native-experimental'],features:['project-buffers','stress','stress-view','image-backends','native-images'],materials:[{name:'pla'}]}
Module._load=function(request,...rest){
 if(request==='vscode') return vscode
 if(request==='vscode-languageclient/node') return {TransportKind:{},LanguageClient:class{start(){return Promise.resolve()}isRunning(){return true}sendNotification(...args){notifications.push(args)}stop(){return Promise.resolve()}}}
 if(request==='child_process') return {execFile:(exe,args,options,callback)=>{
   let input=''; const timer=setTimeout(()=>{
     if(options.signal?.aborted){callback({code:'ABORT_ERR'},'','');return}
     if(args[0]==='--version') callback(null,'coscad 1.3.0.0','')
     else if(args[0]==='capabilities') callback(null,JSON.stringify(capabilities),'')
     else {checks.push({args,input});callback(null,JSON.stringify({schema:'coscad.validate/1',valid:true,diagnostics:[],dependencies:JSON.parse(input).files.map(f=>f.path)}),'')}
   },2)
   return {stdin:{on(){},end:text=>{input=text}}}
 }}
 return original.call(this,request,...rest)
}
const extension=require('./extension')
Module._load=original
const waitUntil=async predicate=>{for(let i=0;i<200;i++){if(predicate())return;await new Promise(r=>setTimeout(r,5))}throw new Error('host test timed out')}
async function run(){
 const context={subscriptions:[],asAbsolutePath:f=>path.join(__dirname,f)}
 try{
  extension.activate(context)
  await commands.get('coscad.toggleShapeVisuals')()
  assert.equal(settings.shapeVisuals, 'off')
  await commands.get('coscad.toggleShapeVisuals')()
  assert.equal(settings.shapeVisuals, 'inline')
  await waitUntil(()=>checks.length>=2)
  const check=checks.find(c=>c.args.at(-1)===root.fileName)
  assert(check.args.includes('--project-stdin'))
  assert.equal(JSON.parse(check.input).files.length,2,'compiler receives both unsaved documents')
  assert(notifications.some(n=>n[0]==='coscad/compilerCapabilities' && n[1]?.materials[0].name==='pla'))
  part.save=async()=>false
  await commands.get('coscad.next')()
  assert.equal(terminals.length,0,'failed dependency save blocks manufacturing')
  part.save=async function(){this.isDirty=false;return true}
  await commands.get('coscad.next')()
  assert.match(terminals.at(-1),/ next \S*root\.assemble$/,'next runs the assembly with no backend flag')
  assert(!part.isDirty)
  await commands.get('coscad.planPng')()
  assert.match(terminals.at(-1),/ plan --png \S*root\.assemble$/)
  vscode.window.activeTextEditor.document=part
  await commands.get('coscad.stress')()
  assert.match(terminals.at(-1),/stress \S*part\.coscad --full --view$/)
  assert(!terminals.some(t=>t.includes('--backend')),'2.0 removed --backend; the extension never passes it')
  // the viewer flags need a compiler with the stress viewer: one with stress alone is told so, not run
  capabilities.features=capabilities.features.filter(f=>f!=='stress-view')
  settings.executableCommand='no-viewer-coscad';events.config({affectsConfiguration:()=>true})
  const beforeViewer=terminals.length, errorsBeforeViewer=errors.length
  await commands.get('coscad.stress')()
  assert.equal(terminals.length,beforeViewer,'stress --view is not sent to a compiler without the viewer')
  assert(errors.slice(errorsBeforeViewer).some(text=>/stress viewer page/.test(text)),'the refusal names the viewer')
  capabilities.features=[...capabilities.features,'stress-view']
  settings.executableCommand='viewer-coscad';events.config({affectsConfiguration:()=>true})
  await commands.get('coscad.stress')()
  assert.equal(terminals.length,beforeViewer+1,'with the viewer back, stress runs again')
  // Open Stress View is for parts: on an assembly it explains that there is no page, and looks for none
  vscode.window.activeTextEditor.document=root
  const infosBefore=infos.length
  await commands.get('coscad.openStressView')()
  assert(infos.slice(infosBefore).some(text=>/Assembly stress writes its results as JSON only/.test(text)))
  vscode.window.activeTextEditor.document=part
  // the 2.0 command words need a 2.0 compiler: a 1.x one would read them as file names
  const before1x=terminals.length
  await commands.get('coscad.runmain')()
  assert.equal(terminals.length,before1x,'export --openscad is not sent to a 1.x compiler')
  assert(errors.some(e=>e.includes('needs CoScad 2.0')))
  capabilities.version='2.0.0.0';capabilities.features=[...capabilities.features,'design-command','export-openscad','analyze-group']
  settings.executableCommand='v2-coscad';events.config({affectsConfiguration:()=>true})
  await commands.get('coscad.runmain')()
  assert.match(terminals.at(-1),/ export --openscad \S*part\.coscad$/)
  vscode.window.activeTextEditor.document=root
  await commands.get('coscad.design')()
  assert.match(terminals.at(-1),/ design \S*root\.assemble$/)
  // a compiler whose capabilities lack the 1.x backends fields still counts
  delete capabilities.backends;delete capabilities.default_backend
  settings.executableCommand='no-backends-coscad';events.config({affectsConfiguration:()=>true})
  await commands.get('coscad.design')()
  assert.match(terminals.at(-1),/ design \S*root\.assemble$/)
  const n=checks.length;settings.compilerDiagnostics=false;events.config({affectsConfiguration:()=>true})
  await new Promise(r=>setTimeout(r,30))
  assert.equal(checks.length,n,'disabled diagnostics launch no new validations')
  console.log('Extension host integration passed (project stdin, capabilities, dependent saves, stress and its viewer guard, design and export commands, configuration changes)')
 } finally {await extension.deactivate();context.subscriptions.forEach(d=>d.dispose());fs.rmSync(dir,{recursive:true,force:true})}
}
run().catch(e=>{console.error(e);process.exitCode=1})
