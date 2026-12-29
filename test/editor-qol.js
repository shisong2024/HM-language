// Run the actual extension callbacks without starting a VS Code window.
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const vm = require('node:vm');
const events = require('node:events');
const stream = require('node:stream');
const file = path.resolve(__dirname, '../editor/vscode-interp/extension.js');
const results = [];
const pending = [];
const vscode = {
  languages: { createDiagnosticCollection: () => ({ set: (_, ds) => results.push(ds), dispose() {} }) },
  DiagnosticSeverity: { Warning: 1, Error: 0 },
  Range: class {},
  MarkdownString: class {
    value = '';
    appendMarkdown(s) { this.value += s; }
    appendCodeblock(s) { this.value += s; }
  },
  Hover: class { constructor(md) { this.value = md.value; } },
  Diagnostic: class { constructor(r, message) { this.message = message; } },
  Uri: { file: fsPath => ({ fsPath }) },
  workspace: {
    getConfiguration: () => ({ get: (_, fallback) => fallback }),
    getWorkspaceFolder: () => ({uri: {fsPath: path.resolve(__dirname, '..')}})
  }
};
const ctx = {
  module: {}, setTimeout, clearTimeout, process,
  // Force workspace fallback even if a parent checkout happens to have a Prelude.
  require: name => name === 'vscode' ? vscode : name === 'fs' ? {
    ...fs, existsSync: p => !['prelude.itr', 'prelude.txt'].includes(path.basename(p)) && fs.existsSync(p)
  } : require(name)
};
vm.runInNewContext(fs.readFileSync(file, 'utf8') +
  '\nmodule.exports.test = {runCheck, provideHover, display, check, schedule, serverFor, swap: f => { runCheck = f; }, mock: f => { cp.spawn = f; }};', ctx);
const { provideHover, display, check, schedule, serverFor, swap, mock } = ctx.module.exports.test;
const doc = { getWordRangeAtPosition: () => null, version: 1, getText: () => '', languageId: 'interp',
  uri: { scheme: 'file', fsPath: file, toString: () => 'test' } };
const reply = msg => ({ diagnostics: [{ sl:1, sc:1, el:1, ec:2, msg, code:'E0301' }] });

(async () => {
  swap(() => new Promise(resolve => pending.push(resolve)));
  const old = check(doc, false);
  doc.version++;
  const next = check(doc, false);
  assert.equal(check(doc, false), next);
  pending[1](reply('fresh'));
  await next;
  pending[0](reply('stale'));
  assert.equal(await old, null);
  assert.equal(results.length, 1);
  assert.equal(results[0][0].code, 'E0301');
  assert.equal(results[0][0].message, 'fresh');
  const closing = check(doc, true);
  doc.isClosed = true;
  pending[2](reply('closed'));
  assert.equal(await closing, null);
  doc.isClosed = false;
  swap(async () => null);
  await check(doc, true);
  assert.equal(results.at(-1)[0].code, 'E0901');
  let edits = 0;
  swap(async () => { edits++; return reply('edit'); });
  schedule(doc); schedule(doc);
  await new Promise(resolve => setTimeout(resolve, 520));
  assert.equal(edits, 1);
  doc.lineAt = () => ({text: 'map map'});
  const pos = {line: 0, character: 0};
  const symbol = {name:'map', t:'raw', display:'f a', full:'forall f a. f a',
    slots:[{name:'show0', type:'Show a', automatic:true}]};
  assert.equal(display(symbol, 'full'), symbol.full);
  assert.equal(display(symbol, 'debug'), symbol.t);
  const loc = {sl:1, sc:1, el:1, ec:4};
  swap(async () => ({version:2, diagnostics:[], symbols:[symbol],
    types:[{...loc, t:'Int', symbol:null}, {...loc, sc:5, ec:8, t:'Int', symbol:'map'}],
    resolutions:[{...loc, sc:5, ec:8, selected:'showList', required:'Show [Int]',
      children:[{selected:'showInt', required:'Show Int'}]}]}));
  doc.version++;
  assert.doesNotMatch((await provideHover(doc, pos)).value, /show0|f a/);
  assert.equal(await provideHover(doc, {...pos, character:3}), null);
  const hover = await provideHover(doc, {...pos, character:4});
  assert.match(hover.value, /f a.*show0.*showList.*showInt/s);
  let line = 'import Container.Abilities (Container) unqualified;';
  doc.lineAt = () => ({text: line});
  doc.getWordRangeAtPosition = pos => {
    const m = Array.from(line.matchAll(/\w+/g)).find(m =>
      m.index <= pos.character && pos.character < m.index + m[0].length);
    return m && { start: {character: m.index}, word: m[0] };
  };
  doc.getText = range => range ? range.word : line;
  const hoverAt = character => provideHover(doc, {...pos, character});
  swap(async () => ({version:2, diagnostics:[], symbols:[
    {name:'Container', t:'dictionary'}, {name:'Container.Abilities', t:'wrong'}]}));
  doc.version++;
  assert.equal(await hoverAt(7), null);
  assert.equal(await hoverAt(18), null);
  assert.match((await hoverAt(line.lastIndexOf('Container'))).value, /dictionary/);
  line = 'data T a = T a;';
  swap(async () => ({version:2, diagnostics:[], symbols:[{name:'T', t:'a -> T a'}],
    kinds:[{sl:1, sc:6, el:1, ec:7, name:'T', kind:'Type -> Type'}]}));
  doc.version++;
  assert.match((await hoverAt(5)).value, /Kind.*T : Type -> Type/s);
  assert.match((await hoverAt(11)).value, /a -> T a/);
  line = 'F 1 :: F Int';
  swap(async () => ({version:2, diagnostics:[], symbols:[{name:'F', t:'a -> F a'}],
    types:[{sl:1, sc:1, el:1, ec:13, t:'F Int'}],
    kinds:[{sl:1, sc:8, el:1, ec:9, name:'F', kind:'Type -> Type'}]}));
  doc.version++;
  assert.match((await hoverAt(7)).value, /Kind.*F : Type -> Type/s);
  assert.doesNotMatch((await hoverAt(0)).value, /Kind/);
  mock(() => Object.assign(new events.EventEmitter(), {
    stdin: new stream.PassThrough(), stdout: new stream.PassThrough(),
    stderr: new stream.PassThrough(), exitCode: null, kill() { this.killed = true; }
  }));
  const first = serverFor('one');
  assert.notEqual(serverFor('two'), first);
  assert.equal(serverFor('one'), first);
  const root = path.resolve(__dirname, '..');
  const server = serverFor(root);
  const dirty = ctx.module.exports.test.runCheck(path.join(__dirname, 'probe.itr'), '未保存', true);
  const target = server.proc.stdin.read().toString().trim();
  assert.equal(path.dirname(target), __dirname);
  assert.equal(fs.readFileSync(target, 'utf8'), '未保存');
  const bytes = Buffer.from('{"msg":"中文"}\n');
  server.proc.stdout.write(bytes.subarray(0, 10));
  server.proc.stdout.write(bytes.subarray(10));
  assert.equal((await dirty).msg, '中文');
  assert.equal(fs.existsSync(target), false);
  ctx.module.exports.deactivate();
  assert.equal(first.proc.killed, true);
  console.log('PASS editor request order, deduplication, close, error, debounce, separate roots, hover, dirty buffer, UTF-8');
})().catch(e => { console.error(e); process.exitCode = 1; });
