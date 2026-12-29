// Interp language extension: keyword completion + type hover + diagnostics.
// Type info comes from `interp --check-types <file>`, which emits one-line JSON:
//   { types:[{sl,sc,el,ec,t}], defs:[{line,name,t}], diagnostics:[{...}] }
// For unsaved buffers we write a temp sibling file (same dir, so imports resolve).
const vscode = require('vscode');
const cp = require('child_process');
const fs = require('fs');
const path = require('path');

const DIAG = vscode.languages.createDiagnosticCollection('interp');

/* ---------------- keyword completion ---------------- */

const CONTROL = ['let', 'in', 'if', 'then', 'else', 'match', 'with',
  'guard', 'do', 'handle', 'return', 'lambda', 'impossible'];
const DECL = ['def', 'data', 'type', 'ability', 'effect',
  'implicit', 'derived', 'forall', 'infix', 'infixl', 'infixr', 'import', 'as',
  'module', 'hiding', 'unqualified'];
const CONSTS = ['true', 'false'];
const BUILTIN_TYPES = ['Int', 'Bool', 'String', 'Float', 'List'];

function completionItem(label, kind, detail) {
  const ci = new vscode.CompletionItem(label, kind);
  ci.detail = detail;
  return ci;
}

function provideCompletionItems() {
  const K = vscode.CompletionItemKind;
  return [
    ...CONTROL.map((k) => completionItem(k, K.Keyword, 'control keyword')),
    ...DECL.map((k) => completionItem(k, K.Keyword, 'declaration keyword')),
    ...CONSTS.map((k) => completionItem(k, K.Constant, 'boolean literal')),
    ...BUILTIN_TYPES.map((k) => completionItem(k, K.TypeParameter, 'builtin type'))
  ];
}

/* ---------------- locating the compiler ---------------- */

function config() {
  return vscode.workspace.getConfiguration('interp');
}

// Walk up from the file to the project root (dir containing utils/prelude.itr).
function findRoot(filePath) {
  let dir = path.dirname(filePath);
  for (let i = 0; i < 64; i++) {
    if (fs.existsSync(path.join(dir, 'utils', 'prelude.itr')) ||
        fs.existsSync(path.join(dir, 'utils', 'prelude.txt'))) return dir;
    const parent = path.dirname(dir);
    if (parent === dir) break;
    dir = parent;
  }
  const wf = vscode.workspace.getWorkspaceFolder(vscode.Uri.file(filePath));
  return wf ? wf.uri.fsPath : path.dirname(filePath);
}

function exePath(root) {
  const configured = (config().get('executable', '') || '').trim();
  if (configured) return configured;
  // 优先问 cabal：optimization: 2 的产物在 .../x/interp/opt/build/... ——
  // 写死旧的非 opt 路径会拿到过期二进制（DN-041/042 之前的行为，签名报错等）。
  try {
    const cabal = process.platform === 'win32' ? 'cabal.exe' : 'cabal';
    const out = cp.execFileSync(cabal, ['list-bin', 'exe:interp'],
      { cwd: root, encoding: 'utf8', stdio: ['ignore', 'pipe', 'ignore'] }).trim();
    if (out && fs.existsSync(out)) return out;
  } catch (e) { /* cabal 不在 PATH 或未配置时退回扫描 */ }
  const rel = path.join('dist-newstyle', 'build', 'x86_64-windows', 'ghc-9.6.7',
    'interp-0.1.0.0', 'x', 'interp');
  const candidates = [
    path.join(root, rel, 'opt', 'build', 'interp', 'interp.exe'),
    path.join(root, rel, 'build', 'interp', 'interp.exe')
  ].filter((c) => fs.existsSync(c));
  if (candidates.length) {
    // 两个都存在时取 mtime 更新的那个（旧路径可能是 optimization 变化前的遗留构建）
    return candidates.sort((a, b) => fs.statSync(b).mtimeMs - fs.statSync(a).mtimeMs)[0];
  }
  return 'interp';
}

/* ---------------- running the checker ---------------- */

let tmpSeq = 0;

// 常驻检查进程（interp --check-server）：stdin 每行一个路径，stdout 每个请求一行 JSON。
// 进程内复用 prelude 与模块缓存（模块按 mtime 失效），保存后的温启动只查目标文件。
// 进程死掉或超时就回退到单次 --check-types。
const servers = new Map();

function stop(st) {
  if (servers.get(st.root) === st) servers.delete(st.root);
  st.pending.splice(0).forEach((p) => { clearTimeout(p.timer); p.resolve(null); });
  if (st.proc.exitCode === null && !st.proc.killed) st.proc.kill();
}

function serverFor(root) {
  const old = servers.get(root);
  if (old && old.proc.exitCode === null) return old;
  const st = {
    proc: cp.spawn(exePath(root), ['--check-server'], { cwd: root, windowsHide: true }),
    root, buf: '', pending: []
  };
  st.proc.stdout.setEncoding('utf8');
  st.proc.stderr.resume();
  st.proc.stdout.on('data', (d) => {
    st.buf += d;
    let i;
    while ((i = st.buf.indexOf('\n')) >= 0) {
      const line = st.buf.slice(0, i);
      st.buf = st.buf.slice(i + 1);
      if (!line.trim().startsWith('{')) continue; // 跳过启动告警等杂音
      const p = st.pending.shift();
      if (p) { clearTimeout(p.timer); p.resolve(line); }
    }
  });
  servers.set(root, st);
  st.proc.on('exit', () => stop(st));
  st.proc.on('error', () => stop(st));
  st.proc.stdin.on('error', () => stop(st));
  return st;
}

function oneShot(root, target) {
  return new Promise((resolve) => {
    cp.execFile(exePath(root), ['--check-types', target],
      { cwd: root, windowsHide: true, timeout: 60000, maxBuffer: 16 << 20 },
      (err, stdout) => {
        const lines = String(stdout || '').split(/\r?\n/).map((l) => l.trim()).filter(Boolean);
        const jsonLine = lines.filter((l) => l.startsWith('{')).pop();
        if (!jsonLine) return resolve(null);
        try { resolve(JSON.parse(jsonLine)); } catch (e) { resolve(null); }
      });
  });
}

// 优先常驻进程；超时/进程死掉就回退单次检查。
function serverCheck(root, target) {
  return new Promise((resolve) => {
    const st = serverFor(root);
    const entry = { resolve: null, timer: null };
    entry.timer = setTimeout(() => {
      const i = st.pending.indexOf(entry);
      if (i >= 0) st.pending.splice(i, 1);
      stop(st);
      resolve(null);
    }, 60000);
    entry.resolve = (line) => resolve(line);
    st.pending.push(entry);
    try { st.proc.stdin.write(target + '\n'); } catch (e) { stop(st); }
  }).then((line) => {
    if (line == null) return oneShot(root, target);
    try { return JSON.parse(line); } catch (e) { return oneShot(root, target); }
  });
}

// text + dirty: when the buffer is unsaved, write a temp sibling so the check
// reflects the buffer (and relative imports still resolve from the same dir).
function runCheck(filePath, text, dirty) {
  const root = findRoot(filePath);
  let target = filePath;
  let tmp = null;
  if (dirty && typeof text === 'string') {
    const name = '.interp-check-' + process.pid + '-' + (tmpSeq++) + '.itr';
    tmp = path.join(path.dirname(filePath), name);
    try { fs.writeFileSync(tmp, text, { encoding: 'utf8', flag: 'wx' }); target = tmp; }
    catch (e) { return Promise.reject(e); }
  }
  return serverCheck(root, target).finally(() => {
    if (tmp) { try { fs.unlinkSync(tmp); } catch (e) { /* ignore */ } }
  });
}

const cache = new Map(); // uri -> { version, promise }

function publishDiagnostics(document, data) {
  if (!data || !Array.isArray(data.diagnostics)) { DIAG.delete(document.uri); return; }
  DIAG.set(document.uri, data.diagnostics.map((d) => {
    const range = new vscode.Range(d.sl - 1, d.sc - 1, d.el - 1, d.ec - 1);
    const diag = new vscode.Diagnostic(range, d.msg || 'type error',
      d.severity === 'warning' ? vscode.DiagnosticSeverity.Warning : vscode.DiagnosticSeverity.Error);
    diag.source = 'interp';
    if (d.code) diag.code = d.code;
    return diag;
  }));
}

// Request identity also protects against close/reopen and forced checks of
// the same version. An outdated reply must not update either hover or Problems.
const timers = new Map();
function check(document, force) {
  if (document.languageId !== 'interp' || document.uri.scheme !== 'file' || document.isClosed)
    return Promise.resolve(null);
  const key = document.uri.toString();
  const version = document.version;
  const old = cache.get(key);
  if (!force && old && old.version === version) return old.promise;
  const entry = { version };
  cache.set(key, entry);
  entry.promise = runCheck(document.uri.fsPath, document.getText(), document.isDirty)
    .catch(() => null).then((data) => {
      if (cache.get(key) !== entry || document.version !== version || document.isClosed) return null;
      if (!data || !Array.isArray(data.diagnostics)) {
        cache.delete(key);
        publishDiagnostics(document, { diagnostics: [{ sl: 1, sc: 1, el: 1, ec: 1,
          code: 'E0901', severity: 'warning',
          msg: 'Interp check failed. Check interp.executable and workspace permissions.' }] });
        return null;
      }
      publishDiagnostics(document, data);
      return data;
    });
  return entry.promise;
}

function cancelTimer(key) {
  clearTimeout(timers.get(key));
  timers.delete(key);
}

function schedule(doc) {
  if (doc.languageId !== 'interp' || doc.uri.scheme !== 'file') return;
  const key = doc.uri.toString();
  cancelTimer(key);
  const delay = config().get('checkDelay', 450);
  if (delay > 0) timers.set(key, setTimeout(() => {
    timers.delete(key);
    check(doc, false);
  }, delay));
}

/* ---------------- hover ---------------- */

// 光标是否落在 `--` 行注释里（跳过字符串内的 `--`）。注释里的词不触发名字 hover：
// 否则注释里提到 `f` 也会弹出 f 的类型；跨多行的表达式 span 也可能把整段注释
// 行“包住”，光靠 span 包含判断挡不住。
function inComment(document, position) {
  const text = document.lineAt(position.line).text;
  const upto = Math.min(position.character, text.length);
  let inStr = false;
  for (let i = 0; i < upto; i++) {
    const ch = text[i];
    if (inStr) {
      if (ch === '\\') i++;
      else if (ch === '"') inStr = false;
    } else if (ch === '"') {
      inStr = true;
    } else if (ch === '-' && text[i + 1] === '-') {
      return true;
    }
  }
  return false;
}

function contains(t, line, col) {
  const s = [t.sl, t.sc];
  const e = [t.el, t.ec];
  const le = (a, b) => a[0] < b[0] || (a[0] === b[0] && a[1] <= b[1]);
  return le(s, [line, col]) && !le(e, [line, col]);
}

function size(t) {
  return (t.el * 100000 + t.ec) - (t.sl * 100000 + t.sc);
}

// Innermost expression span containing the cursor.
function typeAt(types, position) {
  const line = position.line + 1;
  const col = position.character + 1;
  let best = null;
  for (const t of types) {
    if (contains(t, line, col) && (!best || size(t) < size(best))) best = t;
  }
  return best;
}

// Definition-name hover: if the cursor's line is a `def`, and the cursor is on
// the name token, return that definition's scheme (from the `defs` table).
function defAt(document, defs, position) {
  if (!Array.isArray(defs)) return null;
  const lineNo = position.line + 1;
  const lineText = document.lineAt(position.line).text;
  const m = /\bdef\s+([A-Za-z_][A-Za-z0-9_']*|\([^)]*\))/.exec(lineText);
  if (!m) return null;
  const start = m.index + m[0].indexOf(m[1]);
  const end = start + m[1].length;
  const col = position.character;
  if (col < start || col >= end) return null;
  for (const d of defs) {
    if (d.line === lineNo && d.name === m[1].replace(/^\(|\)$/g, "")) {
      return { name: d.name, t: d.t, sl: lineNo, sc: start + 1, el: lineNo, ec: end + 1 };
    }
  }
  return null;
}

function display(item, mode) {
  if (mode === 'debug') return item.t;
  return (mode === 'full' && item.full) || item.display || item.t;
}

function treeLines(ev, prefix = '') {
  const slot = ev.slot ? ev.slot + ' = ' : '';
  const source = ev.source === 'explicit' ? '显式' : '自动';
  return [prefix + slot + ev.selected + ' : ' + ev.required + ' (' + source + ')',
    ...(ev.children || []).flatMap(child => treeLines(child, prefix + '  '))];
}

function hoverFor(item, sym, range, selected) {
  const md = new vscode.MarkdownString();
  const mode = config().get('typeDisplay', 'compact');
  const block = (title, body) => {
    md.appendMarkdown('**' + title + '**\n\n');
    md.appendCodeblock(body, 'interp');
  };
  const type = display(item, mode);
  block('类型', type);
  if (sym && display(sym, mode) !== type) block('定义处类型', display(sym, mode));
  if (sym && sym.slots && sym.slots.length) {
    block('隐式参数', sym.slots.map(s =>
      '@{' + s.name + ' = ...} : ' + s.type + (s.automatic ? ' (自动命名)' : '')).join('\n'));
  }
  if (selected.length) block('此处的实例', selected.flatMap(ev => treeLines(ev)).join('\n'));
  return new vscode.Hover(md, range);
}

function symbolSchemeAt(document, data, position, t) {
  const find = name => (data.symbols || []).find(s => s.name === name) ||
    (data.defs || []).find(s => s.name === name);
  // A null reference is intentional, e.g. a parameter shadowing a global.
  if (t && 'symbol' in t) return t.symbol ? find(t.symbol) : null;
  const range = document.getWordRangeAtPosition(position);
  if (!range) return null;
  const word = document.getText(range);
  // Preserve constructor hovers in declarations without guessing local bindings.
  if (data.version >= 2 && !/^[A-Z]/.test(word)) return null;
  const before = document.lineAt(position.line).text.slice(0, range.start.character);
  // Module paths and aliases share spelling with constructors, but have
  // no value scheme. Keep the actual names in an import list hoverable.
  if (/^\s*(?:import|module)\s+[^()]*$/.test(before)) return null;
  if (/\b(?:data|ability|type)\s+$/.test(before)) return null;
  const alias = /([A-Z][A-Za-z0-9_']*)\.$/.exec(before);
  if (alias) return find(alias[1] + '.' + word);
  return before.endsWith('.') ? null : find(word);
}

async function provideHover(document, position) {
  if (inComment(document, position)) return null;
  const data = await check(document, false);
  if (!data) return null;
  const decl = typeAt(data.kinds || [], position);
  if (decl) {
    const md = new vscode.MarkdownString();
    md.appendMarkdown('**Kind**\n\n');
    md.appendCodeblock(decl.name + ' : ' + decl.kind, 'interp');
    return new vscode.Hover(md, new vscode.Range(decl.sl - 1, decl.sc - 1, decl.el - 1, decl.ec - 1));
  }
  const t = typeAt(data.types || [], position);
  const d = !t && defAt(document, data.defs, position);
  const sym = d ? (data.symbols || []).find(s => s.name === d.name) :
    symbolSchemeAt(document, data, position, t);
  const selected = (data.resolutions || []).filter(r =>
    contains(r, position.line + 1, position.character + 1));
  const loc = t || d || selected[0];
  if (!loc && !sym) return null;
  const range = loc ? new vscode.Range(loc.sl - 1, loc.sc - 1, loc.el - 1, loc.ec - 1)
    : document.getWordRangeAtPosition(position);
  return hoverFor(t || sym || d || { t: loc.required }, sym, range, selected);
}

/* ---------------- activate ---------------- */

function activate(context) {
  context.subscriptions.push(DIAG);
  context.subscriptions.push(
    vscode.languages.registerCompletionItemProvider('interp', { provideCompletionItems }),
    vscode.languages.registerHoverProvider('interp', { provideHover })
  );
  context.subscriptions.push(
    vscode.workspace.onDidChangeTextDocument(({ document }) => schedule(document)),
    vscode.workspace.onDidSaveTextDocument((doc) => {
      cancelTimer(doc.uri.toString());
      // 任一 .itr 保存都可能改变别的文件的 import 结果：整体丢弃结果缓存。
      // 服务端进程内模块缓存按 mtime 失效，不会拿到旧模块。
      if (doc.languageId !== 'interp') return;
      cache.clear();
      const root = findRoot(doc.uri.fsPath);
      if (doc.uri.fsPath === path.join(root, 'utils', 'prelude.itr') && servers.has(root))
        stop(servers.get(root));
      check(doc, true);
    }),
    vscode.workspace.onDidOpenTextDocument((doc) => check(doc, false)),
    vscode.workspace.onDidCloseTextDocument((doc) => {
      cancelTimer(doc.uri.toString());
      cache.delete(doc.uri.toString());
      DIAG.delete(doc.uri);
    })
  );
  vscode.workspace.textDocuments.forEach((doc) => check(doc, false));
}

function deactivate() {
  for (const key of timers.keys()) cancelTimer(key);
  cache.clear();
  for (const st of servers.values()) stop(st);
  DIAG.dispose();
}

module.exports = { activate, deactivate, inComment };
