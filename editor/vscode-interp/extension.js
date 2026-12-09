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
  'implicit', 'infix', 'infixl', 'infixr', 'import', 'as',
  'module', 'hiding', 'unqualified'];
const CONSTS = ['true', 'false'];
const BUILTIN_TYPES = ['Int', 'Bool', 'String', 'Float'];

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
  const wf = vscode.workspace.workspaceFolders;
  return wf && wf.length ? wf[0].uri.fsPath : path.dirname(filePath);
}

function exePath(root) {
  const configured = (config().get('executable', '') || '').trim();
  if (configured) return configured;
  const candidates = [
    path.join(root, 'dist-newstyle', 'build', 'x86_64-windows', 'ghc-9.6.7',
      'interp-0.1.0.0', 'x', 'interp', 'build', 'interp', 'interp.exe')
  ];
  for (const c of candidates) if (fs.existsSync(c)) return c;
  return 'interp';
}

/* ---------------- running the checker ---------------- */

let tmpSeq = 0;

// text + dirty: when the buffer is unsaved, write a temp sibling so the check
// reflects the buffer (and relative imports still resolve from the same dir).
function runCheck(filePath, text, dirty) {
  return new Promise((resolve) => {
    const root = findRoot(filePath);
    const exe = exePath(root);
    let target = filePath;
    let tmp = null;
    if (dirty && typeof text === 'string') {
      const name = '.interp-check-' + process.pid + '-' + (tmpSeq++) + '.itr';
      tmp = path.join(path.dirname(filePath), name);
      try { fs.writeFileSync(tmp, text, 'utf8'); target = tmp; }
      catch (e) { tmp = null; target = filePath; }
    }
    cp.execFile(exe, ['--check-types', target],
      { cwd: root, windowsHide: true, maxBuffer: 16 << 20 },
      (err, stdout) => {
        if (tmp) { try { fs.unlinkSync(tmp); } catch (e) { /* ignore */ } }
        const lines = String(stdout || '').split(/\r?\n/).map((l) => l.trim()).filter(Boolean);
        const jsonLine = lines.filter((l) => l.startsWith('{')).pop();
        if (!jsonLine) return resolve(null);
        try { resolve(JSON.parse(jsonLine)); } catch (e) { resolve(null); }
      });
  });
}

const cache = new Map(); // uri -> { version, data }

function publishDiagnostics(document, data) {
  if (!data || !Array.isArray(data.diagnostics)) { DIAG.delete(document.uri); return; }
  DIAG.set(document.uri, data.diagnostics.map((d) => {
    const range = new vscode.Range(d.sl - 1, d.sc - 1, d.el - 1, d.ec - 1);
    return new vscode.Diagnostic(range, d.msg || 'type error', vscode.DiagnosticSeverity.Error);
  }));
}

// Reuse the cached result for the same document version; re-run otherwise
// (a buffer edit bumps document.version, so unsaved edits are reflected).
async function check(document, force) {
  const key = document.uri.toString();
  const c = cache.get(key);
  if (!force && c && c.version === document.version) return c.data;
  if (document.languageId !== 'interp' || !document.uri.fsPath) return null;
  const data = await runCheck(document.uri.fsPath, document.getText(), document.isDirty);
  cache.set(key, { version: document.version, data });
  publishDiagnostics(document, data);
  return data;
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
  return le(s, [line, col]) && le([line, col], e);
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
    if (d.line === lineNo) {
      return { t: d.t, sl: lineNo, sc: start + 1, el: lineNo, ec: end + 1 };
    }
  }
  return null;
}

function hoverFor(typeText, def, sl, sc, el, ec) {
  const md = new vscode.MarkdownString();
  const showDef = !!(def && def.t && def.t !== typeText);
  md.appendMarkdown('**类型**' + (showDef ? '（此处实例化）' : '') +
    '\n\n```interp\n' + typeText + '\n```');
  if (showDef) {
    md.appendMarkdown('\n\n**定义 `' + def.name + '`（泛化）**\n\n```interp\n' + def.t + '\n```');
  }
  return new vscode.Hover(md, new vscode.Range(sl - 1, sc - 1, el - 1, ec - 1));
}

// 光标所在标识符 → 可见名字的泛化 scheme（symbols 含 prelude / import / 本文件；
// 按名字匹配，无局部遮蔽解析，同名局部变量会误配）。
function symbolSchemeAt(document, data, position) {
  const range = document.getWordRangeAtPosition(position);
  if (!range) return null;
  const word = document.getText(range);
  if (!word) return null;
  const find = (nm) =>
    (Array.isArray(data.symbols) ? data.symbols.find((s) => s.name === nm) : null) ||
    (Array.isArray(data.defs) ? data.defs.find((s) => s.name === nm) : null);
  let hit = find(word);
  if (hit) return hit;
  // 限定名 M.name：光标前紧邻 “大写别名.” → 用 “M.name” 再查（区分于 r.name 字段访问）。
  const lineText = document.lineAt(position.line).text;
  const before = lineText.slice(0, range.start.character);
  const m = /([A-Z][A-Za-z0-9_']*)\.$/.exec(before);
  if (m) {
    hit = find(m[1] + '.' + word);
    if (hit) return hit;
  }
  return null;
}

async function provideHover(document, position) {
  if (inComment(document, position)) return null;
  const data = await check(document, false);
  if (!data) return null;
  const sym = symbolSchemeAt(document, data, position);
  if (Array.isArray(data.types)) {
    const t = typeAt(data.types, position);
    if (t) return hoverFor(t.t, sym, t.sl, t.sc, t.el, t.ec);
  }
  const d = defAt(document, data.defs, position);
  if (d) return hoverFor(d.t, null, d.sl, d.sc, d.el, d.ec);
  // 没有表达式类型（例如语法错/无 span），但名字可见 → 只显示泛化 scheme。
  if (sym) {
    const md = new vscode.MarkdownString('**类型**\n\n```interp\n' + sym.t + '\n```');
    return new vscode.Hover(md, document.getWordRangeAtPosition(position));
  }
  return null;
}

/* ---------------- activate ---------------- */

function activate(context) {
  context.subscriptions.push(DIAG);
  context.subscriptions.push(
    vscode.languages.registerCompletionItemProvider('interp', { provideCompletionItems }),
    vscode.languages.registerHoverProvider('interp', { provideHover })
  );
  context.subscriptions.push(
    vscode.workspace.onDidSaveTextDocument((doc) => check(doc, true)),
    vscode.workspace.onDidOpenTextDocument((doc) => check(doc, false)),
    vscode.workspace.onDidCloseTextDocument((doc) => {
      cache.delete(doc.uri.toString());
      DIAG.delete(doc.uri);
    })
  );
  vscode.workspace.textDocuments.forEach((doc) => check(doc, false));
}

function deactivate() {
  DIAG.dispose();
}

module.exports = { activate, deactivate, inComment };
