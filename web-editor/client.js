// client.js — front-end for the constrained, eval-free editor protocol.
//
// Talks only to same-origin /api/* (CSP connect-src 'self'). No external
// network. The editor surface is abstracted behind mountEditor(): today
// it's a <textarea>; dropping in a vendored pinned Monaco dist means
// replacing ONLY mountEditor()/getValue()/setValue() — the protocol and
// app shell are untouched. That is the "moldable" seam.
//
// Three panes: Files → Outline → Editor. The Outline pane is polymorphic
// on the selected file (server reports a "kind"): archive contents now,
// DOM tree / symbol list later.

const api = {
  async list() {
    const r = await fetch('/api/list');
    return (await r.json()).files || [];
  },
  async open(doc) {
    const r = await fetch('/api/open?doc=' + encodeURIComponent(doc));
    return r.json();
  },
  async save(doc, content) {
    const r = await fetch('/api/save?doc=' + encodeURIComponent(doc), {
      method: 'POST',
      headers: { 'Content-Type': 'text/plain; charset=utf-8' },
      body: content,
    });
    return r.json();
  },
  async outline(doc) {
    const r = await fetch('/api/outline?doc=' + encodeURIComponent(doc));
    return r.json();
  },
  async member(doc, part) {
    const r = await fetch('/api/member?doc=' + encodeURIComponent(doc) +
                          '&part=' + encodeURIComponent(part));
    return r.json();
  },
  async tree(path) {
    const r = await fetch('/api/tree?path=' + encodeURIComponent(path || ''));
    return r.json();
  },
};

// ── Editor abstraction (the Monaco-swap seam) ───────────────────────
// Replace the body of these three with Monaco calls once vendored:
//   mountEditor → monaco.editor.create(el, {...})
//   getValue/setValue → model.getValue() / model.setValue()
let _ta = null;
function mountEditor(el) {
  _ta = document.createElement('textarea');
  _ta.id = 'editor-textarea';
  _ta.spellcheck = false;
  el.appendChild(_ta);
}
function getValue() { return _ta ? _ta.value : ''; }
function setValue(s) { if (_ta) _ta.value = s; }
function setReadOnly(ro) { if (_ta) _ta.readOnly = ro; }
function setLanguageHint(_filename) { /* Monaco: setModelLanguage here */ }

// ── App state ───────────────────────────────────────────────────────
// A plain file is savable. An archive member is, for now, read-only
// (writing back into the zip is a later increment).
let savableDoc = null;     // path of an open plain file, or null
const el = (id) => document.getElementById(id);
const status = (m) => { el('status').textContent = m; };

function setEditorTitle(label) { el('current-doc').textContent = label; }
function setSavable(doc) {
  savableDoc = doc;
  el('save-btn').disabled = !doc;
  setReadOnly(!doc);
}

// ── Files pane: lazy collapsible tree ───────────────────────────────
// Each folder is a branch that fetches its children on first expand
// (/api/tree returns one level); files are leaves. The browsable model
// is built up incrementally as branches open. Navigation is bounded by
// the server's read root.
// ── Generic tree DOM (shared by Files and any Outline) ──────────────
// A leaf row and a <details>/<summary> branch whose children are filled
// once, on first open. Disclosure state + keyboard + ARIA are native;
// the marker is drawn in CSS. Both the file tree and the archive outline
// are built from these, so every tree gets the same disclosure treatment.
// Persistent selection highlight, scoped to the row's own tree (the
// Files pane and the Outline pane each keep an independent selection).
function markSelected(rowEl) {
  const root = rowEl.closest('#file-list, #outline-list');
  if (root) root.querySelectorAll('.selected')
                .forEach((n) => n.classList.remove('selected'));
  rowEl.classList.add('selected');
}

function leafRow(label, depth, { title, archive, onOpen } = {}) {
  const li = document.createElement('li');
  const row = document.createElement('div');
  row.className = 'tree-file' + (archive ? ' is-archive' : '');
  // +16px aligns a leaf name under the folder label (past its marker).
  row.style.paddingLeft = (6 + depth * 14 + 16) + 'px';
  row.textContent = label;
  if (title) row.title = title;
  row.tabIndex = 0;
  const activate = () => { markSelected(row); onOpen(); };
  row.addEventListener('click', activate);
  row.addEventListener('keydown', (e) => { if (e.key === 'Enter') activate(); });
  li.appendChild(row);
  return li;
}

function branchRow(label, depth, { open = false, fill } = {}) {
  const li = document.createElement('li');
  const details = document.createElement('details');
  const summary = document.createElement('summary');
  summary.className = 'tree-dir';
  summary.style.paddingLeft = (6 + depth * 14) + 'px';
  summary.textContent = label;
  const childUl = document.createElement('ul');
  childUl.className = 'tree';
  let filled = false;
  const fillOnce = () => { if (!filled) { filled = true; fill(childUl); } };
  details.addEventListener('toggle', () => { if (details.open) fillOnce(); });
  if (open) { details.open = true; fillOnce(); }
  details.appendChild(summary);
  details.appendChild(childUl);
  li.appendChild(details);
  return li;
}

// File-tree branches/leaves fetch one level from the server lazily.
function makeFileLeaf(entry, depth) {
  return leafRow(entry.name, depth,
    { title: entry.path, archive: entry.archive,
      onOpen: () => selectFile(entry.path) });
}
function makeDirBranch(entry, depth) {
  return branchRow(entry.name, depth,
    { fill: (ul) => fillTree(ul, entry.path, depth + 1) });
}

async function fillTree(ul, path, depth) {
  const t = await api.tree(path);
  ul.innerHTML = '';
  if (!t.ok) {
    const li = document.createElement('li');
    li.className = 'muted';
    li.textContent = t.error || 'cannot list';
    ul.appendChild(li);
    return;
  }
  for (const e of t.entries) {
    ul.appendChild(e.type === 'dir'
      ? makeDirBranch(e, depth)
      : makeFileLeaf(e, depth));
  }
}

async function refreshFileList() {
  const root = el('file-list');
  root.className = 'tree';
  await fillTree(root, '', 0);
  status('ready');
}

// ── Outline pane (polymorphic) ──────────────────────────────────────
// The pane is only present when there's something to show. Plain files
// with no outline hide it entirely, giving the editor the full width.
function showOutline(visible) {
  el('outline').style.display = visible ? '' : 'none';
}

// Fold a flat list of archive part names ("word/_rels/document.xml.rels")
// into a nested {dirs, files} tree so the outline can group + collapse.
function pathTree(entries) {
  const root = { dirs: new Map(), files: [] };
  for (const e of entries) {
    const segs = e.name.split('/').filter((s) => s.length);
    if (!segs.length) continue;
    let node = root;
    for (let i = 0; i < segs.length - 1; i++) {
      if (!node.dirs.has(segs[i])) node.dirs.set(segs[i], { dirs: new Map(), files: [] });
      node = node.dirs.get(segs[i]);
    }
    node.files.push({ label: segs[segs.length - 1], full: e.name, size: e.size });
  }
  return root;
}

function renderPathNode(node, ul, depth, onLeaf) {
  for (const name of [...node.dirs.keys()].sort()) {
    const child = node.dirs.get(name);
    ul.appendChild(branchRow(name + '/', depth,
      { fill: (childUl) => renderPathNode(child, childUl, depth + 1, onLeaf) }));
  }
  for (const f of node.files.sort((a, b) => a.label.localeCompare(b.label))) {
    ul.appendChild(leafRow(f.label, depth,
      { title: f.full + (f.size != null ? '  (' + f.size + ' bytes)' : ''),
        onOpen: () => onLeaf(f.full) }));
  }
}

function renderArchiveOutline(doc, entries) {
  showOutline(true);
  el('outline-title').textContent = 'Archive — ' + entries.length + ' parts';
  el('outline-empty').style.display = 'none';
  const ul = el('outline-list');
  ul.className = 'tree';
  ul.innerHTML = '';
  renderPathNode(pathTree(entries), ul, 0, (part) => openMember(doc, part));
}

// ── Selection flow ──────────────────────────────────────────────────
async function selectFile(doc) {
  const o = await api.outline(doc);
  if (o.ok && o.kind === 'archive') {
    // Archive: show its parts; don't load the binary into the editor.
    renderArchiveOutline(doc, o.entries || []);
    setEditorTitle(doc + '  (archive — pick a part)');
    setSavable(null);
    setValue('');
    status('archive: ' + (o.entries ? o.entries.length : 0) + ' parts');
  } else {
    // Plain file: load it. No outline for this kind yet → hide the pane.
    showOutline(false);
    const res = await api.open(doc);
    if (!res.ok) { status('open failed: ' + (res.error || '?')); return; }
    setValue(res.content);
    setLanguageHint(doc);
    setEditorTitle(doc);
    setSavable(doc);
    status('opened ' + doc);
  }
}

async function openMember(archiveDoc, part) {
  const res = await api.member(archiveDoc, part);
  if (!res.ok) { status('part failed: ' + (res.error || '?')); return; }
  setValue(res.content);
  setLanguageHint(part);
  setEditorTitle(archiveDoc + ' ▸ ' + part + '  (read-only)');
  setSavable(null);   // members aren't written back yet
  status('opened ' + part);
}

async function saveDoc() {
  if (!savableDoc) return;
  const res = await api.save(savableDoc, getValue());
  status(res.ok ? ('saved ' + savableDoc) : ('save failed: ' + (res.error || '?')));
}

window.addEventListener('DOMContentLoaded', () => {
  mountEditor(el('editor'));
  showOutline(false);   // no selection yet → editor gets the full width
  el('save-btn').addEventListener('click', saveDoc);
  window.addEventListener('keydown', (e) => {
    if ((e.ctrlKey || e.metaKey) && e.key === 's') { e.preventDefault(); saveDoc(); }
  });
  refreshFileList();
});
