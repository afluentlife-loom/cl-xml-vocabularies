// live-includes.js — a page's included fragments, kept as their sources are
// (internal record of 2026-12-04, decision of 2026-12-03). It reads the change stream that
// src/web/change-stream.lisp describes, through the browser's own EventSource,
// and tells each stub the rewrite left on the page (src/xinclude/
// htmx-rewrite.lisp, :updates).
//
// The document element names the stream: data-xi-changes="/changes?…". A stub
// is an element with data-xi-doc and, unless it is the whole document,
// data-xi-pointer. There are two kinds, and a page may hold both:
//
//   coarse  a stub with hx-get. Its fragment changed, so `xinclude-changed' is
//           raised on it and htmx asks the fragment endpoint again. htmx is
//           asked for nothing but a trigger that names an event.
//   fine    one without. This script fetches the fragment, as XML, so that
//           the positions an edit's path counts are the positions of the
//           page's nodes, and applies the edits the stream names. It fetches
//           again when there are none, or when an edit does not fit.
//
// EventSource connects again by itself and says the last id it read, so a
// connection that drops misses nothing. `resync' says something was missed:
// every fragment is fetched again, or the page, when it was the page's own
// document that changed.
//
// What it does is told as `live-includes' events on the document, whose detail
// is {kind, …}: open, change, resync, refetch, fetched, applied, misfit.

(() => {
  'use strict';

  const tell = (kind, detail = {}) =>
    document.dispatchEvent(new CustomEvent('live-includes', { detail: { kind, ...detail } }));

  const stubs = () => [...document.querySelectorAll('[data-xi-doc]')];
  const coarse = (stub) => stub.hasAttribute('hx-get');
  const address = (stub) => JSON.stringify([stub.dataset.xiDoc, stub.dataset.xiPointer ?? null]);

  // "7-k3x9w2ab": the seventh set of the log k3x9w2ab
  const revision = (id) => {
    const dash = id.indexOf('-');
    return { number: Number(id.slice(0, dash)), log: id.slice(dash + 1) };
  };

  // ── an edit, applied to a fragment's nodes ────────────────────────────

  const qualified = (name) => (name.prefix ? `${name.prefix}:${name.local}` : name.local);

  const parse = (text) => {
    const parsed = new DOMParser().parseFromString(text, 'application/xml');
    if (parsed.querySelector('parsererror')) throw new Error('not well-formed');
    return document.importNode(parsed.documentElement, true);
  };

  // adjacent text is one node and empty text none, as the source's edit left it
  const merge = (parent) => {
    for (let node = parent.firstChild; node; ) {
      const next = node.nextSibling;
      if (node.nodeType === Node.TEXT_NODE) {
        if (node.data === '') node.remove();
        else if (next && next.nodeType === Node.TEXT_NODE) {
          node.data += next.data;
          next.remove();
          continue;
        }
      }
      node = next;
    }
  };

  // an edit of `merge': false leaves text beside text, and empty text, for the
  // `merge-text' that comes after: the paths between them count those nodes
  const tidy = (edit, parent) => {
    if (edit.merge !== false) merge(parent);
  };

  const renamed = (node, name) => {
    if (node.nodeType === Node.PROCESSING_INSTRUCTION_NODE)
      return document.createProcessingInstruction(name.local, node.data);
    const other = document.createElementNS(name.uri || null, qualified(name));
    for (const a of [...node.attributes]) other.setAttributeNS(a.namespaceURI, a.name, a.value);
    other.append(...node.childNodes);
    return other;
  };

  // EDIT is WEB::EDIT-RECORD's; WRAPPER the element the endpoint wrapped the
  // fragment in, whose children `path' counts from.
  const apply = (wrapper, edit) => {
    const node = edit.path.reduce((n, i) => {
      const child = n && n.childNodes[i];
      if (!child) throw new Error(`no node at ${edit.path}`);
      return child;
    }, wrapper);
    const write = (attributes) => {
      for (const a of attributes) node.setAttributeNS(a.uri || null, qualified(a), a.value);
    };
    const content = () => (edit.content ? [...parse(edit.content).childNodes] : []);
    const parent = node.parentNode;

    if (edit.attribute) {
      const { uri, local } = edit.attribute;
      const was = node.getAttributeNodeNS(uri || null, local);
      if (!was) throw new Error(`no attribute ${local}`);
      switch (edit.kind) {
        case 'replace-value': was.value = edit.value; return;
        case 'delete': node.removeAttributeNode(was); return;
        case 'replace-node': node.removeAttributeNode(was); write(edit.attributes ?? []); return;
        case 'rename':
          node.removeAttributeNode(was);
          node.setAttributeNS(edit.value.uri || null, qualified(edit.value), was.value);
          return;
        default: throw new Error(`no ${edit.kind} of an attribute`);
      }
    }
    switch (edit.kind) {
      case 'insert-before': node.before(...content()); tidy(edit, parent); return;
      case 'insert-after': node.after(...content()); tidy(edit, parent); return;
      case 'insert-into':
      case 'insert-into-as-last': node.append(...content()); tidy(edit, node); return;
      case 'insert-into-as-first': node.prepend(...content()); tidy(edit, node); return;
      case 'insert-attributes': write(edit.attributes ?? []); return;
      case 'delete': node.remove(); tidy(edit, parent); return;
      case 'replace-node': node.replaceWith(...content()); tidy(edit, parent); return;
      case 'replace-value': node.data = edit.value; tidy(edit, parent); return;
      case 'replace-element-content': node.replaceChildren(...content()); tidy(edit, node); return;
      case 'rename': node.replaceWith(renamed(node, edit.value)); return;
      case 'merge-text': merge(node); return;
      case 'declare-namespace': {
        // one the element carries for that prefix already stands
        const name = edit.value.prefix ? `xmlns:${edit.value.prefix}` : 'xmlns';
        if (!node.hasAttribute(name)) node.setAttributeNS('http://www.w3.org/2000/xmlns/', name, edit.value.uri);
        return;
      }
      default: throw new Error(`no edit ${edit.kind}`);
    }
  };

  // ── a fine stub ───────────────────────────────────────────────────────

  // The fragment's revision is the endpoint's own word (Live-Revision), read
  // with its text: a set the text already holds is not applied again. What
  // arrives while a fetch is under way waits for it.
  class Fragment {
    constructor(stub) {
      this.stub = stub;
      this.at = null;
      this.waiting = [];
      this.busy = false;
    }

    async fetch() {
      const query = new URLSearchParams({ doc: this.stub.dataset.xiDoc });
      if (this.stub.dataset.xiPointer !== undefined) query.set('xpointer', this.stub.dataset.xiPointer);
      const response = await fetch(`/fragment?${query}`, { cache: 'no-store' });
      const text = await response.text();
      this.at = revision(response.headers.get('Live-Revision'));
      if (response.ok) this.stub.replaceChildren(parse(text));
      else this.stub.replaceChildren(); // the pointer identifies nothing now
      tell('fetched', { address: address(this.stub), revision: this.at.number, bytes: text.length });
    }

    async told(set) {
      this.waiting.push(set);
      if (this.busy) return;
      this.busy = true;
      try {
        while (this.waiting.length) await this.take(this.waiting.shift());
      } catch (error) {
        // the server is not there: the stream says what to do when it is
        tell('misfit', { address: address(this.stub), why: String(error) });
        this.at = null;
      } finally {
        this.busy = false;
      }
    }

    async take({ at, changes }) {
      const held = this.at;
      if (held && at && held.log === at.log && at.number <= held.number) return;
      if (!held || !at || held.log !== at.log || !changes) return this.fetch();
      try {
        for (const edit of changes) apply(this.stub.firstElementChild, edit);
        this.at = at;
        tell('applied', { address: address(this.stub), revision: at.number, edits: changes.length });
      } catch (error) {
        tell('misfit', { address: address(this.stub), why: String(error) });
        await this.fetch();
      }
    }
  }

  const fragments = new WeakMap();
  const fragment = (stub) => {
    if (!fragments.has(stub)) fragments.set(stub, new Fragment(stub));
    return fragments.get(stub);
  };

  // SET is {at, changes}; neither, for `whatever it is now'
  const touch = (stub, set) => {
    if (coarse(stub)) {
      tell('refetch', { address: address(stub) });
      stub.dispatchEvent(new CustomEvent('xinclude-changed', { bubbles: false }));
    } else fragment(stub).told(set);
  };

  // ── the stream ────────────────────────────────────────────────────────

  // the two functions a page without a stream may want: the demonstration's
  // differential applies the corpus's edits with them
  window.liveIncludes = { apply, parse };

  const start = () => {
    const stream = document.documentElement.dataset.xiChanges;
    if (!stream) return;
    for (const stub of stubs()) if (!coarse(stub)) touch(stub, {});
    const source = new EventSource(stream);
    source.addEventListener('open', () => tell('open'));
    source.addEventListener('change', (event) => {
      const set = JSON.parse(event.data);
      const at = revision(event.lastEventId);
      tell('change', { revision: set.revision, id: event.lastEventId, bytes: event.data.length, set });
      for (const named of set.fragments) {
        const which = JSON.stringify([named.doc, named.xpointer ?? null]);
        for (const stub of stubs())
          if (address(stub) === which) touch(stub, { at, changes: named.changes });
      }
    });
    source.addEventListener('resync', (event) => {
      const { reason, revision: number } = JSON.parse(event.data);
      tell('resync', { reason, revision: number, id: event.lastEventId });
      if (reason === 'assembly') location.reload();
      else for (const stub of stubs()) touch(stub, {});
    });
    window.liveIncludes.source = source;
  };

  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', start);
  else start();
})();
