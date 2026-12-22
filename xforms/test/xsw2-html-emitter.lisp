;;;; xforms/test/xsw2-html-emitter.lisp — intel-xsw X2 (2026-10-22): the
;;;; HTML emitter (xforms/emit/html.xsl), the design note's Q10
;;;; (docs/backlog/xforms-compiler.xhtml, section 4.5).
;;;;
;;;; Four claims, on X1's inline forms (namespace urn:intel-xsw-swiftui, the
;;;; one model both items bind to):
;;;;   1. EACH CONTROL'S MARKUP — every control the queue names, the form's
;;;;      content written by hand from the HTML shape html.xsl's header gives
;;;;      it (native fields, repeat as a template, switch/case as hidden
;;;;      sections), top level and nested in a group (its twin);
;;;;   2. HTML5 — every page emitted here read by the engine's own HTML5
;;;;      parser (cl-html5-parser, strict: a parse error raises) and by the
;;;;      XML parser, and the two trees equal: element by element, attribute
;;;;      by attribute, and the feed client's script text (polyglot XHTML);
;;;;   3. ACCESSIBLE — every field has its label[for]; with the model's
;;;;      state, aria-invalid for invalid only, aria-required for pending
;;;;      and for the required property, aria-describedby naming the static
;;;;      hint and the model's hint;
;;;;   4. LIVE — the feed client and xformsConnect run by JXA (osascript)
;;;;      over a minimal DOM built from the parsed page: the model's
;;;;      snapshot applied, the user's actions as DOM events, the controller
;;;;      calls they make written by hand, those calls performed on the
;;;;      model (FORM-CONTROLLER-ACTION), its next snapshot applied to a
;;;;      fresh page. There is no browser here; the minimal DOM implements
;;;;      only what the client calls, and says so by raising on anything
;;;;      else.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xsw2-cells+
  '(("input" "<div data-xf-key=\"name\" class=\"xforms-control xforms-input\" data-xf-row=\"beside\"><label for=\"name\">Name</label><input id=\"name\" name=\"name\" type=\"text\" /></div>")
    ("secret" "<div data-xf-key=\"pw\" class=\"xforms-control xforms-secret\" data-xf-row=\"beside\"><label for=\"pw\">Password</label><input id=\"pw\" name=\"pw\" type=\"password\" /></div>")
    ("textarea" "<div data-xf-key=\"note\" class=\"xforms-control xforms-textarea\" data-xf-row=\"above\"><label for=\"note\">Note</label><textarea id=\"note\" name=\"note\"></textarea></div>")
    ("output" "<div data-xf-key=\"name\" class=\"xforms-control xforms-output\" data-xf-row=\"beside\"><label for=\"name\">Echo</label><output id=\"name\"></output></div>")
    ("range" "<div data-xf-key=\"n\" class=\"xforms-control xforms-range\" data-xf-row=\"above\"><label for=\"n\">N</label><input id=\"n\" name=\"n\" type=\"range\" min=\"0\" max=\"10\" step=\"1\" /></div>")
    ("select1" "<div data-xf-key=\"c\" class=\"xforms-control xforms-select1\" data-xf-row=\"beside\" data-xf-incremental=\"true\"><label for=\"c\">C</label><select id=\"c\" name=\"c\"><option value=\"x\">X</option><option value=\"y\">Y</option></select></div>")
    ("select" "<!-- limitation: select: an itemset's options arrive from the feed (its choices entry); the page as rendered has its static items only (cs) --><div data-xf-key=\"cs\" class=\"xforms-control xforms-select\" data-xf-row=\"above\" data-xf-incremental=\"true\"><label for=\"cs\">Cs</label><select id=\"cs\" name=\"cs\" multiple=\"multiple\"></select></div>")
    ("upload" "<!-- limitation: upload: the browser keeps the file; its name is written, not its content, URI, filename or mediatype (f) --><div data-xf-key=\"f\" class=\"xforms-control xforms-upload\" data-xf-row=\"above\"><label for=\"f\">File</label><input id=\"f\" name=\"f\" type=\"file\" /></div>")
    ("trigger" "<button type=\"button\" data-xf-key=\"go\" class=\"xforms-trigger\">Go</button>")
    ("submit" "<button type=\"submit\" data-xf-key=\"send\" class=\"xforms-submit\">Send</button>")
    ("group" "<fieldset data-xf-key=\"g\"><legend>G</legend><div data-xf-key=\"name\" class=\"xforms-control xforms-input\" data-xf-row=\"beside\"><label for=\"name\">Name</label><input id=\"name\" name=\"name\" type=\"text\" /></div></fieldset>")
    ("repeat" "<div class=\"xforms-repeat\" data-xf-key=\"r\"><template><div class=\"xforms-repeat-item\"><div data-xf-key=\"v\" class=\"xforms-control xforms-input\" data-xf-row=\"beside\"><label for=\"v\">V</label><input id=\"v\" name=\"v\" type=\"text\" /></div></div></template></div>")
    ("repeat in a repeat" "<div class=\"xforms-repeat\" data-xf-key=\"r\"><template><div class=\"xforms-repeat-item\"><div class=\"xforms-repeat\" data-xf-key=\"r2\"><template><div class=\"xforms-repeat-item\"><div data-xf-key=\"output\" class=\"xforms-control xforms-output\" data-xf-row=\"value\"><label for=\"output\">output</label><output id=\"output\"></output></div></div></template></div></div></template></div>")
    ("switch" "<div class=\"xforms-switch\" data-xf-key=\"sw\"><section class=\"xforms-case xforms-case-selected\" data-xf-case=\"a\"><div data-xf-key=\"name\" class=\"xforms-control xforms-input\" data-xf-row=\"beside\"><label for=\"name\">Name</label><input id=\"name\" name=\"name\" type=\"text\" /></div></section><section class=\"xforms-case\" data-xf-case=\"b\" hidden=\"hidden\"><div data-xf-key=\"name-2\" class=\"xforms-control xforms-output\" data-xf-row=\"beside\"><label for=\"name-2\">Echo</label><output id=\"name-2\"></output></div></section></div>"))
  "(KIND MARKUP): each control's form content, written by hand from the
   shape html.xsl's header gives it — what the form element holds before
   its feed client's script; each control's div saying its row style
   (data-xf-row, form-layout.xsl).")

(defun xsw2-body (kind)
  (second (find kind +xsw1-cells+ :key #'first :test #'string=)))

(defun xsw2-content (html)
  "The form's content in the emitted HTML text: after <form …> and before
   its script."
  (let* ((start (1+ (position #\> html :start (search "<form" html))))
         (end (search "<script" html)))
    (subseq html start end)))

;;; ── HTML5: the engine's parser, both routes ──────────────────────────

(defparameter +xsw2-signature+
  "string-join((for $e in //* return concat(local-name($e), '/', count($e/ancestor::*), '[',
                  string-join(sort($e/@* ! concat(name(.), '=', string(.))), ' '), ']'),
                '|', string-join(//text()[not(parent::*:script)], '')), ' ')"
  "A tree's signature: every element with its depth and its attributes in
   document order, then its text outside the script (whose text is
   compared on its own). The depth is what tells an element an HTML5
   parser left open (a self-closed non-void) from its XML reading.")

(defun xsw2-html5-route (text)
  "TEXT read by the engine's HTML5 parser, strict (a parse error raises)
   and then as a navigable document (nav:parse-html)."
  (html5-parser:parse-html5 text :strictp t)
  (nav:parse-html text))

(defun xsw2-round-trip (page)
  "PAGE (text) as HTML5 and as XML: (SAME-TREE SAME-SCRIPT), or the HTML5
   parser's error text."
  (handler-case
      (let ((h (xsw2-html5-route page)) (x (xi2-parse page)))
        (list (equal (xi2-strings +xsw2-signature+ h) (xi2-strings +xsw2-signature+ x))
              (equal (xi2-strings "string(//*:script)" h) (xi2-strings "string(//*:script)" x))))
    (error (e) (format nil "~a" e))))

;;; ── the live client, by JXA over a minimal DOM ──────────────────────

(defparameter +xsw2-dom+
  "function Sel(text) {
  return text.split(',').map(function (part) {
    var s = part.trim(), m, out = { tag: null, cls: [], attrs: [] };
    m = s.match(/^[a-z]+/); if (m) { out.tag = m[0]; s = s.slice(m[0].length); }
    while (s.length) {
      if ((m = s.match(/^\\.([\\w-]+)/))) { out.cls.push(m[1]); }
      else if ((m = s.match(/^\\[([\\w-]+)(?:=\"([^\"]*)\")?\\]/))) { out.attrs.push([m[1], m[2]]); }
      else throw new Error('selector not in the minimal DOM: ' + text);
      s = s.slice(m[0].length);
    }
    return out;
  });
}
function matches(el, sels) {
  return sels.some(function (q) {
    return (!q.tag || el.localName === q.tag)
      && q.cls.every(function (c) { return el.classList.contains(c); })
      && q.attrs.every(function (a) { return el.hasAttribute(a[0]) && (a[1] === undefined || el.getAttribute(a[0]) === a[1]); });
  });
}
function T(data) { return { nodeType: 3, data: data, parentNode: null, cloneNode: function () { return T(this.data); } }; }
function E(tag, attrs, kids) {
  var el = Object.create(E.prototype);
  el.nodeType = 1; el.localName = tag; el.tagName = tag.toUpperCase(); el.attrs = {}; el.childNodes = []; el.parentNode = null;
  el.listeners = {}; el.ownerDocument = DOC;
  Object.keys(attrs).forEach(function (k) { el.attrs[k] = attrs[k]; });
  if (tag === 'template') { el.content = { firstElementChild: kids.filter(function (k) { return k.nodeType === 1; })[0] }; }
  else kids.forEach(function (k) { el.appendChild(k); });
  return el;
}
var DOC = { createElement: function (tag) { return E(tag, {}, []); } };
E.prototype = {
  get children() { return this.childNodes.filter(function (k) { return k.nodeType === 1; }); },
  get firstElementChild() { return this.children[0]; },
  getAttribute: function (a) { return a in this.attrs ? this.attrs[a] : null; },
  setAttribute: function (a, v) { this.attrs[a] = String(v); },
  hasAttribute: function (a) { return a in this.attrs; },
  removeAttribute: function (a) { delete this.attrs[a]; },
  appendChild: function (k) { if (k.parentNode) k.parentNode.removeChild(k); k.parentNode = this; this.childNodes.push(k); return k; },
  removeChild: function (k) { this.childNodes.splice(this.childNodes.indexOf(k), 1); k.parentNode = null; return k; },
  cloneNode: function () {
    var c = E(this.localName, this.attrs, this.childNodes.map(function (k) { return k.cloneNode(true); }));
    if (this.content) c.content = { firstElementChild: this.content.firstElementChild.cloneNode(true) };
    return c;
  },
  descendants: function () {
    var out = [];
    this.children.forEach(function (c) { out.push(c); out = out.concat(c.descendants()); });
    return out;
  },
  querySelectorAll: function (s) { var q = Sel(s); return this.descendants().filter(function (e) { return matches(e, q); }); },
  querySelector: function (s) { return this.querySelectorAll(s)[0] || null; },
  closest: function (s) { var q = Sel(s), e = this; while (e) { if (e.nodeType === 1 && matches(e, q)) return e; e = e.parentNode; } return null; },
  get textContent() { return this.childNodes.map(function (k) { return k.nodeType === 3 ? k.data : k.textContent; }).join(''); },
  set textContent(t) { this.childNodes = []; this.appendChild(T(t)); },
  get id() { return this.getAttribute('id') || ''; }, set id(v) { this.setAttribute('id', v); },
  get className() { return this.getAttribute('class') || ''; }, set className(v) { this.setAttribute('class', v); },
  get type() { return this.getAttribute('type') || ''; },
  get hidden() { return this.hasAttribute('hidden'); },
  set hidden(v) { if (v) this.setAttribute('hidden', 'hidden'); else this.removeAttribute('hidden'); },
  get disabled() { return this.hasAttribute('disabled'); },
  set disabled(v) { if (v) this.setAttribute('disabled', 'disabled'); else this.removeAttribute('disabled'); },
  get selected() { return this._selected === undefined ? this.hasAttribute('selected') : this._selected; },
  set selected(v) { this._selected = !!v; },
  get options() { return this.querySelectorAll('option'); },
  get value() {
    if (this._value !== undefined) return this._value;
    if (this.localName === 'option') return this.getAttribute('value');
    return this.getAttribute('value') || '';
  },
  set value(v) { this._value = String(v); },
  get files() { return []; },
  get classList() {
    var el = this;
    var list = function () { return el.className.split(' ').filter(function (c) { return c !== ''; }); };
    return {
      contains: function (c) { return list().indexOf(c) !== -1; },
      add: function () { var l = list(); Array.prototype.forEach.call(arguments, function (c) { if (l.indexOf(c) === -1) l.push(c); }); el.className = l.join(' '); },
      remove: function () { var r = Array.prototype.slice.call(arguments); el.className = list().filter(function (c) { return r.indexOf(c) === -1; }).join(' '); },
      toggle: function (c, on) { if (on) this.add(c); else this.remove(c); }
    };
  },
  get dataset() {
    var el = this;
    var attr = function (p) { return 'data-' + String(p).replace(/[A-Z]/g, function (c) { return '-' + c.toLowerCase(); }); };
    return new Proxy({}, {
      get: function (t, p) { var v = el.getAttribute(attr(p)); return v === null ? undefined : v; },
      set: function (t, p, v) { el.setAttribute(attr(p), v); return true; }
    });
  },
  addEventListener: function (type, f) { (this.listeners[type] = this.listeners[type] || []).push(f); }
};
function fire(target, type) {
  var e = { target: target, type: type, preventDefault: function () {} }, n = target;
  while (n) { (n.listeners && n.listeners[type] || []).forEach(function (f) { f(e); }); n = n.parentNode; }
}
"
  "A minimal DOM: what the feed client and xformsConnect call, and no more
   (a selector outside the client's raises).")

(defparameter +xsw2-queries+
  "function key(k) { return form.querySelector('[data-xf-key=\"' + k + '\"]'); }
function field(k) { return key(k).querySelector('input, output, select, textarea'); }
function report() {
  var age = key('age'), out = [];
  out.push('state age ' + age.dataset.validity + ' aria-invalid=' + field('age').getAttribute('aria-invalid'));
  out.push('value count ' + field('count').textContent);
  out.push('items r ' + key('r').children.filter(function (c) { return c.classList.contains('xforms-repeat-item'); })
    .map(function (c) { return c.dataset.xfPath + (c.classList.contains('xforms-repeat-index') ? '*' : ''); }).join(','));
  out.push('item 1 ' + key('v@1').querySelector('label').getAttribute('for') + ' ' + field('v@1').id + ' ' + field('v@1').value);
  out.push('case sw ' + key('sw').children.filter(function (s) { return !s.hidden; }).map(function (s) { return s.dataset.xfCase; }).join(','));
  out.push('choices cs ' + field('cs').options.map(function (o) { return o.value + '=' + o.textContent; }).join(','));
  out.push('value cs ' + xformsFieldValue(field('cs')));
  out.push('value n ' + field('n').value);
  out.push('submit disabled=' + form.querySelector('button[type=\"submit\"]').disabled);
  return out;
}
")

(defparameter +xsw2-actions+
  "field('age').value = '30'; fire(field('age'), 'change');
fire(key('add'), 'click');
fire(key('r').children.filter(function (c) { return c.classList.contains('xforms-repeat-item'); })[1].querySelector('label'), 'click');
fire(key('next'), 'click');
field('cs').options[1].selected = true; fire(field('cs'), 'change');
field('n').value = '7'; fire(field('n'), 'change');
field('v@1').value = '9'; fire(field('v@1'), 'change');
"
  "The user's actions as DOM events: age typed and changed, Add clicked,
   item 2 of r clicked, Next clicked, b chosen in cs, n slid to 7, 9 typed
   in item 1's v.")

(defparameter +xsw2-live-calls+
  '("setValue age 30" "activate add" "setIndex r 2" "activate next" "setValue cs a b" "setValue n 7" "setValue v@1 9")
  "The controller calls those events make, written by hand: X1's calls, as
   the HTML client keys them.")

(defparameter +xsw2-live-before+
  '("state age invalid aria-invalid=true" "value count 2" "items r 1*,2" "item 1 v@1 v@1 1" "case sw one"
    "choices cs a=a,b=b" "value cs a" "value n 3" "submit disabled=true")
  "The page after the model's first snapshot: age, required and empty in a
   model held to no schema, invalid; r's two items made from its template,
   item 1's label and field re-keyed v@1; the index at 1.")

(defparameter +xsw2-live-after+
  '("state age valid aria-invalid=null" "value count 3" "items r 1,2*,3" "item 1 v@1 v@1 9" "case sw two"
    "choices cs a=a,b=b" "value cs a b" "value n 7" "submit disabled=false")
  "A fresh page after the next snapshot: the insert's third item, the index
   at 2, case two shown and one hidden.")

(defun xsw2-js-string (s)
  (with-output-to-string (o)
    (write-char #\" o)
    (loop for c across s
          do (case c
               (#\" (write-string "\\\"" o)) (#\\ (write-string "\\\\" o))
               (#\Newline (write-string "\\n" o)) (#\Tab (write-string "\\t" o))
               (t (write-char c o))))
    (write-char #\" o)))

(defun xsw2-js-tree (node)
  "The form element NODE (parsed XML) as minimal-DOM constructor calls;
   comments and the script are left out."
  (with-output-to-string (o)
    (labels ((walk (n)
               (case (nav:node-type n)
                 (:element
                  (format o "E(~a, {~{~a~^, ~}}, ["
                          (xsw2-js-string (nav:local-name n))
                          (mapcar (lambda (a) (format nil "~a: ~a" (xsw2-js-string (nav:local-name a)) (xsw2-js-string (nav:string-value a))))
                                  (nav:attributes n)))
                  (let ((first t))
                    (dolist (c (nav:child-nodes n))
                      (when (or (eq (nav:node-type c) :text)
                                (and (eq (nav:node-type c) :element) (not (string= (nav:local-name c) "script"))))
                        (unless first (write-string ", " o))
                        (setf first nil)
                        (walk c))))
                  (write-string "])" o))
                 (:text (format o "T(~a)" (xsw2-js-string (nav:string-value n)))))))
      (walk node))))

(defun xsw2-live-run (html lines actions)
  "HTML's feed client in JXA over the minimal DOM: LINES applied, then
   ACTIONS (JS) with xformsConnect's controller recording its calls; the
   report's lines then each call, or NIL with no osascript here."
  (when (fe1-tool "osascript")
    (let* ((doc (xi2-parse html))
           (form (first (xi2-strings "//*:form" doc)))
           (script (format nil "~a~%~a~%~a~%var form = ~a;~%var calls = [];~%xformsConnect(form, { setValue: function (k, v) { calls.push('setValue ' + k + ' ' + v); }, activate: function (k) { calls.push('activate ' + k); }, setIndex: function (k, i) { calls.push('setIndex ' + k + ' ' + i); } });~%[~{~a~^, ~}].forEach(function (l) { xformsApply(form, l); });~%var shown = report();~%~a~%shown.concat(calls).join('\\n')"
                           +xsw2-dom+ (first (xi2-strings "string(//*:script)" doc)) +xsw2-queries+
                           (xsw2-js-tree form) (mapcar #'xsw2-js-string lines) actions)))
      (multiple-value-bind (out err status)
          (uiop:run-program (list "osascript" "-l" "JavaScript" "-e" script) :output :string :error-output :string :ignore-error-status t)
        (if (zerop status)
            (cl-ppcre:split "\\n" (string-right-trim '(#\Newline) out))
            (list (format nil "osascript: ~a" (string-trim '(#\Newline) err))))))))

(defun xsw2-live-cells (nested)
  (let* ((where (if nested "nested: " ""))
         (source (lambda () (xsw1-form (xsw1-body +xsw1-live-body+ nested))))
         (fm (handler-case (xf:make-form-model (funcall source))
               (error (e) (check (format nil "xsw2 ~alive: the model (raised: ~a)" where e) t nil) nil)))
         (html (and fm (handler-case (xf:emit-html (xf:compile-form (funcall source)))
                         (error (e) (check (format nil "xsw2 ~alive: the page (raised: ~a)" where e) t nil) nil)))))
    (when html
      ;; each skipped by name where this host has no osascript (intel-gh H1, 2026-10-22)
      (let* ((absent (fe1-absent "osascript"))
             (before (unless absent
                       (handler-case (xsw2-live-run html (append (xf:control-state-lines fm) (xf:form-structure-lines fm)) +xsw2-actions+)
                         (error (e) (list (format nil "raised: ~a" e)))))))
        (host-check absent (format nil "xsw2 ~alive: the page after the model's first snapshot" where)
                    +xsw2-live-before+ (lambda () (subseq before 0 (min (length before) (length +xsw2-live-before+)))))
        (host-check absent (format nil "xsw2 ~alive: the user's events go out as the controller's calls" where)
                    +xsw2-live-calls+ (lambda () (nthcdr (length +xsw2-live-before+) before)))
        (host-check absent (format nil "xsw2 ~alive: each call performed on the model by FORM-CONTROLLER-ACTION" where)
                    '(t t t t t t t)
                    (lambda () (mapcar (lambda (c) (and (xsw1-perform fm (concatenate 'string "out " c)) t)) +xsw2-live-calls+)))
        (host-check absent (format nil "xsw2 ~alive: a fresh page after the model's next snapshot" where)
                    +xsw2-live-after+
                    (lambda () (xsw2-live-run html (append (xf:control-state-lines fm) (xf:form-structure-lines fm)) "")))))))

;;; ── the pure functions of the client, by JXA ─────────────────────────

(defparameter +xsw2-unit-cells+
  `(("choices: one VALUE TAB LABEL a line" ,(format nil "JSON.stringify(xformsChoices(~a))" (xsw2-js-string (format nil "a~cA~%b~cB c" #\Tab #\Tab)))
     "[{\"value\":\"a\",\"label\":\"A\"},{\"value\":\"b\",\"label\":\"B c\"}]")
    ("an item's path: top level, then inside item 1" "[xformsItemPath('', 2), xformsItemPath('1', 2)].join(' ')" "2 1.2")
    ("re-keying: the key, its -hint and -help, and no other name"
     "['v', 'v-hint', 'v-help', 'v-2', 'vv'].map(function (n) { return xformsRekeyName(n, 'v', 'v@1'); }).join(' ')"
     "v@1 v@1-hint v@1-help v-2 vv")
    ("more: a comparison written without the less-than sign"
     "[xformsMore(3, 2), xformsMore(2, 3), xformsMore(2, 2)].join(' ')" "true false false"))
  "(LABEL EXPRESSION EXPECTED): the client's pure functions, each expected
   value written by hand.")

(defun xsw2-unit-cells ()
  ;; each skipped by name where this host has no osascript (intel-gh H1, 2026-10-22)
  (let ((absent (fe1-absent "osascript"))
        (script (first (xi2-strings "string(//*:script)" (xi2-parse (xf:emit-html (xf:compile-form (xsw1-form +xsw1-input+))))))))
    (loop for (label expr expected) in +xsw2-unit-cells+
          do (let ((expr expr))
               (host-check absent (format nil "xsw2 client: ~a" label) expected
                           (lambda () (string-trim '(#\Newline)
                                                   (uiop:run-program (list "osascript" "-l" "JavaScript" "-e" (format nil "~a~%~a" script expr))
                                                                     :output :string))))))))

;;; ── accessibility ────────────────────────────────────────────────────

(defun xsw2-a11y-cells ()
  "Every field labelled; the model's state as aria on the live form, its
   age invalid (no schema), then on E1's person form, its age pending."
  (let* ((fm (xf:make-form-model (xsw1-form +xsw1-live-body+)))
         (html (xi2-parse (xf:emit-html (xf:compile-form (xsw1-form +xsw1-live-body+)) :states (xf:control-states-document fm)))))
    (xi2-check "xsw2 a11y: every field (input, select, textarea, output) has a label naming it"
               '() (lambda () (xi2-strings "//(*:input | *:select | *:textarea | *:output)[not(@id = //*:label/@for)]/string(@id)" html)))
    (xi2-check "xsw2 a11y: an invalid field is aria-invalid, and aria-required as the required property"
               '("true" "true") (lambda () (xi2-strings "//*:input[@id = 'age']/(string(@aria-invalid), string(@aria-required))" html)))
    (xi2-check "xsw2 a11y: a valid field is neither"
               '("" "") (lambda () (xi2-strings "//*:input[@id = 'name']/(string(@aria-invalid), string(@aria-required))" html))))
  (let ((html (xi2-parse (xf:emit-html (xsw2-hint-ir) :states (xf:control-states-document (xf:make-form-model (fe1-form "")))))))
    (xi2-check "xsw2 a11y: a pending field is aria-required, never aria-invalid"
               '("" "true") (lambda () (xi2-strings "//*:input[@id = 'ageIn']/(string(@aria-invalid), string(@aria-required))" html))))
  (let ((html (xi2-parse (xf:emit-html (xf:compile-form (xsw1-form "<xf:input ref='d:name'><xf:label>Name</xf:label><xf:hint>as on your passport</xf:hint></xf:input>"))))))
    (xi2-check "xsw2 a11y: the static hint is a span the field names by aria-describedby"
               '("name-help" "as on your passport")
               (lambda () (list (first (xi2-strings "string(//*:input[@id = 'name']/@aria-describedby)" html))
                                (first (xi2-strings "string(//*[@id = //*:input[@id = 'name']/@aria-describedby])" html)))))))

(defun xsw2-hint-ir () (xf:compile-form (fe1-form "")))

;;; ── the suite ────────────────────────────────────────────────────────

(defun xsw2-pages ()
  "Every page this suite emits, (LABEL . TEXT): each control's top level
   and nested, the live form bare and with its model's state, E1's person
   form with its state."
  (append
   (loop for nested in '(nil t)
         append (loop for (kind) in +xsw2-cells+
                      collect (cons (format nil "~:[~;nested ~]~a" nested kind)
                                    (xf:emit-html (xf:compile-form (xsw1-form (xsw1-body (xsw2-body kind) nested))) :part :page))))
   (list (cons "the live form" (xf:emit-html (xf:compile-form (xsw1-form +xsw1-live-body+)) :part :page))
         (cons "the live form with its state"
               (xf:emit-html (xf:compile-form (xsw1-form +xsw1-live-body+)) :part :page
                             :states (xf:control-states-document (xf:make-form-model (xsw1-form +xsw1-live-body+)))))
         (cons "E1's person form, pending"
               (xf:emit-html (xsw2-hint-ir) :part :page :states (xf:control-states-document (xf:make-form-model (fe1-form ""))))))))

(defun test-xquery-reader-xsw2-html-emitter ()
  "intel-xsw X2 (2026-10-22): the HTML emitter — every control as HTML5
   with the feed client, accessible, polyglot, live."
  (format t "~%--- XSW2: the HTML emitter (every control, HTML5, live) ---~%")
  (dolist (nested '(nil t))
    (loop for (kind expected) in +xsw2-cells+
          do (let ((kind kind) (nested nested)
                   (expected (if nested
                                 (format nil "<fieldset data-xf-key=\"outer\"><legend>Outer</legend>~a</fieldset>" expected)
                                 expected)))
               (xi2-check (format nil "xsw2 ~a~a: its markup" (if nested "nested: " "") kind)
                          expected (lambda () (xsw2-content (xf:emit-html (xf:compile-form (xsw1-form (xsw1-body (xsw2-body kind) nested))))))))))
  (let ((pages (handler-case (xsw2-pages) (error (e) (check (format nil "xsw2 the pages (raised: ~a)" e) t nil) nil))))
    (loop for (label . page) in pages
          do (let ((page page))
               (xi2-check (format nil "xsw2 HTML5: ~a reads strictly, and as HTML5 and as XML the same tree and script" label)
                          '(t t) (lambda () (xsw2-round-trip page))))))
  (xi2-check "xsw2 HTML5: the round trip is live — a self-closed output reads differently as HTML5"
             '(nil t) (lambda () (let ((r (xsw2-round-trip "<!DOCTYPE html><html xmlns=\"http://www.w3.org/1999/xhtml\"><head><title>t</title></head><body><p><output id=\"o\"/><span>x</span></p></body></html>")))
                                   (if (stringp r) (list nil t) r))))
  (xi2-check "xsw2 HTML5: the round trip is live — an escaped && in a script reads differently as HTML5"
             '(t nil) (lambda () (xsw2-round-trip "<!DOCTYPE html><html xmlns=\"http://www.w3.org/1999/xhtml\"><head><title>t</title></head><body><script>var a = 1 &amp;&amp; 2;</script></body></html>")))
  (xi2-check "xsw2 HTML5: the strict reading is live — a stray end tag is a parse error"
             t (lambda () (stringp (xsw2-round-trip "<!DOCTYPE html><html xmlns=\"http://www.w3.org/1999/xhtml\"><head><title>t</title></head><body></p></body></html>"))))
  (xsw2-a11y-cells)
  (xsw2-unit-cells)
  (dolist (nested '(nil t)) (xsw2-live-cells nested)))
