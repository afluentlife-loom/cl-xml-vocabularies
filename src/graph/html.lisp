;;;; html.lisp — self-contained HTML visualization projector.
;;;;
;;;; One more method on PROJECT (the same seam as lpg/cypher/rdf): the
;;;; graph rendered as a single self-contained HTML page — inline CSS
;;;; and JS, no CDN, no network. Lesson taken from the graphify
;;;; comparison (2026-08, see narrative graph-substrate-lessons-2026-08):
;;;; its graph.html is the feature worth having; its unpkg dependency is
;;;; the flaw worth not having.
;;;;
;;;; Encoding decisions (dataviz discipline, validated 2026-08-02):
;;;;   - Node color = top 3 groups by node count in the GROUP-LAYER
;;;;     (default :package), palette slots 1-3 — the 3-slot categorical
;;;;     set validates all-pairs in both light and dark modes; remaining
;;;;     groups fold to a neutral "Other", per the series-cap rule for
;;;;     scatter-like forms. Identity is never color-alone: group names
;;;;     ride the legend, tooltip, and detail panel.
;;;;   - Edge provenance (the :provenance layer) is structural, not
;;;;     color: :inferred edges render DASHED, observed edges solid —
;;;;     graphify's EXTRACTED/INFERRED distinction, kept visible.
;;;;   - Light/dark both selected, swapped by prefers-color-scheme and
;;;;     a data-theme stamp, per the palette reference.
;;;;
;;;; (project (make-html-projector :title "…") graph) -> HTML string.
;;;; (save-graph-html graph path &key title group-layer) -> path.

(in-package #:cl-xml-vocabularies/graph)

(defstruct (html-projector
            (:constructor make-html-projector (&key (title "pgraph")
                                                    (group-layer :package))))
  (title "pgraph" :type string)
  (group-layer :package))

;;; ------------------------------------------------------------------
;;; JS-literal rendering (self-contained page: data is inlined, so
;;; strings must be escaped and "</" broken to keep the script intact)
;;; ------------------------------------------------------------------

(defun %js-str (v)
  (let ((s (princ-to-string v)))
    (with-output-to-string (out)
      (write-char #\" out)
      (loop for i below (length s)
            for ch = (char s i)
            do (case ch
                 (#\" (write-string "\\\"" out))
                 (#\\ (write-string "\\\\" out))
                 (#\Newline (write-string "\\n" out))
                 (#\/ (if (and (plusp i) (char= (char s (1- i)) #\<))
                          (write-string "\\/" out)
                          (write-char ch out)))
                 (t (write-char ch out))))
      (write-char #\" out))))

;;; ------------------------------------------------------------------
;;; Data preparation
;;; ------------------------------------------------------------------

(defun %group-assignments (graph group-layer-name)
  "Group each node by its GROUP-LAYER-NAME property. Returns
\(values group-names node->group-index) where GROUP-NAMES lists the top
3 groups by node count followed by \"Other\" (index 3), matching the
all-pairs-validated 3-slot palette."
  (let ((layer (property-layer group-layer-name))
        (counts (make-hash-table :test 'equal)))
    (dolist (n (graph-nodes graph))
      (let ((gv (node-property n layer)))
        (when gv (incf (gethash (princ-to-string gv) counts 0)))))
    (let* ((ranked (sort (loop for k being the hash-keys of counts
                                 using (hash-value c)
                               collect (cons k c))
                         #'> :key #'cdr))
           (top (mapcar #'car (subseq ranked 0 (min 3 (length ranked)))))
           (index (make-hash-table :test 'equal)))
      (loop for name in top for i from 0
            do (setf (gethash name index) i))
      (values (append top (list "Other"))
              (lambda (node)
                (let ((gv (node-property node layer)))
                  (or (and gv (gethash (princ-to-string gv) index))
                      3)))))))

(defun %html-data (graph group-layer-name)
  "Render the NODES / EDGES / GROUPS JS declarations for GRAPH."
  (multiple-value-bind (group-names node-group)
      (%group-assignments graph group-layer-name)
    (let* ((prov (property-layer :provenance))
           (nodes (sort (graph-nodes graph) #'string<
                        :key (lambda (n) (princ-to-string (node-id n)))))
           (idx (make-hash-table :test 'equal))
           (degree (make-hash-table :test 'equal)))
      (loop for n in nodes for i from 0
            do (setf (gethash (node-id n) idx) i))
      (dolist (e (graph-edges graph))
        (incf (gethash (edge-src e) degree 0))
        (incf (gethash (edge-dst e) degree 0)))
      (with-output-to-string (out)
        (write-string "const GROUPS=[" out)
        (loop for g in group-names for sep = "" then ","
              do (format out "~A~A" sep (%js-str g)))
        (format out "];~%const NODES=[")
        (loop for n in nodes for sep = "" then ","
              do (format out "~A{i:~A,g:~D,d:~D}"
                         sep (%js-str (node-id n))
                         (funcall node-group n)
                         (gethash (node-id n) degree 0)))
        (format out "];~%const EDGES=[")
        (let ((first t))
          (dolist (e (graph-edges graph))
            (let ((s (gethash (edge-src e) idx))
                  (d (gethash (edge-dst e) idx)))
              (when (and s d)
                (unless first (write-char #\, out))
                (setf first nil)
                (format out "[~D,~D,~D]" s d
                        (if (eq :inferred (edge-property e prov)) 1 0))))))
        (format out "];~%")))))

;;; ------------------------------------------------------------------
;;; The page
;;; ------------------------------------------------------------------

(defparameter *html-style* "
:root{color-scheme:light;
 --surface:#fcfcfb;--panel:#f4f3f0;--border:#dddcd6;
 --text:#0b0b0b;--text-2:#52514e;
 --s1:#2a78d6;--s2:#eb6834;--s3:#1baf7a;--other:#98968b;
 --edge:rgba(82,81,78,.35)}
@media (prefers-color-scheme:dark){:root:where(:not([data-theme=\"light\"])){
 color-scheme:dark;
 --surface:#1a1a19;--panel:#232322;--border:#3a3936;
 --text:#ffffff;--text-2:#c3c2b7;
 --s1:#3987e5;--s2:#d95926;--s3:#199e70;--other:#7d7c72;
 --edge:rgba(195,194,183,.30)}}
:root[data-theme=\"dark\"]{color-scheme:dark;
 --surface:#1a1a19;--panel:#232322;--border:#3a3936;
 --text:#ffffff;--text-2:#c3c2b7;
 --s1:#3987e5;--s2:#d95926;--s3:#199e70;--other:#7d7c72;
 --edge:rgba(195,194,183,.30)}
*{box-sizing:border-box;margin:0}
body{display:flex;height:100vh;overflow:hidden;background:var(--surface);
 color:var(--text);font:13px/1.45 system-ui,sans-serif}
#side{width:290px;min-width:290px;padding:14px;overflow-y:auto;
 background:var(--panel);border-right:1px solid var(--border)}
#side h1{font-size:15px;margin-bottom:2px}
#side .sub{color:var(--text-2);font-size:12px;margin-bottom:10px}
#q{width:100%;padding:6px 8px;margin-bottom:10px;border-radius:6px;
 border:1px solid var(--border);background:var(--surface);color:var(--text)}
.legend div{display:flex;align-items:center;gap:7px;margin:3px 0;
 color:var(--text-2)}
.legend .chip{width:10px;height:10px;border-radius:50%;flex:none}
.legend .solid,.legend .dashed{width:22px;height:0;border-top:2px solid
 var(--text-2);flex:none}
.legend .dashed{border-top-style:dashed}
#detail{margin-top:12px;padding-top:10px;border-top:1px solid var(--border)}
#detail .id{font-weight:600;word-break:break-all}
#detail .muted{color:var(--text-2)}
#detail ul{margin:4px 0 8px 16px;padding:0;max-height:180px;overflow-y:auto}
#detail li{cursor:pointer;word-break:break-all}
#detail li:hover{text-decoration:underline}
#stage{flex:1;position:relative}
canvas{position:absolute;inset:0;cursor:grab}
#tip{position:absolute;pointer-events:none;display:none;max-width:340px;
 padding:5px 8px;border-radius:6px;background:var(--panel);
 border:1px solid var(--border);color:var(--text);font-size:12px;
 word-break:break-all}
")

(defparameter *html-script* "
const CLR=[getCSS('--s1'),getCSS('--s2'),getCSS('--s3'),getCSS('--other')];
function getCSS(v){return getComputedStyle(document.documentElement)
 .getPropertyValue(v).trim();}
const cv=document.getElementById('cv'),ctx=cv.getContext('2d');
const tip=document.getElementById('tip');
const N=NODES.length;
let W=0,H=0,dpr=window.devicePixelRatio||1;
function resize(){const r=cv.parentElement.getBoundingClientRect();
 W=r.width;H=r.height;cv.width=W*dpr;cv.height=H*dpr;draw();}
window.addEventListener('resize',resize);
// layout state
NODES.forEach((n,i)=>{const a=i*2.3999632;const r=Math.sqrt(i)*14;
 n.x=Math.cos(a)*r;n.y=Math.sin(a)*r;n.vx=0;n.vy=0;
 n.r=3+2*Math.sqrt(n.d||0);if(n.r>14)n.r=14;});
let alpha=1,view={x:0,y:0,k:1},selected=-1,hover=-1,query='';
// grid-approximate repulsion + edge springs + weak centering
function tick(){
 const cell=60,grid=new Map();
 NODES.forEach((n,i)=>{const k=((n.x/cell)|0)+':'+((n.y/cell)|0);
  (grid.get(k)||grid.set(k,[]).get(k)).push(i);});
 NODES.forEach((n,i)=>{
  const gx=(n.x/cell)|0,gy=(n.y/cell)|0;
  for(let ax=gx-1;ax<=gx+1;ax++)for(let ay=gy-1;ay<=gy+1;ay++){
   const b=grid.get(ax+':'+ay);if(!b)continue;
   for(const j of b){if(j===i)continue;const m=NODES[j];
    let dx=n.x-m.x,dy=n.y-m.y,d2=dx*dx+dy*dy;
    if(d2<1e-4){dx=(i-j)*.01;dy=.01;d2=.0002;}
    if(d2<3600){const f=520/d2;n.vx+=dx*f*.016;n.vy+=dy*f*.016;}}}
  n.vx-=n.x*.0009;n.vy-=n.y*.0009;});
 EDGES.forEach(e=>{const a=NODES[e[0]],b=NODES[e[1]];
  const dx=b.x-a.x,dy=b.y-a.y,d=Math.sqrt(dx*dx+dy*dy)||1;
  const f=(d-46)*.004;
  a.vx+=dx/d*f;a.vy+=dy/d*f;b.vx-=dx/d*f;b.vy-=dy/d*f;});
 NODES.forEach(n=>{if(n===drag.node)return;
  n.x+=n.vx*alpha;n.y+=n.vy*alpha;n.vx*=.6;n.vy*=.6;});
 alpha*=.995;}
function toScreen(n){return[(n.x*view.k)+W/2+view.x,(n.y*view.k)+H/2+view.y];}
function draw(){
 ctx.setTransform(dpr,0,0,dpr,0,0);ctx.clearRect(0,0,W,H);
 const edge=getCSS('--edge');
 ctx.lineWidth=1;
 EDGES.forEach(e=>{const a=toScreen(NODES[e[0]]),b=toScreen(NODES[e[1]]);
  ctx.beginPath();ctx.strokeStyle=edge;
  ctx.setLineDash(e[2]?[4,3]:[]);
  ctx.moveTo(a[0],a[1]);ctx.lineTo(b[0],b[1]);ctx.stroke();});
 ctx.setLineDash([]);
 const q=query.toLowerCase();
 NODES.forEach((n,i)=>{const p=toScreen(n);
  const dim=q&&!n.i.toLowerCase().includes(q);
  ctx.beginPath();ctx.globalAlpha=dim?0.12:1;
  ctx.fillStyle=CLR[n.g];
  ctx.arc(p[0],p[1],n.r*Math.sqrt(view.k),0,7);ctx.fill();
  if(i===selected||i===hover){ctx.lineWidth=2;
   ctx.strokeStyle=getCSS('--text');ctx.stroke();ctx.lineWidth=1;}
  ctx.globalAlpha=1;});}
function loop(){if(alpha>.02)tick();draw();requestAnimationFrame(loop);}
// interaction
const drag={node:null,pan:false,px:0,py:0};
function pick(x,y){let best=-1,bd=1e9;
 NODES.forEach((n,i)=>{const p=toScreen(n);
  const dx=p[0]-x,dy=p[1]-y,d=dx*dx+dy*dy,
        r=Math.max(8,n.r*Math.sqrt(view.k))+2;
  if(d<r*r&&d<bd){bd=d;best=i;}});
 return best;}
cv.addEventListener('pointerdown',ev=>{
 const i=pick(ev.offsetX,ev.offsetY);
 if(i>=0){drag.node=NODES[i];select(i);}
 else{drag.pan=true;}
 drag.px=ev.offsetX;drag.py=ev.offsetY;cv.setPointerCapture(ev.pointerId);});
cv.addEventListener('pointermove',ev=>{
 if(drag.node){drag.node.x=(ev.offsetX-W/2-view.x)/view.k;
  drag.node.y=(ev.offsetY-H/2-view.y)/view.k;alpha=Math.max(alpha,.1);}
 else if(drag.pan){view.x+=ev.offsetX-drag.px;view.y+=ev.offsetY-drag.py;
  drag.px=ev.offsetX;drag.py=ev.offsetY;}
 else{hover=pick(ev.offsetX,ev.offsetY);
  if(hover>=0){const n=NODES[hover];tip.style.display='block';
   tip.style.left=(ev.offsetX+14)+'px';tip.style.top=(ev.offsetY+8)+'px';
   tip.textContent=n.i+'  ·  '+GROUPS[n.g]+'  ·  degree '+n.d;}
  else tip.style.display='none';}});
cv.addEventListener('pointerup',()=>{drag.node=null;drag.pan=false;});
cv.addEventListener('wheel',ev=>{ev.preventDefault();
 const f=ev.deltaY<0?1.12:0.89,nk=view.k*f;
 view.x=ev.offsetX-W/2-(ev.offsetX-W/2-view.x)*f;
 view.y=ev.offsetY-H/2-(ev.offsetY-H/2-view.y)*f;
 view.k=nk;},{passive:false});
// adjacency for the detail panel
const OUT=new Map(),IN=new Map();
EDGES.forEach(e=>{(OUT.get(e[0])||OUT.set(e[0],[]).get(e[0])).push(e[1]);
 (IN.get(e[1])||IN.set(e[1],[]).get(e[1])).push(e[0]);});
function select(i){selected=i;const n=NODES[i],el=document.getElementById('detail');
 const li=a=>[...new Set(a||[])].map(j=>
  '<li data-i=\"'+j+'\">'+esc(NODES[j].i)+'</li>').join('');
 el.innerHTML='<div class=\"id\">'+esc(n.i)+'</div>'
  +'<div class=\"muted\">'+esc(GROUPS[n.g])+' · degree '+n.d+'</div>'
  +'<div class=\"muted\">in:</div><ul>'+li(IN.get(i))+'</ul>'
  +'<div class=\"muted\">out:</div><ul>'+li(OUT.get(i))+'</ul>';
 el.querySelectorAll('li').forEach(x=>x.addEventListener('click',
  ()=>{const j=+x.dataset.i;select(j);centre(j);}));}
function centre(i){const n=NODES[i];view.x=-n.x*view.k;view.y=-n.y*view.k;}
function esc(s){return s.replace(/&/g,'&amp;').replace(/</g,'&lt;');}
document.getElementById('q').addEventListener('input',
 ev=>{query=ev.target.value;});
resize();loop();
")

(defmethod project ((p html-projector) g)
  (let ((data (%html-data g (html-projector-group-layer p)))
        (title (html-projector-title p))
        (nodes (length (graph-nodes g)))
        (edges (length (graph-edges g))))
    (with-output-to-string (out)
      (format out "<!DOCTYPE html>~%<html><head><meta charset=\"utf-8\">~%")
      (format out "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">~%")
      (format out "<title>~A</title>~%<style>~A</style></head>~%<body>~%"
              title *html-style*)
      (format out "<div id=\"side\"><h1>~A</h1>~%" title)
      (format out "<div class=\"sub\">~D nodes · ~D edges</div>~%" nodes edges)
      (format out "<input id=\"q\" type=\"search\" placeholder=\"filter by id…\">~%")
      (write-string "<div class=\"legend\" id=\"legend\"></div>
<div class=\"legend\"><div><span class=\"solid\"></span>observed edge</div>
<div><span class=\"dashed\"></span>inferred edge</div></div>
<div id=\"detail\"><div class=\"muted\">click a node…</div></div></div>
<div id=\"stage\"><canvas id=\"cv\"></canvas><div id=\"tip\"></div></div>
<script>
" out)
      (write-string data out)
      (write-string "const LC=['--s1','--s2','--s3','--other'];
document.getElementById('legend').innerHTML=GROUPS.map((g,i)=>
 '<div><span class=\"chip\" style=\"background:var('+LC[i]+')\"></span>'
 +g.replace(/&/g,'&amp;').replace(/</g,'&lt;')+'</div>').join('');
" out)
      (write-string *html-script* out)
      (write-string "</script></body></html>" out))))

(defun save-graph-html (graph path &key (title "pgraph") (group-layer :package))
  "Project GRAPH through the HTML projector and write the page to PATH.
Returns PATH."
  (with-open-file (out path :direction :output
                            :if-exists :supersede
                            :if-does-not-exist :create)
    (write-string (project (make-html-projector :title title
                                                :group-layer group-layer)
                           graph)
                  out))
  path)
