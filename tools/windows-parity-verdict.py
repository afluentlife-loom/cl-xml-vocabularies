#!/usr/bin/env python3
"""tools/windows-parity-verdict.py — the windows-parity stage's verdict
(plan-1161; plan-1134 R1, plan-1155 Q1): the gate's results streams of the
same blocks run on the WSL SBCL and on SBCL for Windows from copies of one
commit, judged against data/windows-platform-differences.sexp.

  python3 -I tools/windows-parity-verdict.py [--block B] LINUX_OUT WINDOWS_OUT LIST [LABELS]

LINUX_OUT and WINDOWS_OUT hold BLOCK.xml streams (windows-parity-measure.sh's
out/); LIST is the named platform-difference list; LABELS, when given, a file
of the suite labels the run covers, one per line (else: every suite either
stream holds). --block B judges block B's streams alone (the stage's early
mode, after each block).

A SUITE DIFFERS when one side lacks it or has no result, when its pass or fail
count differs, when any check's outcome differs, or — counts equal — when its
result's error text differs once paths, addresses and numbers are taken out
(plan-1181 S1, plan-1174 F6: event-store failed 0/1 on both systems, for two
causes); a CASE differs when a corpus case's outcome or code differs or one
side lacks it. Seconds never.

A DEAD BLOCK (plan-1181 S1, plan-1174 F3): each half's runs.tsv, beside its
out/, says which blocks DIED (no RUN-1126 line) or were capped; each is RED by
name with its log's last lines, and a label that half lacks, or has no result
for, because its block died there is that block's — never "only on linux".

Exit 0 GREEN; 1 RED with every red line a named entry's (NO LONGER DIFFERS,
NAMES NO CELLS, FAILS short of its :fails); 2 RED with an UNNAMED one — a
difference beyond the named entries, or a dead block — which the stage's early
mode stops on (decision #82).

RED for any differing suite whose label the list names nowhere (:suites,
:cells, :undetermined), any differing case not in :cases, and any named entry
of a label the run covers that NO LONGER DIFFERS — the list stays exactly the
differences. A label named in :suites or :undetermined is named whole; one
named only in :cells is judged by the cells its entries name (plan-1170,
plan-1161 R2: JUDGE-CELLS) — :checks, prefixes of check names, and :fails,
Windows's fail count less Linux's — so a new Windows-only red inside it is
RED. GREEN otherwise; there is no tolerance beyond the list. The last
line is `WINDOWS-PARITY-VERDICT GREEN|RED' with the counts.

The streams are read structurally (ElementTree, the stream's namespace),
never by line; a stream a run left open, even inside a tag, is read
incrementally to its cut (plan-1134's diff-results.py, whose reader this was;
plan-1181 S1)."""
import os
import re
import sys
import xml.etree.ElementTree as ET

NS = "{urn:cl-xml-vocabularies:gate-results}"


def read_stream(path):
    """(gate element or None, None or why it was cut). A stream a process left
    unfinished — capped, or dead mid-write, perhaps INSIDE a tag (plan-1174 F3:
    `<suite name="net-quic" started="…"' and no `>') — is read incrementally:
    every element that was complete is kept, a partial tag at the cut is
    dropped, what was open is closed (plan-1181 S1). Unreadable only when not
    even the root's start tag was written."""
    text = open(path, encoding="utf-8", errors="replace").read()
    try:
        return ET.fromstring(text), None
    except ET.ParseError:
        pass
    parser = ET.XMLPullParser(events=("start", "end"))
    root, stack, broken = None, [], None
    try:
        parser.feed(text)
    except ET.ParseError as e:
        broken = str(e)
    for event, el in parser.read_events():
        if event == "start":
            if root is None:
                root = el
            stack.append(el)
        else:
            stack.pop()
    if root is None:
        return None, "unreadable"
    tail = text[text.rfind(">") + 1:]
    where = " > ".join(e.tag.replace(NS, "") + (f" {e.get('name')}" if e.get("name") else "")
                       for e in stack) or "after the root"
    why = (f"malformed ({broken}); read to there, inside {where}" if broken else
           f"cut inside {where}" + ("; a partial tag dropped" if "<" in tail else ""))
    return root, why


def runs_tsv(out_dir):
    """The half's runs.tsv beside OUT_DIR (windows-parity-run-blocks.sh writes
    LOGDIR/runs.tsv, windows-parity-measure.sh copies the streams to
    LOGDIR/out): {block: (wall, line, mode)}; {} when there is none."""
    logdir = os.path.dirname(os.path.abspath(out_dir))
    path = os.path.join(logdir, "runs.tsv")
    rows = {}
    if os.path.exists(path):
        for line in open(path, encoding="utf-8", errors="replace"):
            parts = line.rstrip("\n").split("\t", 3)
            if len(parts) == 4:
                rows[parts[1]] = (parts[2], parts[3], parts[0])
    return rows


def last_output(out_dir, mode, block, n=4):
    """What a block's log (LOGDIR/MODE-BLOCK.log) last said: the last
    unhandled condition SBCL reported in it (its `Unhandled …' or `debugger
    invoked …' paragraph, up to the backtrace) when there is one, then its
    last N non-empty lines that are not backtrace frames."""
    log = os.path.join(os.path.dirname(os.path.abspath(out_dir)), f"{mode}-{block}.log")
    if not os.path.exists(log):
        return f"(no log at {log})"
    lines = [l.strip() for l in open(log, encoding="utf-8", errors="replace").read().replace("\r", "").splitlines()
             if l.strip()]
    said = []
    starts = [i for i, l in enumerate(lines) if l.startswith(("Unhandled ", "debugger invoked"))]
    if starts:
        for l in lines[starts[-1]:]:
            if l.startswith(("See also:", "Backtrace for", "Type HELP", "restarts (invokable")):
                break
            said.append(l)
    frames = re.compile(r"^\d+: ")
    after = lines
    if said:
        bt = [i for i, l in enumerate(lines) if l.startswith("Backtrace for") and i > starts[-1]]
        after = lines[bt[-1] + 1:] if bt else lines[starts[-1] + len(said):]
    tail = [l for l in after if not frames.match(l)][-n:]
    return " | ".join(l[:200] for l in said + ["…"] + tail if l) if said else " | ".join(l[:200] for l in tail)


def dead_blocks(out_dir):
    """{block: (DIED|CAPPED, why)} for each block whose run left no RUN-1126
    line (DIED) or ended at its cap (RUN-1126-CAP), with its log's last
    output."""
    dead = {}
    for block, (wall, line, mode) in runs_tsv(out_dir).items():
        if line.startswith("DIED") or line.startswith("RUN-1126-CAP"):
            what = "DIED" if line.startswith("DIED") else "CAPPED"
            dead[block] = (what, f"after {wall} s; its last output: {last_output(out_dir, mode, block)}")
    return dead


def norm_error(text):
    """An error text with what differs per run or per host taken out: paths
    (a quoted string with a / or \\ in it, or a bare one), addresses ({…}),
    numbers, and runs of white space. What is left is the cause."""
    if not text:
        return ""
    t = re.sub(r'(#P)?"[^"]*[/\\][^"]*"', "<path>", text)
    t = re.sub(r"(?:[A-Za-z]:)?(?:[\\/][^\s\\/\"'>]+)+[\\/]?", "<path>", t)
    t = re.sub(r"\{[0-9A-Fa-f]+\}", "{…}", t)
    t = re.sub(r"\d+", "N", t)
    return " ".join(t.split())


def side(out_dir, only=None):
    """suites {suite: row}, cases {(corpus, set, name): (outcome, code)},
    checks {(suite, name): outcome}, truncated [(block, why)], blocks {suite:
    block}, dead {block: (what, why)}, case_blocks {case key: block}. ONLY, a block
    name: that block's stream alone."""
    suites, cases, checks, truncated, blocks, case_blocks = {}, {}, {}, [], {}, {}
    dead = dead_blocks(out_dir)
    if only is not None:
        dead = {b: w for b, w in dead.items() if b == only}
    for f in sorted(os.listdir(out_dir)):
        if not f.endswith(".xml") or (only is not None and f[:-4] != only):
            continue
        gate, cut = read_stream(os.path.join(out_dir, f))
        if gate is None:
            truncated.append((f[:-4], cut))
            continue
        if cut:
            truncated.append((f[:-4], "closed by the reader: " + cut))
        for s in gate.iter(NS + "suite"):
            name = s.get("name")
            blocks[name] = f[:-4]
            r = s.find(NS + "result")
            row = {"pass": None, "fail": None, "error": None}
            if r is not None:
                row = {"pass": r.get("pass", ""), "fail": r.get("fail", ""), "error": r.get("error")}
            suites[name] = row
            for c in s.iter(NS + "cases"):
                corpus, cset = c.get("corpus"), c.get("set")
                p = c.find(NS + "pass")
                if p is not None and p.text:
                    for tok in p.text.split():
                        cases[(corpus, cset, tok)] = ("pass", "")
                        case_blocks[(corpus, cset, tok)] = f[:-4]
                for k in c.iter(NS + "case"):
                    cases[(corpus, cset, k.get("name"))] = (k.get("outcome"), k.get("code", ""))
                    case_blocks[(corpus, cset, k.get("name"))] = f[:-4]
            for k in s.iter(NS + "check"):
                checks[(name, k.get("name"))] = k.get("outcome")
    return suites, cases, checks, truncated, blocks, dead, case_blocks


# ---- the list: a small reader for its subset of s-expressions ----

def sexp_tokens(text):
    i, n = 0, len(text)
    while i < n:
        c = text[i]
        if c == ";":
            while i < n and text[i] != "\n":
                i += 1
        elif c.isspace():
            i += 1
        elif c in "()":
            yield c
            i += 1
        elif c == '"':
            j, buf = i + 1, []
            while text[j] != '"':
                if text[j] == "\\":
                    j += 1
                buf.append(text[j])
                j += 1
            yield ("str", "".join(buf))
            i = j + 1
        else:
            j = i
            while j < n and not text[j].isspace() and text[j] not in '()";':
                j += 1
            yield ("sym", text[i:j].lower())
            i = j


def sexp_read(text):
    stack, top = [[]], None
    for t in sexp_tokens(text):
        if t == "(":
            stack.append([])
        elif t == ")":
            top = stack.pop()
            stack[-1].append(top)
        else:
            stack[-1].append(t[1])
    return stack[0][0]


def entry_keys(entry):
    """An entry's keyword arguments after (LABEL REASON): {':checks': [...], ...}."""
    rest = entry[2:]
    return {k: v for k, v in zip(rest[0::2], rest[1::2])}


def read_list(path):
    """labels {label: [(kind, reason, keys)]}, cases {(corpus, set, case): reason}."""
    plist = sexp_read(open(path, encoding="utf-8").read())
    out = {}
    for k, v in zip(plist[0::2], plist[1::2]):
        out[k] = v
    labels = {}
    for kind in (":suites", ":cells", ":undetermined"):
        for entry in out.get(kind, []):
            labels.setdefault(entry[0], []).append((kind, entry[1], entry_keys(entry)))
    cases = {(e[0], e[1], e[2]): e[3] for e in out.get(":cases", [])}
    return labels, cases


def judge_cells(s, entries, lin, win):
    """A label named only in :cells, judged by the cells its entries name
    (plan-1170; plan-1161 R2): (ok-detail, [red lines]).

    A CHECK DIFFERS when its outcome differs between the systems. One that
    passes on one side and is absent on the other is a check whose name
    carries a per-run value, or a skip: counted, not judged. Every other
    differing check — a fail on one side only — must start with one of the
    entries' :checks prefixes; every prefix must match a differing check;
    and where entries give :fails, Windows's fail count less Linux's must be
    their sum (a suite whose stream carries only its counts). An entry with
    neither names nothing, and is RED."""
    red = []
    a, b = lin[0].get(s), win[0].get(s)
    if a is None or b is None or a["pass"] is None or b["pass"] is None:
        return None, [f"NO RESULT {s} on {'linux' if a is None or a['pass'] is None else 'windows'}: "
                      f"a :cells label runs on both systems"]
    prefixes, fails = [], None
    for _, _, keys in entries:
        if ":checks" not in keys and ":fails" not in keys:
            red.append(f"NAMES NO CELLS {s}: its :cells entry gives neither :checks nor :fails")
        prefixes += keys.get(":checks", [])
        if ":fails" in keys:
            fails = (fails or 0) + int(keys[":fails"])
    differing = sorted(k[1] for k in set(lin[2]) | set(win[2])
                       if k[0] == s and lin[2].get(k) != win[2].get(k))
    renamed = [n for n in differing if {lin[2].get((s, n)), win[2].get((s, n))} <= {"pass", None}]
    judged = [n for n in differing if n not in renamed]
    for n in judged:
        if not any(n.startswith(p) for p in prefixes):
            red.append(f"UNNAMED check {s}: {n[:200]} (linux {lin[2].get((s, n))}, "
                       f"windows {win[2].get((s, n))})")
    for p in prefixes:
        if not any(n.startswith(p) for n in differing):
            red.append(f"NO LONGER DIFFERS {s} check {p!r}: remove it from the entry's :checks")
    delta = int(b["fail"] or 0) - int(a["fail"] or 0)
    if fails is not None and delta != fails:
        red.append(f"FAILS {s}: windows fails {delta:+d} on linux's, "
                   f"{'beyond' if delta > fails else 'short of'} the entry's :fails {fails}")
    ok = (f"{len(judged)} differing check(s) named by {len(prefixes)} prefix(es)"
          + (f", fails {delta:+d} as :fails" if fails is not None else "")
          + (f"; {len(renamed)} pass/absent" if renamed else ""))
    return ok, red


STOPS = ("UNNAMED", "DIED", "CAPPED", "NO RESULT")


def unnamed(line):
    """A red line beyond the named entries (decision #82's early stop):
    an unnamed difference, check or case; a dead block; a :cells label
    without a result; Windows failing beyond an entry's :fails."""
    return line.startswith(STOPS) or (line.startswith("FAILS") and " beyond " in line)


def main():
    args = sys.argv[1:]
    only = None
    if "--block" in args:
        i = args.index("--block")
        only = args[i + 1]
        del args[i:i + 2]
    lin_dir, win_dir, list_path = args[0:3]
    covered = None
    if len(args) > 3:
        covered = {l.strip() for l in open(args[3]) if l.strip()}
    lin, win = side(lin_dir, only), side(win_dir, only)
    named, named_cases = read_list(list_path)
    red, green = [], []
    for block, why in lin[3]:
        print(f"note: linux stream {block}: {why}")
    for block, why in win[3]:
        print(f"note: windows stream {block}: {why}")
    suites = sorted(set(lin[0]) | set(win[0]))

    # a dead block: RED by name; what its side lacks for it is its, not judged
    lost = {}   # suite -> (side, block)
    for name, here, there in (("linux", lin, win), ("windows", win, lin)):
        for s in suites:
            row = here[0].get(s)
            block = here[4].get(s) or there[4].get(s)
            if block in here[5] and (row is None or row["pass"] is None):
                lost[s] = (name, block)
    for name, here in (("linux", lin), ("windows", win)):
        for block, (what, why) in sorted(here[5].items()):
            gone = sorted(s for s, (n, b) in lost.items() if n == name and b == block)
            red.append(f"{what} block {block} on {name}: {why}"
                       + (f"; not reached there: {', '.join(gone)}" if gone else ""))
    if covered is None:
        covered = set(suites)
    covered -= set(lost)

    differing = {}
    for s in suites:
        if s in lost:
            continue
        a, b = lin[0].get(s), win[0].get(s)
        why = []
        if a is None or b is None:
            why.append(f"only on {'windows' if a is None else 'linux'}")
        else:
            if a["pass"] is None or b["pass"] is None:
                why.append("no result on " + ("linux" if a["pass"] is None else "windows"))
            elif (a["pass"], a["fail"]) != (b["pass"], b["fail"]):
                why.append(f"linux {a['pass']}/{a['fail']}, windows {b['pass']}/{b['fail']}")
            elif norm_error(a["error"]) != norm_error(b["error"]):
                # equal counts, different causes (internal record of 2026-12-19 F6)
                one_line = lambda e: " ".join((e or "(none)").split())[:200]
                why.append(f"error differs at equal counts {a['pass']}/{a['fail']}: "
                           f"linux «{one_line(a['error'])}», windows «{one_line(b['error'])}»")
        checks = sorted({k for k in set(lin[2]) | set(win[2]) if k[0] == s
                         and lin[2].get(k) != win[2].get(k)})
        if checks:
            why.append(f"{len(checks)} check(s) differ, first: {checks[0][1][:160]} "
                       f"(linux {lin[2].get(checks[0])}, windows {win[2].get(checks[0])})")
        if why:
            differing[s] = why
    for s, why in sorted(differing.items()):
        if s not in named:
            red.append(f"UNNAMED difference {s}: {'; '.join(why)}")
            continue
        kinds = ", ".join(sorted({k for k, _, _ in named[s]}))
        if kinds == ":cells":
            ok, cell_red = judge_cells(s, named[s], lin, win)
            red += cell_red
            if not cell_red:
                green.append(f"named (:cells) {s}: {why[0] if why else ''}; {ok}")
        else:
            green.append(f"named ({kinds}) {s}: {'; '.join(why)}")
    for s, entries in sorted(named.items()):
        if s in covered and s not in differing:
            for kind, _, _ in entries:
                red.append(f"NO LONGER DIFFERS {s} (named in {kind}): remove it from the list")

    def case_lost(k):
        for here in (lin, win):
            if k not in here[1]:
                other = win if here is lin else lin
                if other[6].get(k) in here[5]:
                    return True
        return False
    all_cases = set(lin[1]) | set(win[1])
    lost_cases = {k for k in all_cases if case_lost(k)}
    case_diff = sorted(k for k in all_cases - lost_cases if lin[1].get(k) != win[1].get(k))
    for k in case_diff:
        if k in named_cases:
            green.append(f"named case {k}")
        else:
            red.append(f"UNNAMED case {'/'.join(k)}: linux {lin[1].get(k)}, windows {win[1].get(k)}")
    for k in sorted(named_cases):
        if k not in case_diff and k not in lost_cases and (k in lin[1] or k in win[1]):
            red.append(f"NO LONGER DIFFERS case {'/'.join(k)}: remove it from the list")
    for line in green:
        print("  ok   " + line)
    for line in red:
        print("  RED  " + line)
    stops = [l for l in red if unnamed(l)]
    print(f"WINDOWS-PARITY-VERDICT {'RED' if red else 'GREEN'}{f' block {only}' if only else ''} "
          f"suites {len(suites)}, cases {len(all_cases)}, differing {len(differing)} suite(s) "
          f"{len(case_diff)} case(s), named {len(green)}, red {len(red)}, unnamed {len(stops)}"
          + (f", dead {len(lin[5]) + len(win[5])} block(s) ({len(lost)} label(s), {len(lost_cases)} case(s) not reached)"
             if lin[5] or win[5] else ""))
    return 2 if stops else 1 if red else 0


if __name__ == "__main__":
    sys.exit(main())
