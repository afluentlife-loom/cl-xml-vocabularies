#!/usr/bin/env python3
"""xforms/tools/android-replay.py -- a trace (the porting spec's Replay
section, selvedge-remote/spec/rendering.xml) driven on the Android app with
adb input events, the screen read back after each step (plan-0008 C4,
2026-10-26).

    android-replay.py FORM.xhtml TRACE.json OUT-DIR [--back-by key|arrow]

Each step is done as a user does it, through the app:
  {"control": ID, "value": TEXT}   the field xf-ID-field tapped, cleared,
                                   TEXT typed (adb input text), then Tab: the
                                   focus moves on, so the value is sent
                                   (XForms 1.1 §8.1.2) with no DOMActivate;
  {"control": ID, "event": "DOMActivate"}
                                   an input: its field focused and Return
                                   pressed; a case's back trigger (a trigger
                                   of FORM with appearance sr:back, drawn as
                                   the top bar's arrow): the system back key,
                                   or with --back-by arrow alternately the
                                   arrow; any other trigger: its button
                                   tapped;
  {"expect": ...}                  nothing done: the oracle judges it against
                                   the screen after the step before.
After every action the screen's uiautomator XML and a screenshot are saved
as OUT-DIR/c4-NN.xml/.png, and OUT-DIR/c4-observations.xml gathers every
step with its screen's xf- nodes, for xforms/tools/replay-oracle.lisp to
compare with the FormModel. Text only ASCII: adb's input text types nothing
else (plan-0008 H7)."""
import json, os, re, subprocess, sys, time
import xml.etree.ElementTree as ET
from xml.sax.saxutils import quoteattr

ADB = os.path.expanduser("~/Library/Android/sdk/platform-tools/adb")
ENTER, BACK, TAB = 66, 4, 61


def adb(*args, check=True):
    return subprocess.run([ADB, *args], capture_output=True, text=True, check=check).stdout


def nodes():
    for _ in range(6):
        if "dumped" in adb("shell", "uiautomator", "dump", "/sdcard/ui.xml", check=False):
            break
        time.sleep(0.5)
    xml = adb("shell", "cat", "/sdcard/ui.xml")
    return xml, [n.attrib for n in ET.fromstring(xml).iter("node")]


def present(rid):
    _, ns = nodes()
    hit = [n for n in ns if n.get("resource-id") == rid]
    return hit[0] if hit else None


def find(rid):
    """The node RID, scrolling the form down to it, then back up if absent.
    The swipes stay above an on-screen keyboard (the lower part of the
    screen): one across it is glide typing."""
    for direction in ("1100 500", "500 1100"):
        for _ in range(6):
            hit = present(rid)
            if hit:
                return hit
            a, b = direction.split()
            adb("shell", "input", "swipe", "540", a, "540", b, "300")
            time.sleep(0.4)
    raise RuntimeError("no node %s on the screen" % rid)


def back_triggers(form):
    """The ids of FORM's triggers whose appearance is sr:back."""
    root = ET.parse(form).getroot()
    xf, sr = "{http://www.w3.org/2002/xforms}", "urn:selvedge:rendering"
    out = set()
    for t in root.iter(xf + "trigger"):
        a = t.get("appearance", "")
        if a.endswith(":back"):
            out.add(t.get("id"))
    return out


def tap(node):
    x1, y1, x2, y2 = map(int, re.findall(r"\d+", node["bounds"]))
    adb("shell", "input", "tap", str((x1 + x2) // 2), str((y1 + y2) // 2))
    time.sleep(0.4)


def key(code):
    adb("shell", "input", "keyevent", str(code))


def act(step, back_by, backs_done, backs):
    control = step["control"]
    if "value" in step:
        tap(find("xf-%s-field" % control))
        adb("shell", "input", "keycombination", "113", "29")  # ctrl+a
        key(67)                                                 # delete
        adb("shell", "input", "text", step["value"].replace(" ", "%s"))
        time.sleep(0.3)
        key(TAB)
        return "typed, then Tab"
    if control in backs:
        button = present("xf-%s-button" % control)
        if button is None:
            raise RuntimeError("no back arrow for %s on the screen" % control)
        if back_by == "arrow" and backs_done % 2 == 1:
            tap(button)
            return "the top bar's back arrow"
        key(BACK)
        return "the system back key"
    if present("xf-%s-button" % control) is None:
        tap(find("xf-%s-field" % control))
        key(ENTER)
        return "Return in its field"
    tap(present("xf-%s-button" % control))
    return "its button tapped"


def screen_element(name, xml):
    out = ['    <screen file=%s>' % quoteattr(name + ".xml")]
    for n in ET.fromstring(xml).iter("node"):
        rid = n.get("resource-id", "")
        if rid.startswith("xf-"):
            out.append('      <node id=%s text=%s desc=%s/>' % (quoteattr(rid), quoteattr(n.get("text", "")),
                                                             quoteattr(n.get("content-desc", ""))))
    out.append("    </screen>")
    return "\n".join(out)


def main():
    form, trace_path, out = sys.argv[1], sys.argv[2], sys.argv[3]
    backs = back_triggers(form)
    back_by = sys.argv[sys.argv.index("--back-by") + 1] if "--back-by" in sys.argv else "key"
    os.makedirs(out, exist_ok=True)
    trace = json.load(open(trace_path, encoding="utf-8"))
    adb("shell", "am", "force-stop", "xforms.app")
    adb("shell", "am", "start", "-n", "xforms.app/.MainActivity")
    time.sleep(5)
    steps, backs_done, shot = [], 0, 0

    def snapshot():
        nonlocal shot
        name = "c4-%02d" % shot
        shot += 1
        time.sleep(1.5)
        xml, _ = nodes()
        open(os.path.join(out, name + ".xml"), "w", encoding="utf-8").write(xml)
        png = subprocess.run([ADB, "exec-out", "screencap", "-p"], capture_output=True, check=True).stdout
        open(os.path.join(out, name + ".png"), "wb").write(png)
        return screen_element(name, xml)

    steps.append('  <step n="0" kind="start">\n%s\n  </step>' % snapshot())
    for i, step in enumerate(trace, 1):
        if "expect" in step:
            body = "".join('<case switch=%s case=%s/>' % (quoteattr(k), quoteattr(v)) for k, v in step["expect"].get("case", {}).items())
            body += "".join('<value control=%s text=%s/>' % (quoteattr(k), quoteattr(v)) for k, v in step["expect"].get("value", {}).items())
            steps.append('  <step n="%d" kind="expect">%s</step>' % (i, body))
            continue
        how = act(step, back_by, backs_done, backs)
        if "event" in step and how.startswith("the"):
            backs_done += 1
        kind = "value" if "value" in step else "event"
        attrs = 'control=%s %s how=%s' % (quoteattr(step["control"]),
                                          ('value=%s' % quoteattr(step["value"])) if kind == "value"
                                          else ('event=%s' % quoteattr(step["event"])), quoteattr(how))
        steps.append('  <step n="%d" kind="%s" %s>\n%s\n  </step>' % (i, kind, attrs, snapshot()))
        print("step %d: %s %s — %s" % (i, step["control"], step.get("value", step.get("event")), how), flush=True)
    with open(os.path.join(out, "c4-observations.xml"), "w", encoding="utf-8") as f:
        f.write('<?xml version="1.0" encoding="UTF-8"?>\n<replay trace=%s>\n%s\n</replay>\n'
                % (quoteattr(os.path.basename(trace_path)), "\n".join(steps)))


if __name__ == "__main__":
    main()
