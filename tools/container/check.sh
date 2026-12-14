#!/bin/bash
# tools/container/check.sh WORKTREE LISP-FILE [CPUS] [MEMORY]
#
# A FOCUSED check in a resource-capped OrbStack container, so concurrent work
# cannot starve the full gate — the constraint the whole schedule is
# organised around (memory feedback_full_gate_is_the_constraint). The full
# gate itself stays on the host, uncapped.
#
#   - SBCL is clxv/sbcl:2.6.9 (tools/container/build.sh): the gate's version.
#   - The project's dependency closure (tools/remote-gate.sh closure — the
#     same 61 directories the remote gate ships), WORKTREE, LISP-FILE's
#     directory and the corpora cache are mounted READ-ONLY at their host
#     paths, so one source registry serves host and container alike.
#     --mount, not -v: one closure path contains a colon (qlot:/localhost/…).
#   - The registry is PINNED: WORKTREE first, :ignore-inherited-configuration.
#   - FASLs go to a named volume (clxv-fasl-2.6.9), never the host cache: the
#     clone-run FASL poisoning cannot happen here.
#
# Measured 2026-10-03 on the Apple M5 Max machine (load + fn/format-number + the gated QT3
# sets, warm FASLs): host 4.2-4.6 s; container 8 CPUs 4.4 s, 2 CPUs/4 GB
# 4.4-4.5 s, 1 CPU/3.5 GB 4.5 s — identical answers (248/252, 11758/0). The
# caps cost a single-threaded check nothing; a container's FIRST run pays
# the cold page cache of the mounts (16 s), and a cold compile is ~35 s.
# Each invocation also walks the closure on the host first (~6 s wall).
set -eu
WT=$(cd "$1" && pwd); SCRIPT=$(cd "$(dirname "$2")" && pwd)/$(basename "$2")
CPUS=${3:-2}; MEM=${4:-4g}
PRIMARY=$(cd "$(dirname "$0")/../.." && pwd -P)
CORPORA="$HOME/.cache/cl-xml-vocabularies/corpora"
DEPS=$(mktemp); trap 'rm -f "$DEPS"' EXIT
"$PRIMARY/tools/remote-gate.sh" closure > "$DEPS"
[ -s "$DEPS" ] || { echo "check.sh: the closure walk found no dependencies — refusing" >&2; exit 2; }
mounts=()
bind() { mounts+=(--mount "type=bind,source=$1,target=$1,readonly"); }
while read -r d; do bind "$d"; done < "$DEPS"
bind "$WT"; bind "$(dirname "$SCRIPT")"; [ -d "$CORPORA" ] && bind "$CORPORA"
reg="(:source-registry (:directory \"$WT/\") $(sed 's|.*|(:directory "&")|' "$DEPS" | tr '\n' ' ') :ignore-inherited-configuration)"
docker run --rm --cpus "$CPUS" --memory "$MEM" \
  -v clxv-fasl-2.6.9:/fasl "${mounts[@]}" \
  -e HOME="$HOME" -w "$WT" clxv/sbcl:2.6.9 \
  sbcl --dynamic-space-size 3072 --non-interactive \
    --eval '(require :asdf)' \
    --eval "(asdf:initialize-source-registry '$reg)" \
    --eval "(asdf:initialize-output-translations '(:output-translations (t (\"/fasl\" :implementation :**/ :*.*.*)) :ignore-inherited-configuration))" \
    --load "$SCRIPT"
