#!/bin/sh
# tools/engine-host.sh — the engine host (internal record of 2026-11-18) on a play worktree's
# PINNED warm image: never the shared development image.
#
#   tools/engine-host.sh start   NAME   # serve NAME's image (cl-xml-vocabularies/impl, cl-archive-xpath) and load the host
#   tools/engine-host.sh restart NAME   # restart that image and load the host again
#   tools/engine-host.sh stop    NAME
#   tools/engine-host.sh status  NAME
#   tools/engine-host.sh query   NAME TARGET LANGUAGE TEXT [code-dom] [VERSION]   # one request, the answer as JSON
#
# The image is tools/play-worktree.sh's (serve / restart / stop): pinned to
# the worktree, leak-checked over its life, idle-stopped after
# $PLAY_SERVE_IDLE seconds. The host (tools/engine-host.lisp) logs every
# request to ROOT/.state/NAME/engine-host/requests.jsonl; tools/host-gaps.lisp
# lists that log's gaps; tools/engine-host-mcp.lisp is the MCP stdio server
# that forwards to the same image.
set -eu
here=$(cd "$(dirname "$0")" && pwd -P)
pw="$here/play-worktree.sh"
cmd=${1:-}; name=${2:-}
[ -n "$cmd" ] && [ -n "$name" ] || { sed -n '5,10p' "$0" | sed 's/^# \{0,1\}//'; exit 2; }
shift 2
load_host() { "$pw" load "$name" "$here/engine-host.lisp" > /dev/null && echo "engine host loaded into $name's image"; }
# a Lisp string literal: \ and " escaped
lit() { printf '"%s"' "$(printf '%s' "$1" | sed 's/\\/\\\\/g; s/"/\\"/g')"; }
case "$cmd" in
  start)   "$pw" serve "$name" --dynamic-space-size 3072 cl-xml-vocabularies/impl cl-archive-xpath; load_host;;
  restart) "$pw" restart "$name"; load_host;;
  stop)    "$pw" stop "$name";;
  status)  "$pw" status "$name";;
  query)
    [ $# -ge 3 ] || { echo "query NAME TARGET LANGUAGE TEXT [code-dom] [VERSION]" >&2; exit 2; }
    cd=nil; [ "${4:-}" = code-dom ] && cd=t
    v=nil; [ -n "${5:-}" ] && v=$(lit "$5")
    "$pw" eval "$name" "(engine-host:request-json $(lit "$1") $(lit "$2") $(lit "$3") $cd $v)" |
      sed -n 's/^@@ENGINE-HOST //p';;
  *) echo "engine-host: unknown command $cmd" >&2; exit 2;;
esac
