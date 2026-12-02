#!/bin/sh
# tools/bootstrap.sh — clone the six libraries this engine needs that are not
# in Quicklisp, where Quicklisp finds them.
#
#   sh tools/bootstrap.sh [DIR]
#
#   DIR  the Quicklisp local-projects directory to clone into; it must exist.
#        Default: ~/quicklisp/local-projects
#
# The libraries and the commit of each are in data/published-siblings.txt. The
# home they are cloned from is the one cl-xml-vocabularies.asd's :homepage
# names, so it is written in one place. Needs git, and nothing else that a
# POSIX system lacks.
#
# Nothing that exists is overwritten: if DIR already holds any of the six, the
# script names them and stops before it clones. All six are cloned and checked
# out in a temporary directory inside DIR, and moved into place only when all
# are there, so a failed clone leaves DIR as it was.
#
# Exit: 0 all six cloned · 1 a clone or a checkout failed, nothing kept ·
#       2 refused: no such DIR, a library already there, or a bad file
set -u
here=$(cd "$(dirname "$0")/.." && pwd -P) || exit 2
list=$here/data/published-siblings.txt
asd=$here/cl-xml-vocabularies.asd

refuse() { echo "bootstrap: $*" >&2; exit 2; }

[ $# -le 1 ] || refuse "usage: sh tools/bootstrap.sh [DIR]"
dir=${1:-$HOME/quicklisp/local-projects}
[ -d "$dir" ] || refuse "no directory $dir: install Quicklisp first, or name its local-projects directory"
dir=$(cd "$dir" && pwd -P) || exit 2
home=$(sed -n 's|^ *:homepage "\(.*\)/cl-xml-vocabularies"$|\1|p' "$asd")
[ -n "$home" ] || refuse "no :homepage in $asd"
names=$(sed -e '/^#/d' -e 's/ .*//' "$list")
[ -n "$names" ] || refuse "no libraries in $list"

there=
for n in $names; do
  if [ -e "$dir/$n" ] || [ -L "$dir/$n" ]; then there="$there $n"; fi
done
[ -z "$there" ] || refuse "already in $dir, left as they are, nothing cloned:$there"

tmp=$dir/.bootstrap.$$
mkdir "$tmp" || exit 2
trap 'rm -rf "${tmp:?}"' EXIT
trap 'exit 1' HUP INT TERM

for n in $names; do
  commit=$(sed -n "s/^$n //p" "$list")
  echo "bootstrap: $n at $commit"
  if ! git clone -q "$home/$n" "$tmp/$n" ||
     ! git -C "$tmp/$n" -c advice.detachedHead=false checkout -q "$commit"; then
    echo "bootstrap: $n not cloned from $home/$n at $commit; $dir is as it was" >&2
    exit 1
  fi
done
for n in $names; do
  mv "$tmp/$n" "$dir/$n" || { echo "bootstrap: could not move $n into $dir" >&2; exit 1; }
done
echo "bootstrap: done, in $dir"
