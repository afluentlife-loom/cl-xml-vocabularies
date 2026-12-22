#!/bin/sh
# formal/acl2/heddle-utf8/certify.sh — certify the ACL2 books from scratch
# and require the planted wrong theorems to be rejected at their theorem.
#
#   ACL2_DIR=/path/to/acl2 formal/acl2/heddle-utf8/certify.sh
#
# ACL2_DIR holds saved_acl2 (ACL2 8.7 on SBCL was used) and books/; the
# books used from it are arithmetic-5, arithmetic/top-with-meta and
# centaur/bitops/ihsext-basics. Nothing in ACL2_DIR is written except
# certificates cert.pl makes for library books not yet certified.
# Exits non-zero if a book fails to certify or a planted book certifies.
set -eu
: "${ACL2_DIR:?set ACL2_DIR to the ACL2 directory (saved_acl2 and books/)}"
HERE=$(cd "$(dirname "$0")" && pwd)
CERT="$ACL2_DIR/books/build/cert.pl --acl2 $ACL2_DIR/saved_acl2"
BOOKS="spec model table forward readings roundtrip twodoor count"
PLANTED="wrong-surrogate-roundtrip wrong-subpart-width wrong-reverse-answers"
cd "$HERE"

echo "== 1. certify $BOOKS (from scratch)"
rm -f ./*.cert ./*.cert.out ./*.cert.time ./*.fasl ./*.port \
      planted/*.cert planted/*.cert.out planted/*.cert.time planted/*.fasl planted/*.port
start=$(date +%s)
$CERT -j 8 $(for b in $BOOKS; do printf "%s.cert " $b; done) > certify.log 2>&1 || { tail -20 certify.log; echo "FAIL: certification"; exit 1; }
for b in $BOOKS; do
  test -f $b.cert || { echo "FAIL: $b.cert missing"; exit 1; }
  echo "   $b: $(grep -c '^Form:  ( DEFTHM' $b.cert.out) theorems, $(grep -c '^Form:  ( DEFUN' $b.cert.out) definitions"
done
echo "   certified in $(( $(date +%s) - start )) s"

echo "== 2. planted wrong theorems must be rejected"
for p in $PLANTED; do
  b=planted/$p
  if $CERT $b.cert > /dev/null 2>&1 && test -f $b.cert; then
    echo "FAIL: $b certified"; exit 1
  fi
  grep -q "ACL2 Error \[Failure\] in ( DEFTHM" $b.cert.out || { echo "FAIL: $b failed before its theorem"; exit 1; }
  echo "   rejected: $b"
done
rm -f workxxx* Makefile-tmp* planted/workxxx* planted/Makefile-tmp*
