#!/bin/sh
# formal/acl2/certify.sh — certify the ACL2 books from scratch and require
# the planted wrong theorems to be rejected.
#
#   ACL2_DIR=/path/to/acl2 formal/acl2/certify.sh
#
# ACL2_DIR holds saved_acl2 (ACL2 8.7 was used) and books/, with the RTL
# rel11 library (books/rtl/rel11/lib/top) certified. Nothing in ACL2_DIR is
# written except certificates cert.pl makes for books not yet certified.
# Exits non-zero if a book fails to certify or a planted book certifies.
set -eu
: "${ACL2_DIR:?set ACL2_DIR to the ACL2 directory (saved_acl2 and books/)}"
HERE=$(cd "$(dirname "$0")" && pwd)
CERT="$ACL2_DIR/books/build/cert.pl --acl2 $ACL2_DIR/saved_acl2"
cd "$HERE"

echo "== 1. certify model.lisp, rounding.lisp, keys.lisp (from scratch)"
rm -f ./*.cert ./*.cert.out ./*.cert.time ./*.fasl ./*.port planted/*.cert planted/*.cert.out planted/*.fasl planted/*.port
start=$(date +%s)
$CERT -j 8 model.cert rounding.cert keys.cert > certify.log 2>&1 || { tail -20 certify.log; echo "FAIL: certification"; exit 1; }
for b in model rounding keys; do
  test -f $b.cert || { echo "FAIL: $b.cert missing"; exit 1; }
  echo "   $b: $(grep -c '^Form:  ( DEFTHM' $b.cert.out) theorems, $(grep -c '^Form:  ( DEFUN' $b.cert.out) definitions"
done
echo "   certified in $(( $(date +%s) - start )) s"

echo "== 2. planted wrong theorems must be rejected"
for b in planted/wrong-tie planted/wrong-normal-only planted/wrong-partition; do
  if $CERT $b.cert > /dev/null 2>&1 && test -f $b.cert; then
    echo "FAIL: $b certified"; exit 1
  fi
  grep -q "ACL2 Error \[Failure\] in ( DEFTHM" $b.cert.out || { echo "FAIL: $b failed before its theorem"; exit 1; }
  echo "   rejected: $b"
done
