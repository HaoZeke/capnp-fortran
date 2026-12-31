#!/usr/bin/env bash
# Persistent.save against a C++ vat. Starts persist_peer as the server,
# runs its C++ client mode and the Fortran client against it, and
# requires both to print the same transcript.
# Usage: run_persist.sh <persist_peer> <persist_client>
set -u
PEER=$1
CLIENT=$2
PORT=$((RANDOM % 20000 + 30000))
OUT=$(mktemp -d)

"$PEER" "$PORT" &
SPID=$!
trap 'kill $SPID 2>/dev/null || true; rm -rf "$OUT"' EXIT

for _ in $(seq 1 50); do
  (exec 3<>"/dev/tcp/127.0.0.1/$PORT") 2>/dev/null && break
  sleep 0.2
done

fail=0
"$PEER" "$PORT" client > "$OUT/cpp.txt"
rc=$?
echo "=== C++ client (rc $rc) ==="
cat "$OUT/cpp.txt"
[ "$rc" -eq 0 ] || fail=1

"$CLIENT" "$PORT" > "$OUT/f.txt"
rc=$?
echo "=== Fortran client (rc $rc) ==="
cat "$OUT/f.txt"
[ "$rc" -eq 0 ] || fail=1

if ! diff -u "$OUT/cpp.txt" "$OUT/f.txt"; then
  echo "FAIL: Fortran transcript differs from the C++ client"
  fail=1
fi
exit $fail
