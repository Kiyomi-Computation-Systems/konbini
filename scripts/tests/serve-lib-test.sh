#!/bin/sh
# The waits and ports of serve-lib.sh, which the process tests of the built
# executable share. The executable and the sealed SBCL are stubs, so this
# needs neither and `make check-scripts` runs it.
set -u

root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
pass=0
failed=0
ok()  { pass=$((pass + 1)); printf 'ok   %s\n' "$1"; }
bad() { failed=$((failed + 1)); printf 'FAIL %s\n' "$1" >&2; }

# A stub executable: `serve` ends at once, or stays when STUB_STAYS is set.
cat >"$work/exe" <<'STUB'
#!/bin/sh
case " $* " in *" serve "*) [ -n "${STUB_STAYS:-}" ] && exec sleep 60; exit 1 ;; esac
exit 0
STUB
# A stub of the sealed SBCL running the HTTP client: it takes a while, then
# prints the reply in STUB_REPLY, or says that the connection was refused.
cat >"$work/sealed" <<'STUB'
#!/bin/sh
sleep 0.5
[ -n "${STUB_REPLY:-}" ] || exit 3
printf 'HTTP/1.1 %s OK\r\n\r\n' "$STUB_REPLY"
STUB
chmod +x "$work/exe" "$work/sealed"

# scenario SCRIPT: run SCRIPT in a shell that has sourced serve-lib.sh with
# the stubs and started a case; its output is $work/out, $status its exit
# status and $took the seconds it took.
scenario() {
  printf '. scripts/tests/serve-lib.sh\nnew_case\n%s\n' "$1" >"$work/scenario.sh"
  started=$(date +%s)
  (cd "$root" && SEALED="$work/sealed" timeout 60 sh "$work/scenario.sh" "$work/exe") \
    </dev/null >"$work/out" 2>&1
  status=$?
  took=$(($(date +%s) - started))
}

scenario 'serve a; wait_code /health/ready 200 20'
if [ "$status" != 0 ] && [ "$took" -le 2 ]; then
  ok "a serve that ends at once fails its wait at once ($took s)"
else
  bad "a serve that ends at once: status $status after $took s"
fi
if grep -q 'the process [0-9]* ended' "$work/out"; then
  ok "the wait says that the process ended"
else
  bad "the wait does not say that the process ended: $(cat "$work/out")"
fi

scenario 'STUB_STAYS=1 serve a STUB_STAYS=1; wait_code /health/ready 200 4'
if [ "$status" != 0 ] && [ "$took" -ge 3 ] && [ "$took" -le 6 ]; then
  ok "a wait ends at its limit by the clock ($took s of 4)"
else
  bad "a wait of 4 s: status $status after $took s"
fi

# Something answers 200, but the process of the case holds no listener.
scenario 'serve a STUB_STAYS=1; STUB_REPLY=200; export STUB_REPLY; wait_code /health/ready 200 3'
if [ "$status" != 0 ] && grep -q 'another process is listening' "$work/out"; then
  ok "an answer from another process's listener does not pass the wait"
else
  bad "another listener: status $status: $(cat "$work/out")"
fi

# The ports: five runs do not all take one base, and each stays in its range.
bases=
for run in 1 2 3 4 5; do
  scenario 'echo "base=$base"'
  bases="$bases $(sed -n 's/^base=//p' "$work/out")"
done
if [ "$(printf '%s\n' $bases | sort -u | wc -l)" -gt 1 ]; then
  ok "runs take their ports from different bases"
else
  bad "five runs took:$bases"
fi
# the base comes from the random octets, not from the process id
mkdir "$work/bin"
printf '#!/bin/sh\necho 7\n' >"$work/bin/od"
chmod +x "$work/bin/od"
saved=$PATH; PATH=$work/bin:$PATH; export PATH
scenario 'echo "base=$base"'
PATH=$saved; export PATH
base=$(sed -n 's/^base=//p' "$work/out")
if [ "$base" = $((12000 + 7 * 16)) ]; then
  ok "the base is the random number's"
else
  bad "with od answering 7 the base is ${base:-none}"
fi
for low in 12000 14000 22000 24000; do
  PORT_BASE=$low; export PORT_BASE
  scenario 'echo "base=$base"'
  unset PORT_BASE
  base=$(sed -n 's/^base=//p' "$work/out")
  # sixteen ports of a case and as many again, below the kernel's range
  if [ "${base:-0}" -ge "$low" ] && [ "$base" -le $((32768 - 32)) ]; then
    ok "from $low the base is $base"
  else
    bad "from $low the base is ${base:-none}"
  fi
done

printf '%d passed, %d failed\n' "$pass" "$failed"
[ "$failed" -eq 0 ]
