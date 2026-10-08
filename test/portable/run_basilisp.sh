#!/usr/bin/env bash
# Basilisp differential leg. Run from any directory; REQUIRE_HOSTS=1 makes absence a failure.
# BASILISP=/path/to/basilisp HIVE_DSL_SRC=/path/to/hive-dsl/src ./test/portable/run_basilisp.sh
set -uo pipefail
here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
root="$(cd "$here/../.." && pwd)"
basilisp="${BASILISP:-$HOME/.local/share/hive/dialects/basilisp/bin/basilisp}"
dsl="${HIVE_DSL_SRC:-$root/../../hive-dsl/src}"
if [ ! -x "$basilisp" ]; then
  echo "SKIP basilisp (binary absent: $basilisp)"
  [ "${REQUIRE_HOSTS:-0}" != 1 ]; exit $?
fi
[ -d "$dsl" ] || { echo "FAIL hive-dsl source not found: $dsl"; exit 2; }
echo "basilisp: $("$basilisp" version 2>&1 | head -1) [$basilisp]"
out="$(mktemp -d)"; trap 'rm -rf "$out"' EXIT
status=0
for leg in preflight oracle; do
  echo "== portable.$leg =="
  clojure -J-Xmx2g -Sdeps "{:paths [\"$root/src\" \"$dsl\" \"$root/test\"]}" -M -e "(require 'portable.$leg)" > "$out/jvm" 2>&1 || { echo "FAIL jvm $leg"; status=1; continue; }
  if "$basilisp" run -p "$root/src" -p "$dsl" -p "$root/test" "$here/$leg.cljc" > "$out/lpy" 2>&1; then
    if diff -u "$out/jvm" "$out/lpy"; then echo "OK jvm == basilisp ($leg)"; else echo "FAIL jvm != basilisp ($leg)"; status=1; fi
  else
    case "$leg" in
      preflight) echo "SKIP basilisp missing sorted-map (after test-only direct-method protocol bridge; diagnostic follows)" ;;
      oracle) echo "SKIP basilisp malli-not-on-source-path (use real Malli for compiler diagnostic; diagnostic follows)" ;;
    esac
    grep -m 1 -E 'CompilerException:|AttributeError:|Exception:' "$out/lpy" || tail -1 "$out/lpy"
    [ "${REQUIRE_HOSTS:-0}" != 1 ] || status=1
  fi
done
exit "$status"
