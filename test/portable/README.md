# Basilisp portable host

Install: `python3 -m venv ~/.local/share/hive/dialects/basilisp` then `~/.local/share/hive/dialects/basilisp/bin/pip install basilisp pytest pytest-xdist`.

From this checkout, run under caps:

```sh
systemd-run --user --scope -q --slice=hive-lanes.slice -p MemoryMax=6G -p CPUQuota=400% nice -n 15 timeout 120 bash test/portable/run_basilisp.sh
```

For the staging DSL with the Python exception catch present, set `HIVE_DSL_SRC="$HOME/PP/hive/hive-dsl-wt/staging-ro/src"` (read-only). Third pass against staging hive-dsl PR #6: a test-only `:lpy` reader branch calls the actual `._via_keyword` / `._via_this_map` methods to bypass broken protocol dispatch without touching production code or JVM behaviour. The next preflight blocker is `CompilerException: unable to resolve symbol 'sorted-map'` at line 112; preflight emits zero lines because the compiler analyzes the entire file first. The portable runner also stops before emitting oracle lines at `ImportError: Basilisp namespace 'malli.core' not found` (it does not put Malli on its source path). With real Malli 0.20.2 added as first source path, the next blocker is `malli/impl/regex.cljc:74` `(inc pos)` / `error occurred during inlining` when `+` is excluded. Diagnostic Malli core shim (not validation) gets farther but stops at missing `malli.error`. Therefore no Basilisp vs JVM portable line diff is yet possible; staging DSL's old `catch :default` failure is no longer the first observed blocker, not proven fixed end-to-end. No staging DSL edits were made here.

Upstream Basilisp 0.5.1 issue draft — **Cross-namespace protocol fn drops leading underscore on defrecord method dispatch**. Five-line repro (save `api.lpy` and `main.lpy` in the same directory; `basilisp run -p . main.lpy`):
```clojure
;; api.lpy: (ns repro.api) (defprotocol P (-via-keyword [this]))
(ns repro.main (:require [repro.api :as p]))
(defrecord Probe [x] p/P (-via-keyword [this] (:x this)))
(def v (->Probe 1))
(println (._via_keyword v) (p/-via-keyword v))
```
Expected: `1 1`; actual: direct method prints `1`, protocol fn raises `AttributeError: 'Probe' object has no attribute 'via_keyword'`. The generated Python record defines `_via_keyword`, but the protocol dispatch asks for `via_keyword`; `(.via_keyword v)` fails too. Workaround is **test-only** `#?(:lpy (._via_keyword p) :default (-via-keyword p))`; production protocol calls remain blocked. The legacy text below records the unbridged baseline, not the current preflight stop.

`REQUIRE_HOSTS=1` makes a missing binary or blocked construct a failure. The driver, opaque and schema legs are not yet admitted on Basilisp: preflight cannot invoke `-via-keyword` on its `Probe` record (`AttributeError: 'Probe' object has no attribute 'via_keyword'`), and the primary oracle cannot expand `hive-dsl.result/try-effect` on Basilisp (`catch forms must name a class type to catch`, `catch :default`). Both failures are reported as named skips, not claimed as identical. Minimal cross-namespace repro (suggested upstream title: "Cross-namespace defrecord protocol methods with leading hyphens lose dispatch"): `api.lpy: (ns repro.api) (defprotocol P (-via-keyword [this]) (-via-this-map [this]))`; `fail.lpy: (ns repro.fail (:require [repro.api :as p])) (defrecord Probe [x] p/P (-via-keyword [this] (:x this)) (-via-this-map [this] (:x this))) (println (p/-via-keyword (->Probe 1)))` -> `AttributeError: 'Probe' object has no attribute 'via_keyword'` on 0.5.1. Local same-namespace protocol succeeds; cross-namespace two-method protocol fails. Diagnostic files `/tmp/basilisp-proto-repro/repro/{api,fail}.lpy` were tested. `bb test-lpy` in the clojure-test-suite (with Basilisp 0.5.1) stopped during collection with 248 errors in 403.37 seconds, 0 executed tests. No hive-addon source or JVM semantics were changed.
