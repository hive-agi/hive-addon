# Basilisp portable host

Install: `python3 -m venv ~/.local/share/hive/dialects/basilisp` then `~/.local/share/hive/dialects/basilisp/bin/pip install basilisp pytest pytest-xdist`.

From this checkout, run under caps:

```sh
systemd-run --user --scope -q --slice=hive-lanes.slice -p MemoryMax=6G -p CPUQuota=400% nice -n 15 timeout 120 bash test/portable/run_basilisp.sh
```

For the staging DSL with the Python exception catch present, set `HIVE_DSL_SRC="$HOME/PP/hive/hive-dsl-wt/staging-ro/src"` (read-only). Second pass: the oracle now gets past the DSL but fails at `hive-addon.hot.strategy` where the DSL macro expands `(catch :default e ...)` from `&env` on Basilisp; it must distinguish `:lpy` and use `python/Exception` in the macro expansion. No staging DSL edits were made here.

`REQUIRE_HOSTS=1` makes a missing binary or blocked construct a failure. The driver, opaque and schema legs are not yet admitted on Basilisp: preflight cannot invoke `-via-keyword` on its `Probe` record (`AttributeError: 'Probe' object has no attribute 'via_keyword'`), and the primary oracle cannot expand `hive-dsl.result/try-effect` on Basilisp (`catch forms must name a class type to catch`, `catch :default`). Both failures are reported as named skips, not claimed as identical. Minimal cross-namespace repro (suggested upstream title: "Cross-namespace defrecord protocol methods with leading hyphens lose dispatch"): `api.lpy: (ns repro.api) (defprotocol P (-via-keyword [this]) (-via-this-map [this]))`; `fail.lpy: (ns repro.fail (:require [repro.api :as p])) (defrecord Probe [x] p/P (-via-keyword [this] (:x this)) (-via-this-map [this] (:x this))) (println (p/-via-keyword (->Probe 1)))` -> `AttributeError: 'Probe' object has no attribute 'via_keyword'` on 0.5.1. Local same-namespace protocol succeeds; cross-namespace two-method protocol fails. Diagnostic files `/tmp/basilisp-proto-repro/repro/{api,fail}.lpy` were tested. `bb test-lpy` in the clojure-test-suite (with Basilisp 0.5.1) stopped during collection with 248 errors in 403.37 seconds, 0 executed tests. No hive-addon source or JVM semantics were changed.
