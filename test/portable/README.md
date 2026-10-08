# Basilisp portable host

Install: `python3 -m venv ~/.local/share/hive/dialects/basilisp` then `~/.local/share/hive/dialects/basilisp/bin/pip install basilisp pytest pytest-xdist`.

From this checkout, run under caps:

```sh
systemd-run --user --scope -q --slice=hive-lanes.slice -p MemoryMax=6G -p CPUQuota=400% nice -n 15 timeout 120 bash test/portable/run_basilisp.sh
```

`REQUIRE_HOSTS=1` makes a missing binary or blocked construct a failure. The driver, opaque and schema legs are not yet admitted on Basilisp: preflight cannot invoke `-via-keyword` on its `Probe` record (`AttributeError: 'Probe' object has no attribute 'via_keyword'`), and the primary oracle cannot load `hive-dsl.result` (`catch forms must name a class type to catch`, `catch :default`). Both failures are reported as named skips, not claimed as identical. `bb test-lpy` in the clojure-test-suite (with Basilisp 0.5.1) stopped during collection with 248 errors in 403.37 seconds, 0 executed tests. No hive-addon source or JVM semantics were changed.
