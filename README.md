# hive-addon

Failed mount results and reload requests for absent addons include a
`:diagnostic` map rendered through hive-help: `:code`, `:message`, `:retryable`,
and `:actions`. Existing phase, error, and preservation fields remain intact.
Mount guidance follows the reported phase. Missing-addon guidance distinguishes
initial injection from reloading and points operators to startup dependency
wiring. Guidance never grants an entitlement or performs recovery automatically.

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-addon.svg)](https://clojars.org/io.github.hive-agi/hive-addon)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-addon)](https://cljdoc.org/d/io.github.hive-agi/hive-addon/CURRENT)
[![release](https://github.com/hive-agi/hive-addon/actions/workflows/release.yml/badge.svg)](https://github.com/hive-agi/hive-addon/actions/workflows/release.yml)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://opensource.org/licenses/MIT)

<!-- /hive-badges -->

Standalone `IAddon` contract — the addon/plugin abstraction as a leaf library.

A host loads addons that implement `IAddon` to gain capabilities (Dependency
Inversion): the host depends on this abstraction, never on the concrete addons,
and no addon compile-depends on the host. Any project — an MCP server or
something entirely unrelated — can host addons by consuming this lib.

## Coordinates

```clojure
io.github.hive-agi/hive-addon {:mvn/version "1.0.0"}
```

Deps: Clojure + [hive-dsl](https://github.com/hive-agi/hive-dsl) + [malli](https://github.com/metosin/malli) + [propolis](https://github.com/hive-agi/propolis) (loaded by `hive-addon.skills` only). `.cljc`.

## The contract

`hive-addon.protocol/IAddon`:

| Method | Returns |
|---|---|
| `addon-id` | stable string identifier (registry key) |
| `addon-type` | `:native` \| `:mcp-bridge` \| `:external` |
| `capabilities` | set of capability keywords |
| `initialize!` / `shutdown!` | idempotent lifecycle |
| `health` | `{:status :ok\|:degraded\|:down}` |
| `tools` / `schema-extensions` / `resources` / `hooks` | host contributions |
| `excluded-tools` | tool names this addon supersedes |

Plus predicates (`addon?`, `valid-addon-type?`, `healthy?`/`degraded?`/`down?`)
and constants (`valid-addon-types`, `standard-capabilities`, `health-statuses`).

```clojure
(require '[hive-addon.protocol :as addon])

(defrecord MyAddon []
  addon/IAddon
  (addon-id     [_] "my.addon")
  (addon-type   [_] :native)
  (capabilities [_] #{:tools})
  (initialize!  [_ _config] {:success? true})
  (shutdown!    [_] nil)
  (tools        [_] [...])
  (schema-extensions [_] [])
  (health       [_] {:status :ok})
  (excluded-tools [_] #{})
  (hooks        [_] {}))
```

## Runs on

The contract is `.cljc`, and an addon written against it is checked on every
runtime below by a DIFFERENTIAL oracle: the same `test/portable/*.cljc` files
run on each host, and the printed lines must be byte-identical to the JVM's.
A host is listed as supported only on that evidence, never on "it loads".

| Runtime | Reader feature | Contract oracle vs JVM | Runner |
|---|---|---|---|
| JVM Clojure 1.12 | `:clj` | reference | `clojure -M:test` |
| ClojureWasm (`cljw`) 1.14.11 | `:clj` | identical: preflight 34 constructs, oracle 74, driver, opaque 56, schema 22 observations | `test/portable/run.sh` |
| clojurust (`cljrs`) 0.1.0 | `:cljrs` | identical: preflight 34 constructs, oracle 74 observations (driver and schema legs blocked: cross-namespace protocols, `deftype`) | `test/portable/run.sh` |
| ClojureScript 1.12.42 on Node 22 | `:cljs` | identical: preflight 34, oracle 75, driver 81, opaque 57, schema 98 lines | `test/portable/run_cljs.sh` |
| ClojureCLR 1.12.2 (.NET 9) | `:cljr` | identical: preflight 34 constructs, oracle 75 lines, driver 81 lines | `test/portable/run_clojureclr.sh` |

In progress (branches, not yet admitted): Basilisp (`:lpy`; blocked on
cross-namespace protocol dispatch, reported upstream) and Phel (`:phel`;
blocked on its namespace scanner). Every new dialect gets its own reader
feature and libraries add an explicit branch for it, so a non-JVM host never
borrows JVM interop through `:clj`. (cljw is the deliberate exception: its
reader features are `#{:clj :default}` and it implements the interop-free
subset of Clojure, which is exactly what `run.sh` checks.)

What this buys an addon author: one `.cljc` addon can be hosted by a JVM
service, a ~7.5 MB single-binary `cljw` tool, a Rust process, or a .NET
application, with the same tool surface and the same contract checks.

## Reliable mounting

Mount manifests may request bounded initialization retries:

~~~clojure
{:addon/id "my.addon"
 :addon/type :native
 :addon/init-ns "my.addon"
 :addon/init-fn "addon-ctor"
 :addon/init-retry {:max-attempts 4
                    :initial-delay-ms 250
                    :max-delay-ms 2000
                    :backoff-factor 2}}
~~~

hive-addon.mount/mount-classpath! and
hive-addon.mount/compose-classpath! accept :on-event for structured lifecycle
events and :sleep-fn for deterministic tests. Mount results report
:init-attempts.

## Hot reload and injection

`hive-addon.hot` rebuilds a mounted addon from its manifest when its code
changes, and cascades to every addon that was handed its instance. hive-hot is
a SOFT dependency: with it on the classpath the namespace reload is delegated
to `hive-hot.core/reload-scoped!`, scoped to the seeds' own source roots: a
change another session left under some other watched root is declined and
reported under `:hot/ns-skipped`, never loaded on the caller's behalf.

~~~clojure
(require '[hive-addon.hot :as hot])

(hot/reload-addon! host specs "my.addon" {:mount-opts {:resolve-config my-resolver}})
;; => RemountReport: :hot/affected, :hot/torn-down, :mounted,
;;    :hot/ns-reloaded / :hot/ns-skipped / :hot/ns-dragged, :hot/stale-ctors ...
~~~

A reload whose namespace pass claims a load that did not happen (the
constructor var is provably the same object afterwards) is REFUSED
(`:hot/stale-ctors`) instead of remounting from old code and reporting success.

`hive-addon.hot.inject/inject!` mounts an addon that was not on the classpath
at boot: it puts the project's `deps.edn :paths` (or a source dir, or a jar) on
the live DynamicClassLoader, discovers the manifests under those paths only,
solves them against the mounted peers, remounts the mounted dependents that
now have a new sibling to receive, and registers the new addons with hive-hot.

~~~clojure
(require '[hive-addon.hot.inject :as inject])

(inject/inject! host mounted-specs "/path/to/addon-project"
                {:mount-opts {:resolve-config my-resolver}})
;; => InjectReport: :hot/injected, :hot/already-mounted, :hot/affected, :mounted ...
~~~

## Agent skills

An addon ships [Agent Skills](https://agentskills.io/specification) by naming
one skill root in its manifest: a directory of `<name>/SKILL.md`, relative to
the classpath entry (source dir or jar) that holds the manifest.

~~~clojure
;; resources/META-INF/hive-addons/acme.orders.edn
{:addon/id "acme.orders"
 :addon/type :native
 :addon/init-ns "acme.orders"
 :addon/init-fn "make"
 :addon/skills {:skills/root "acme_orders/skills"}}

;; resources/acme_orders/skills/refund-order/SKILL.md
~~~

The files are the only source of a skill's name and description.
`hive-addon.skills.boundary/addon-skills` reads them for the specs it is given,
and `propolis.skills` judges each one:

~~~clojure
(require '[hive-addon.skills.boundary :as skills])

(skills/addon-skills specs)
;; => {:skills [{:addon/id "acme.orders" :addon/trust-class :foss
;;               :skill/name "refund-order"
;;               :skill/uri "skill://acme.orders/refund-order/SKILL.md" ...}]
;;     :rejected []       ; what was left out, each with a :reason and :problems
;;     :shared-names {}}  ; a name several addons ship -> its uris
~~~

Pass specs from `hive-addon.mount/discover-specs`: it records where each manifest
was found. The host chooses which ones, so it may include an addon that is
installed but not mounted yet. A bad skill is reported and never stops its addon
from mounting. This library collects skills; listing them to a client is the
host's part.

A skill is guarded as its addon is. The installed licence gate judges each spec
before a file is opened, and what it refuses to mount is not read:
`:rejected` then says `:skills/not-permitted` and nothing about the skill. A host
that serves skills has three duties:

- Call `addon-skills` for every listing and for every read. Nothing is cached, so
  an eject or a licence that lapsed closes the next answer.
- Keep skills whose `:addon/trust-class` is `:proprietary` off every surface that
  answers without a licence, such as an A2A AgentCard. The name and description
  are as private as the text.
- Show `:rejected` to the operator only. It names addons.

## Companion contracts

An addon that is more than tools implements one of these beside `IAddon`, on
the same reify, so a vessel or terminal never compile-depends on a host:

| Namespace              | Protocol         | For                                                        |
|------------------------|------------------|------------------------------------------------------------|
| `hive-addon.terminal`  | `ITerminalAddon` | an addon-contributed terminal backend (started in `initialize!`) |
| `hive-addon.vessel`    | `IVessel`        | a headed environment (Emacs, tmux, a web UI) supplying terminals, editors, channels and REPLs |
| `hive-addon.capability`| (data)           | the machine-readable description of one tool's commands, their arguments and their stability |

`hive-addon.opaque` mounts a compiled, source-free addon: an ordinary mount
manifest with `:addon/type :external` and `:addon/trust-class :proprietary`,
governed by the same licence gate as any other, with nothing special-cased in
the mount path.

Every request to the kernel is bounded by a deadline taken from the spec that
rides as `:addon/config`: `:opaque/init-timeout-ms` for the first request after
each kernel start (default 60000) and `:opaque/request-timeout-ms` for every
later one (default 30000). A kernel that misses one is stopped, its calls fail
with an error naming the deadline, its health reports `:down` with that reason,
and the next `initialize!` restarts it.

## Versioning

From 1.0.0 this library follows [Semantic Versioning](https://semver.org).
The public contract is `IAddon` and its companion protocols, the mount and plug
manifest schemas, and the registry APIs.

- Removing a protocol or a manifest key, or adding a required method or key, is
  a **major** change: every addon in the fleet must be edited to stay mountable.
- Adding an optional manifest key, an optional companion protocol, or a new
  registry function is a **minor** change.
- A host may add capabilities; an addon may ignore capabilities it does not
  declare. Neither is a breaking change.

## Releasing

Bump `VERSION`, merge to `main`. CI tags `v<VERSION>` and cuts a GitHub release.

## License

MIT. Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW).
