(ns hive-addon.mount.schema
  "Malli value objects for the addon mounter.

   Declarative mount manifests (MountSpec), the pure solver output (MountPlan),
   and the effectful outcome reports (MountResult, MountReport, TeardownReport).
   Shapes are uncompiled malli DATA (house idiom: PascalCase defs) seeded into a
   LOCAL composite registry that COMPOSES hive-addon.schema's registry — the
   AddonId/AddonType/CapabilitySet value objects are reused, never redefined.
   The registry is NEVER installed as the malli global default; reach it via
   `schema`/`validate`/`explain`/`validate*` or by passing {:registry registry}
   yourself.

   Mount shapes are registered under :mount/* keys (:mount/spec, :mount/plan,
   :mount/result, :mount/report, :mount/teardown-report).

   TeardownReport carries the no-nuke invariant as data: :teardown/data-preserved?
   is [:= true], so a report can only validate when teardown preserved data."
  (:require [malli.core :as m]
            [malli.error :as me]
            [malli.registry :as mr]
            [hive-addon.schema :as s]
            [hive-addon.extension :as ext]
            [hive-dsl.result :as r]
            [hive-addon.plug.schema :as ps]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

;; =============================================================================
;; Value-object schemas — uncompiled malli DATA (house idiom: PascalCase defs)
;; =============================================================================

(def InitRetryPolicy
  "Bounded initializer retry policy. :max-attempts includes the first call."
  [:map {:closed false}
   [:max-attempts {:optional true} [:int {:min 1}]]
   [:initial-delay-ms {:optional true} [:int {:min 0}]]
   [:max-delay-ms {:optional true} [:int {:min 0}]]
   [:backoff-factor {:optional true}
    [:or [:int {:min 1}] [:double {:min 1.0}]]]])

(def MountSpec
  "The declarative mount manifest value object — a data description of an addon
   to mount (identity, constructor coordinates, deps, capabilities). Reuses
   hive-addon.schema value objects for :addon/id, :addon/type, :addon/capabilities.

   :addon/extension-points is the third capability edge (hive-addon.extension):
   :addon/capabilities is what this addon OFFERS, :addon/requires-capabilities
   what it needs a HOST to offer, and :addon/extension-points what it accepts
   PROVIDERS for. A provider fills a point by declaring the point's
   :extension/capability in its own :addon/capabilities.

   :addon/requires-programs names host executables required before construction.
   The mount boundary asks an injected resolver for each program; no shell
   lookup belongs in this manifest or its pure solver.

   :addon/trust-class defaults to :foss when absent; :proprietary makes the
   spec gated, and a gated spec mounts only through a licence gate.
   :addon/entitlement names the unit a gate checks the licence against.

   :addon/maturity is the how-finished claim every downstream surface renders
   from: the store badge, `hive addon status`, and any host policy that
   declines to mount unfinished work. It defaults to :experimental, NOT
   :stable, so a manifest that never made the claim must not be read as having
   made the strongest one. It is deliberately not spelled :addon/status, which
   hive-store already owns for whether the coordinate resolves today.

   :addon/reload-strategy names the hot-reload strategy this addon requires
   (hive-addon.hot.strategy). Absent means the default chain selects one. It is
   an open :keyword, never an enum — the strategy set is extensible by any
   module, and closing it here would be the defect.

   :addon/lifecycle is a hive-addon.lifecycle.schema/LifecycleDecl (:policy
   :eager|:lazy|:pinned, :idle-ms). :addon/surface is a Surface: the tools and
   contributed commands a dormant addon is advertised by. The lifecycle ignores
   a malformed key in either (the host defaults apply, and a lazy addon with no
   usable surface mounts eagerly) rather than refusing the mount.
   :addon/runtime lists the client runtimes the addon ships (editor-side code a
   host provisions after the addon initializes). Each entry is a
   hive-addon.runtime.schema/RuntimeDecl, validated when provisioned, so a
   malformed entry is a failed runtime, never a refused mount.

   :addon/skills names the Agent Skills the addon ships, a
   hive-addon.skills/SkillsDecl. It is :any here because it is judged when the
   skills are collected: a malformed one is a rejected contribution, never a
   refused mount. discover-specs stamps :skills/base beside it; a manifest
   author never writes that key.
   Open."
  [:map {:closed false}
   [:addon/id s/AddonId]
   [:addon/type s/AddonType]
   [:addon/init-ns [:string {:min 1}]]
   [:addon/init-fn [:string {:min 1}]]
   [:addon/kind {:optional true} [:enum :addon :library]]
   [:addon/maturity {:optional true :default :experimental} s/Maturity]
   [:addon/version {:optional true} [:string {:min 1}]]
   [:addon/config {:optional true :default {}} [:map-of :keyword :any]]
   [:addon/capabilities {:optional true :default #{}} s/CapabilitySet]
   [:addon/dependencies {:optional true :default #{}} [:set s/AddonId]]
   [:addon/requires-capabilities {:optional true :default #{}} [:set :keyword]]
   [:addon/requires-programs {:optional true :default #{}} [:set [:string {:min 1}]]]
   [:addon/extension-points {:optional true :default []} ext/ExtensionPoints]
   [:addon/init-retry {:optional true} InitRetryPolicy]
   [:addon/reload-strategy {:optional true} :keyword]
   [:addon/lifecycle {:optional true} [:map-of :keyword :any]]
   [:addon/surface {:optional true} [:map-of :keyword :any]]
   [:addon/runtime {:optional true} [:vector {:max 4} [:map {:closed false}]]]
   [:addon/skills {:optional true} :any]
   [:addon/description {:optional true} [:maybe :string]]
   [:addon/author {:optional true} [:maybe :string]]
   [:addon/license {:optional true} [:maybe :string]]
   [:addon/trust-class {:optional true :default :foss} ps/TrustClass]
   [:addon/entitlement {:optional true} [:maybe [:string {:min 1}]]]])

(def MountPlan
  "Pure output of solve — the ordered mount plan plus diagnostics as data. No
   IO, no resolved constructors. :ordered is the deterministic topo order (deps
   before dependents); :cycles/:missing/:unmet-capabilities/:duplicates record
   the graceful diagnostics (:duplicates maps an :addon/id shared by >1 spec to
   its count; one surviving spec still appears in :ordered). Open."
  [:map {:closed false}
   [:ordered [:sequential MountSpec]]
   [:cycles [:set s/AddonId]]
   [:missing [:map-of s/AddonId [:set s/AddonId]]]
   [:unmet-capabilities [:map-of s/AddonId [:set :keyword]]]
   [:duplicates [:map-of s/AddonId :int]]])

(def SolveArgs
  "Arglist of hive-addon.mount.solve/solve in its single-arity form: just the
   spec set. A :cat schema, so a schema-driven test APPLIES the subject rather
   than handing it the vector as one argument.

   The options map is deliberately not modelled here. Its two keys select
   behaviour (a custom rule chain, fail-closed cycles) rather than describe a
   value, and a generated `:rules` would be a generated rule chain — which is a
   different subject under test, not a wider sample of this one."
  [:cat [:sequential MountSpec]])

(def MountResult
  "Per-addon mount outcome. :phase records how far the addon got; :success?
   whether that addon mounted; :errors the accumulated failure strings.

   :entitlement is the earliest phase: a refused spec never has its constructor
   namespace loaded. :programs records a refused prerequisite before ctor load;
   :programs carries the per-name resolution report on preview results.

   :restored? appears only on a FAILED result whose previous instance was put
   back (mount!'s :fallback-instance): true when the old instance is live again,
   false when that restore failed too (its reasons under :restore/errors).
   :success? stays false either way — the NEW code did not mount. Open."
  [:map {:closed false}
   [:addon/id s/AddonId]
   [:success? :boolean]
   [:phase [:enum :entitlement :programs :config :resolved :registered :initialized :skipped :failed]]
   [:errors {:optional true} [:sequential :string]]
   [:programs {:optional true} [:map
                               [:programs/resolved [:map-of :string [:maybe :any]]]
                               [:programs/missing [:set :string]]]]
   [:deny/reason {:optional true} :keyword]
   [:init-attempts {:optional true} [:int {:min 1}]]
   [:already-initialized? {:optional true} :boolean]
   [:restored? {:optional true} :boolean]
   [:restore/errors {:optional true} [:sequential :string]]
   [:constructor/status {:optional true} [:enum :resolved :absent :failed :invalid]]
   [:constructor/symbol {:optional true} :string]
   [:constructor/error {:optional true} :string]
   [:constructor/exception {:optional true} :string]
   [:constructor/cause {:optional true} :string]
   [:constructor/cause-message {:optional true} :string]])

(def MountReport
  "Aggregate outcome of mounting a plan. :ok? is true only when every attempted
   spec succeeded (graceful degrade still yields a report). :restored lists the
   failed ids whose previous instance was put back. Open."
  [:map {:closed false}
   [:mounted [:sequential MountResult]]
   [:order [:sequential s/AddonId]]
   [:skipped [:set s/AddonId]]
   [:restored {:optional true} [:sequential s/AddonId]]
   [:ok? :boolean]])

(def TeardownReport
  "Outcome of tearing down a mounted system. :teardown/data-preserved? is the
   [:= true] no-nuke invariant — teardown MUST preserve data, so a report can
   only validate when the flag is true. Open."
  [:map {:closed false}
   [:torn-down [:sequential s/AddonId]]
   [:teardown/data-preserved? [:= true]]
   [:errors {:optional true} [:sequential :string]]])

;; =============================================================================
;; Local composite registry — hive-addon.schema registry + :mount/* schemas
;; =============================================================================

(def ^:private mount-schemas
  "Static :mount/* -> schema map seeded into the local registry."
  {:mount/init-retry-policy InitRetryPolicy
   :mount/spec            MountSpec
   :mount/plan            MountPlan
   :mount/solve-args      SolveArgs
   :mount/result          MountResult
   :mount/report          MountReport
   :mount/teardown-report TeardownReport})

(def registry
  "Composite malli registry: hive-addon.extension's registry (malli defaults +
   :addon/* + :extension/* schemas) plus this ns's :mount/* schemas. NOT
   installed as the global default: reach it via the wrappers below or
   {:registry registry}."
  (mr/composite-registry
   ext/registry
   (mr/registry mount-schemas)))

(defn schema
  "Compile ?s against the local :mount/* + :addon/* registry."
  [?s]
  (m/schema ?s {:registry registry}))

(m/=> schema [:=> [:cat s/SchemaForm] s/CompiledSchema])

(defn validate
  "Registry-aware validate — true/false."
  [?s x]
  (m/validate ?s x {:registry registry}))

(m/=> validate [:=> [:cat s/SchemaForm :any] :boolean])

(defn explain
  "Registry-aware explain — nil on success, error map on failure."
  [?s x]
  (m/explain ?s x {:registry registry}))

(m/=> explain [:=> [:cat s/SchemaForm :any] [:maybe s/Explanation]])

(defn humanize-errors
  "Human-readable error data for x against ?s, or nil if x conforms."
  [?s x]
  (some-> (explain ?s x) me/humanize))

(m/=> humanize-errors [:=> [:cat s/SchemaForm :any] [:maybe s/Humanized]])

(defn validate*
  "Validate x against ?s, bridging to hive-dsl Result.
   (r/ok x) on success; (r/err category {:explanation <humanized>}) on failure.
   `category` defaults to :mount/schema-violation and must be a qualified
   keyword (hive-dsl taxonomy convention)."
  ([?s x] (validate* ?s x :mount/schema-violation))
  ([?s x category]
   (if (validate ?s x)
     (r/ok x)
     (r/err category {:explanation (humanize-errors ?s x)}))))

(m/=> validate* [:function
                 [:=> [:cat s/SchemaForm :any] s/ValidationResult]
                 [:=> [:cat s/SchemaForm :any :qualified-keyword] s/ValidationResult]])
