(ns hive-addon.contracts
  "The m/=> contract spine for the PORTABLE stratum: the namespaces that must
   load on the JVM, cljw and cljrs (hive-addon.mount.portable-test derives
   them), plus the malli-free pure namespaces beside them.

   Every contract lives HERE rather than beside its function for the reason
   hive-addon.opaque.contracts gives for the kernel tier: those namespaces are
   malli-free by admission rule. malli does not load on cljrs (malli.impl.regex
   needs `deftype`) and the portable oracle requires them on all three hosts,
   so a `(m/=> ...)` next to `registry.tools/register!` would end the three-host
   claim. Stating the contracts from outside keeps the stratum lean and the
   host fully checked.

   Contracts name their subject by its FULLY QUALIFIED symbol. `m/=>` registers
   under the namespace part of the symbol as written, so an alias here would
   register the schema under the alias and no instrumentation would reach it.

   HOST-ONLY, and loading it is OPTIONAL. Nothing requires this namespace at
   runtime; the suite loads it (hive-addon.contract-coverage-test) and a host
   that wants instrumentation may too.

   Schemas are referenced as VARS, never registry keywords, so a contract
   resolves without anyone having installed a registry."
  (:require [hive-addon.cli]
            [hive-addon.cli.response]
            [hive-addon.cli.tree]
            [hive-addon.hot.cascade]
            [hive-addon.hot.report]
            [hive-addon.hot.schema :as hs]
            [hive-addon.lifecycle.oracle]
            [hive-addon.lifecycle.policy]
            [hive-addon.lifecycle.port :as lport]
            [hive-addon.lifecycle.schema :as ls]
            [hive-addon.lifecycle.surface]
            [hive-addon.mount.injected :as injected]
            [hive-addon.mount.port :as mport]
            [hive-addon.mount.schema :as ms]
            [hive-addon.mount.solve]
            [hive-addon.plug.lint]
            [hive-addon.plug.merge]
            [hive-addon.plug.schema :as ps]
            [hive-addon.plug.source :as source]
            [hive-addon.protocol]
            [hive-addon.registry.branches :as branches]
            [hive-addon.registry.commands]
            [hive-addon.registry.extension]
            [hive-addon.registry.schema]
            [hive-addon.registry.tools]
            [hive-addon.wire]
            [malli.core :as m]
            [hive-addon.hot.strategy :as strategy]
            [hive-addon.tool-contract.check]
            [hive-addon.hot.failures]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

;; =============================================================================
;; Shared shapes
;; =============================================================================

(def AnyMap [:map-of :any :any])

(def Spec
  "A spec as the pure derivations read it: any map. They default every key
   they read, so narrowing to MountSpec would delete the defaulting branches
   from the domain."
  AnyMap)

(def Specs
  "A spec collection. Callers pass vectors and SETS alike (solve folds its
   input into a set before it reaches edges), so both are the domain."
  [:or [:sequential Spec] [:set Spec]])

(def Ids
  "A collection of addon ids, as seeds or closures: a set or a sequence."
  [:or [:set :any] [:sequential :any]])

(def ToolDefIn
  "What registry.tools accepts: its own precondition, :name string and an
   invokable :handler."
  [:map {:closed false} [:name :string] [:handler ifn?]])

(def CommandSpec
  "One contributed command as registry.commands stores it."
  [:map {:closed false} [:addon :any]])

(def CliResponse
  [:map {:closed true} [:type [:= "text"]] [:text :any] [:isError {:optional true} [:= true]]])

(defn- satisfies-schema
  "A predicate schema for protocol satisfaction. Generation is not offered:
   an instance is constructed by its own factory, never drawn."
  [proto label]
  [:fn {:error/message (str "should satisfy " label)} #(satisfies? proto %)])

;; =============================================================================
;; registry.*: atom-backed registries (contract the arguments they accept and
;; the shapes they answer; the atom itself is the namespace's private state)
;; =============================================================================

(m/=> hive-addon.registry.tools/register! [:=> [:cat ToolDefIn] :string])
(m/=> hive-addon.registry.tools/registered [:=> [:cat] [:vector ToolDefIn]])
(m/=> hive-addon.registry.tools/registered-names [:=> [:cat] [:vector :string]])
(m/=> hive-addon.registry.tools/get-tool [:=> [:cat :any] [:maybe ToolDefIn]])
;; deregister! echoes its argument whatever it is: the identity is the contract.
(m/=> hive-addon.registry.tools/deregister! [:=> [:cat :any] :any])
(m/=> hive-addon.registry.tools/clear! [:=> [:cat] :nil])

(m/=> hive-addon.registry.extension/register! [:=> [:cat :keyword ifn?] :keyword])
(m/=> hive-addon.registry.extension/register-many!
      [:=> [:cat [:map-of :keyword ifn?]] [:maybe [:sequential :keyword]]])
(m/=> hive-addon.registry.extension/get-extension
      [:function [:=> [:cat :any] [:maybe ifn?]] [:=> [:cat :any :any] :any]])
(m/=> hive-addon.registry.extension/extension-available? [:=> [:cat :any] :boolean])
(m/=> hive-addon.registry.extension/registered-keys [:=> [:cat] [:set :keyword]])
(m/=> hive-addon.registry.extension/deregister! [:=> [:cat :any] :any])
(m/=> hive-addon.registry.extension/clear! [:=> [:cat] :nil])

(m/=> hive-addon.registry.schema/register! [:=> [:cat :string AnyMap] :string])
(m/=> hive-addon.registry.schema/get-extensions [:=> [:cat :any] [:maybe AnyMap]])
(m/=> hive-addon.registry.schema/extended-tool-names [:=> [:cat] [:vector :string]])
(m/=> hive-addon.registry.schema/clear! [:=> [:cat] :nil])

(m/=> hive-addon.registry.commands/add-listener! [:=> [:cat :any ifn?] :any])
(m/=> hive-addon.registry.commands/remove-listener! [:=> [:cat :any] :any])
(m/=> hive-addon.registry.commands/listener-ids [:=> [:cat] [:vector :any]])
(m/=> hive-addon.registry.commands/contribute!
      [:=> [:cat :any :any [:map-of [:or :keyword :string :symbol] AnyMap]] [:vector :string]])
(m/=> hive-addon.registry.commands/contribute-from!
      [:=> [:cat :any :any :symbol ifn?] [:maybe [:vector :string]]])
(m/=> hive-addon.registry.commands/refresh-namespaces!
      [:=> [:cat [:sequential :any] ifn?] [:map-of :any [:vector :string]]])
(m/=> hive-addon.registry.commands/retract! [:=> [:cat :any :any] :nil])
(m/=> hive-addon.registry.commands/retract-all! [:=> [:cat :any] :nil])
(m/=> hive-addon.registry.commands/get-commands [:=> [:cat :any] [:maybe [:map-of :string CommandSpec]]])
(m/=> hive-addon.registry.commands/contributed-tool-names [:=> [:cat] [:vector :any]])
(m/=> hive-addon.registry.commands/clear! [:=> [:cat] :nil])

;; =============================================================================
;; registry.branches: runtime branches composed onto contributed commands
;; =============================================================================

(def Tool
  "A tool name as the command store keys it. The store keys by whatever the host
   passes, so the branch store does too."
  :any)

(def Path
  "A parsed branch path: one keyword per segment, [] for the whole tool."
  [:vector :keyword])

(def PathIn
  "What a caller hands parse-path: \"belt hello\", [\"belt\" :hello], :belt or nil."
  [:maybe [:or :keyword :string [:sequential [:or :keyword :string]]]])

(def Segs
  "A leaf path flatten-graft derives from a verb map. A key that names no keyword
   (a number, a map) folds to nil instead of throwing."
  [:vector [:maybe :keyword]])

(def Handler
  "Invocable code, or a var holding it, as branches/handler? reads it. Drawn as a
   constant-answering fn, since no generator can draw code."
  [:fn {:error/message "should be a handler (invocable, not data)"
        :gen/schema    :string
        :gen/fmap      (fn [s] (fn [_] {:type "text" :text s}))}
   branches/handler?])

(def Node
  "What a graft routes: a handler, or a verb map of them, either one possibly
   behind a var. graft! checks the top level only, so leaves stay unnarrowed."
  [:fn {:error/message "should be a handler or a verb map"
        :gen/schema    :string
        :gen/fmap      (fn [s] (fn [_] {:type "text" :text s}))}
   (fn [x] (or (branches/handler? x) (map? (branches/current x))))])

(def Wrap
  "(fn [next] handler): the middleware an around branch holds."
  [:fn {:error/message "should be (fn [next] handler)"
        :gen/elements  [(fn [next-handler] next-handler)]}
   branches/handler?])

(def Guard
  "(fn [branch tool f]) -> f as dispatched, injected by the host."
  [:fn {:error/message "should be (fn [branch tool f])"
        :gen/elements  [(fn [_ _ f] f)]}
   ifn?])

(def HostFn
  "A host callback: (fn [tool]) -> its handler, or its routes."
  [:fn {:error/message "should be invocable" :gen/elements [(constantly nil)]} ifn?])

(def Kind [:enum :graft :around])

(def Branch
  "One branch as the store holds it: the registration's select-keys plus who and where."
  [:multi {:dispatch :kind}
   [:graft [:map {:closed true}
            [:kind [:= :graft]]
            [:path Path]
            [:owner :string]
            [:handler Node]
            [:params {:optional true} [:maybe AnyMap]]
            [:summary {:optional true} [:maybe :string]]
            [:description {:optional true} [:maybe :string]]]]
   [:around [:map {:closed true}
             [:kind [:= :around]]
             [:path Path]
             [:owner :string]
             [:wrap Wrap]
             [:order {:optional true} [:maybe :int]]
             [:params {:optional true} [:maybe AnyMap]]
             [:summary {:optional true} [:maybe :string]]
             [:description {:optional true} [:maybe :string]]]]])

(def Refusal
  [:map {:closed true}
   [:kind Kind]
   [:path Segs]
   [:owner :string]
   [:reason [:enum :branch/occupied :branch/shadows-verb :branch/no-target :branch/no-host]]])

(def FoldOpts
  [:maybe [:map {:closed false}
           [:declared {:optional true} [:maybe HostFn]]
           [:routes {:optional true} [:maybe [:set :string]]]
           [:guard {:optional true} [:maybe Guard]]]])

(def ComposeHost
  [:maybe [:map {:closed false}
           [:routes {:optional true} [:maybe [:set :string]]]
           [:next-handler {:optional true} [:maybe Handler]]
           [:guard {:optional true} [:maybe Guard]]]])

(m/=> hive-addon.registry.branches/current [:=> [:cat :any] :any])
(m/=> hive-addon.registry.branches/handler? [:=> [:cat :any] :boolean])
(m/=> hive-addon.registry.branches/tokens [:=> [:cat :any] [:vector [:string {:min 1}]]])
(m/=> hive-addon.registry.branches/parse-path [:=> [:cat PathIn] Path])
(m/=> hive-addon.registry.branches/path-str [:=> [:cat [:sequential :keyword]] :string])
(m/=> hive-addon.registry.branches/flatten-graft [:=> [:cat Segs :any] [:vector [:tuple Segs :any]]])
(m/=> hive-addon.registry.branches/failure
      [:=> [:cat [:map {:closed false} [:kind Kind] [:path Path] [:owner :any]] Tool :any]
       [:map {:closed true} [:type [:= "text"]] [:isError [:= true]] [:text :string]]])
;; The tree is a command tree with handler leaves, but fold reads no more of it
;; than map-ness: a leaf that is not a handler is simply not wrapped.
(m/=> hive-addon.registry.branches/fold
      [:=> [:cat AnyMap [:maybe [:sequential Branch]] Tool FoldOpts]
       [:map {:closed true} [:tree AnyMap] [:refusals [:vector Refusal]]]])
(m/=> hive-addon.registry.branches/compose
      [:=> [:cat [:maybe [:map-of :string AnyMap]] [:maybe [:sequential Branch]] Tool ComposeHost]
       [:map {:closed true} [:specs [:map-of :string AnyMap]] [:refusals [:vector Refusal]]]])

;; registry.commands' branch store. Registration takes ANY spec and owner: refusing
;; what cannot work is its job, answered as a verdict and never as a contract throw.

(def BranchVerdict
  [:or
   [:map {:closed true} [:ok? [:= true]] [:tool Tool] [:path :string] [:owner :string]]
   [:map {:closed true}
    [:ok? [:= false]]
    [:reason [:enum :branch/empty-path :branch/not-invocable :branch/no-owner
              :branch/owned-by :branch/protected]]
    [:message :string]
    [:owner {:optional true} :string]]])

(def GraftSpec
  [:map {:closed false}
   [:handler {:optional true} :any]
   [:owner {:optional true} :any]
   [:params {:optional true} [:maybe AnyMap]]
   [:summary {:optional true} [:maybe :string]]
   [:description {:optional true} [:maybe :string]]])

(def AroundSpec
  [:map {:closed false}
   [:wrap {:optional true} :any]
   [:owner {:optional true} :any]
   [:order {:optional true} [:maybe :int]]
   [:params {:optional true} [:maybe AnyMap]]
   [:summary {:optional true} [:maybe :string]]
   [:description {:optional true} [:maybe :string]]])

(def BranchHost
  [:maybe [:map {:closed false}
           [:tool-handler {:optional true} [:maybe HostFn]]
           [:routes {:optional true} [:maybe HostFn]]
           [:guard {:optional true} [:maybe Guard]]]])

(m/=> hive-addon.registry.commands/graft! [:=> [:cat Tool PathIn GraftSpec] BranchVerdict])
(m/=> hive-addon.registry.commands/around! [:=> [:cat Tool PathIn AroundSpec] BranchVerdict])
(m/=> hive-addon.registry.commands/prune! [:=> [:cat Tool PathIn :any] [:int {:min 0 :max 2}]])
(m/=> hive-addon.registry.commands/protect! [:=> [:cat Tool PathIn] :nil])
(m/=> hive-addon.registry.commands/branches-of [:=> [:cat Tool] [:vector Branch]])
(m/=> hive-addon.registry.commands/branch-refusals [:=> [:cat Tool] [:vector Refusal]])
(m/=> hive-addon.registry.commands/drop-owner-branches! [:=> [:cat :any] [:vector Tool]])
(m/=> hive-addon.registry.commands/set-branch-host! [:=> [:cat BranchHost] :nil])
(m/=> hive-addon.registry.commands/forget-composition! [:=> [:cat Tool] :nil])
(m/=> hive-addon.registry.commands/composed? [:=> [:cat Tool] :boolean])
(m/=> hive-addon.registry.commands/clear-branches! [:=> [:cat] :nil])

;; =============================================================================
;; cli.*: command parsing and dispatch
;; =============================================================================

(m/=> hive-addon.cli.response/text [:=> [:cat :any] CliResponse])
(m/=> hive-addon.cli.response/error [:=> [:cat :any] CliResponse])
(m/=> hive-addon.cli.response/error? [:=> [:cat :any] :boolean])

(m/=> hive-addon.cli.tree/normalize-command [:=> [:cat :any] [:maybe :string]])
(m/=> hive-addon.cli.tree/parse-command [:=> [:cat [:maybe :string]] [:maybe [:vector {:min 1} :keyword]]])
(m/=> hive-addon.cli.tree/collect-command-paths [:=> [:cat AnyMap [:vector :any]] [:vector [:vector :any]]])
(m/=> hive-addon.cli.tree/format-help [:=> [:cat AnyMap] :string])
(m/=> hive-addon.cli.tree/resolve-handler
      [:=> [:cat :any [:sequential :any]]
       [:or
        [:map {:closed true} [:handler ifn?] [:path-used [:vector :any]] [:remaining [:vector :any]]]
        [:map {:closed true} [:tree :any] [:path-used [:vector :any]]]
        [:map {:closed true} [:error [:= :not-found]] [:path-used [:vector :any]] [:remaining [:vector :any]]]]])

(m/=> hive-addon.cli/make-handler
      [:function
       [:=> [:cat AnyMap] ifn?]
       [:=> [:cat AnyMap [:maybe [:map {:closed false}
                                  [:coerce-schema {:optional true} :any]
                                  [:coerce-fn {:optional true} [:maybe ifn?]]
                                  [:error-fn {:optional true} [:maybe ifn?]]]]]
        ifn?]])

;; =============================================================================
;; plug.*: config merge, lint, source classification
;; =============================================================================

;; deep-merge folds any values: a non-map right side REPLACES, by design.
(m/=> hive-addon.plug.merge/deep-merge [:=> [:cat [:* :any]] :any])
(m/=> hive-addon.plug.merge/merge-configs [:=> [:cat [:sequential [:maybe AnyMap]]] AnyMap])
;; check's input is any map, not IaddonConfig: lint runs on what a user wrote,
;; and it is the lint (not the schema) that must name a bad repo or credential.
;; Its :ok echoes that map back unchanged.
(m/=> hive-addon.plug.lint/check
      [:=> [:cat AnyMap]
       [:or [:map {:closed true} [:ok AnyMap]]
            [:map {:closed true} [:error [:= :iaddon/lint-failed]] [:violations ps/Violations]]]])
;; A plug with no :source hands nil to both classifiers; nil is no family.
(m/=> hive-addon.plug.source/coord->source
      [:=> [:cat [:maybe AnyMap]] [:maybe (satisfies-schema source/ISource "ISource")]])
(m/=> hive-addon.plug.source/families [:=> [:cat [:maybe AnyMap]] [:set [:enum :local :git :mvn]]])

;; =============================================================================
;; mount.solve / mount.port / mount.injected
;; =============================================================================

(m/=> hive-addon.mount.solve/edges
      [:function
       [:=> [:cat Specs] [:set [:tuple :any :any]]]
       [:=> [:cat Specs [:sequential :any]] [:set [:tuple :any :any]]]])

(def SolvePlan
  "solve's plan, stated over the specs it was GIVEN: :ordered holds those very
   maps. ms/MountPlan narrows :ordered to full MountSpecs, which is right for
   the mounter and wrong for hive-addon.composite, which solves projected
   member specs (id, dependencies, capabilities only)."
  [:map {:closed true}
   [:ordered [:vector AnyMap]]
   [:cycles [:set :any]]
   [:missing [:map-of :any [:set :any]]]
   [:unmet-capabilities [:map-of :any [:set :any]]]
   [:duplicates [:map-of :any pos-int?]]])

(m/=> hive-addon.mount.solve/solve
      [:function
       [:=> [:cat Specs] SolvePlan]
       [:=> [:cat Specs [:maybe AnyMap]]
        [:or SolvePlan
             [:map {:closed true} [:error [:= :mount/unsolvable]] [:cycles [:set :any]]]]]])

(m/=> hive-addon.mount.port/resolve-config-default [:=> [:cat AnyMap] :any])
(m/=> hive-addon.mount.port/atom-mount-host [:=> [:cat] (satisfies-schema mport/IMountHost "IMountHost")])

(m/=> hive-addon.mount.injected/union-specs [:=> [:cat [:sequential AnyMap] [:sequential AnyMap]] [:vector AnyMap]])
(m/=> hive-addon.mount.injected/entries-for-path [:=> [:cat [:sequential AnyMap] :any] [:vector AnyMap]])
(m/=> hive-addon.mount.injected/remember! [:=> [:cat [:sequential injected/InjectedEntry]] [:vector :string]])
(m/=> hive-addon.mount.injected/forget! [:=> [:cat Ids] [:vector :any]])
(m/=> hive-addon.mount.injected/entries [:=> [:cat] [:vector injected/InjectedEntry]])
(m/=> hive-addon.mount.injected/entry [:=> [:cat :any] [:maybe injected/InjectedEntry]])
(m/=> hive-addon.mount.injected/injected-specs [:=> [:cat] [:vector AnyMap]])
(m/=> hive-addon.mount.injected/reset-registry! [:=> [:cat] :nil])
(m/=> hive-addon.mount.injected/fail! [:=> [:cat [:sequential AnyMap]] [:vector :any]])
(m/=> hive-addon.mount.injected/failed-entries [:=> [:cat] [:vector AnyMap]])
(m/=> hive-addon.mount.injected/failed-entry [:=> [:cat :any] [:maybe AnyMap]])
(m/=> hive-addon.mount.injected/forget-failed! [:=> [:cat Ids] [:vector :any]])
(m/=> hive-addon.mount.injected/stamp-loaded! [:=> [:cat :any :any] :nil])
(m/=> hive-addon.mount.injected/loaded-stamp [:=> [:cat :any] [:maybe :any]])

;; =============================================================================
;; hot.cascade / hot.report
;; =============================================================================

(m/=> hive-addon.hot.cascade/dependents
      [:function
       [:=> [:cat Specs Ids] [:set :any]]
       [:=> [:cat Specs Ids [:maybe AnyMap]] [:set :any]]])
(m/=> hive-addon.hot.cascade/affected-plan
      [:function
       [:=> [:cat Specs Ids]
        [:map {:closed false} [:ordered [:vector AnyMap]] [:hot/affected-ids [:set :any]]]]
       [:=> [:cat Specs Ids [:maybe AnyMap]] AnyMap]])
(m/=> hive-addon.hot.cascade/ns->addon-ids [:=> [:cat Specs] [:map-of :any [:set :any]]])
(m/=> hive-addon.hot.cascade/seeds-for-ns [:=> [:cat Specs :any] [:set :any]])

(m/=> hive-addon.hot.report/released? [:=> [:cat AnyMap] :boolean])
(m/=> hive-addon.hot.report/data-preserved? [:=> [:cat [:sequential AnyMap]] :boolean])
(m/=> hive-addon.hot.report/remount-outcome [:=> hs/RemountOutcomeArgs hs/RemountOutcome])
(m/=> hive-addon.hot.report/released-dirs [:=> [:cat [:or [:sequential :string] [:set :string]] [:or [:sequential :string] [:set :string]]] [:vector :string]])
(m/=> hive-addon.hot.report/dirs-outcome
      [:=> [:cat [:sequential AnyMap] [:sequential AnyMap]]
       [:map {:closed true}
        [:removed [:vector :any]]
        [:retained [:vector :any]]
        [:shared [:map-of :any [:vector :any]]]
        [:reason {:optional true} :string]]])

(def ^:private FailureMarks
  "hive-addon.hot.failures marks: {addon-id {:reload/... any}}."
  [:map-of :any [:map-of :keyword :any]])

(m/=> hive-addon.hot.failures/failures [:=> [:cat] FailureMarks])
(m/=> hive-addon.hot.failures/failed? [:=> [:cat :any] :boolean])
(m/=> hive-addon.hot.failures/clear!
      [:function
       [:=> [:cat] FailureMarks]
       [:=> [:cat Ids] FailureMarks]])
(m/=> hive-addon.hot.failures/blocked
      [:=> [:cat Ids ifn? [:or [:set :any] AnyMap]] [:map-of :any [:vector :any]]])
(m/=> hive-addon.hot.failures/refusal-line [:=> [:cat :any [:sequential :any] AnyMap] :string])
(m/=> hive-addon.hot.failures/failed-line [:=> [:cat [:sequential :any] AnyMap] :string])
(m/=> hive-addon.hot.failures/next-marks [:=> [:cat FailureMarks AnyMap :int] FailureMarks])
(m/=> hive-addon.hot.failures/record! [:=> [:cat AnyMap :int] FailureMarks])

;; =============================================================================
;; lifecycle.*: pure policy, surface, oracle, in-memory store
;; =============================================================================

(m/=> hive-addon.lifecycle.surface/tool-decl [:=> [:cat AnyMap] AnyMap])
(m/=> hive-addon.lifecycle.surface/normalize
      [:=> [:cat [:maybe AnyMap]]
       [:map {:closed true}
        [:tools [:vector AnyMap]]
        [:commands [:map-of :string [:vector :string]]]]])
(m/=> hive-addon.lifecycle.surface/blank? [:=> [:cat [:maybe AnyMap]] :boolean])
(m/=> hive-addon.lifecycle.surface/well-formed? [:=> [:cat :any] :boolean])
(m/=> hive-addon.lifecycle.surface/declared [:=> [:cat AnyMap] [:maybe ls/Surface]])
(m/=> hive-addon.lifecycle.surface/observed
      [:=> [:cat :any [:maybe [:sequential AnyMap]] [:maybe AnyMap]] ls/Surface])
(m/=> hive-addon.lifecycle.surface/resolve-surface
      [:=> [:cat AnyMap :any]
       [:or [:tuple ls/Surface [:enum :declared :learned]]
            [:tuple :nil [:= :none]]]])

(m/=> hive-addon.lifecycle.policy/resolve-lifecycle [:=> [:cat AnyMap :any :any] ls/Lifecycle])
(m/=> hive-addon.lifecycle.policy/resolve-all [:=> [:cat Specs [:maybe AnyMap]] [:map-of :any ls/Lifecycle]])
(m/=> hive-addon.lifecycle.policy/dependency-closure [:=> [:cat Specs Ids] [:set :any]])
(m/=> hive-addon.lifecycle.policy/dependent-closure [:=> [:cat Specs Ids] [:set :any]])
(m/=> hive-addon.lifecycle.policy/boot-partition
      [:=> [:cat Specs [:map-of :any AnyMap] ifn?]
       [:map {:closed true}
        [:eager [:vector :any]]
        [:dormant [:vector :any]]
        [:downgraded [:map-of :any [:enum :required-by-eager :no-surface]]]]])
(m/=> hive-addon.lifecycle.policy/activation-ids [:=> [:cat Specs :any ifn?] [:vector :any]])
(m/=> hive-addon.lifecycle.policy/lazy-permitted? [:=> [:cat [:maybe AnyMap]] :boolean])
(m/=> hive-addon.lifecycle.policy/sweep-plan
      [:=> [:cat :int Specs [:map-of :any AnyMap]]
       [:map {:closed true}
        [:now-ms :int]
        [:evict [:vector :any]]
        [:kept [:map-of :any ls/KeepReason]]]])

(m/=> hive-addon.lifecycle.oracle/install-dormancy! [:=> [:cat [:maybe ifn?]] [:maybe ifn?]])
(m/=> hive-addon.lifecycle.oracle/reset-dormancy! [:=> [:cat] :nil])
(m/=> hive-addon.lifecycle.oracle/dormant? [:=> [:cat :any] :boolean])

(m/=> hive-addon.lifecycle.port/atom-surface-store
      [:function
       [:=> [:cat] (satisfies-schema lport/ISurfaceStore "ISurfaceStore")]
       [:=> [:cat AnyMap] (satisfies-schema lport/ISurfaceStore "ISurfaceStore")]])

;; =============================================================================
;; protocol predicates, wire
;; =============================================================================

(m/=> hive-addon.protocol/addon? [:=> [:cat :any] :boolean])
(m/=> hive-addon.protocol/valid-addon-type? [:=> [:cat :any] :boolean])
(m/=> hive-addon.protocol/unimplemented-method? [:=> [:cat :any] :boolean])
(m/=> hive-addon.protocol/healthy? [:=> [:cat :any] :boolean])
(m/=> hive-addon.protocol/degraded? [:=> [:cat :any] :boolean])
(m/=> hive-addon.protocol/down? [:=> [:cat :any] :boolean])

;; =============================================================================
;; hot.strategy: the OCP reload chain (portable, so contracted from here)
;; =============================================================================

(def Strategy (satisfies-schema strategy/IReloadStrategy "IReloadStrategy"))

(def Chain [:vector Strategy])

(m/=> hive-addon.hot.strategy/default-strategies [:=> [:cat] Chain])
(m/=> hive-addon.hot.strategy/installed-strategies [:=> [:cat] Chain])
(m/=> hive-addon.hot.strategy/register-strategy! [:=> [:cat Strategy] Chain])
;; nil falls back to registered-plus-built-in, per the docstring.
(m/=> hive-addon.hot.strategy/install-strategies! [:=> [:cat [:maybe [:sequential Strategy]]] Chain])
(m/=> hive-addon.hot.strategy/reset-strategies! [:=> [:cat] Chain])
(m/=> hive-addon.hot.strategy/strategy-by-id [:=> [:cat [:sequential Strategy] :any] [:maybe Strategy]])
(m/=> hive-addon.hot.strategy/select
      [:function
       [:=> [:cat Spec AnyMap] [:or [:map {:closed true} [:ok Strategy]] [:map [:error :qualified-keyword]]]]
       [:=> [:cat Spec AnyMap [:sequential Strategy]]
        [:or [:map {:closed true} [:ok Strategy]] [:map [:error :qualified-keyword]]]]])
;; Never throws: every outcome, refusal and blow-up included, is a report.
(m/=> hive-addon.hot.strategy/reload!
      [:=> [:cat Spec AnyMap]
       [:map {:closed false} [:hot/strategy :any] [:ok? :boolean] [:mounted [:sequential AnyMap]]]])

(def WireValue
  "What json-safe folds anything into: nil, string, boolean, number, keyword,
   or vectors / string-or-keyword-keyed maps of the same."
  [:schema {:registry {::wire [:or :nil :string :boolean number? :keyword
                               [:vector [:ref ::wire]]
                               [:map-of [:or :string :keyword] [:ref ::wire]]]}}
   ::wire])

;; =============================================================================
;; tool-contract.check: the CI entry point (.clj, contracted from here so the
;; namespace stays loadable without malli in its runtime classpath)
;; =============================================================================

(def CtorResult
  "What tool-contract.check/addon-tools answers: the ctor's tools, or the
   resolve/call failure as a string."
  [:or
   [:map {:closed true} [:ctor :any] [:tools [:vector :any]]]
   [:map {:closed true} [:ctor :any] [:error :string]]])

;; :lines is a lazy concat, so it is sequential rather than a vector.
(def Verdict
  [:map {:closed true} [:exit [:enum 0 1 2]] [:lines [:sequential :string]]])

(m/=> hive-addon.tool-contract.check/addon-tools
      [:function
       [:=> [:cat [:or :string :symbol]] CtorResult]
       [:=> [:cat [:or :string :symbol] [:maybe [:sequential :any]]] CtorResult]])

(m/=> hive-addon.tool-contract.check/verdict
      [:function
       [:=> [:cat [:sequential CtorResult]] Verdict]
       [:=> [:cat [:sequential CtorResult] [:maybe [:map-of :any :any]]] Verdict]])

(m/=> hive-addon.tool-contract.check/manifest-ctors
      [:=> [:cat [:maybe [:sequential [:map {:closed false}]]]] [:vector :string]])

(m/=> hive-addon.tool-contract.check/read-manifests
      [:function
       [:=> [:cat] [:map {:closed true} [:manifests [:vector :any]] [:errors [:vector :string]]]]
       [:=> [:cat :string] [:map {:closed true} [:manifests [:vector :any]] [:errors [:vector :string]]]]])

(m/=> hive-addon.tool-contract.check/with-manifest-ctors
      [:function
       [:=> [:cat [:map {:closed false}]] [:map {:closed false}]]
       [:=> [:cat [:map {:closed false}] ifn?] [:map {:closed false}]]])

(m/=> hive-addon.tool-contract.check/parse-args
      [:=> [:cat [:maybe [:sequential :string]]]
       [:map {:closed true}
        [:opts [:map-of :keyword :any]]
        [:ctors [:vector :string]]
        [:unknown [:vector :string]]]])

;; -main ends in System/exit, so it never returns; the contract states its
;; argument domain (CLI strings) and the :nil it would answer were exit stubbed.
(m/=> hive-addon.tool-contract.check/-main [:=> [:cat [:* :string]] :nil])

(m/=> hive-addon.wire/json-safe [:=> [:cat :any] WireValue])
