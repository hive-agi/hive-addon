(ns hive-addon.mount.boundary
  "Effectful boundary of the addon mounter — all IO and var resolution, injected
   through the IMountHost port and an optional config resolver.

   Collect: discover-specs scans the classpath for META-INF/hive-addons/*.edn
   (the no-arg arity unions in the injected-spec registry, so an addon injected
   from another thread's loader is still discovered).
   Promote: parse-spec turns an EDN string into a validated MountSpec Result.
   Pipeline is hive-addon.mount.solve (pure, elsewhere).
   Boundary: mount!/dry-run/teardown!/unregister! resolve constructors, inject
   already-mounted sibling instances into each dependent's config (DIP), and
   drive the host.

   mount! GRACEFULLY DEGRADES: a spec that fails at any step is recorded in the
   MountReport and the loop CONTINUES; already-mounted addons are NEVER torn down
   on a mid-DAG failure. Given :fallback-instance, a failed spec's PREVIOUS
   instance is put back in order (:restored?). teardown! shuts down in reverse
   mount order and reports :teardown/data-preserved? true (shutdown! never
   deletes data). unregister! plugs torn-down addons out through the optional
   IMountUnregister port and reports hosts without it as :unsupported."
  (:require [hive-addon.diagnostic :as diagnostic]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-addon.mount.port :as port]
            [hive-addon.mount.schema :as ms]
            [hive-addon.mount.solve :as solve]
            [hive-addon.protocol :as proto]
            [hive-dsl.result :as r]
            [hive-addon.mount.entitlement :as ent]
            [hive-addon.mount.injected :as injected]
            [malli.core :as m]
            [hive-addon.mount.origin :as origin])
  (:import [java.util.jar JarFile]
           [java.net URL]
           [java.io File]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

;; =============================================================================
;; Collect — classpath discovery of META-INF/hive-addons/*.edn
;; =============================================================================

(def ^:private manifest-resource-path
  "Classpath resource dir addons drop their mount manifests into."
  "META-INF/hive-addons")

(defn- list-edn-files-from-dir
  "List .edn file URLs under a file: directory URL."
  [^File dir]
  (when (.isDirectory dir)
    (->> (.listFiles dir)
         (filter #(str/ends-with? (.getName ^File %) ".edn"))
         (mapv #(.toURL ^File %)))))

(defn- list-edn-files-from-jar
  "List .edn entry URLs under META-INF/hive-addons/ inside a JAR."
  [^URL jar-url]
  (r/rescue []
    (let [jar-path (-> (.getPath jar-url)
                       (str/replace #"^file:" "")
                       (str/replace #"!.*$" ""))
          jar-file (JarFile. jar-path)
          prefix   (str manifest-resource-path "/")
          entries  (->> (enumeration-seq (.entries jar-file))
                        (filter (fn [e]
                                  (let [n (.getName e)]
                                    (and (str/starts-with? n prefix)
                                         (str/ends-with? n ".edn")
                                         (not (.isDirectory e))))))
                        (mapv (fn [e]
                                (URL. (str "jar:file:" jar-path "!/" (.getName e))))))]
      (.close jar-file)
      entries)))

(defn- discover-manifest-urls
  "Scan the classpath (file: dirs + jar: entries) for all
   META-INF/hive-addons/*.edn resources. Returns a vec of URLs."
  [^ClassLoader classloader]
  (let [urls (enumeration-seq (.getResources classloader manifest-resource-path))]
    (into []
          (mapcat
           (fn [^URL url]
             (case (.getProtocol url)
               "file" (list-edn-files-from-dir (io/file url))
               "jar"  (list-edn-files-from-jar url)
               [])))
          urls)))

;; =============================================================================
;; Promote — EDN string -> validated MountSpec Result
;; =============================================================================

(defn parse-spec
  "Parse an EDN manifest string into a validated MountSpec.
   (r/ok MountSpec) on success; (r/err :mount/spec-invalid {:explanation ..})
   on a read error or schema violation."
  [edn-string]
  (let [parsed (r/try-effect* :mount/spec-invalid (edn/read-string edn-string))]
    (if (r/err? parsed)
      parsed
      (ms/validate* ms/MountSpec (:ok parsed) :mount/spec-invalid))))

;; Contract shapes for the boundary. A host is any IMountHost; a plan is what
;; solve (or cascade/affected-plan) answers, of which mount! reads :ordered.
(def ^:private AnyMap [:map-of :any :any])
(def ^:private Plan [:map {:closed false} [:ordered [:sequential AnyMap]]])
(def ^:private Opts [:maybe AnyMap])

(m/=> parse-spec
      [:=> [:cat :any]
       [:or [:map {:closed true} [:ok ms/MountSpec]]
            [:map [:error [:= :mount/spec-invalid]]]]])

(defn discover-specs
  "Scan the classpath for META-INF/hive-addons/*.edn and parse each into a
   MountSpec. Returns {:specs [MountSpec] :errors [{:url .. :errors ..}]}.
   Result-guarded: a bad file becomes an :errors entry, never aborts the scan.
   A spec that declares :addon/skills also carries :skills/base, the classpath
   entry its manifest was found in.

   The no-argument arity is the IMAGE's view: the calling thread's context
   loader UNIONED with the injected-spec registry (hive-addon.mount.injected),
   so an addon injected from another thread's DynamicClassLoader is still
   discovered here. The classpath wins a tie by id. Passing a classloader
   explicitly asks for exactly that loader's manifests and nothing else."
  ([]
   (update (discover-specs (.getContextClassLoader (Thread/currentThread)))
           :specs injected/union-specs (injected/injected-specs)))
  ([^ClassLoader classloader]
   (reduce
    (fn [acc url]
      (let [content (r/rescue nil (slurp url))]
        (if (nil? content)
          (update acc :errors conj {:url (str url) :errors ["unreadable manifest resource"]})
          (let [res (parse-spec content)]
            (if (r/ok? res)
              (update acc :specs conj (origin/stamp-skills-base (:ok res) (str url)))
              (update acc :errors conj {:url (str url) :errors (:explanation res)}))))))
    {:specs [] :errors []}
    (discover-manifest-urls classloader))))

(m/=> discover-specs
      [:function
       [:=> [:cat] [:map {:closed true} [:specs [:vector ms/MountSpec]] [:errors [:vector AnyMap]]]]
       [:=> [:cat :any] [:map {:closed true} [:specs [:vector ms/MountSpec]] [:errors [:vector AnyMap]]]]])

;; =============================================================================
;; Boundary helpers — constructor resolution + sibling-instance injection
;; =============================================================================

(defn- root-cause
  [^Throwable error]
  (loop [cause error]
    (if-let [next-cause (ex-cause cause)]
      (recur next-cause)
      cause)))

(defn resolve-constructor
  "Resolve a MountSpec constructor without erasing load failures.

   Returns tagged resolution data. `:absent` means no such var; `:failed`
   means requiring the constructor namespace threw (including compiler/load
   order failures); `:invalid` means the var exists but is not callable.
   Never throws ordinary Exceptions."
  [spec]
  (let [sym (symbol (:addon/init-ns spec) (:addon/init-fn spec))]
    (try
      (if-let [resolved (requiring-resolve sym)]
        (let [ctor (var-get resolved)]
          (if (ifn? ctor)
            {:constructor/status :resolved
             :constructor/symbol (str sym)
             :constructor ctor}
            {:constructor/status :invalid
             :constructor/symbol (str sym)
             :constructor/error (str "constructor var is not callable: " sym)}))
        {:constructor/status :absent
         :constructor/symbol (str sym)
         :constructor/error (str "constructor var is absent: " sym)})
      (catch Exception error
        (let [root (root-cause error)]
          {:constructor/status :failed
           :constructor/symbol (str sym)
           :constructor/error (str "constructor namespace failed to load: " sym
                                   " — " (or (ex-message error)
                                             (.getName (class error))))
           :constructor/exception (.getName (class error))
           :constructor/cause (.getName (class root))
           :constructor/cause-message (or (ex-message root)
                                          (.getName (class root)))})))))

(m/=> resolve-constructor
      [:=> [:cat AnyMap]
       [:map {:closed false}
        [:constructor/status [:enum :resolved :absent :failed :invalid]]
        [:constructor/symbol :string]]])

(defn resolve-programs
  "Resolve every declared executable through the host-supplied resolver, without
   invoking a shell. Returns the per-program locations and missing names as data.
   A nil resolver is intentionally fail-closed for nonempty requirements."
  [spec resolve-program]
  (let [names (sort (:addon/requires-programs spec #{}))
        resolved (into (sorted-map)
                       (map (fn [name]
                              [name (when resolve-program
                                      (r/rescue nil (resolve-program name)))]))
                       names)]
    {:programs/resolved resolved
     :programs/missing (into (sorted-set)
                             (keep (fn [[name location]]
                                     (when-not location name)))
                             resolved)}))

;; The resolver is an ifn (a map is the usual test double) or nil, which is
;; fail-closed for a nonempty requirement.
(m/=> resolve-programs
      [:=> [:cat AnyMap [:maybe ifn?]]
       [:map {:closed true}
        [:programs/resolved [:map-of :string :any]]
        [:programs/missing [:set :string]]]])

(defn- dependency-ids
  "The ids `spec` depends on within `all-specs`: hard :addon/dependencies plus
   every peer whose :addon/capabilities satisfy a :addon/requires-capabilities."
  [spec all-specs]
  (let [hard (set (:addon/dependencies spec #{}))
        reqs (set (:addon/requires-capabilities spec #{}))
        cap-providers (into #{}
                            (comp
                             (filter (fn [p]
                                       (and (not= (:addon/id p) (:addon/id spec))
                                            (some reqs (:addon/capabilities p #{})))))
                             (map :addon/id))
                            all-specs)]
    (into hard cap-providers)))

(defn- inject-dependencies
  "Assoc :mount/dependencies {dep-id instance ...} into config for every dep of
   `spec` already registered in `host` — the DIP sibling injection."
  [config host spec all-specs]
  (let [deps (into {}
                   (keep (fn [dep-id]
                           (when-let [inst (port/registered host dep-id)]
                             [dep-id inst])))
                   (dependency-ids spec all-specs))]
    (assoc config :mount/dependencies deps)))

(defn- mount-result
  [id success? phase & {:keys [errors already-initialized? init-attempts
                               constructor-resolution]}]
  (diagnostic/mount-outcome
    (cond-> {:addon/id id :success? success? :phase phase}
    (seq errors)                (assoc :errors (vec errors))
    (some? already-initialized?) (assoc :already-initialized? already-initialized?)
    (some? init-attempts)        (assoc :init-attempts init-attempts)
    (map? constructor-resolution) (merge (dissoc constructor-resolution :constructor)))))

(def default-init-retry
  "Default bounded initializer retry policy. :max-attempts counts the first call."
  {:max-attempts 1
   :initial-delay-ms 100
   :max-delay-ms 5000
   :backoff-factor 2})

(defn- retry-policy
  [spec override]
  (let [{:keys [max-attempts initial-delay-ms max-delay-ms backoff-factor] :as policy}
        (merge default-init-retry (:addon/init-retry spec) override)]
    (when-not (pos-int? max-attempts)
      (throw (ex-info ":max-attempts must be a positive integer" {:policy policy})))
    (when-not (and (int? initial-delay-ms) (not (neg? initial-delay-ms)))
      (throw (ex-info ":initial-delay-ms must be a non-negative integer" {:policy policy})))
    (when-not (and (int? max-delay-ms) (not (neg? max-delay-ms)))
      (throw (ex-info ":max-delay-ms must be a non-negative integer" {:policy policy})))
    (when-not (and (number? backoff-factor) (<= 1 backoff-factor))
      (throw (ex-info ":backoff-factor must be a number >= 1" {:policy policy})))
    policy))

(defn- retry-delay-ms
  [{:keys [initial-delay-ms max-delay-ms backoff-factor]} attempt]
  (long
   (min max-delay-ms
        (* initial-delay-ms
           (Math/pow (double backoff-factor) (double (dec attempt)))))))

(defn- emit!
  [on-event event]
  (when on-event
    (r/rescue nil (on-event event))))

(defn- init-attempt
  [host id config]
  (let [effect (r/try-effect (port/init! host id config))]
    (if (r/err? effect)
      {:success? false :errors [(:message effect)]}
      (let [result (:ok effect)]
        (if (map? result)
          (if (:success? result)
            result
            (update result :errors
                    #(if (seq %) (vec %) ["initializer reported failure"])))
          {:success? false
           :errors ["initializer returned a non-map result"]})))))

(defn- retry-init!
  [host id config policy on-event sleep-fn]
  (loop [attempt 1]
    (emit! on-event {:event :mount/init-attempt
                     :level :debug
                     :addon/id id
                     :attempt attempt
                     :max-attempts (:max-attempts policy)})
    (let [result (init-attempt host id config)
          result (assoc result :init-attempts attempt)]
      (cond
        (:success? result)
        (do
          (emit! on-event {:event :mount/init-succeeded
                           :level :info
                           :addon/id id
                           :attempt attempt
                           :max-attempts (:max-attempts policy)})
          result)

        (>= attempt (:max-attempts policy))
        (do
          (emit! on-event {:event :mount/init-failed
                           :level :error
                           :addon/id id
                           :attempt attempt
                           :max-attempts (:max-attempts policy)
                           :errors (vec (:errors result))})
          result)

        :else
        (let [delay-ms (retry-delay-ms policy attempt)]
          (emit! on-event {:event :mount/init-retry
                           :level :warn
                           :addon/id id
                           :attempt attempt
                           :next-attempt (inc attempt)
                           :max-attempts (:max-attempts policy)
                           :delay-ms delay-ms
                           :errors (vec (:errors result))})
          (let [sleep-result (r/try-effect (sleep-fn delay-ms))]
            (if (r/err? sleep-result)
              (let [failed {:success? false
                            :errors [(str "retry delay failed: " (:message sleep-result))]
                            :init-attempts attempt}]
                (emit! on-event {:event :mount/init-failed
                                 :level :error
                                 :addon/id id
                                 :attempt attempt
                                 :max-attempts (:max-attempts policy)
                                 :errors (:errors failed)})
                failed)
              (recur (inc attempt)))))))))

;; =============================================================================
;; mount! — drive the plan through the host, graceful degrade
;; =============================================================================

(defn- registration-took?
  "Did `host` actually accept `instance` as the addon for `id`?

   A host is free to REFUSE a duplicate registration — hive-mcp's addon registry
   does exactly that, logging a warning and returning {:success? false} rather
   than replacing. Through the IMountHost port that refusal is invisible:
   register! returns the host either way. The mount then initializes whatever
   object the registry still holds and reports success, so a REMOUNT silently
   degrades into `shutdown! + initialize!` on the STALE instance — the precise
   failure this pipeline exists to prevent, wearing a green result.

   Returns true when the host holds this exact instance, or when it holds nothing
   for the id (a minimal host may not track instances at all — nil is
   indistinguishable from `not implemented`, so it is not treated as a refusal).
   Only a DIFFERENT object counts as a refusal."
  [host id instance]
  (let [held (r/rescue nil (port/registered host id))]
    (or (nil? held) (identical? held instance))))

(defn- provision-runtime!
  "Run PROVISION for an initialized addon. Returns its ProvisionReport, nil when
   the addon has no runtime, or a failed report when PROVISION threw."
  [provision spec instance on-event]
  (let [id     (:addon/id spec)
        effect (r/try-effect (provision spec instance))
        report (if (r/err? effect)
                 {:addon/id id :ok? false :runtimes [] :error (:message effect)}
                 (:ok effect))]
    (when report
      (emit! on-event {:event (if (:ok? report) :mount/runtime-provisioned :mount/runtime-failed)
                       :level (if (:ok? report) :info :warn)
                       :addon/id id
                       :runtimes (mapv (juxt :runtime/id :ok?) (:runtimes report))})
      report)))

(defn- register-and-init!
  "The shared tail of every mount: register INSTANCE for SPEC, verify the host
   really took it, initialize it with CONFIG, and provision its runtime. Returns
   a MountResult. Never throws."
  [spec instance host config retry-policy on-event sleep-fn provision]
  (let [id  (:addon/id spec)
        reg (r/try-effect (port/register! host instance))]
    (cond
      (r/err? reg)
      (mount-result id false :registered :errors [(:message reg)])

      (not (registration-took? host id instance))
      (do
        (emit! on-event {:event :mount/registration-refused
                         :level :error
                         :addon/id id})
        (mount-result id false :registered
                      :errors [(str "host kept a different instance for " id
                                    " — register! did not replace. A host driving a "
                                    "remount must accept the new instance; otherwise "
                                    "the stale one stays live.")]))

      :else
      (let [ir     (retry-init! host id config retry-policy on-event sleep-fn)
            result (mount-result id (boolean (:success? ir)) :initialized
                                 :errors (:errors ir)
                                 :already-initialized? (:already-initialized? ir)
                                 :init-attempts (:init-attempts ir))]
        (if-let [runtime (when (and provision (:success? ir))
                           (provision-runtime! provision spec instance on-event))]
          (assoc result :runtime runtime)
          result)))))

(defn- mount-config
  "(r/ok {:config .. :retry-policy ..}) for SPEC, or the error that stopped it."
  [spec host all-specs resolve-config init-retry]
  (r/try-effect
   {:config (inject-dependencies (resolve-config spec) host spec all-specs)
    :retry-policy (retry-policy spec init-retry)}))

(defn- mount-one
  "Attempt to mount a single spec into host. Returns a MountResult. Never
   throws — every failure is folded into the result (graceful degrade).

   The licence gate runs FIRST: a refused spec never has its constructor
   namespace loaded, so unlicensed code is not merely unused but unread.

   When PROVISION is given and the addon initialized, (provision spec
   instance) runs and its report is attached as :runtime. Provisioning is
   auxiliary: its failure is reported, never turned into a mount failure."
  [spec host all-specs resolve-config init-retry on-event sleep-fn gate provision resolve-program]
  (let [id (:addon/id spec)]
    (if-let [reason (ent/permit gate spec)]
      (do
        (emit! on-event {:event :mount/entitlement-refused
                         :level :warn
                         :addon/id id
                         :deny/reason reason})
        (assoc (mount-result id false :entitlement
                             :errors [(str "licence gate refused: " (symbol reason))])
               :deny/reason reason))
      (let [{:programs/keys [missing] :as programs} (resolve-programs spec resolve-program)]
        (if (seq missing)
          (assoc (mount-result id false :programs
                               :errors [(str "missing required programs: "
                                             (str/join ", " missing))])
                 :programs programs)
          (let [resolution (resolve-constructor spec)
                ctor       (:constructor resolution)]
            (if-not (= :resolved (:constructor/status resolution))
              (mount-result id false :resolved
                            :errors [(:constructor/error resolution)]
                            :constructor-resolution resolution)
              (let [cfg (mount-config spec host all-specs resolve-config init-retry)]
                (if (r/err? cfg)
                  (mount-result id false :config :errors [(:message cfg)])
                  (let [{:keys [config retry-policy]} (:ok cfg)
                        built    (r/try-effect (ctor config))
                        instance (when-not (r/err? built) (:ok built))]
                    (cond
                      (r/err? built)
                      (mount-result id false :failed
                                    :errors [(str "constructor threw: " (:message built))])

                      (nil? instance)
                      (mount-result id false :failed :errors ["constructor returned nil"])

                      (not (proto/addon? instance))
                      (mount-result id false :failed
                                    :errors [(str "constructor did not return an IAddon; got "
                                                  (.getName (class instance))
                                                  (when (map? instance)
                                                    (str " with keys "
                                                         (pr-str (vec (sort (map str (keys instance))))))))])

                      :else
                      (register-and-init! spec instance host config retry-policy
                                          on-event sleep-fn provision))))))))))))

(defn- restore-one
  "Put PREVIOUS — the instance SPEC's addon had before this mount — back into
   HOST after the new one FAILED, re-initializing it through the same config
   path (sibling injection included). Returns FAILED annotated with
   :restored? and, when the restore itself failed, :restore/errors. The result
   keeps :success? false: the NEW code did not mount; the system is up on the
   old code."
  [failed spec previous host all-specs resolve-config init-retry on-event sleep-fn provision]
  (let [cfg      (mount-config spec host all-specs resolve-config init-retry)
        restored (if (r/err? cfg)
                   {:success? false :errors [(:message cfg)]}
                   (let [{:keys [config retry-policy]} (:ok cfg)]
                     (register-and-init! spec previous host config retry-policy
                                         on-event sleep-fn provision)))]
    (emit! on-event {:event (if (:success? restored) :mount/restored :mount/restore-failed)
                     :level (if (:success? restored) :warn :error)
                     :addon/id (:addon/id spec)})
    (cond-> (assoc failed :restored? (boolean (:success? restored)))
      (not (:success? restored)) (assoc :restore/errors (vec (:errors restored []))))))

(defn mount!
  "Mount every spec in (plan :ordered) into host, in order. Returns a MountReport.
   For each spec: check the licence gate, resolve ctor, build config via
   resolve-config then inject already-mounted sibling instances under
   :mount/dependencies, construct, verify IAddon, register!, init!. Any failure
   is recorded and the loop CONTINUES — already-mounted addons are NEVER torn
   down (graceful degrade). :ok? is true only when every attempted spec
   succeeded.

   opts: {:resolve-config (fn [spec] -> config-map)  (default resolve-config-default)
          :resolve-program (fn [program-name] -> path | nil) — host executable
                         lookup; absent fails closed for declared requirements
          :init-retry    retry-policy override
          :license-gate  ILicenseGate or (fn [spec] -> nil | reason)
                         (default: the installed gate)
          :peer-specs    the spec set used to resolve each spec's dependencies
                         for sibling injection (default: the plan's own :ordered)
          :provision     (fn [spec instance] -> ProvisionReport | nil), run after
                         an addon initializes; its report lands on the result as
                         :runtime (see hive-addon.runtime.boundary/provisioner)
          :fallback-instance (fn [spec] -> IAddon | nil) — the instance SPEC's
                         addon had BEFORE this mount (a remount's snapshot). When
                         the new one fails, that instance is put back and
                         re-initialized IN ORDER, so the dependents mounted after
                         it receive a live sibling. The result keeps
                         :success? false and gains :restored? (and
                         :restore/errors when putting it back failed too); the
                         report lists them under :restored. A licence refusal is
                         never restored around.
          :on-event      (fn [event-map])
          :sleep-fn      (fn [milliseconds])}.

   :peer-specs exists for mounting a SLICE of a larger system — a hot-reload
   remounts only the affected addons, but their capability-providing siblings
   live outside that slice. Resolving dependencies against :ordered alone would
   silently drop those siblings from :mount/dependencies, handing the remounted
   addon a thinner config than its original mount got."
  ([plan host] (mount! plan host {}))
  ([plan host {:keys [resolve-config resolve-program init-retry on-event sleep-fn license-gate peer-specs
                      provision fallback-instance]
               :or {resolve-config port/resolve-config-default
                    init-retry {}
                    on-event (constantly nil)
                    sleep-fn (fn [ms] (Thread/sleep (long ms)))}}]
   (let [gate    (or license-gate (ent/installed-gate))
         ordered (:ordered plan)
         peers   (or (seq peer-specs) ordered)
         previous (fn [spec]
                    (when fallback-instance
                      (let [p (r/rescue nil (fallback-instance spec))]
                        (when (proto/addon? p) p))))
         results (mapv (fn [spec]
                         (let [res (mount-one spec host peers resolve-config
                                              init-retry on-event sleep-fn gate provision resolve-program)
                               old (when-not (or (:success? res) (#{:entitlement :programs} (:phase res)))
                                     (previous spec))]
                           (if old
                             (restore-one res spec old host peers resolve-config
                                          init-retry on-event sleep-fn provision)
                             res)))
                       ordered)]
     (cond-> {:mounted results
              :order   (mapv :addon/id ordered)
              :skipped (into #{} (comp (remove :success?) (map :addon/id)) results)
              :ok?     (every? :success? results)}
       (some :restored? results)
       (assoc :restored (into [] (comp (filter :restored?) (map :addon/id)) results))))))

(m/=> mount!
      [:function
       [:=> [:cat Plan :any] ms/MountReport]
       [:=> [:cat Plan :any Opts] ms/MountReport]])

;; =============================================================================
;; dry-run — same shape, NO effects (golden-replay parity)
;; =============================================================================

(defn dry-run
  "Compute the MountReport that mounting would produce WITHOUT any effects:
   no construction, registration, or initialization. Applies the licence gate
   and resolves each ctor read-only, marking a spec :phase :skipped :success?
   true when it would mount, :phase :entitlement when the gate refuses, else
   :phase :resolved :success? false. Golden-replay parity: for an all-success
   plan, dry-run :order and :mounted ids equal mount! :order and :mounted ids.
   A host may supply :resolve-program (name -> path or nil) to report declared
   executable prerequisites; missing programs fail the preview before ctor load."
  ([plan host] (dry-run plan host {}))
  ([plan _host {:keys [license-gate resolve-program]}]
   (let [gate    (or license-gate (ent/installed-gate))
         ordered (:ordered plan)
         results (mapv (fn [spec]
                         (let [id (:addon/id spec)]
                           (if-let [reason (ent/permit gate spec)]
                             (assoc (mount-result id false :entitlement
                                                  :errors [(str "licence gate refused: " (symbol reason))])
                                    :deny/reason reason)
                             (let [{:programs/keys [missing] :as programs}
                                   (resolve-programs spec resolve-program)]
                               (if (seq missing)
                                 (assoc (mount-result id false :programs
                                                      :errors [(str "missing required programs: "
                                                                    (str/join ", " missing))])
                                        :programs programs)
                                 (let [resolution (resolve-constructor spec)]
                                   (assoc (if (= :resolved (:constructor/status resolution))
                                            (mount-result id true :skipped)
                                            (mount-result id false :resolved
                                                          :errors [(:constructor/error resolution)]
                                                          :constructor-resolution resolution))
                                          :programs programs)))))))
                       ordered)]
     {:mounted results
      :order   (mapv :addon/id ordered)
      :skipped (into #{} (comp (remove :success?) (map :addon/id)) results)
      :ok?     (every? :success? results)})))

(m/=> dry-run
      [:function
       [:=> [:cat Plan :any] ms/MountReport]
       [:=> [:cat Plan :any Opts] ms/MountReport]])

;; =============================================================================
;; teardown! — shutdown in reverse mount order, no-nuke
;; =============================================================================

(defn teardown!
  "Shut down addon-ids in REVERSE order via (port/shutdown! host id). Returns a
   TeardownReport. :teardown/data-preserved? is always true (shutdown! never
   deletes data); a shutdown that throws is recorded in :errors but the flag
   stays true — we did not delete.

   opts: {:deprovision (fn [addon-id] -> ProvisionReport | nil)}, run after each
   addon shuts down to remove the client runtime a provisioner installed for
   it. Reports that ran land under :runtime keyed by addon id. Generated
   runtime files are not addon data, so the no-nuke flag is unaffected."
  ([host addon-ids] (teardown! host addon-ids {}))
  ([host addon-ids {:keys [deprovision]}]
   (let [order    (vec (reverse addon-ids))
         errors   (into []
                        (keep (fn [id]
                                (let [res (r/try-effect (port/shutdown! host id))]
                                  (when (r/err? res)
                                    (str id ": " (:message res))))))
                        order)
         runtimes (when deprovision
                    (into {}
                          (keep (fn [id]
                                  (let [res (r/try-effect (deprovision id))]
                                    (cond
                                      (r/err? res) [id {:addon/id id :ok? false :runtimes []
                                                        :error (:message res)}]
                                      (:ok res)    [id (:ok res)]))))
                          order))]
     (cond-> {:torn-down order
              :teardown/data-preserved? true}
       (seq errors)   (assoc :errors errors)
       (seq runtimes) (assoc :runtime runtimes)))))

(m/=> teardown!
      [:function
       [:=> [:cat :any [:sequential :any]] ms/TeardownReport]
       [:=> [:cat :any [:sequential :any] Opts] ms/TeardownReport]])

;; =============================================================================
;; unregister! — plug out, through the optional IMountUnregister port
;; =============================================================================

(defn unregister!
  "Drop ADDON-IDS from HOST's registry, AFTER they were torn down. Goes through
   hive-addon.mount.port/IMountUnregister; a host that does not implement it is
   not an error — every id is reported under :unsupported, which tells the
   caller the host still holds an inert (shut-down) entry for it.

   Returns {:unregistered [id] :unsupported [id] :errors [string]}. Never throws."
  [host addon-ids]
  (if-not (satisfies? port/IMountUnregister host)
    {:unregistered [] :unsupported (vec addon-ids) :errors []}
    (reduce (fn [acc id]
              (let [res (r/try-effect (port/unregister! host id))]
                (if (r/err? res)
                  (update acc :errors conj (str id ": " (:message res)))
                  (update acc :unregistered conj id))))
            {:unregistered [] :unsupported [] :errors []}
            addon-ids)))

(m/=> unregister!
      [:=> [:cat :any [:sequential :any]]
       [:map {:closed true}
        [:unregistered [:vector :any]]
        [:unsupported [:vector :any]]
        [:errors [:vector :string]]]])
