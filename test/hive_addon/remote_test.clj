(ns hive-addon.remote-test
  "Coverage for the REMOTE facade (SPLIT-2, slice 1): an IAddon standing in for
   a capability on the far side of a peer session, over a BORROWED, addon-scoped
   handle.

   No peer connection is opened here, and that is the slice. The session is an
   in-memory map of injected callbacks: :session/request serves a live kernel
   through hive-addon.opaque.serve (the real wire, framed by the real codec), so
   everything proven below holds for a session backed by a socket exactly as it
   holds for this one. What the tests pin is the facade's own contract: the
   configured identity is validated, only wire-safe config crosses, deadlines
   travel with the request, failures come back as answers rather than throws,
   and shutdown RELEASES the borrowed handle without closing the shared
   connection."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-addon.opaque.addon :as oaddon]
            [hive-addon.opaque.codec :as codec]
            [hive-addon.opaque.opaque-facets :as fx]
            [hive-addon.opaque.serve :as serve]
            [hive-addon.opaque.transport :as t]
            [hive-addon.protocol :as proto]
            [hive-addon.remote :as remote]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

;; =============================================================================
;; A session that owns one connection and lends addon-scoped handles
;; =============================================================================

(defn- session
  "An in-memory peer session. `kernels` maps an addon id to the live IAddon the
   far side serves for that id; a request on a handle reaches the kernel its
   handle is scoped to. Every request records [addon-id deadline-ms], so a test
   can assert the deadline travelled and which addon was addressed.

   `opts` may override :alive? (liveness), :on-release (an extra effect on
   release) and :request-fn (to inject a failing or misbehaving request path)."
  [kernels & {:keys [alive? on-release request-fn]
              :or {alive? (constantly true)}}]
  (let [sent       (atom [])
        released   (atom [])
        conn-open? (atom true)]
    {:kernels    kernels
     :sent       sent
     :released   released
     :conn-open? conn-open?
     :session/handle {:addon/id (ffirst kernels)}
     :session/deadline-ms 5000
     :session/alive? (fn [handle]
                       (and @conn-open? (alive? handle)))
     :session/release (fn [handle]
                        (swap! released conj (:addon/id handle))
                        (when on-release (on-release handle)))
     :session/down-reason (fn [_handle] (when-not @conn-open? "session closed"))
     :session/request
     (fn [handle line deadline-ms]
       (swap! sent conj [(:addon/id handle) deadline-ms])
       (if request-fn
         (request-fn handle line deadline-ms)
         (serve/handle-line (get kernels (:addon/id handle)) line)))}))

(defn- handle-for
  "A session whose borrowed handle is scoped to `id`, serving `kernel`."
  [id kernel]
  (session {id kernel}))

(defn- remote
  "A remote addon for `id` over a fresh session serving a mini kernel."
  ([] (remote "mini.kernel"))
  ([id] (remote id (fx/kernel)))
  ([id kernel]
   (remote/remote-addon (assoc fx/spec :opaque/id id) (handle-for id kernel))))

;; =============================================================================
;; The whole IAddon surface survives the session
;; =============================================================================

(deftest every-iaddon-method-round-trips-over-a-borrowed-handle
  (let [proxy (remote)]
    (testing "initialize! reaches the far side and reports success"
      (is (true? (:success? (proto/initialize! proxy {:tuning 0.5})))))

    (testing "identity is the CONFIGURED one, known before anything crosses"
      (is (= "mini.kernel" (proto/addon-id proxy)))
      (is (= :external (proto/addon-type proxy))))

    (testing "tools arrive with a working handler the proxy supplied"
      (let [tools (proto/tools proxy)]
        (is (= ["double"] (mapv :name tools)))
        (is (= {:result 8} ((:handler (first tools)) {:x 4})))
        (is (= {:result 8} ((:handler (first tools)) {"x" 4})))))

    (testing "health is the FAR side's answer, not a liveness check on the handle"
      (is (= :ok (:status (proto/health proxy)))))

    (testing "the remaining pure surface crosses as data"
      (is (= [] (proto/schema-extensions proxy)))
      (is (= #{} (proto/excluded-tools proxy)))
      (is (= {:a 1} (get (proto/hooks proxy) :mini/table))))))

;; =============================================================================
;; Identity: validated before anything crosses
;; =============================================================================

(deftest the-configured-identity-is-validated
  (testing "a non-string or empty id is refused at construction"
    (doseq [bad [nil "" 42 :mini.kernel]]
      (let [e (try (remote/remote-addon {:opaque/id bad}
                                        (handle-for "mini.kernel" (fx/kernel)))
                   nil
                   (catch clojure.lang.ExceptionInfo e e))]
        (is (some? e) (str "id " (pr-str bad) " must be refused"))
        (is (= :remote/invalid-identity (:remote/error (ex-data e)))))))

  (testing "a handle scoped to ANOTHER addon is refused, not reconciled"
    ;; The licence gate upstream decided in favour of the configured id; mounting
    ;; a handle that answers as a different addon would run one nobody checked.
    (let [s (session {"other.addon" (fx/kernel)})
          e (try (remote/remote-addon {:opaque/id "mini.kernel"} s)
                 nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (some? e))
      (is (= :remote/identity-mismatch (:remote/error (ex-data e))))
      (is (= "mini.kernel" (:remote/configured (ex-data e))))
      (is (= "other.addon" (:remote/handle (ex-data e))))))

  (testing "a handle that declares no id is accepted — the spec still names one"
    (let [s (assoc (handle-for "mini.kernel" (fx/kernel)) :session/handle {})]
      (is (proto/addon? (remote/remote-addon {:opaque/id "mini.kernel"} s))))))

(deftest a-session-missing-a-required-callback-is-refused
  (let [full (handle-for "mini.kernel" (fx/kernel))]
    (doseq [k remote/required-callbacks]
      (let [e (try (remote/remote-addon fx/spec (dissoc full k))
                   nil
                   (catch clojure.lang.ExceptionInfo e e))]
        (is (some? e) (str k " is required and its absence must be refused"))
        (is (= :remote/missing-callback (:remote/error (ex-data e))))
        (is (= [k] (:remote/missing (ex-data e))))))))

;; =============================================================================
;; Wire safety: only what the far side can read crosses
;; =============================================================================

(deftest only-wire-safe-config-crosses
  (testing "an unusable leaf is dropped and the rest is intact"
    (is (= {:opts {:tuning 0.5}}
           (remote/wire-config {:opts {:tuning 0.5 :cb (fn [_] :x)}}))))

  (testing "a live object in the spec is dropped, identity preserved"
    (let [safe (remote/remote-spec (assoc fx/spec :opaque/conn (atom {})))]
      (is (= "mini.kernel" (:opaque/id safe)))
      (is (not (contains? safe :opaque/conn)))))

  (testing "the projection is codec/edn-safe — one codec, not a second copy"
    (is (= (codec/edn-safe fx/spec) (remote/remote-spec fx/spec))))

  (testing "and a dropped callback does NOT cost the addon its mount"
    ;; The config reaches the kernel through the proxy's own call!, which
    ;; projects it the same way. A live dependency beside data the far side
    ;; needs must not fail the whole config.
    (let [proxy (remote)]
      (is (true? (:success? (proto/initialize! proxy {:addon/id "mini.kernel"
                                                       :live (atom 1)
                                                       :n 3})))))))

;; =============================================================================
;; Deadlines travel with the request
;; =============================================================================

(deftest the-deadline-travels-with-every-request
  (let [s     (handle-for "mini.kernel" (fx/kernel))
        proxy (remote/remote-addon fx/spec s)]
    (proto/initialize! proxy {})
    (testing "the session sees the configured deadline on each call"
      (is (seq @(:sent s)))
      (is (every? (fn [[_ ms]] (= 5000 ms)) @(:sent s))))
    (testing "and it is the deadline the SESSION configured, not a literal here"
      (let [s2    (assoc (handle-for "mini.kernel" (fx/kernel)) :session/deadline-ms 1234)
            proxy (remote/remote-addon fx/spec s2)]
        (proto/initialize! proxy {})
        (is (every? (fn [[_ ms]] (= 1234 ms)) @(:sent s2)))))))

(deftest a-missed-deadline-becomes-an-error-answer-not-a-throw
  ;; A session bounds the call and throws when the far side does not answer in
  ;; time. Every caller here is an IAddon method, and IAddon has no exception
  ;; channel: health must answer, tools must return a seq.
  (let [s     (session {"mini.kernel" (fx/kernel)}
                       :request-fn (fn [_handle _line _ms]
                                     (throw (ex-info "kernel did not answer within 5000 ms"
                                                     {:remote/deadline? true}))))
        proxy (remote/remote-addon fx/spec s)
        tr    (remote/session-transport s)]
    (t/-start! tr)
    (testing "the deadline reason survives to the caller"
      (is (= "kernel did not answer within 5000 ms"
             (:error (oaddon/call! tr :addon/health nil)))))
    (testing "and the IAddon methods still answer their fixed shapes"
      (is (= [] (proto/tools proxy)))
      (is (= :down (:status (proto/health proxy)))))))

;; =============================================================================
;; Failures that must be answers, not crashes
;; =============================================================================

(deftest a-down-session-is-enumerable-not-explosive
  ;; Close the session's OWN connection atom: the callbacks close over it, so
  ;; assoc'ing a fresh atom onto the map would leave them reading the open one.
  (let [s     (doto (handle-for "mini.kernel" (fx/kernel))
                (-> :conn-open? (reset! false)))
        proxy (remote/remote-addon fx/spec s)]
    (proto/initialize! proxy {})
    (testing "a host enumerates a remote addon's surface without crashing"
      (is (= [] (proto/tools proxy)))
      (is (= {} (proto/hooks proxy)))
      (is (= :down (:status (proto/health proxy)))))
    (testing "and health names the session's reason"
      (is (= "session closed" (get-in (proto/health proxy) [:details :last-error]))))))

;; =============================================================================
;; Shutdown releases the handle without closing the shared connection
;; =============================================================================

(deftest shutdown-releases-the-borrowed-handle
  (let [s     (handle-for "mini.kernel" (fx/kernel))
        proxy (remote/remote-addon fx/spec s)]
    (proto/initialize! proxy {})
    (is (nil? (proto/shutdown! proxy)))
    (testing "the session got the handle back"
      (is (= ["mini.kernel"] @(:released s))))
    (testing "and the shared connection is NOT closed"
      (is (true? @(:conn-open? s))))
    (testing "afterwards the addon reports itself down"
      (is (= :down (:status (proto/health proxy)))))))

(deftest repeated-shutdown-releases-once
  (let [s     (handle-for "mini.kernel" (fx/kernel))
        proxy (remote/remote-addon fx/spec s)]
    (proto/initialize! proxy {})
    (dotimes [_ 3] (proto/shutdown! proxy))
    (testing "release is idempotent: a second shutdown has nothing left to give"
      (is (= ["mini.kernel"] @(:released s))))))

(deftest unmounting-one-addon-does-not-touch-a-sibling
  ;; Two addons borrow the SAME connection. Releasing one handle must not close
  ;; the connection or release the other handle, or a sibling addon would go
  ;; down with it.
  (let [kernels  {"a.addon" (fx/kernel) "b.addon" (fx/kernel)}
        released (atom [])
        conn?    (atom true)
        base     {:session/deadline-ms 5000
                  :session/alive? (fn [_] @conn?)
                  :session/release (fn [h] (swap! released conj (:addon/id h)))
                  :session/request (fn [h line _ms]
                                     (serve/handle-line (get kernels (:addon/id h)) line))}
        pa       (remote/remote-addon {:opaque/id "a.addon"}
                                      (assoc base :session/handle {:addon/id "a.addon"}))
        pb       (remote/remote-addon {:opaque/id "b.addon"}
                                      (assoc base :session/handle {:addon/id "b.addon"}))]
    (proto/initialize! pa {})
    (proto/initialize! pb {})
    (proto/shutdown! pa)
    (testing "only the unmounted addon's handle was released"
      (is (= ["a.addon"] @released)))
    (testing "the connection is still open and the sibling still answers"
      (is (true? @conn?))
      (is (= :ok (:status (proto/health pb))))
      (is (= ["double"] (mapv :name (proto/tools pb)))))))

;; =============================================================================
;; The transport is a faithful ITransport, not a stub
;; =============================================================================

(deftest the-session-transport-is-an-ITransport
  (let [tr (remote/session-transport (handle-for "mini.kernel" (fx/kernel)))]
    (is (satisfies? t/ITransport tr))
    (testing "it answers nil before -start! and after -stop!, like a dead pipe"
      (is (nil? (t/-request! tr "{}")))
      (is (false? (t/-alive? tr)))
      (t/-start! tr)
      (is (true? (t/-alive? tr)))
      (let [answer (codec/decode (t/-request! tr
                                              (codec/encode (codec/request :addon/describe))))]
        (is (= "mini.kernel" (:addon/id (codec/result answer)))))
      (t/-stop! tr)
      (is (nil? (t/-request! tr "{}")))
      (is (false? (t/-alive? tr))))))

(deftest the-down-reason-is-optional
  (testing "a session with no down-reason answers nil, not a throw"
    (let [tr (remote/session-transport (dissoc (handle-for "mini.kernel" (fx/kernel))
                                               :session/down-reason))]
      (is (nil? (t/down-reason tr)))))
  (testing "a session that gives one is read through the handle"
    (let [s (assoc (handle-for "mini.kernel" (fx/kernel))
                   :session/down-reason (fn [h] (str "down: " (:addon/id h))))]
      (is (= "down: mini.kernel" (t/down-reason (remote/session-transport s)))))))
