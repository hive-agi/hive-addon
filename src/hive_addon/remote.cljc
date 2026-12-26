(ns hive-addon.remote
  "Facade: one IAddon standing in for a capability on the FAR side of a peer
   session, borrowing an addon-scoped handle.

   SPLIT-2, slice 1. This namespace does NOT open a peer connection. It composes
   the EXISTING hive-addon.opaque.addon proxy over an ITransport adapter whose
   request, liveness and release behaviour are INJECTED by whoever owns the
   session. The peer connection itself (SPLIT-1), host mounting (slice 3) and
   live addon reload are deliberately out of scope here.

   Why a facade rather than a second proxy: the generic OpaqueAddon already
   turns the whole IAddon surface into line traffic and already answers every
   failure as an error response. What a remote capability adds is WHERE those
   lines go (a borrowed session handle), HOW they are bounded (a deadline), and
   WHO releases the handle (the session, not this proxy). All three are the
   transport's business, which is exactly the seam hive-addon.opaque.transport
   exists for, so a remote addon is an OpaqueAddon over a SessionTransport and
   nothing else.

   The handle is BORROWED and ADDON-SCOPED. The session owns the connection and
   hands this addon a slice of it; shutdown RELEASES that slice and must not
   close the shared connection, because sibling addons borrow the same one.
   That distinction is the whole reason this transport is not the subprocess
   one.

   Wire safety is INHERITED, not re-implemented: the spec carried here is
   projected through hive-addon.opaque.codec/edn-safe (`remote-spec`), and the
   initialize! config is projected by the proxy's own `call!`, so only the
   vocabulary the far side can read ever leaves this side. No codec is
   duplicated; the one the kernel and the host already share is used."
  (:require [hive-addon.opaque.addon :as oaddon]
            [hive-addon.opaque.codec :as codec]
            [hive-addon.opaque.transport :as t]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

;; =============================================================================
;; The session, seen as an ITransport
;; =============================================================================

(def required-callbacks
  "The session callbacks a remote addon cannot work without. :session/request
   moves a request line to the far side, :session/alive? answers whether the
   borrowed slice can still be used, and :session/release gives the slice back.
   A session may add :session/deadline-ms and :session/down-reason; neither is
   required, and a session without them is a session with no deadline and no
   reason to give."
  [:session/request :session/alive? :session/release])

(defrecord SessionTransport [handle request alive? release deadline-ms down-reason started?]
  t/ITransport

  (-start! [this]
    ;; The handle is BORROWED, not opened: there is nothing to acquire, only a
    ;; flag to raise so -request! answers the same nil a stopped transport does
    ;; before the session is ready. Idempotent, because the mount pipeline may
    ;; initialize an already-initialized addon.
    (reset! (:started? this) true)
    this)

  (-request! [this line]
    (when @(:started? this)
      ;; The deadline travels WITH the request: the session bounds the call,
      ;; and a session that misses it throws, which the proxy turns into an
      ;; error response whose message names the deadline. Nothing here swallows
      ;; it, so the reason survives to the caller.
      ((:request this) (:handle this) line (:deadline-ms this))))

  (-alive? [this]
    ;; A borrowed slice is alive only while the session says so AND the slice
    ;; is started. MUST NOT throw: it is read from a health check.
    (boolean (and @(:started? this) ((:alive? this) (:handle this)))))

  (-stop! [this]
    ;; RELEASE the borrowed slice; never close the shared connection. Idempotent
    ;; per the IAddon contract: a second shutdown! releases nothing, because
    ;; there is nothing left borrowed.
    (when @(:started? this)
      (reset! (:started? this) false)
      ((:release this) (:handle this)))
    nil)

  t/IDiagnosable

  (-down-reason [this]
    ;; Optional. A session that cannot say why answers nil, which every reader
    ;; already treats as "no reason to give".
    (when-let [f (:down-reason this)]
      (f (:handle this)))))

(defn session-transport
  "An ITransport over a borrowed session handle, driven by the session's own
   callbacks: :session/request (handle line deadline-ms -> response-line),
   :session/alive? (handle -> boolean), :session/release (handle -> nil).
   :session/deadline-ms and :session/down-reason are optional."
  [session]
  (->SessionTransport (:session/handle session)
                      (:session/request session)
                      (:session/alive? session)
                      (:session/release session)
                      (:session/deadline-ms session)
                      (:session/down-reason session)
                      (atom false)))

;; =============================================================================
;; Identity: the configured addon, checked before anything crosses
;; =============================================================================

(defn valid-identity?
  "True when `id` is a non-empty string — the AddonId value object, stated here
   rather than pulled in from the schema tier, so this namespace stays a leaf."
  [id]
  (and (string? id) (pos? (count id))))

(defn handle-identity
  "The addon id a borrowed handle is scoped to, or nil when it declares none."
  [handle]
  (when (map? handle) (:addon/id handle)))

(defn missing-callbacks
  "The required session callbacks that are absent or not invokable."
  [session]
  (into []
        (filter (fn [k] (not (ifn? (get session k)))))
        required-callbacks))

(defn identity-error
  "The reason the configured identity is invalid, as data, or nil when it is
   valid. Two failures: an id that is not a non-empty string, and a handle
   scoped to a DIFFERENT addon than the one configured."
  [spec session]
  (let [id  (:opaque/id spec)
        hid (handle-identity (:session/handle session))]
    (cond
      (not (valid-identity? id))
      {:remote/error :remote/invalid-identity :remote/value id}

      (and (some? hid) (not= hid id))
      {:remote/error :remote/identity-mismatch
       :remote/configured id
       :remote/handle hid})))

;; =============================================================================
;; The facade
;; =============================================================================

(defn remote-spec
  "Project an OpaqueSpec onto the wire vocabulary, so a spec carrying a live
   object (a callback, an atom, a host object) carries data instead. The
   identity keys are strings and survive; an unusable leaf is DROPPED rather
   than nilled, so a spec with one bad field is still mountable."
  [spec]
  (codec/edn-safe spec))

(defn wire-config
  "Project a mount config onto the wire vocabulary. The proxy's own `call!`
   already does this on the way out; this is the same projection, exposed so a
   caller can see exactly what the far side will receive."
  [config]
  (codec/edn-safe config))

(defn remote-addon
  "The IAddon for one remote capability, over a borrowed session handle.

   `spec` is OpaqueSpec-shaped and its :opaque/id is the CONFIGURED identity;
   `session` carries the borrowed handle and the injected callbacks (see
   `session-transport`).

   Throws ex-info when the session lacks a required callback, when the identity
   is invalid, or when the handle is scoped to another addon. Construction is
   the right place to fail loudly: an IAddon METHOD must answer whatever went
   wrong, but a mis-identified remote addon is a caller error, and the licence
   gate upstream has already decided in favour of the id the spec named."
  [spec session]
  (let [spec (remote-spec spec)]
    (when-let [missing (seq (missing-callbacks session))]
      (throw (ex-info (str "remote addon is missing session callbacks: " (pr-str missing))
                      {:remote/error :remote/missing-callback
                       :remote/missing missing})))
    (when-let [err (identity-error spec session)]
      (throw (ex-info (str "remote addon identity: " (pr-str err)) err)))
    (oaddon/opaque-addon spec (session-transport session))))
