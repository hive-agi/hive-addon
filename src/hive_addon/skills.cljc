(ns hive-addon.skills
  "The Agent Skills (agentskills.io) an addon contributes. Pure.

   A manifest names ONE skill root under :addon/skills, a directory holding
   <name>/SKILL.md inside the addon's own artifact:

     :addon/skills {:skills/root \"acme_orders/skills\"}

   The SKILL.md files are the only source of a skill's name and description; the
   manifest repeats none of it. propolis.skills judges each file, and propolis
   also owns every protocol shape: this namespace answers which skills the given
   addons contribute, not how a protocol lists them.

   A skill is addressed as skill://<addon-id>/<name>/SKILL.md, always with the
   addon id. SEP-2640 wants the LAST path segment to equal the skill's name and
   leaves the prefix to the server, so two addons may ship one name, and
   injecting an addon never changes the address of a skill already served.

   `collect` is a function of the sources it is handed and nothing is registered:
   collecting over the specs mounted now is what makes an inject add an addon's
   skills and an eject remove them. Reading the files is
   hive-addon.skills.boundary's.

   This is the only stratum that loads propolis; no mount or opaque-kernel
   namespace requires it."
  (:require [hive-addon.plug.schema :as ps]
            [malli.core :as m]
            [malli.error :as me]
            [propolis.mcp.skills :as mcp-skills]
            [propolis.skills.frontmatter :as frontmatter]
            [propolis.skills.spec :as spec]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

;; =============================================================================
;; Value objects
;; =============================================================================

(def SkillRoot
  "A resource directory relative to the classpath entry that holds the manifest.
   No leading slash and no segment starting with a dot, so it cannot leave that
   entry. Name it after the addon's own namespace. Keep it out of
   META-INF/hive-addons: every .edn below that path in a jar is read as a
   manifest."
  [:re {:error/message "should be a relative resource path such as acme_orders/skills"}
   #"^[A-Za-z0-9_-][A-Za-z0-9._-]*(/[A-Za-z0-9_-][A-Za-z0-9._-]*)*$"])

(def SkillsDecl
  "The value of :addon/skills in a manifest. Open."
  [:map {:closed false} [:skills/root SkillRoot]])

(def Reason
  "Why a contribution is not among the collected skills."
  [:enum
   :skills/not-permitted
   :skills/invalid-decl
   :skills/no-base
   :skills/root-not-found
   :skills/unreadable
   :skills/missing-skill-md
   :skills/unaddressable-addon
   :skills/invalid-skill
   :skills/duplicate-uri])

(def Rejected
  "One contribution left out, and why."
  [:map {:closed true}
   [:addon/id :string]
   [:reason Reason]
   [:problems [:vector :string]]
   [:skill/dir {:optional true} :string]
   [:skill/location {:optional true} :string]])

(def SkillText
  "One SKILL.md as read: its directory's name, its text, the URL of its
   directory, and the trust class of the addon that ships it."
  [:map {:closed true}
   [:addon/id :string]
   [:addon/trust-class ps/TrustClass]
   [:skill/dir :string]
   [:skill/text :string]
   [:skill/location :string]])

(def Source
  "What the boundary reads for `collect`: a SKILL.md, or the reason there is
   none to judge."
  [:or SkillText Rejected])

(def Skill
  "One contributed skill. :skill/frontmatter is verbatim (string keys), as
   SEP-2640 serves it. :skill/location is the URL of the skill's directory, where
   a server finds the other files. The name and description of a :proprietary
   skill are as private as its text: a host keeps them off every surface that
   answers without a licence, an A2A AgentCard among them."
  [:map {:closed true}
   [:addon/id :string]
   [:addon/trust-class ps/TrustClass]
   [:skill/name :string]
   [:skill/description :string]
   [:skill/uri :string]
   [:skill/location :string]
   [:skill/frontmatter [:map-of :string :any]]
   [:skill/warnings [:vector :string]]])

(def Report
  "The skills in uri order, what was left out, and the names more than one skill
   carries with the uris that tell them apart."
  [:map {:closed true}
   [:skills [:vector Skill]]
   [:rejected [:vector Rejected]]
   [:shared-names [:map-of :string [:vector {:min 2} :string]]]])

(defn decl-problems
  "What is wrong with the :addon/skills value `decl`; empty when it is valid."
  [decl]
  (if-let [explanation (m/explain SkillsDecl decl)]
    [(pr-str (me/humanize explanation))]
    []))

(m/=> decl-problems [:=> [:cat :any] [:vector :string]])

;; =============================================================================
;; Judging one source
;; =============================================================================

(defn- reject
  [source reason problems]
  (assoc (select-keys source [:addon/id :skill/dir :skill/location])
         :reason reason
         :problems (vec problems)))

(defn- addressable?
  "Can `addon-id` be the first segment of a skill:// uri as it is? An id is never
   rewritten to fit: two ids could then meet at one address."
  [addon-id]
  (boolean (re-matches #"[A-Za-z0-9][A-Za-z0-9._~-]*" addon-id)))

(defn- address-problems
  "Why a skill whose frontmatter passed the spec still cannot be served at `uri`.
   The spec accepts Unicode names and trims them; a uri segment does neither."
  [dir uri frontmatter]
  (cond
    (not (re-matches spec/NameRegex dir))
    [(str "directory name '" dir "' is outside [a-z0-9-], so no skill:// uri can carry it")]

    (not (mcp-skills/name-matches-uri? {:uri uri :frontmatter frontmatter}))
    [(str "name must equal its directory name '" dir "' exactly")]

    :else []))

(defn- judge-text
  "SKILL.md source -> Skill or Rejected."
  [{:addon/keys [id trust-class] :skill/keys [dir text location] :as source}]
  (let [findings (spec/text-findings text dir)
        errors   (spec/errors-only findings)]
    (if (seq errors)
      (reject source :skills/invalid-skill errors)
      (let [fm       (:frontmatter (frontmatter/read-skill-md text))
            uri      (mcp-skills/skill-uri (str id "/" dir))
            problems (address-problems dir uri fm)]
        (if (seq problems)
          (reject source :skills/invalid-skill problems)
          {:addon/id          id
           :addon/trust-class trust-class
           :skill/name        (get fm "name")
           :skill/description (get fm "description")
           :skill/uri         uri
           :skill/location    location
           :skill/frontmatter fm
           :skill/warnings    (mapv :message findings)})))))

(defn- judge
  "Source -> Skill or Rejected."
  [source]
  (cond
    (:reason source) source

    (not (addressable? (:addon/id source)))
    (reject source :skills/unaddressable-addon
            [(str "addon id " (pr-str (:addon/id source)) " cannot be a skill:// uri segment")])

    :else (judge-text source)))

;; =============================================================================
;; Collecting
;; =============================================================================

(defn- admit
  "Add one judged source to the accumulator. The first skill at a uri keeps it."
  [{:keys [by-uri] :as acc} {:skill/keys [uri] :as judged}]
  (cond
    (:reason judged) (update acc :rejected conj judged)

    (contains? by-uri uri)
    (update acc :rejected conj
            (reject (assoc judged :skill/dir (:skill/name judged))
                    :skills/duplicate-uri
                    [(str uri " is already contributed from "
                          (:skill/location (get by-uri uri)))]))

    :else (assoc-in acc [:by-uri uri] judged)))

(defn- shared-names
  [skills]
  (into {}
        (keep (fn [[skill-name same]]
                (when (next same) [skill-name (mapv :skill/uri same)])))
        (group-by :skill/name skills)))

(defn collect
  "The Report over `sources`, in the order the addons are given. A bad skill is
   left out with its reason and never hides a good one. Two addons shipping one
   name both keep it, at their own uris, and the name is listed under
   :shared-names."
  [sources]
  (let [{:keys [by-uri rejected]} (transduce (map judge)
                                             (completing admit)
                                             {:by-uri {} :rejected []}
                                             sources)
        skills (vec (sort-by :skill/uri (vals by-uri)))]
    {:skills       skills
     :rejected     rejected
     :shared-names (shared-names skills)}))

(m/=> collect [:=> [:cat [:sequential Source]] Report])
