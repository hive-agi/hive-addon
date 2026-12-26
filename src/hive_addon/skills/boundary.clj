(ns hive-addon.skills.boundary
  "Reads the SKILL.md files the manifests name, for hive-addon.skills/collect.

   A root is resolved against :skills/base, the classpath entry (directory or
   jar) hive-addon.mount.boundary/discover-specs found the manifest in, and never
   through a class loader. Two addons that picked the same root path therefore
   read their own files, and an addon injected through another thread's loader is
   read like any other."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-addon.skills :as skills]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [propolis.skills.spec :as spec])
  (:import [java.io File]
           [java.net JarURLConnection URL]
           [java.util.jar JarFile]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

;; =============================================================================
;; Listing a root: [{:skill/dir :skill/location :skill/text}], nil when absent.
;; :skill/text is nil for a directory without a SKILL.md.
;; =============================================================================

(defn- hidden? [dir-name] (str/starts-with? dir-name "."))

(defn- list-dir-root
  [^URL base root]
  (let [dir (io/file (io/file base) root)]
    (when (.isDirectory dir)
      (into []
            (comp (filter #(.isDirectory ^File %))
                  (remove #(hidden? (.getName ^File %)))
                  (map (fn [^File d]
                         (let [md (io/file d spec/skill-file)]
                           {:skill/dir      (.getName d)
                            :skill/location (str (.toURL (.toURI d)))
                            :skill/text     (when (.isFile md) (slurp md :encoding "UTF-8"))}))))
            (sort-by #(.getName ^File %) (.listFiles dir))))))

(defn- open-jar
  ^JarFile [^URL base]
  (let [^JarURLConnection conn (.openConnection base)]
    ;; A cached JarFile is shared; closing it would break the class loader's.
    (.setUseCaches conn false)
    (.getJarFile conn)))

(defn- list-jar-root
  [^URL base root]
  (with-open [jar (open-jar base)]
    (let [prefix (str root "/")
          below  (into []
                       (comp (map str)
                             (filter #(str/starts-with? % prefix))
                             (map #(subs % (count prefix))))
                       (enumeration-seq (.entries jar)))
          dirs   (into (sorted-set)
                       (comp (filter #(str/includes? % "/"))
                             (map #(subs % 0 (str/index-of % "/")))
                             (remove hidden?))
                       below)]
      (when (seq below)
        (mapv (fn [dir]
                (let [entry (.getEntry jar (str prefix dir "/" spec/skill-file))]
                  {:skill/dir      dir
                   :skill/location (str base prefix dir "/")
                   :skill/text     (when entry
                                     (slurp (.getInputStream jar entry) :encoding "UTF-8"))}))
              dirs)))))

(defn- list-root
  [base root]
  (let [url (URL. base)]
    (if (= "jar" (.getProtocol url))
      (list-jar-root url root)
      (list-dir-root url root))))

;; =============================================================================
;; Sources
;; =============================================================================

(defn- problem [id reason message]
  {:addon/id id :reason reason :problems [message]})

(defn- listed->source
  [id {:skill/keys [dir text location] :as listed}]
  (if text
    (assoc listed :addon/id id)
    (assoc (problem id :skills/missing-skill-md (str "no " spec/skill-file " in " location))
           :skill/dir dir
           :skill/location location)))

(defn- read-root
  [id base root]
  (let [listed (r/try-effect (list-root base root))]
    (cond
      (r/err? listed)
      [(problem id :skills/unreadable (str base root ": " (:message listed)))]

      (nil? (:ok listed))
      [(problem id :skills/root-not-found (str "no directory " root " in " base))]

      :else (mapv #(listed->source id %) (:ok listed)))))

(defn sources
  "The skill Sources of one mount `spec`: [] when it declares no :addon/skills.
   Never throws; what cannot be read is a Source carrying its reason."
  [{:addon/keys [id] :skills/keys [base] :as spec}]
  (if-not (contains? spec :addon/skills)
    []
    (let [decl     (:addon/skills spec)
          problems (skills/decl-problems decl)]
      (cond
        (seq problems)
        [{:addon/id id :reason :skills/invalid-decl :problems problems}]

        (nil? base)
        [(problem id :skills/no-base
                  "the spec has no :skills/base; take it from hive-addon.mount/discover-specs")]

        :else (read-root id base (:skills/root decl))))))

(def ^:private Spec
  "A mount spec as read here. Whatever :addon/skills holds is judged, not
   assumed."
  [:map {:closed false}
   [:addon/id [:string {:min 1}]]
   [:skills/base {:optional true} :string]])

(m/=> sources [:=> [:cat Spec] [:vector skills/Source]])

(defn addon-skills
  "The skills Report of `specs`. Hand it the specs MOUNTED now, on every listing:
   nothing is cached here, so an inject or an eject shows in the next answer."
  [specs]
  (skills/collect (into [] (mapcat sources) specs)))

(m/=> addon-skills [:=> [:cat [:sequential Spec]] skills/Report])
