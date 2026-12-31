(ns hive-addon.skills.boundary-test
  "Skills read from real directories and jars, through real manifest discovery,
   and across a hot inject and eject."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.hot.inject :as inject]
            [hive-addon.mount :as mount]
            [hive-addon.mount.boundary :as mount-boundary]
            [hive-addon.mount.entitlement :as entitlement]
            [hive-addon.mount.injected :as injected]
            [hive-addon.mount.port :as port]
            [hive-addon.skills.boundary :as skills])
  (:import [clojure.lang DynamicClassLoader]
           [java.io File]
           [java.net URL URLClassLoader]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.jar JarEntry JarOutputStream]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

;; =============================================================================
;; Fixtures: addon projects as {path text}
;; =============================================================================

(def ^:dynamic *tmp* nil)

(defn- delete-tree! [^File f]
  (when (.isDirectory f) (run! delete-tree! (.listFiles f)))
  (.delete f))

(defn- in-a-dynamic-loader [f]
  (let [thread (Thread/currentThread)
        old    (.getContextClassLoader thread)]
    (.setContextClassLoader thread (DynamicClassLoader. old))
    (try (f) (finally (.setContextClassLoader thread old)))))

(use-fixtures :each
  (fn [f]
    (let [tmp (.toFile (Files/createTempDirectory "hive-addon-skills" (make-array FileAttribute 0)))]
      (injected/reset-registry!)
      (try (binding [*tmp* tmp] (in-a-dynamic-loader f))
           (finally (injected/reset-registry!)
                    (delete-tree! tmp))))))

(defn- skill-md [skill-name]
  (str "---\nname: " skill-name "\ndescription: Use for " skill-name ".\n---\n\n# Body\n"))

(defn- manifest [id extra]
  {(str "META-INF/hive-addons/" id ".edn")
   (pr-str (merge {:addon/id id
                   :addon/type :native
                   :addon/init-ns "hive-addon.hot-fixture"
                   :addon/init-fn "make-a"}
                  extra))})

(def ^:private declared {:addon/skills {:skills/root "pack/skills"}})

(defn- write-dir! [dir-name files]
  (let [root (io/file *tmp* dir-name)]
    (doseq [[path text] files]
      (let [f (io/file root path)]
        (io/make-parents f)
        (spit f text)))
    root))

(defn- write-jar!
  "A jar of `files` with an entry for every directory, as tools.build writes
   them: manifest discovery finds META-INF/hive-addons by its directory entry."
  [jar-name files]
  (let [jar     (io/file *tmp* jar-name)
        parents (fn [path]
                  (let [segments (butlast (str/split path #"/"))]
                    (map #(str (str/join "/" (take % segments)) "/")
                         (range 1 (inc (count segments))))))]
    (with-open [out (JarOutputStream. (io/output-stream jar))]
      (doseq [dir (into (sorted-set) (mapcat parents) (keys files))]
        (.putNextEntry out (JarEntry. ^String dir))
        (.closeEntry out))
      (doseq [[path text] files]
        (.putNextEntry out (JarEntry. ^String path))
        (.write out (.getBytes ^String text "UTF-8"))
        (.closeEntry out)))
    jar))

(defn- discover
  "The specs whose manifests lie under `entries` (dirs or jars), and no others."
  [& entries]
  (let [urls (into-array URL (map #(.toURL (.toURI ^File %)) entries))]
    (with-open [loader (URLClassLoader. urls nil)]
      (:specs (mount-boundary/discover-specs loader)))))

(defn- names [report] (mapv :skill/name (:skills report)))
(defn- reasons [report] (mapv :reason (:rejected report)))

;; =============================================================================
;; Reading
;; =============================================================================

(def ^:private pack
  (merge (manifest "acme.orders" declared)
         {"pack/skills/refund-order/SKILL.md"          (skill-md "refund-order")
          "pack/skills/refund-order/references/FAQ.md" "# FAQ\n"
          "pack/skills/broken/SKILL.md"                "---\nname: broken\n---\n"
          "pack/skills/empty/notes.txt"                "no SKILL.md here\n"
          "pack/skills/README.md"                      "a file is not a skill\n"}))

(deftest a-directory-and-a-jar-answer-the-same-skills
  (doseq [[kind entry] {"dir" (write-dir! "orders" pack)
                        "jar" (write-jar! "orders.jar" pack)}]
    (testing kind
      (let [report (skills/addon-skills (discover entry))
            skill  (first (:skills report))]
        (is (= ["skill://acme.orders/refund-order/SKILL.md"] (mapv :skill/uri (:skills report))))
        (is (= {"broken" :skills/invalid-skill "empty" :skills/missing-skill-md}
               (into {} (map (juxt :skill/dir :reason)) (:rejected report))))
        (testing "and the location reaches the skill's other files"
          (is (= "# FAQ\n" (slurp (URL. (str (:skill/location skill) "references/FAQ.md"))))))))))

(deftest reading-a-jar-leaves-the-class-loaders-jar-open
  (let [jar    (write-jar! "orders.jar" pack)
        loader (URLClassLoader. (into-array URL [(.toURL (.toURI ^File jar))]) nil)]
    (with-open [loader loader]
      (let [url (.getResource loader "pack/skills/refund-order/SKILL.md")]
        (slurp url)
        (skills/addon-skills (:specs (mount-boundary/discover-specs loader)))
        (is (str/includes? (slurp url) "refund-order"))))))

(deftest addons-that-chose-the-same-root-read-their-own-files
  (let [project (fn [id skill-names]
                  (write-dir! id (into (manifest id declared)
                                       (map (fn [n] [(str "pack/skills/" n "/SKILL.md") (skill-md n)]))
                                       skill-names)))
        report  (skills/addon-skills (discover (project "acme.a" ["setup" "only-a"])
                                               (project "acme.b" ["setup"])))]
    (is (= ["skill://acme.a/only-a/SKILL.md"
            "skill://acme.a/setup/SKILL.md"
            "skill://acme.b/setup/SKILL.md"]
           (mapv :skill/uri (:skills report))))
    (is (= {"setup" ["skill://acme.a/setup/SKILL.md" "skill://acme.b/setup/SKILL.md"]}
           (:shared-names report)))))

(deftest what-cannot-be-read-is-reported-never-thrown
  (testing "no such root"
    (is (= [:skills/root-not-found]
           (reasons (skills/addon-skills (discover (write-dir! "a" (manifest "a" declared))))))))
  (testing "a declaration that is not one still leaves the addon discoverable"
    (let [specs (discover (write-dir! "b" (manifest "b" {:addon/skills {:skills/root "../up"}})))]
      (is (= ["b"] (mapv :addon/id specs)))
      (is (= [:skills/invalid-decl] (reasons (skills/addon-skills specs))))))
  (testing "a spec that did not come from discovery"
    (is (= [:skills/no-base] (reasons (skills/addon-skills [(assoc declared :addon/id "c")])))))
  (testing "a jar that is gone"
    (let [jar   (write-jar! "gone.jar" pack)
          specs (discover jar)]
      (.delete ^File jar)
      (is (= [:skills/unreadable] (reasons (skills/addon-skills specs)))))))

;; =============================================================================
;; The licence gate
;; =============================================================================

(def ^:private private-pack
  (merge (manifest "acme.paid" (assoc declared
                                      :addon/trust-class :proprietary
                                      :addon/entitlement "acme-paid"))
         {"pack/skills/price-order/SKILL.md" (skill-md "price-order")}))

(deftest a-proprietary-addons-skills-pass-the-gate-its-mount-passes
  (let [specs (discover (write-dir! "paid" private-pack) (write-dir! "orders" pack))
        paid  (fn [report] (filterv (comp #{"acme.paid"} :addon/id) (:skills report)))]
    (doseq [[why gate] {"no gate installed"  entitlement/closed-gate
                        "no licence"         (constantly :deny/unlicensed)
                        "a gate that throws" (fn [_] (throw (ex-info "boom" {})))
                        "not a gate"         nil}]
      (testing why
        (let [report  (skills/addon-skills gate specs)
              refused (filterv (comp #{:skills/not-permitted} :reason) (:rejected report))]
          (is (= ["refund-order"] (names report)) "the free addon still answers")
          (is (= ["acme.paid"] (mapv :addon/id refused)))
          (is (not (str/includes? (pr-str report) "price-order"))
              "not even the name of the skill is told"))))
    (testing "a licence opens it, and says what it is"
      (is (= [["price-order" :proprietary]]
             (mapv (juxt :skill/name :addon/trust-class)
                   (paid (skills/addon-skills (constantly nil) specs))))))
    (testing "the installed gate is the default, and it is closed"
      (is (= [] (paid (skills/addon-skills specs)))))))

(deftest a-refused-addons-files-are-never-opened
  (let [jar   (write-jar! "paid.jar" private-pack)
        specs (discover jar)]
    (.delete ^File jar)
    (is (= [:skills/not-permitted]
           (reasons (skills/addon-skills (constantly :deny/unlicensed) specs))))
    (is (= [:skills/unreadable]
           (reasons (skills/addon-skills (constantly nil) specs))))))

(deftest a-licence-that-lapses-closes-the-next-answer
  (let [verdict (atom nil)
        specs   (discover (write-dir! "paid" private-pack))
        listed  #(names (skills/addon-skills (fn [_] @verdict) specs))]
    (is (= ["price-order"] (listed)))
    (reset! verdict :deny/expired)
    (is (= [] (listed)))))

;; =============================================================================
;; An addon that declares no skills
;; =============================================================================

(deftest an-addon-without-skills-is-discovered-exactly-as-written
  (let [files (manifest "plain" {})
        specs (discover (write-dir! "plain" files))]
    (is (= [(read-string (first (vals files)))] specs))
    (is (= {:skills [] :rejected [] :shared-names {}} (skills/addon-skills specs)))))

;; =============================================================================
;; Lifecycle
;; =============================================================================

(defn- mounted-specs [host]
  (filterv #(port/registered host (:addon/id %)) (:specs (mount/discover-specs))))

(deftest an-inject-adds-the-skills-and-an-eject-removes-them
  (let [root   (write-dir! "live" (merge (manifest "probe.a" declared)
                                         {"pack/skills/refund-order/SKILL.md" (skill-md "refund-order")}))
        host   (mount/atom-mount-host)
        listed #(names (skills/addon-skills (mounted-specs host)))]
    (is (= [] (listed)))
    (let [report (inject/inject! host [] (str root) {:hot? false})]
      (is (:ok? report) (pr-str (:errors report))))
    (is (= ["refund-order"] (listed)))
    (testing "on a thread whose loader never saw the addon too"
      (let [seen (promise)]
        (doto (Thread. #(deliver seen (listed)))
          (.setContextClassLoader (ClassLoader/getSystemClassLoader))
          (.start))
        (is (= ["refund-order"] (deref seen 10000 :timeout)))))
    (let [report (inject/eject! host (mounted-specs host) "probe.a" {})]
      (is (:ok? report) (pr-str (:errors report))))
    (testing "though the classpath entry itself cannot be dropped"
      (is (some #{"probe.a"} (map :addon/id (:specs (mount/discover-specs))))))
    (is (= [] (listed)))))
