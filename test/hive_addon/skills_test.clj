(ns hive-addon.skills-test
  "Collecting the Agent Skills of a set of addons, over sources as data."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-addon.skills :as skills]
            [malli.core :as m]
            [propolis.mcp.skills :as mcp-skills]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(defn- skill-md [skill-name description]
  (str "---\nname: " skill-name "\ndescription: " description "\n---\n\n# Body\n"))

(defn- source
  ([addon-id dir] (source addon-id dir (skill-md dir (str "Use for " dir "."))))
  ([addon-id dir text]
   {:addon/id addon-id
    :addon/trust-class :foss
    :skill/dir dir
    :skill/text text
    :skill/location (str "file:/" addon-id "/" dir "/")}))

(def ^:private refund (source "acme.orders" "refund-order"))

(defn- reasons [report] (mapv :reason (:rejected report)))

(deftest a-valid-skill-is-collected-with-its-frontmatter-verbatim
  (let [report (skills/collect [refund])]
    (is (= {:skills [{:addon/id "acme.orders"
                      :addon/trust-class :foss
                      :skill/name "refund-order"
                      :skill/description "Use for refund-order."
                      :skill/uri "skill://acme.orders/refund-order/SKILL.md"
                      :skill/location "file:/acme.orders/refund-order/"
                      :skill/frontmatter {"name" "refund-order"
                                          "description" "Use for refund-order."}
                      :skill/warnings []}]
            :rejected []
            :shared-names {}}
           report))
    (is (m/validate skills/Report report))))

(deftest every-collected-uri-meets-the-sep-2640-name-rule
  (doseq [{:skill/keys [uri frontmatter]} (:skills (skills/collect [refund (source "b" "pack")]))]
    (is (mcp-skills/name-matches-uri? {:uri uri :frontmatter frontmatter}))))

(deftest an-invalid-skill-is-rejected-with-its-problems-and-hides-no-other
  (doseq [[why text] {"no frontmatter"  "# Just a body\n"
                      "no description"  "---\nname: broken\n---\n"
                      "not its dir"     (skill-md "other" "Named otherwise.")
                      "a field outside" "---\nname: broken\ndescription: d\nprimer: x\n---\n"}]
    (testing why
      (let [report (skills/collect [(source "acme.orders" "broken" text) refund])]
        (is (= ["refund-order"] (mapv :skill/name (:skills report))))
        (is (= [:skills/invalid-skill] (reasons report)))
        (is (= "broken" (:skill/dir (first (:rejected report)))))
        (is (seq (:problems (first (:rejected report)))))))))

(deftest a-name-the-spec-accepts-but-no-uri-can-carry-is-rejected
  (is (= [:skills/invalid-skill]
         (reasons (skills/collect [(source "acme.orders" "devolução")])))))

(deftest two-addons-shipping-one-name-both-keep-it
  (let [report (skills/collect [(source "acme.b" "setup") (source "acme.a" "setup")])]
    (is (= ["skill://acme.a/setup/SKILL.md" "skill://acme.b/setup/SKILL.md"]
           (mapv :skill/uri (:skills report))))
    (is (= [] (:rejected report)))
    (is (= {"setup" ["skill://acme.a/setup/SKILL.md" "skill://acme.b/setup/SKILL.md"]}
           (:shared-names report)))))

(deftest one-uri-contributed-twice-keeps-the-first
  (let [again  (assoc refund :skill/location "file:/elsewhere/refund-order/")
        report (skills/collect [refund again])]
    (is (= ["file:/acme.orders/refund-order/"] (mapv :skill/location (:skills report))))
    (is (= [:skills/duplicate-uri] (reasons report)))
    (is (= "file:/elsewhere/refund-order/" (:skill/location (first (:rejected report)))))
    (is (m/validate skills/Report report))))

(deftest an-address-does-not-depend-on-the-other-addons
  (let [address #(->> (:skills (skills/collect %))
                      (filter (comp #{"acme.orders"} :addon/id))
                      (mapv :skill/uri))]
    (is (= (address [refund])
           (address [(source "acme.a" "refund-order") refund])))))

(deftest an-addon-id-that-is-no-uri-segment-is-rejected-not-rewritten
  (is (= [:skills/unaddressable-addon]
         (reasons (skills/collect [(source "acme/orders" "refund-order")])))))

(deftest a-source-that-could-not-be-read-passes-through
  (let [unread {:addon/id "a" :reason :skills/root-not-found :problems ["no directory"]}]
    (is (= [unread] (:rejected (skills/collect [unread]))))))

(deftest nothing-contributed-is-an-empty-report
  (is (= {:skills [] :rejected [] :shared-names {}} (skills/collect []))))

(deftest a-skill-root-cannot-leave-its-classpath-entry
  (doseq [root ["skills" "acme_orders/skills" "a.b/c-d"]]
    (is (= [] (skills/decl-problems {:skills/root root})) root))
  (doseq [root ["" "/etc" "../x" "a/../b" "a//b" "a/" ".hidden" nil 7]]
    (is (seq (skills/decl-problems {:skills/root root})) (pr-str root)))
  (is (seq (skills/decl-problems nil)))
  (is (seq (skills/decl-problems "acme_orders/skills"))))
