(ns hive-addon.mount.origin
  "Where a manifest was found, kept on the spec for the keys that name files
   relative to it. Pure."
  (:require [clojure.string :as str]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(def ManifestUrl
  "The URL of a manifest, below META-INF/hive-addons/ of a directory or a jar."
  [:re #"META-INF/hive-addons/"])

(defn stamp-skills-base
  "`spec` with :skills/base, the URL of the classpath entry its manifest
   `manifest-url` lives in, when it declares :addon/skills; otherwise `spec`
   untouched. The skill root is relative to that entry, and only discovery knows
   the URL. A :skills/base written in a manifest is overwritten."
  [spec manifest-url]
  (cond-> spec
    (contains? spec :addon/skills)
    (assoc :skills/base
           (subs manifest-url 0 (str/last-index-of manifest-url "META-INF/hive-addons/")))))

(m/=> stamp-skills-base
      [:=> [:cat [:map-of :any :any] ManifestUrl] [:map-of :any :any]])
