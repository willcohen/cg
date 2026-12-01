;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-vscode.calva-test
  (:require [cljs.test :as t :refer [deftest is]]
            ["../../src/cg_vscode/repl/calva.mjs" :as calva]))

(deftest the-ns-of-a-file-is-the-name-in-its-ns-form
  (is (= "boston" (calva/file-ns "(ns boston\n  \"Doc.\"\n  (:require [cg.dataset :as ds]))")))
  (is (= "cg.parcel" (calva/file-ns ";; a comment\n\n(ns ^:no-doc cg.parcel)")))
  (is (nil? (calva/file-ns "(require '[cg.dataset :as ds])\n(def x 1)")))
  (is (nil? (calva/file-ns "(def x 1)\n(ns late)"))))

(deftest a-cg-file-goes-to-the-jvm-repl-which-starts-in-the-file-ns
  (let [jvm (calva/connect-sequence "jvm" "/w/proj" "boston")
        js (calva/connect-sequence "js" "/w/proj" "boston")
        files (fn [s k] (vec (get-in s [:replSessionFilePatterns :primary k])))]
    (is (= ["*.cg" "*.clj" "*.edn"] (files jvm "always-claim")))
    (is (= ["*.cljs"] (files js "always-claim")))
    (is (= ["*.cg"] (files js "is-fallback-for")))
    (is (= ["/w/proj"] (vec (:projectRootPath jvm))))
    (is (= "(when (find-ns 'boston) (in-ns 'boston))" (:afterPrimaryReplConnectedCode jvm)))
    (is (nil? (:afterPrimaryReplConnectedCode js)))))

(deftest a-file-with-no-ns-or-no-root-gives-no-key
  (let [s (calva/connect-sequence "jvm" nil nil)]
    (is (not (contains? s :projectRootPath)))
    (is (not (contains? s :afterPrimaryReplConnectedCode)))))

(.then (js/Promise.resolve (t/run-tests)) #(js/process.exit (if (t/successful? %) 0 1)))
