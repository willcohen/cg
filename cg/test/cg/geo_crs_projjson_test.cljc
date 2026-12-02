;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg.geo-crs-projjson-test
  "geo/crs->projjson starts PROJ itself. A suite of its own, so that no earlier
   test of the process has started PROJ."
  #?(:clj (:require [clojure.string :as str]
                    [clojure.test :refer [deftest is]]
                    [cg.geo :as geo])
     :cljs (:require [clojure.string :as str]
                     [cljs.test :refer [deftest is]]
                     ["../../src/cg/geo.mjs" :as geo]
                     ["./test_runner.mjs" :refer [run_tests_and_exit_BANG_ after]])))

#?(:clj (set! *warn-on-reflection* true))

(deftest crs->projjson-is-the-first-proj-call-of-a-process
  #?(:clj (is (str/starts-with? (geo/crs->projjson "EPSG:2249") "{"))
     :cljs (after (geo/crs->projjson "EPSG:2249")
                  (fn [pj] (is (str/starts-with? (str pj) "{") (str pj))))))

#?(:cljs (run_tests_and_exit_BANG_ "cg.geo-crs-projjson-test"))
