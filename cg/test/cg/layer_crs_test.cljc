;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg.layer-crs-test
  "The CRS of a dataset, on both runtimes. A loader on the JS runtime can
   give geometries with no CRS, and reproject-to then reads the tag of the
   dataset. Without the tag it read EPSG:4326, and feet became infinite
   degrees."
  #?(:clj (:require [clojure.test :refer [deftest is use-fixtures]]
                    [cg.run :as run])
     :cljs (:require [cljs.test :refer [deftest is]]
                     ["../../src/cg/run.mjs" :as run]
                     ["../../src/cg/dataset.mjs" :as ds]
                     ["./wasmts_setup.mjs" :refer [init_wasmts_BANG_]]
                     ["./test_runner.mjs" :refer [run_tests_and_exit_BANG_]])))

#?(:clj (set! *warn-on-reflection* true))

(def ^:private layer "src/cg/layer.cg")

#?(:clj (use-fixtures :once (fn [t] (run/load-module layer) (t))))

(defn- dataset-crs [geometry-crs]
  (run/eval-cg
   (str "(require '[cg.layer :as layer] '[cg.dataset :as ds] '[cg.feature :as f])
         (let [g (f/point 756549.0 2928938.0)]
           " (when geometry-crs (str "(f/set-crs g \"" geometry-crs "\")")) "
           (layer/get-dataset-crs (layer/tag-crs (ds/->dataset [{:geometry g}]) \"EPSG:2249\")))")))

(deftest the-geometry-crs-comes-first-then-the-tag
  (is (= "EPSG:6492" (dataset-crs "EPSG:6492")))
  (is (= "EPSG:2249" (dataset-crs nil)) "a geometry with no CRS")
  (is (= "EPSG:2249" (dataset-crs "")) "an empty CRS string is no CRS"))

#?(:cljs (-> (init_wasmts_BANG_)
             (.then (fn [_] (ds/init-arquero!)))
             (.then (fn [_] (run/load-module layer)))
             (.then (fn [_] (run_tests_and_exit_BANG_ "cg.layer-crs-test")))))
