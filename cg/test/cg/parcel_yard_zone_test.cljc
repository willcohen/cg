;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg.parcel-yard-zone-test
  "The area that the yards leave on a lot, on both runtimes. A yard is
   measured square to its lot line, therefore two yards meet at a corner with
   no arc. Each number is made up."
  #?(:clj (:require [clojure.test :refer [deftest is use-fixtures]]
                    [cg.run :as run])
     :cljs (:require [cljs.test :refer [deftest is]]
                     ["../../src/cg/run.mjs" :as run]
                     ["../../src/cg/dataset.mjs" :as ds]
                     ["./wasmts_setup.mjs" :refer [init_wasmts_BANG_]]
                     ["./test_runner.mjs" :refer [run_tests_and_exit_BANG_]])))

#?(:clj (set! *warn-on-reflection* true))

(def ^:private parcel "src/cg/parcel.cg")

#?(:clj (use-fixtures :once (fn [t] (run/load-module parcel) (t))))

;; An L: 60 by 40, and 30 by 60 more on top. Its corner at (30, 40) points
;; into the lot. Each yard is 5 ft, and the yard along (60 40)-(30 40) is
;; `depth`.
(defn- area [depth]
  (run/eval-cg
   (str "(require '[cg.parcel :as parcel] '[cg.feature :as f] '[cg.geo :as geo])
         (let [ring  [[0 0] [60 0] [60 40] [30 40] [30 100] [0 100] [0 0]]
               edges (mapv (fn [[a b]] {:edge (f/linestring [a b]) :depth 5.0})
                           (partition 2 1 ring))]
           (geo/area (parcel/yard-zone (f/polygon ring)
                                       (assoc-in edges [2 :depth] " depth "))))")))

(defn- near? [a b] (< (- a 0.01) b (+ a 0.01)))

(deftest yards-meet-at-a-corner-with-no-arc
  (is (near? 2700.0 (area 5.0)) "50 x 30 + 20 x 60")
  (is (near? 2550.0 (area 10.0)) "50 x 25 + 20 x 65: the 10 ft yard ends on the 5 ft yard"))

;; The lot is on the two sides of a line inside it, as on the imaginary rear
;; of a pointed lot. Its yard is the 10 by 10 band toward the centroid, and
;; not the tip of 60 sf toward the apex. The direction of the line does not
;; change the yard.
(deftest the-yard-of-a-line-inside-the-lot-is-toward-the-centroid
  (is (= [900.0 900.0]
         (run/eval-cg
          "(require '[cg.parcel :as parcel] '[cg.feature :as f] '[cg.geo :as geo] '[cg.math :as math])
           (let [lot (f/polygon [[0 0] [40 0] [20 50] [0 0]])
                 zone (fn [coords]
                        (/ (math/round (* 1000.0 (geo/area (parcel/yard-zone
                                                            lot [{:edge (f/linestring coords)
                                                                  :depth 10.0}]))))
                           1000.0))]
             [(zone [[15 37.5] [25 37.5]]) (zone [[25 37.5] [15 37.5]])])"))))

;; The ring of this lot crosses itself at (40, 20), and a cut from it throws
;; on both runtimes. The cut runs again on the valid form of the lot.
(deftest a-yard-cuts-from-the-valid-form-of-a-lot-that-crosses-itself
  (let [zone (run/eval-cg
              "(require '[cg.parcel :as parcel] '[cg.feature :as f] '[cg.geo :as geo])
               (let [ring [[0 0] [40 0] [40 40] [20 20] [60 20] [60 60] [0 60] [0 0]]
                     z    (parcel/yard-zone (f/polygon ring) [{:edge (f/linestring [[0 0] [40 0]]) :depth 5.0}])]
                 (when z (geo/area z)))")]
    (is (some? zone))
    (is (near? 3000.0 zone) "3200 of the valid form, less the yard of 40 x 5")))

#?(:cljs (-> (init_wasmts_BANG_)
             (.then (fn [_] (ds/init-arquero!)))
             (.then (fn [_] (run/load-module parcel)))
             (.then (fn [_] (run_tests_and_exit_BANG_ "cg.parcel-yard-zone-test")))))
