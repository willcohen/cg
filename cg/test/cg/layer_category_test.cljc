;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg.layer-category-test
  "The change between two category maps, its patch over the first map, and
   a dataset as a literal, on both runtimes. Each square is made up."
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

;; Before: R1 on x 0 to 10 and R2 on x 10 to 20. After: R1 on x 0 to 10.01,
;; R3 on x 10 to 15 and R2 on x 15 to 25. The sliver of R1 over R2 is 0.1 sf.
(def ^:private scene
  "(require '[cg.layer :as layer] '[cg.dataset :as ds] '[cg.feature :as f] '[cg.geo :as geo] '[cg.math :as math]
            '[cg.twkb :as twkb])
   (let [sq      (fn [x0 x1] (f/polygon [[x0 0] [x1 0] [x1 10] [x0 10] [x0 0]]))
         rnd     (fn [x] (/ (math/round (* 100.0 x)) 100.0))
         before  (ds/->dataset [{:zone \"R1\" :geometry (sq 0 10)} {:zone \"R2\" :geometry (sq 10 20)}])
         after   (ds/->dataset [{:zone \"R1\" :geometry (sq 0 10.01)} {:zone \"R3\" :geometry (sq 10 15)}
                                {:zone \"R2\" :geometry (sq 15 25)}])
         changes (layer/category-changes before after :zone {:min-area 1.0})
         summary (fn [d k] (mapv (fn [r] [(get r k) (rnd (geo/area (:geometry r)))]) (ds/rows d :as-maps)))]
     ")

(defn- ev [expr] (run/eval-cg (str scene expr ")")))

(deftest the-changes-are-the-pairs-that-differ
  (is (= [[nil "R2" 50.0] ["R2" "R3" 50.0]]
         (ev "(mapv (fn [r] [(:before r) (:after r) (rnd (geo/area (:geometry r)))])
                    (ds/rows changes :as-maps))")))
  (is (= [["R2" "R1" 0.1] ["R2" "R3" 50.0]]
         (ev "(mapv (fn [r] [(:before r) (:after r) (rnd (geo/area (:geometry r)))])
                    (filter :before (ds/rows (layer/category-changes before after :zone {}) :as-maps)))"))
      "with no :min-area the sliver stays")
  (is (= [[nil "R2" 50.0] ["R2" "R3" 50.0]]
         (ev "(mapv (fn [r] [(:before r) (:after r) (rnd (geo/area (:geometry r)))])
                    (ds/rows (layer/category-changes before after :zone {:min-width 1.0}) :as-maps))"))
      "the sliver is 0.01 wide"))

;; N1 on x 0 to 10 and N2 on x 5 to 15 overlap in each map. After, R1 on x
;; 12 to 20 cuts N2. The overlap of N1 and N2 on x 5 to 10 is no change.
(deftest an-overlap-that-each-map-has-is-no-change
  (is (= [[nil "R1" 50.0] ["N2" "R1" 30.0]]
         (ev "(let [b (ds/->dataset [{:zone \"N1\" :geometry (sq 0 10)} {:zone \"N2\" :geometry (sq 5 15)}])
                    a (ds/->dataset [{:zone \"N1\" :geometry (sq 0 10)} {:zone \"N2\" :geometry (sq 5 12)}
                                     {:zone \"R1\" :geometry (sq 12 20)}])]
                (mapv (fn [r] [(:before r) (:after r) (rnd (geo/area (:geometry r)))])
                      (ds/rows (layer/category-changes b a :zone {:min-area 1.0}) :as-maps)))"))))

;; The patch lays the new R2 and R3 over the first map, in the order of the
;; changes, then keeps R1 and R2 on x 15 to 20 of the first map.
(deftest a-patch-replaces-the-first-map-in-its-area
  (is (= [["R2" 50.0] ["R3" 50.0] ["R1" 100.0] ["R2" 50.0]]
         (ev "(summary (layer/patch-categories
                        before
                        (ds/->dataset (mapv (fn [r] {:zone (:after r) :geometry (:geometry r)})
                                            (ds/rows changes :as-maps))))
                       :zone)"))))

;; A row of a line has no area, and an overlay refuses a collection of a
;; line and a polygon.
(deftest a-shape-with-no-area-is-no-change
  (is (= [[nil "R2" 50.0] ["R2" "R3" 50.0]]
         (ev "(let [line (f/linestring [[0 5] [30 5]])
                    more (ds/->dataset (conj (vec (ds/rows after :as-maps)) {:zone \"R9\" :geometry line}))]
                (mapv (fn [r] [(:before r) (:after r) (rnd (geo/area (:geometry r)))])
                      (ds/rows (layer/category-changes before more :zone {:min-area 1.0}) :as-maps)))"))))

(deftest a-dataset-goes-to-a-literal-and-comes-back
  (is (= [{:crs "EPSG:2249" :precision 1 :columns [:before :after]}
          [[nil "R2" 50.0] ["R2" "R3" 50.0]]
          "EPSG:2249"]
         (ev "(let [lit  (layer/dataset->literal changes {:crs \"EPSG:2249\" :precision 1
                                                         :columns [:before :after]})
                    back (layer/literal->dataset lit)]
                [(dissoc lit :rows)
                 (mapv (fn [r] [(:before r) (:after r) (rnd (geo/area (:geometry r)))])
                       (ds/rows back :as-maps))
                 (layer/get-dataset-crs back)])"))))

;; The rounding of a literal can make a ring cross itself, as this bowtie
;; does. Each triangle is 25; a buffer of zero width keeps one of them.
(deftest a-literal-comes-back-valid
  (is (= [true 50.0]
         (ev "(let [bow  (f/polygon [[0 0] [10 10] [10 0] [0 10] [0 0]])
                    back (layer/literal->dataset {:crs \"EPSG:2249\" :precision 0 :columns []
                                                :rows [[(twkb/->text bow 0)]]})
                    g    (:geometry (first (ds/rows back :as-maps)))]
                [(geo/valid? g) (rnd (geo/area g))])"))))

#?(:cljs (-> (init_wasmts_BANG_)
             (.then (fn [_] (ds/init-arquero!)))
             (.then (fn [_] (run/load-module layer)))
             (.then (fn [_] (run_tests_and_exit_BANG_ "cg.layer-category-test")))))
