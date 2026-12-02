;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg.grid-test
  "The grids of cg.grid, through .cg code on both runtimes. Each lot is made
   up, with cells of 1 unit."
  #?(:clj (:require [clojure.test :refer [deftest is]]
                    [cg.run :as run])
     :cljs (:require [cljs.test :refer [deftest is]]
                     ["../../src/cg/run.mjs" :as run]
                     ["./wasmts_setup.mjs" :refer [init_wasmts_BANG_]]
                     ["./test_runner.mjs" :refer [run_tests_and_exit_BANG_]])))

#?(:clj (set! *warn-on-reflection* true))

(def ^:private scene
  "(require '[cg.grid :as grid] '[cg.feature :as f] '[cg.geo :as geo] '[cg.math :as math])
   (let [rect   (fn [x y w d]
                  (f/polygon [[x y] [(+ x w) y] [(+ x w) (+ y d)] [x (+ y d)] [x y]]))
         rnd    (fn [x] (when x (/ (math/round (* 1000.0 x)) 1000.0)))
         dims   (fn [r] (mapv #(rnd (get r %)) [:s :t :w :h :area]))
         origin (grid/frame [0 0] [1 0])]
     ")

(defn- ev [expr]
  (run/eval-cg (str scene expr ")")))

;; The rear wall of the building is at y 60, from x 10 to x 40, and the zone
;; ends at y 80. A shed at x 30 to 45 and y 70 to 80 cuts the free depth
;; behind the right third of the wall to 10.
(deftest the-largest-rectangle-on-a-wall
  (is (= [[0.0 0.0 20.0 20.0 400.0] [0.0 0.0 30.0 10.0 300.0] 400.0]
         (ev "(let [zone (geo/difference (geo/difference (rect 5 0 40 80) (rect 10 20 30 40))
                                        (rect 30 70 15 10))
                    fr   (grid/frame [10 60] [1 0])
                    g    (grid/grid zone fr 1.0 {:extent [0 0 30 40]})
                    r    (grid/base-rectangle g)]
                [(dims r) (dims (grid/base-rectangle g {:min-width 25}))
                 (rnd (geo/area (grid/rect->polygon fr r)))])"))))

;; The long arm is 80 by 10 and the short arm is 20 by 35. The aspect limit
;; changes the winner, and the area limit makes it smaller.
(deftest the-largest-rectangle-in-an-l-shaped-zone
  (is (= [[0.0 0.0 80.0 10.0 800.0] [0.0 0.0 20.0 35.0 700.0] [0.0 0.0 20.0 20.0 400.0]]
         (ev "(let [g (grid/grid (f/polygon [[0 0] [80 0] [80 10] [20 10] [20 35] [0 35] [0 0]])
                                origin 1.0)]
                [(dims (grid/largest-rectangle g))
                 (dims (grid/largest-rectangle g {:max-aspect 2.0}))
                 (dims (grid/largest-rectangle g {:max-aspect 2.0 :max-area 400.0 :min-side 16.0}))])"))))

;; A wall from x 0 to x 20 at y 10 to 12 is across the left part of a 30 by
;; 30 zone. The route from the bottom edge to the cell at (5.5, 20.5) goes up
;; at x 20.5 to y 12.5 (12.5), then 8 diagonal steps and 7 straight steps.
;; The path goes back to the start cell at y 0.5, therefore it is 0.5
;; shorter than the route.
(deftest the-route-goes-around-a-wall
  (is (= [1 1 30.814 30.314 0.5]
         (ev "(let [g (grid/grid (geo/difference (rect 0 0 30 30) (rect 0 10 20 2)) origin 1.0)
                    d (grid/route-distances g (f/linestring [[0 0] [30 0]]))
                    r (grid/route-near g d (f/point 5.5 20.5) 0.5)
                    p (grid/route-path g d (f/point 5.5 20.5) 0.5)]
                [(:cells r) (:reached r) (rnd (:min r)) (rnd (geo/length p))
                 (rnd (second (last (geo/coordinates p))))])"))))

;; The house is 30 wide on a lot 60 wide, therefore each side yard is 15
;; wide. A lane of 10 goes along a side yard to the shed at the rear. A lane
;; of 20 does not.
(deftest a-lane-fits-at-10-and-not-at-20
  (is (= [true nil "LineString"]
         (ev "(let [shed (rect 20 75 20 15)
                    g    (grid/grid (geo/difference (geo/difference (rect 0 0 60 100) (rect 15 20 30 40))
                                                    shed)
                                    origin 1.0)
                    street (f/linestring [[0 0] [60 0]])
                    lane   (grid/lane-route g street shed 10.0)]
                [(number? (:length lane)) (grid/lane-route g street shed 20.0)
                 (geo/geometry-type (:path lane))])"))))

;; The second zone is the left half of the first, on the same cells.
(deftest a-grid-like-another-has-the-same-cells
  (is (= [[10 10 100] [10 10 50]]
         (ev "(let [free (fn [g] [(:cols g) (:rows g) (count (filter #(== 1 %) (seq (:free g))))])
                    g    (grid/grid (rect 0 0 10 10) origin 1.0)]
                [(free g) (free (grid/grid-like g (rect 0 0 5 10)))])"))))

;; The routes start on the first row, at 0.5 from the line, and go straight
;; up: the rows at 0.5, 1.5 and 2.5 are within 3.
(deftest the-cells-within-a-route-length
  (is (= 30
         (ev "(let [g (grid/grid (rect 0 0 10 10) origin 1.0)
                    d (grid/route-distances g (f/linestring [[0 0] [10 0]]))]
                (count (filter #(== 1 %) (seq (:free (grid/within-route g d 3.0))))))"))))

(deftest the-length-of-a-lane
  (let [r (ev "(let [shed (rect 20 75 20 15)
                     g    (grid/grid (geo/difference (geo/difference (rect 0 0 60 100) (rect 15 20 30 40))
                                                     shed)
                                     origin 1.0)
                     lane (grid/lane-route g (f/linestring [[0 0] [60 0]]) shed 10.0)]
                 [(rnd (:length lane)) (rnd (geo/length (:path lane)))])")]
    (is (= [73.399 67.899] r))))

#?(:cljs (-> (init_wasmts_BANG_)
             (.then (fn [_] (run_tests_and_exit_BANG_ "cg.grid-test")))))
