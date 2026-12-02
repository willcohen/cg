;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg.fit-test
  "Shapes that fit in a polygon under conditions, on both runtimes. Each
   polygon is made up: a site of 50 by 100 with its first line at y 0, and
   a block on it."
  #?(:clj (:require [clojure.test :refer [deftest is use-fixtures]]
                    [cg.run :as run])
     :cljs (:require [cljs.test :refer [deftest is]]
                     ["../../src/cg/run.mjs" :as run]
                     ["../../src/cg/dataset.mjs" :as ds]
                     ["./wasmts_setup.mjs" :refer [init_wasmts_BANG_]]
                     ["./test_runner.mjs" :refer [run_tests_and_exit_BANG_]])))

#?(:clj (set! *warn-on-reflection* true))

(def ^:private fit "src/cg/fit.cg")

#?(:clj (use-fixtures :once (fn [t] (run/load-module fit) (t))))

(def ^:private scene
  "(require '[cg.fit :as fit] '[cg.feature :as f] '[cg.geo :as geo] '[cg.grid :as grid] '[cg.math :as math])
   (let [rect  (fn [x y w d] (f/polygon [[x y] [(+ x w) y] [(+ x w) (+ y d)] [x (+ y d)] [x y]]))
         line  (fn [a b] (f/linestring [a b]))
         rnd   (fn [x] (when x (/ (math/round (* 100.0 x)) 100.0)))
         site  (rect 0 0 50 100)
         edges [{:edge (line [0 0] [50 0]) :kind \"first\"}
                {:edge (line [50 0] [50 100]) :kind \"right\"}
                {:edge (line [50 100] [0 100]) :kind \"back\"}
                {:edge (line [0 100] [0 0]) :kind \"left\"}]
         opts  {:min-width 8.0 :min-depth 8.0 :max-depth-ratio 2.0 :wing-length-ratio 4.0
                :merge-angle 5.0 :max-cells 250000.0}]
     ")

(defn- ev [expr] (run/eval-cg (str scene expr ")")))

(deftest a-rectangle-shrinks-in-proportion-under-a-cap
  (is (= [[20.0 10.0] [10.0 5.0] [16.0 8.0] [8.0 12.5] nil nil]
         (ev "(mapv #(when % (mapv rnd %))
                    [(fit/scaled 20.0 10.0 300.0 opts) (fit/scaled 20.0 10.0 50.0 (assoc opts :min-width 1.0 :min-depth 1.0))
                     (fit/scaled 40.0 10.0 128.0 opts) (fit/scaled 9.0 40.0 100.0 opts)
                     (fit/scaled 20.0 10.0 0.0 opts) (fit/scaled 20.0 10.0 40.0 opts)])"))))

;; The block has a jog of 2 in its back wall, shorter than :min-width, so the
;; back wall is one face 20 long toward the back line.
(deftest the-walls-that-face-one-line-are-one-face
  (is (= [["back" 20.0 -2.0 30.0] ["first" 20.0 0.0 30.0] ["left" 30.0 0.0 20.0] ["right" 28.0 0.0 20.0]]
         (ev "(let [block (f/polygon [[15 20] [35 20] [35 48] [25 48] [25 50] [15 50] [15 20]])]
                (sort (mapv (fn [fc] [(:kind (:edge fc)) (rnd (:len fc)) (rnd (:tmin fc)) (rnd (:depth fc))])
                            (fit/faces block edges 200.0 opts))))"))))

;; Behind the back face of a block 20 by 30 at y 20 to 50, the site is free
;; out to y 100. The rectangle is 20 wide, and 2 times 20 deep at most, and no
;; deeper than the block.
(deftest the-rectangle-on-a-face-is-width-first
  (is (= [[20.0 30.0 600.0] [20.0 50.0 1000.0]]
         (ev "(let [block (rect 15 20 20 30)
                    zone  (geo/difference site block)
                    fc    (first (filter #(= \"back\" (:kind (:edge %))) (fit/faces block edges 200.0 opts)))
                    r     (fit/face-rectangle zone (:frame fc) 20.0 (fit/reach-from (:frame fc) site) (:depth fc) opts)]
                [(mapv rnd [(:w (:shaped r)) (:h (:shaped r)) (:area (:shaped r))])
                 (mapv rnd [(:w (:zone r)) (:h (:zone r)) (:area (:zone r))])])"))))

;; The rectangle of 20 by 30 is over the cap of 300, so each side shrinks by
;; the square root of 300 over 600.
(deftest a-face-fit-shrinks-under-its-cap
  (is (= [14.14 21.21 300.0]
         (ev "(let [block (rect 15 20 20 30)
                    zone  (geo/difference site block)
                    fc    (first (filter #(= \"back\" (:kind (:edge %))) (fit/faces block edges 200.0 opts)))
                    c     (fit/face-fit fc zone site 300.0 (fn [_] 0.0) opts)]
                (mapv rnd [(:w (:fit c)) (:d (:fit c)) (:area (:fit c))]))"))))

;; Along the right face, the wing is on the back half, from the back corner,
;; and it meets the block on the back face. The side is 15 wide, so the wing
;; is 15 deep, and 15 long: the half of the face.
(deftest an-l-joins-a-wing-and-a-block
  (is (= [true 15.0 15.0]
         (ev "(let [block (rect 15 20 20 30)
                    zone  (geo/difference site block)
                    fcs   (fit/faces block edges 200.0 opts)
                    back  (fit/face-fit (first (filter #(= \"back\" (:kind (:edge %))) fcs)) zone site 2000.0 (fn [_] 0.0) opts)
                    right (first (filter #(= \"right\" (:kind (:edge %))) fcs))
                    l     (fit/l-fit right [back] zone site (line [0 0] [50 0]) 2000.0 opts)]
                [(some? (:wing-rect (:fit l))) (rnd (:wing-l (:fit l))) (rnd (:wing-d (:fit l)))])"))))

(deftest a-tolerance-is-an-option-in-the-units-of-the-crs
  (is (= [1.0 0.3 0.3]
         (ev "[(fit/cell-size 100.0 250000.0) (fit/cell-size 100.0 250000.0 0.3)
               (fit/cell-size 100.0 250000.0 (:min-cell (assoc fit/tolerance-defaults :min-cell 0.3)))]"))))

(deftest the-open-rectangle-that-a-shape-leaves
  (is (= [5000.0 2500.0]
         (ev "(let [fr (grid/frame [0 0] [1 0])]
                [(rnd (fit/open-area site (rect 0 0 0.5 0.5) fr 250000.0))
                 (rnd (fit/open-area site (rect 0 0 50 50) fr 250000.0))])"))))

;; The block covers x 15 to 35. Behind it, from y 20 to the back line, minus
;; the block: 20 by 80 less 20 by 30.
(deftest the-part-behind-a-shape
  (is (= 1000.0
         (ev "(rnd (geo/area (fit/hidden-zone site (rect 15 20 20 30) (line [0 0] [50 0]))))"))))

(deftest a-line-moves-out-and-a-band-joins-two-lines
  (is (= [[[0.0 -7.0] [50.0 -7.0]] 350.0]
         (ev "(let [m (fit/moved-line (line [0 0] [50 0]) site 7.0)]
                [(mapv #(mapv rnd %) (geo/coordinates m))
                 (rnd (geo/area (fit/hull-band [[(line [0 0] [50 0]) m]])))])"))))

;; Two lines 7 and 12 out are within the band of 10 of the nearest; a line 45
;; out is past the reach of 40. Each line is 90 long, inside the reach.
(deftest the-lines-near-a-line
  (is (= [7.0 180.0]
         (ev "(let [r (fit/lines-near (line [0 0] [50 0]) site
                                      [(line [-20 -7] [70 -7]) (line [-20 -12] [70 -12]) (line [-20 -45] [70 -45])]
                                      40.0 10.0)]
                [(rnd (:distance r)) (rnd (geo/length (:lines r)))])"))))

;; A strip 10 wide from the first line stays; a strip 5 wide and a patch 10
;; wide away from the line go. The opening rounds the 4 corners of the strip,
;; approximately 300 less 4 times (1 - pi/4) times 4.5 squared. The arc of
;; a buffer has 8 segments for each quarter, therefore a little less.
(deftest the-wide-parts-near-a-line
  (is (= 282.21
         (ev "(let [g (reduce geo/union [(rect 0 0 10 30) (rect 20 0 5 30) (rect 30 60 10 10)])]
                (rnd (geo/area (fit/wide-parts-near g site [(line [0 0] [50 0])] 9.0 1.0))))"))))

;; A bow tie crosses itself at (5, 5), and a subtraction from it throws on
;; both runtimes. Its valid form is two triangles of 25, and the square of 6
;; covers 9 of each.
(deftest a-subtraction-that-throws-runs-on-the-valid-forms
  (is (= 32.0
         (ev "(rnd (geo/area (fit/minus (f/polygon [[0 0] [10 10] [10 0] [0 10] [0 0]]) [(rect 2 2 6 6)])))"))))

(deftest a-band-of-no-pairs-is-nil
  (is (nil? (ev "(fit/hull-band [])"))))

(deftest a-nil-key-comes-last
  (is (= [2 1 0]
         (ev "(let [xs [{:k nil :i 0} {:k 2 :i 1} {:k 1 :i 2}]]
                [(:i (fit/min-by #(:k %) xs)) (:i (fit/max-by #(:k %) xs))
                 (:i (fit/min-by #(:k %) [{:k nil :i 0} {:k nil :i 1}]))])"))))

(deftest a-frame-on-a-line-points-in-or-out
  (is (= [[0.0 1.0] [0.0 -1.0]]
         (ev "[(mapv rnd (:n (fit/line-frame (line [50 0] [0 0]) site :in)))
               (mapv rnd (:n (fit/line-frame (line [50 0] [0 0]) site :out)))]"))))

#?(:cljs (-> (init_wasmts_BANG_)
             (.then (fn [_] (ds/init-arquero!)))
             (.then (fn [_] (run/load-module fit)))
             (.then (fn [_] (run_tests_and_exit_BANG_ "cg.fit-test")))))
