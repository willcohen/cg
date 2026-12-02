;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg.parcel-lot-frontage-test
  "The lot frontage, on both runtimes: the length of the frontage group of
   the primary front. :street-frontage also includes the second street of a
   corner lot or a through lot. The primary front is :min-frontage-length or
   longer when the lot has such a front. Each number is made up."
  #?(:clj (:require [clojure.test :refer [deftest is testing use-fixtures]]
                    [cg.run :as run])
     :cljs (:require [cljs.test :refer [deftest is testing]]
                     ["../../src/cg/run.mjs" :as run]
                     ["../../src/cg/dataset.mjs" :as ds]
                     ["./wasmts_setup.mjs" :refer [init_wasmts_BANG_]]
                     ["./test_runner.mjs" :refer [run_tests_and_exit_BANG_]])))

#?(:clj (set! *warn-on-reflection* true))

(def ^:private parcel "src/cg/parcel.cg")

#?(:clj (use-fixtures :once (fn [t] (run/load-module parcel) (t))))

(def ^:private base-thresholds
  "{:units {:length \"ft\" :area \"sf\" :large-area \"acres\" :area-per-large-area 43560.0}
    :min-front-street-width 20.0 :corner-max-angle-deg 135.0
    :rear-angle-tolerance-deg 45.0 :pointed-lot-max-angle-deg 80.0
    :pointed-lot-min-rear-length 10.0 :construct-imaginary-rear? true
    :primary-front-selector :widest-right-of-way :treat-curved-street-as-tangent? true
    :split-edge-at-abutting-changes? true :abutting-split-min-segment-length 2.0
    :min-frontage-length 10.0 :same-street-angle-deg 25.0 :same-street-offset 15.0
    :same-street-gap 25.0 :corner-gap 40.0 :through-parallel-tol-deg 25.0
    :vertex-tolerance 1.0e-3 :right-of-way-width-step 5 :right-of-way-width-max 500
    :right-of-way-width-resolution 0.1 :slice-vertex-snap 0.1 :slice-dedup 1.0e-3
    :split-min-coarse 6.0 :pointed-rear-step 0.5 :pointed-rear-max 500}")

;; `edge` makes a typed edge map. `frontage` gives the lot frontage of the
;; typed edges. `primary` gives the length of the primary front of a corner
;; lot of `edges`, with a 30 by 15 building. `analyzed` gives [lot frontage,
;; street frontage] of the 50 by 100 lot at the origin, with the parcels
;; `others` around it.
(def ^:private scene
  (str "(require '[cg.parcel :as parcel] '[cg.feature :as f] '[cg.dataset :as ds]
                 '[cg.geo :as geo])
        (let [base     " base-thresholds "
              rect     (fn [x y w d]
                         (f/polygon [[x y] [(+ x w) y] [(+ x w) (+ y d)] [x (+ y d)] [x y]]))
              edge     (fn [coords abutting width edge-type]
                         {:edge (f/linestring coords) :abutting abutting
                          :right-of-way-width width :edge-type edge-type})
              lot-side (fn [coords edge-type] (edge coords :lot nil edge-type))
              frontage (fn [edges] (parcel/lot-frontage edges base))
              primary  (fn [selector edges]
                         (let [typed (parcel/assign-edge-types
                                      (rect 0 0 50 100) edges :corner
                                      (assoc base :primary-front-selector selector)
                                      {:geometry (rect 10 10 30 15)})]
                           (geo/length (:edge (first (filter #(= :primary-front (:edge-type %))
                                                             typed))))))
              analyzed (fn [others]
                         (let [lot-row {:geometry (rect 0 0 50 100) :id \"lot-1\"}
                               rows    (into [lot-row]
                                             (map-indexed (fn [i g] {:geometry g :id (str \"n-\" i)})
                                                          others))
                               r       (persistent!
                                        (parcel/analyze-parcel
                                         (transient lot-row)
                                         (ds/add-spatial-index (ds/->dataset rows))
                                         nil nil
                                         {:schema {:parcel-id-keys [:id]} :thresholds base}))]
                           [(:lot-frontage r) (:street-frontage (:metrics r))]))]
          "))

(defn- ev [expr]
  (run/eval-cg (str scene expr ")")))

(deftest a-mid-block-lot-gives-its-street-edge
  (is (= 50.0 (ev "(frontage [(edge [[0 0] [50 0]] :street 40.0 :front)
                              (lot-side [[50 0] [50 100]] :side)
                              (lot-side [[50 100] [0 100]] :rear)
                              (lot-side [[0 100] [0 0]] :side)])")))
  (testing "a narrow rear alley is not frontage"
    (is (= 50.0 (ev "(frontage [(edge [[0 0] [50 0]] :street 40.0 :front)
                                (edge [[50 100] [0 100]] :street 12.0 :front)])")))))

(deftest a-corner-lot-gives-only-the-primary-front
  (is (= 40.0 (ev "(frontage [(edge [[0 0] [40 0]] :street 60.0 :primary-front)
                              (edge [[0 100] [0 0]] :street 30.0 :front)
                              (lot-side [[40 0] [40 100]] :side)
                              (lot-side [[40 100] [0 100]] :side)])")))
  (testing "a primary front that a shallow bend divides: 20 + 25"
    (is (= 45.0 (ev "(frontage [(edge [[0 0] [20 0]] :street 60.0 :primary-front)
                                (edge [[20 0] [44 7]] :street 60.0 :front)
                                (edge [[0 100] [0 0]] :street 30.0 :front)])")))))

(deftest a-through-lot-gives-only-the-primary-front
  (is (= 50.0 (ev "(frontage [(edge [[0 0] [50 0]] :street 60.0 :primary-front)
                              (edge [[50 100] [0 100]] :street 40.0 :front)])"))))

(deftest a-primary-front-outside-each-group-gives-its-own-length
  (testing "the edge is shorter than :min-frontage-length"
    (is (= 8.0 (ev "(frontage [(edge [[0 0] [8 0]] :street 60.0 :primary-front)
                               (edge [[0 100] [0 0]] :street 30.0 :front)])")))))

(deftest a-short-piece-on-the-line-of-the-group-is-frontage
  (testing "the edge detection divided the primary front at 40 ft"
    (is (= 44.0 (ev "(frontage [(edge [[0 0] [40 0]] :street 60.0 :primary-front)
                                (edge [[40 0] [44 0]] :street 61.0 :front)
                                (edge [[0 100] [0 0]] :street 30.0 :front)])"))))
  (testing "a mid-block lot"
    (is (= 50.0 (ev "(frontage [(edge [[0 0] [46 0]] :street 40.0 :front)
                                (edge [[46 0] [50 0]] :street 40.0 :front)
                                (lot-side [[50 0] [50 100]] :side)])"))))
  (testing "a diagonal piece at the corner is on neither street"
    (is (= 37.0 (ev "(frontage [(edge [[3 0] [40 0]] :street 60.0 :primary-front)
                                (edge [[0 3] [3 0]] :street 80.0 :front)
                                (edge [[0 100] [0 3]] :street 30.0 :front)])")))))

;; The corner lot has a 3 by 3 ft cut at the street corner. The building
;; projects 31.8 ft onto the cut, 30 ft onto the front and 15 ft onto the
;; side street. A probe from the cut crosses the intersection, so the cut
;; has the widest right-of-way.
(def ^:private cut-corner
  "[(edge [[3 0] [50 0]] :street 40.0 nil)
    (lot-side [[50 0] [50 100]] nil)
    (lot-side [[50 100] [0 100]] nil)
    (edge [[0 100] [0 3]] :street 30.0 nil)
    (edge [[0 3] [3 0]] :street 80.0 nil)]")

(deftest a-front-shorter-than-the-minimum-is-not-the-primary-front
  (testing "the front that the building faces most widely"
    (is (= 47.0 (ev (str "(primary :most-building-frontage " cut-corner ")")))))
  (testing "the front on the widest right-of-way"
    (is (= 47.0 (ev (str "(primary :widest-right-of-way " cut-corner ")")))))
  (testing "a collinear piece of the front"
    (is (= 40.0 (ev "(primary :widest-right-of-way
                              [(edge [[0 0] [40 0]] :street 40.0 nil)
                               (edge [[40 0] [44 0]] :street 41.0 nil)
                               (edge [[0 100] [0 0]] :street 30.0 nil)])"))))
  (testing "when each front is short, a short front is the primary front"
    (is (= 6.0 (ev "(primary :widest-right-of-way
                             [(edge [[0 0] [8 0]] :street 40.0 nil)
                              (edge [[0 6] [0 0]] :street 60.0 nil)])")))))

(deftest a-lot-on-a-narrow-street-gives-a-long-edge
  (testing "no edge qualifies, and a short cut has the widest right-of-way"
    (is (= 46.0 (ev "(frontage [(edge [[0 0] [46 0]] :street 15.0 :front)
                                (edge [[46 0] [49 3]] :street 40.0 :front)
                                (lot-side [[49 3] [50 100]] :side)])")))))

(deftest a-lot-with-no-street-edge-has-no-frontage
  (is (nil? (ev "(frontage [(lot-side [[0 0] [50 0]] :side)
                            (lot-side [[50 0] [50 100]] :side)])"))))

;; The street in front is 60 wide and the street at the left 30 wide, thus
;; the front is the primary front. Parcels are at the right and at the
;; rear.
(deftest analyze-parcel-writes-the-lot-frontage
  (testing "a corner lot: the front only, and the two streets"
    (is (= [50.0 150.0]
           (vec (ev "(analyzed [(rect 50 0 50 100) (rect 0 100 50 100)
                                (rect -100 -160 300 100) (rect -130 0 100 100)])")))))
  (testing "a mid-block lot: the two values agree"
    (is (= [50.0 50.0]
           (vec (ev "(analyzed [(rect 50 0 50 100) (rect 0 100 50 100)
                                (rect -100 -160 300 100) (rect -50 0 50 100)])"))))))

(deftest flatten-row-keeps-the-lot-frontage
  (is (= 50.0 (ev "(:lot-frontage (parcel/flatten-row {:lot-frontage 50.0}))"))))

#?(:cljs (-> (init_wasmts_BANG_)
             (.then (fn [_] (ds/init-arquero!)))
             (.then (fn [_] (run/load-module parcel)))
             (.then (fn [_] (run_tests_and_exit_BANG_ "cg.parcel-lot-frontage-test")))))
