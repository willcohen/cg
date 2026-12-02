;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg.parcel-lot-lines-test
  "The lot lines and the setbacks of a code that has no fallback rear
   (:fallback-rear false) and a rule for walls not parallel to their lot
   lines, on both runtimes. Each number is made up."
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
    :split-min-coarse 6.0 :pointed-rear-step 0.5 :pointed-rear-max 500
    :fallback-rear false}")

(def ^:private scene
  (str "(require '[cg.parcel :as parcel] '[cg.feature :as f] '[cg.geo :as geo]
                 '[cg.math :as math] '[cg.dataset :as ds])
        (let [base     " base-thresholds "
              edge     (fn [coords abutting width]
                         {:edge (f/linestring coords) :abutting abutting
                          :right-of-way-width width})
              rect     (fn [x y w d]
                         (f/polygon [[x y] [(+ x w) y] [(+ x w) (+ y d)] [x (+ y d)] [x y]]))
              indexed  (fn [rows] (ds/add-spatial-index (ds/->dataset rows)))]
          "))

(defn- ev [expr]
  (run/eval-cg (str scene expr ")")))

;; Neither side of the triangle is a rear lot line, because each touches the
;; front. The sides meet at 43.6 degrees, and the rear is the imaginary line
;; where the lot is 10 ft wide.
(deftest a-pointed-lot-has-the-imaginary-rear
  (is (= [[:front :side :side] [15.0 25.0 37.5]]
         (ev "(let [lot   (f/polygon [[0 0] [40 0] [20 50] [0 0]])
                    typed (parcel/assign-edge-types
                           lot [(edge [[0 0] [40 0]] :street 40.0)
                                (edge [[40 0] [20 50]] :lot nil)
                                (edge [[20 50] [0 0]] :lot nil)]
                           :mid-block base nil)
                    rear  (parcel/pointed-lot-imaginary-rear lot typed :mid-block base)
                    cs    (when rear (geo/coordinates (:edge rear)))]
                [(mapv :edge-type typed)
                 (when cs [(apply min (map first cs)) (apply max (map first cs))
                           (second (first cs))])])"))))

;; Without :fallback-rear, one side of the same triangle is the rear.
(deftest without-the-key-a-side-is-the-fallback-rear
  (is (= [1 :fallback]
         (ev "(let [typed (parcel/assign-edge-types
                           (f/polygon [[0 0] [40 0] [20 50] [0 0]])
                           [(edge [[0 0] [40 0]] :street 40.0)
                            (edge [[40 0] [20 50]] :lot nil)
                            (edge [[20 50] [0 0]] :lot nil)]
                           :mid-block (dissoc base :fallback-rear) nil)
                    rears (filterv #(= :rear (:edge-type %)) typed)]
                [(count rears) (:rear-source (first rears))])"))))

;; The lot is 50 by 100, with the front at y 0. The rear wall of the building
;; is at an angle to the rear line, and each other wall is parallel to a
;; lot line. The order of the result is front, right, rear, left.
(def ^:private wall-setbacks
  "(fn [rear-y]
     (mapv #(/ (math/round (* 1000.0 %)) 1000.0)
           (parcel/wall-setbacks
            [{:edge (f/linestring [[0 0] [50 0]])} {:edge (f/linestring [[50 0] [50 100]])}
             {:edge (f/linestring [[50 100] [0 100]])} {:edge (f/linestring [[0 100] [0 0]])}]
            (f/polygon [[15 60] [35 60] [35 92] [15 rear-y] [15 60]])
            0.75 5.0 5.0)))")

(deftest an-angled-wall-meets-the-yard-by-its-average-and-three-quarters
  (is (= [60.0 15.0 9.0 15.0] (ev (str "(" wall-setbacks " 90)")))
      "8 to 10 ft from the rear: the average of 9 ft")
  (is (= [60.0 15.0 10.667 15.0] (ev (str "(" wall-setbacks " 86)")))
      "8 to 14 ft: the average is 11 ft, and 8 ft is 3/4 of 10.667 ft")
  (is (= [60.0 15.0 8.0 15.0] (ev (str "(" wall-setbacks " 91)")))
      "8 to 9 ft is 2.9 degrees from parallel, under the tolerance of 5"))

;; A corner lot at the origin, 50 by 100, with a street at the bottom (the
;; center line at y -30) and a street at the left (x -15). The building
;; faces the bottom street most widely, and the address is on the left
;; street. Parcels are at the right, at the rear, and across each street.
(deftest the-primary-front-is-on-the-street-of-the-address
  (is (= ["Oak Ave" 100.0]
         (ev "(let [lot-row {:geometry (rect 0 0 50 100) :id \"lot-1\" :street \"OAK AVE\"}
                    others  [(rect 50 0 50 100) (rect 0 100 50 100)
                             (rect -100 -160 300 100) (rect -130 0 100 100)]
                    r (persistent!
                       (parcel/analyze-parcel
                        (transient lot-row)
                        (indexed (into [lot-row] (map-indexed (fn [i g] {:geometry g :id (str \"n-\" i)})
                                                              others)))
                        (indexed [{:geometry (rect 10 10 30 15)}])
                        (indexed [{:geometry (f/linestring [[-100 -30] [200 -30]]) :street-name \"MAIN ST\"}
                                  {:geometry (f/linestring [[-15 -100] [-15 200]]) :street-name \"Oak Ave\"}])
                        {:schema {:parcel-id-keys [:id] :address-street-col :street}
                         :thresholds (assoc base :primary-front-selector :address-street
                                            :street-name-max-distance 100.0)}))
                    pf (first (filter #(= :primary-front (:edge-type %)) (:edges r)))]
                [(:street-name pf) (geo/length (:edge pf))])"))))

#?(:cljs (-> (init_wasmts_BANG_)
             (.then (fn [_] (ds/init-arquero!)))
             (.then (fn [_] (run/load-module parcel)))
             (.then (fn [_] (run_tests_and_exit_BANG_ "cg.parcel-lot-lines-test")))))
