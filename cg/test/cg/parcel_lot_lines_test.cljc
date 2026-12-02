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
  "{:min-front-street-width 20.0 :corner-max-angle-deg 135.0
    :pointed-lot-max-angle-deg 80.0 :pointed-lot-min-rear-length 10.0
    :construct-imaginary-rear? true :primary-front-selector :widest-right-of-way
    :min-frontage-length 10.0 :vertex-tolerance 1.0e-3
    :pointed-rear-step 0.5 :pointed-rear-max 500 :fallback-rear false}")

(def ^:private scene
  (str "(require '[cg.parcel :as parcel] '[cg.feature :as f] '[cg.geo :as geo])
        (let [base     " base-thresholds "
              edge     (fn [coords abutting width]
                         {:edge (f/linestring coords) :abutting abutting
                          :right-of-way-width width})]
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

#?(:cljs (-> (init_wasmts_BANG_)
             (.then (fn [_] (ds/init-arquero!)))
             (.then (fn [_] (run/load-module parcel)))
             (.then (fn [_] (run_tests_and_exit_BANG_ "cg.parcel-lot-lines-test")))))
