;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg.twkb-test
  "TWKB and its base64 text, through .cg code on both runtimes. Each
   expected text is a literal, therefore the two runtimes give the same
   bytes."
  #?(:clj (:require [clojure.test :refer [deftest is]]
                    [cg.run :as run])
     :cljs (:require [cljs.test :refer [deftest is]]
                     ["../../src/cg/run.mjs" :as run]
                     ["./wasmts_setup.mjs" :refer [init_wasmts_BANG_]]
                     ["./test_runner.mjs" :refer [run_tests_and_exit_BANG_]])))

#?(:clj (set! *warn-on-reflection* true))

(defn- ev [expr]
  (run/eval-cg (str "(require '[cg.twkb :as twkb] '[cg.feature :as f] '[cg.geo :as geo])\n" expr)))

;; The header byte holds the type 1 and the precision 0, then no metadata,
;; then x 1 and y 2 as zigzag varints, 2 and 4.
(deftest a-point-has-the-bytes-of-the-format
  (is (= [[1 0 2 4] "AQACBA=="]
         (ev "(let [p (f/point 1 2)] [(twkb/encode p 0) (twkb/->text p 0)])"))))

;; The header byte holds the type 2 and the zigzag of the precision 1, 2,
;; times 16. A coordinate of 200.5 at precision 1 is 2005, and its zigzag
;; 4010 is a varint of 2 bytes, 42 + 128 and 31.
(deftest a-large-coordinate-takes-more-bytes
  (is (= [34 0 2 170 31 0 0 2]
         (ev "(twkb/encode (f/linestring [[200.5 0] [200.5 0.1]]) 1)"))))

(def ^:private shapes
  "(let [ring (fn [x y w h] [[x y] [(+ x w) y] [(+ x w) (+ y h)] [x (+ y h)] [x y]])
         holed (f/polygon (ring 0 0 10 10) [(ring 2 2 3 3)])
         multi (f/multi-polygon [(f/polygon (ring 0 0 1 1)) (f/polygon (ring 5.25 5 2 2))])]
     [holed multi])")

(deftest a-polygon-with-a-hole-and-a-multipolygon-go-and-come-back
  (is (= ["IwACBQAAyAEAAMgBxwEAAMcBBSgoPAAAPDsAADs="
          "JgACAQUAABQAABQTAAATAQVqZCgAACgnAAAn"]
         (ev (str "(mapv #(twkb/->text % 1) " shapes ")"))))
  (is (= [true true]
         (ev (str "(mapv (fn [g] (let [b (twkb/<-text (twkb/->text g 2))]
                                   (and (= (geo/geometry-type g) (geo/geometry-type b))
                                        (= (geo/num-geometries g) (geo/num-geometries b))
                                        (= (mapv vec (geo/coordinates g)) (mapv vec (geo/coordinates b))))))
                         " shapes ")")))))

(deftest base64-goes-and-comes-back
  (is (= [[] [255] [1 2] [0 128 255] [7 8 9 10]]
         (ev "(mapv (comp twkb/unbase64 twkb/base64) [[] [255] [1 2] [0 128 255] [7 8 9 10]])"))))

#?(:cljs (-> (init_wasmts_BANG_)
             (.then (fn [_] (run_tests_and_exit_BANG_ "cg.twkb-test")))))
