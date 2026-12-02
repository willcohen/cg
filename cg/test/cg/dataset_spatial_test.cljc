;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg.dataset-spatial-test
  "The spatial helpers of cg.dataset that parcel.cg and zoning.cg call, on
   both runtimes: the zoning chain runs on the JS runtime too."
  #?(:clj (:require [clojure.test :refer [deftest is testing]]
                    [cg.dataset :as ds]
                    [cg.feature :as feature]
                    [cg.geo :as geo])
     :cljs (:require [cljs.test :refer [deftest is testing]]
                     ["../../src/cg/dataset.mjs" :as ds]
                     ["../../src/cg/feature.mjs" :as feature]
                     ["../../src/cg/geo.mjs" :as geo]
                     ["./wasmts_setup.mjs" :refer [init_wasmts_BANG_]]
                     ["./test_runner.mjs" :refer [run_tests_and_exit_BANG_]])))

#?(:clj (set! *warn-on-reflection* true))

(defn- square [x0 side]
  (feature/polygon [[x0 0] [(+ x0 side) 0] [(+ x0 side) side] [x0 side] [x0 0]]))

(defn- two-squares []
  (ds/maps->dataset [{:id 1 :geometry (square 0 10)}
                     {:id 2 :geometry (square 100 10)}]))

(defn- ids [d]
  (mapv (fn [r] (get r :id)) (ds/rows d :as-maps)))

(deftest select-intersects-keeps-the-rows-that-intersect
  (is (= [1] (ids (ds/select-intersects (two-squares) (feature/point 5 5))))))

(defn- indexed-squares []
  (ds/add-spatial-index (two-squares)))

;; Each index is in the metadata of its dataset, so no store keeps it after
;; the dataset goes.
(deftest a-dataset-holds-its-index
  (let [e (first (:spatial (ds/fd-meta (indexed-squares))))]
    (is (= :geometry (:geometry-column e)))
    (is (some? (:tree e)))))

(deftest a-select-with-no-index-skips-a-row-with-no-geometry
  (let [d (ds/maps->dataset [{:id 1 :geometry (square 0 10)} {:id 2 :geometry nil}])]
    (is (= [1] (ids (ds/select-intersects d (feature/point 5 5)))))
    (is (= [1] (ids (ds/select-contains d (feature/point 5 5)))))
    (is (= [1] (ids (ds/select-within d (feature/polygon [[-5 -5] [50 -5] [50 50] [-5 50] [-5 -5]])))))))

(deftest a-select-with-no-hit-keeps-the-columns
  (doseq [d [(two-squares) (indexed-squares)]]
    (let [r (ds/select-intersects d (feature/point 500 500))]
      (is (= 0 (ds/row-count r)))
      (is (= (count (ds/column-names d)) (count (ds/column-names r)))))))

(deftest concat-takes-indexed-datasets
  (is (= [1 2 1 2] (ids (ds/concat (indexed-squares) (indexed-squares))))))

(deftest a-new-geometry-column-drops-its-index
  (let [far (fn [gs] (mapv (fn [_] (square 1000 10)) gs))]
    (doseq [[label d] [["update-column" (ds/update-column (indexed-squares) :geometry far)]
                       ["add-or-update-column" (ds/add-or-update-column (indexed-squares) :geometry (far [1 2]))]]]
      (testing label
        (is (= [1 2] (ids (ds/select-intersects d (feature/point 1005 5)))))
        (is (false? (ds/has-spatial-index? d)))))))

(deftest query-spatial-index-gives-the-payloads-whose-envelopes-meet
  (let [envelope-of #(geo/geometry-get-envelope-internal (feature/point % 5))]
    (is (= 1 (count (ds/query-spatial-index (indexed-squares) (envelope-of 5) :geometry))))
    (is (= 0 (count (ds/query-spatial-index (indexed-squares) (envelope-of 50) :geometry))))))

(deftest index-candidates-fn-gives-the-index-payloads-near-a-geometry
  (testing "the candidates of a point in the first square: one payload, as on the JVM"
    (let [candidates-of (ds/index-candidates-fn (indexed-squares) :geometry)
          hits (vec (candidates-of (feature/point 5 5)))]
      (is (= 1 (count hits)))
      (is (true? (geo/intersects? (:prepared-geometry (first hits)) (feature/point 5 5)))
          "a predicate on :prepared-geometry answers for the indexed geometry")
      (is (= 100.0 (geo/area (geo/prepared-geometry-get-geometry (:prepared-geometry (first hits)))))
          ":prepared-geometry is a prepared geometry, as on the JVM")
      (is (some? (:indexed-id (first hits))) "the payload names the row")))
  (testing "no index, no closure (the JVM gives nil and callers scan)"
    (is (nil? (ds/index-candidates-fn (two-squares) :geometry)))))

;; The JS runtime keeps the prepared geometries of the 2048 candidates used
;; last. A row of 2100 squares makes the first one leave that cache.
(defn- probe-square [candidates-of i]
  (let [p    (feature/point (+ 5 (* 20 i)) 5)
        hits (vec (candidates-of p))]
    (and (= 1 (count hits))
         (true? (geo/intersects? (:prepared-geometry (first hits)) p)))))

(deftest index-candidates-fn-answers-for-a-candidate-it-prepared-long-ago
  (let [n             2100
        d             (ds/add-spatial-index
                       (ds/maps->dataset (mapv (fn [i] {:id i :geometry (square (* 20 i) 10)})
                                               (range n))))
        candidates-of (ds/index-candidates-fn d :geometry)]
    (is (every? (fn [i] (probe-square candidates-of i)) (range n))
        "each square is the one candidate of a point in it")
    (is (probe-square candidates-of 0) "the first square, prepared again")
    (is (probe-square candidates-of (dec n)) "the last square")))

(deftest the-prepared-geometry-operations-that-parcel-cg-applies
  (let [pg (geo/prepared-geometry-factory-prepare (square 0 10))]
    (is (true? (geo/prepared-geometry-intersects pg (feature/point 5 5))))
    (is (false? (geo/prepared-geometry-intersects pg (feature/point 50 50))))
    (is (true? (geo/intersects? pg (feature/point 5 5)))
        "geo/intersects? with a prepared receiver, as the JVM reaches it by reflection")
    (is (true? (geo/contains? pg (feature/point 5 5))))
    (is (= 100.0 (geo/area (geo/prepared-geometry-get-geometry pg))))))

(deftest intersects-any?-with-and-without-an-index
  (is (true? (ds/intersects-any? (indexed-squares) (feature/point 5 5))))
  (is (false? (ds/intersects-any? (indexed-squares) (feature/point 50 50))))
  (is (true? (ds/intersects-any? (two-squares) (feature/point 105 5)))
      "with no index, a scan of the rows"))

(defn- small-square []
  (feature/polygon [[2 2] [4 2] [4 4] [2 4] [2 2]]))

(defn- nested-squares []
  (ds/maps->dataset [{:id "big" :geometry (square 0 10)}
                     {:id "small" :geometry (small-square)}]))

(deftest select-contains-and-select-within-test-the-row-against-the-query
  (doseq [[label d] [["no index" (nested-squares)]
                     ["index" (ds/add-spatial-index (nested-squares))]]]
    (testing label
      (is (= ["small"] (ids (ds/select-within d (small-square)))))
      (is (= ["big" "small"] (ids (ds/select-within d (square 0 10)))))
      (is (= ["big" "small"] (ids (ds/select-contains d (small-square)))))
      (is (= ["big"] (ids (ds/select-contains d (square 0 10))))))))

;; :footprint holds the squares of :geometry in the opposite order, so a
;; point in the first square selects row 1 by :geometry and row 2 by
;; :footprint.
(defn- swapped-squares []
  (ds/maps->dataset [{:id 1 :geometry (square 0 10) :footprint (square 100 10)}
                     {:id 2 :geometry (square 100 10) :footprint (square 0 10)}]))

(deftest has-spatial-index?-with-one-argument-reads-the-geometry-column
  (is (false? (ds/has-spatial-index? (two-squares))))
  (is (true? (ds/has-spatial-index? (indexed-squares))))
  (is (false? (ds/has-spatial-index? (ds/add-spatial-index (swapped-squares) :footprint)))
      "an index on another column only"))

(deftest two-indexed-geometry-columns
  (let [d (-> (swapped-squares)
              (ds/add-spatial-index :geometry :geometry-id)
              (ds/add-spatial-index :footprint :footprint-id))]
    (is (= [1] (ids (ds/select-intersects d (feature/point 5 5) :geometry))))
    (is (= [2] (ids (ds/select-intersects d (feature/point 5 5) :footprint)))
        "the select uses the index of its own column")
    (is (true? (ds/has-spatial-index? d)))
    #?(:clj (is (thrown-with-msg? clojure.lang.ExceptionInfo #"more than one spatial index"
                                  (ds/get-spatial-index d))
                "the 1-arity cannot choose an index"))
    (is (re-find #"uses the id column geometry-id"
                 (str (try (ds/add-spatial-index d :footprint :geometry-id) nil
                           (catch #?(:clj Exception :cljs :default) e (ex-message e)))))
        "a second index cannot take the ids of another index")
    (let [m (ds/map-geometry d identity {:geometry-column :footprint})]
      (is (= [2] (ids (ds/select-intersects m (feature/point 5 5) :footprint))))
      (is (true? (ds/has-spatial-index? m :footprint)) "the index is built again")
      (is (true? (ds/has-spatial-index? m :geometry)) "the index of the other column stays")
      #?(:clj (is (= :footprint-id (:indexed-id-column (ds/get-spatial-index m :footprint)))
                  "the new index keeps the id column of the old one")))))

(deftest map-geometry-on-an-indexed-dataset
  (let [moved (ds/map-geometry (indexed-squares) (fn [_] (square 1000 10)))]
    (is (= [1 2] (ids moved)))
    (is (true? (ds/intersects-any? moved (feature/point 1005 5)))
        "the new geometries answer")
    (is (false? (ds/intersects-any? moved (feature/point 5 5)))
        "the index of the old geometries does not answer")
    (is (true? (ds/has-spatial-index? moved)) "the index is built again")))


(deftest one-scalar-property-is-a-flat-property
  (let [p (feature/point 1 2)]
    (is (= {:area 3} (feature/properties {:geometry p :area 3})))
    (is (= {:name "Main St"} (feature/properties {:geometry p :name "Main St"})))))

#?(:cljs (-> (init_wasmts_BANG_)
             (.then (fn [_] (ds/init-arquero!)))
             (.then (fn [_] (run_tests_and_exit_BANG_ "cg.dataset-spatial-test")))))
