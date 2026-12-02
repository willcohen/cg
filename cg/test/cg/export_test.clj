;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg.export-test
  "cg.export/column-order: the order of the export columns, from a spec.
   cg.export/export-rows! writes a GeoPackage and a CSV."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [cg.io :as cio]
            [cg.run :as run]))

(set! *warn-on-reflection* true)

(use-fixtures :once
  (fn [t]
    (run/load-module "src/cg/export.cg")
    (t)))

(defn- column-order [cols spec]
  ((deref (run/eval-cg "#'cg.export/column-order")) cols spec))

(def ^:private new-columns {:any [{:prefix "new_"} {:suffix "_new"}]})

(def ^:private spec
  {:ordered [["id" "name"] ["area"]]
   :groups  [{:prefix "actual_"}
             {:contains "conformity" :not new-columns}
             new-columns]})

(deftest column-order-follows-its-spec
  (testing "the listed names come first, in their lists' order"
    (is (= ["id" "name" "area" :geometry]
           (column-order [:geometry "area" "name" "id"] spec))))
  (testing "the first group that matches wins, and :not keeps a new column
            out of the conformity group"
    (is (= ["actual_width" "lot_conformity" "conformity_new" "new_district"
            "zoning" :geometry]
           (column-order ["zoning" "new_district" "conformity_new" :geometry
                          "lot_conformity" "actual_width"]
                         spec))))
  (testing "each key of a rule must hold"
    (is (= ["a_base" "a_other" "zz_base"]
           (column-order ["zz_base" "a_other" "a_base"]
                         {:groups [{:prefix "a" :suffix "_base"}]})))))

(defn- temp-prefix []
  (str (java.nio.file.Files/createTempDirectory
        "cg-export-test" (make-array java.nio.file.attribute.FileAttribute 0))
       "/lots"))

(defn- exported
  "[result rows-read-back csv-header] of export-rows! on two point rows
   with the fids `fid-a` and `fid-b`."
  [fid-a fid-b]
  (let [prefix (temp-prefix)
        result (run/eval-cg
                (str "(require '[cg.export :as export] '[cg.feature :as f])
                      (export/export-rows! [{:fid " fid-a " :id \"a\" :indexed-id 7 :geometry (f/point 0.0 0.0)}
                                            {:fid " fid-b " :id \"b\" :indexed-id 8 :geometry (f/point 1.0 1.0)}]
                                           " (pr-str prefix) " \"lots\" {:ordered [[\"id\"]] :groups []})"))]
    [result
     (:rows (cio/load-source (str prefix ".gpkg")))
     (with-open [r (io/reader (str prefix ".csv"))] (first (line-seq r)))]))

;; cg.io/load-source gives each row the :fid of its file, therefore the rows
;; of two files can have the same :fid.
(deftest rows-of-two-reads-with-one-fid-export
  (let [[result rows header] (exported 1 1)]
    (is (= 2 (:rows result)))
    (is (= ["a" "b"] (sort (map #(get % "id") rows))))
    (is (= "id" header) "no fid and no indexed-id")))

(deftest rows-of-one-read-keep-their-fid
  (let [[_ rows header] (exported 4 9)]
    (is (= ["a" "b"] (sort (map #(get % "id") rows))))
    (is (= "id,fid" header))))
