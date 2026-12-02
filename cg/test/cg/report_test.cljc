;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg.report-test
  "Tests for the study-area report ops (cg.dataset summarize /
   block-presence) and their serializable spec grammar."
  #?(:clj (:require [cg.dataset :as ds :refer [summarize]]
                    [cg.run :as run]
                    [cg.macros :refer [table->]]
                    [cg.test-runner :refer [after]]
                    [clojure.edn :as edn]
                    [clojure.test :refer [deftest is]])
     :cljs (:require [cljs.test :refer [deftest is]]
                     ["../../src/cg/dataset.mjs" :as ds]
                     ["../../src/cg/run.mjs" :as run]
                     ["./wasmts_setup.mjs" :refer [init_wasmts_BANG_]]
                     ["./test_runner.mjs" :refer [run_tests_and_exit_BANG_ after]])))

#?(:clj (set! *warn-on-reflection* true))

(def rows
  "Synthetic study-area rows: two districts, three blocks, one row with
   no district (filtered by :where), one 0-unit row (non-residential)."
  [{:d :rs-2 :units 1 :block "A" :zone "R1-A"}
   {:d :rs-2 :units 1 :block "A" :zone "R1-A"}
   {:d :rs-2 :units 2 :block "A" :zone "R1-B"}
   {:d :rs-2 :units 3 :block "B" :zone "R2-A"}
   {:d :rs-3 :units 2 :block "B" :zone "R1-A"}
   {:d :rs-3 :units 5 :block "C" :zone "R3-A"}
   {:d :rs-3 :units 9 :block "C" :zone "MX"}
   {:d nil   :units 4 :block "C" :zone "R1-A"}
   {:d :rs-3 :units 0 :block "C" :zone "R1-A"}])

(def residential-where
  [{:col :d :present true}
   {:col :units :positive-number true}])

(def family-buckets
  [{:label "1"   :eq 1}
   {:label "2"   :eq 2}
   {:label "3"   :eq 3}
   {:label "4-6" :range [4 6]}
   {:label "7+"  :gte 7}])

(deftest summarize-by-parcels
  (let [res (ds/summarize rows {:value :units :as-int true
                                :weight :rows
                                :scope :d :scopes [:rs-2 :rs-3]
                                :where residential-where
                                :buckets family-buckets})
        [all rd2 rd3] res]
    (is (= 3 (count res)))
    (is (= "ALL" (:label all)))
    (is (= 7 (:total all)) "7 residential rows (nil-district + 0-unit excluded)")
    (is (= [2 2 1 1 1] (mapv :n (:cells all))))
    (is (= 4 (:total rd2)))
    (is (= "rs-2" (:label rd2)))
    (is (= [2 1 1 0 0] (mapv :n (:cells rd2))))
    (is (= 3 (:total rd3)))
    (is (= [0 1 0 1 1] (mapv :n (:cells rd3))))
    (is (= 50.0 (:pct (first (:cells rd2)))))
    (is (= 0.0 (:pct (nth (:cells rd2) 3)))
        "an empty bucket in a non-empty tally reads 0.0, not nil")))

(deftest summarize-by-units
  (let [[all] (ds/summarize rows {:value :units :as-int true
                                  :weight :value
                                  :scope :d :scopes [:rs-2 :rs-3]
                                  :where residential-where
                                  :buckets family-buckets})]
    (is (= 23 (:total all)) "1+1+2+3+2+5+9")
    (is (= [2 4 3 5 9] (mapv :n (:cells all))))))

(deftest summarize-unscoped-and-prefix-where
  (let [t (ds/summarize rows {:value :units :as-int true
                              :weight :rows
                              :where (conj residential-where
                                           {:col :zone :prefix "R1"})
                              :buckets [{:label "1-unit" :eq 1}
                                        {:label "2+ unit" :gte 2}]})]
    (is (= 4 (:total t)) "the residential rows of an R1 zone")
    (is (= [2 2] (mapv :n (:cells t))))))

(deftest summarize-where-takes-a-list-and-bounds
  (let [t (ds/summarize rows {:value :units
                              :where [{:col :zone :in ["R1-A" "R2-A"]}
                                      {:col :units :gt 0 :lte 3}]
                              :buckets [{:label "1" :eq 1} {:label "2-3" :gt 1 :lt 4}]})]
    (is (= 4 (:total t)) "the rows of R1-A or R2-A with 1 to 3 units")
    (is (= [2 2] (mapv :n (:cells t))))))

(deftest median-of-numbers
  (is (= 3.0 (ds/median [5.0 1.0 3.0])))
  (is (= 2.5 (ds/median [4.0 1.0 2.0 3.0])))
  (is (nil? (ds/median []))))

;; In [1 2 4 8] the position is q times 3: 0.25 is at 0.75, between 1 and
;; 2, and 0.75 is at 2.25, between 4 and 8.
(deftest quantile-interpolates-between-the-nearest-ranks
  (let [xs [8 1 4 2]]
    (is (== 1 (ds/quantile xs 0)))
    (is (== 3.0 (ds/quantile xs 0.5)))
    (is (== (ds/median xs) (ds/quantile xs 0.5)))
    (is (== 1.75 (ds/quantile xs 0.25)))
    (is (== 5.0 (ds/quantile xs 0.75)))
    (is (== 8 (ds/quantile xs 1)))
    (is (== 5 (ds/quantile [5] 0.9)))
    (is (nil? (ds/quantile [] 0.5)))
    (is (= :threw (try (ds/quantile xs 1.5) :no
                       (catch #?(:clj Exception :cljs :default) _ :threw))))))

(deftest markdown-table-gives-a-row-for-each-row
  (is (= (str "| scope | total | 1 |\n"
              "| --- | --- | --- |\n"
              "| ALL | 3 | 2 (67%) |\n"
              "| a\\|b | c d |  |")
         (ds/markdown-table {:columns ["scope" "total" "1"]
                             :rows    [["ALL" "3" "2 (67%)"] ["a|b" "c\nd" nil]]}))))

(deftest thousands-puts-a-comma-between-each-group-of-three-digits
  (is (= ["0" "999" "1,000" "39,472" "1,234,567" "-1,234" "-999" "1,000"]
         (mapv ds/thousands [0 999 1000.4 39472 1234567 -1234 -999.4 999.5]))))

(def ^:private stats-spec
  {:value :units
   :scope :d :scopes [:rs-2 :rs-3]
   :where [{:col :d :present true}]
   :buckets [{:label "none" :eq 0} {:label "some" :gt 0}]
   :stats {:of {:gt 0} :fns [:median :mean :max]}})

(deftest summarize-stats-cover-the-values-of-each-tally
  (let [[all rd2 rd3] (ds/summarize rows stats-spec)]
    (is (= {:n 4 :median 1.5 :mean 1.75 :max 3} (:stats rd2)))
    (is (= 3 (:n (:stats rd3))) "the row of 0 units is not over 0")
    (is (= 5 (:median (:stats rd3))))
    (is (= [7 2 9] [(:n (:stats all)) (:median (:stats all)) (:max (:stats all))]))))

(deftest report-table-shows-the-stats
  (let [t (ds/report-table (ds/summarize rows stats-spec) {:title "units"})]
    (is (= ["scope" "total" "none" "some" "n" "median" "mean" "max"] (:columns t)))
    (is (= ["ALL" "8" "1 (13%)" "7 (88%)" "7" "2" "3.29" "9"] (first (:rows t))))
    (is (= ["rs-2" "4" "0 (0%)" "4 (100%)" "4" "1.5" "1.75" "3"] (second (:rows t))))))

(deftest block-presence-counts-the-blocks
  (let [spec {:group :block :class :d :classes [:rs-2 :rs-3]
              :value :units :as-int true
              :where residential-where
              :rows [{:label "all single-family" :all {:eq 1}}
                     {:label "has >=1 two-family" :any {:eq 2}}
                     {:label "has >=2 two-family" :count {:eq 2} :min 2}
                     {:label "has >=1 7+" :any {:gte 7}}]}
        pt (ds/block-presence rows spec)]
    ;; Block B ties rs-2 and rs-3, and the winner of a tie can change from
    ;; platform to platform. Thus the test asserts only the total.
    (is (= 4 (count (:rows pt))))
    (is (= 3 (reduce + (vals (:counts pt)))))
    (let [row1 (first (:rows pt))]
      (is (= "all single-family" (:label row1)))
      (is (every? (fn [c] (contains? (:cells row1) c)) [:rs-2 :rs-3])))))

(deftest presence-count-min-semantics
  (let [pt (ds/block-presence
            [{:d :rs-2 :units 2 :block "A"}
             {:d :rs-2 :units 2 :block "A"}
             {:d :rs-2 :units 2 :block "B"}]
            {:group :block :class :d :classes [:rs-2]
             :value :units
             :rows [{:label ">=2 two-family" :count {:eq 2} :min 2}]})]
    (is (= {:rs-2 2} (:counts pt)))
    (is (= 1 (get-in pt [:rows 0 :cells :rs-2 :n]))
        "only block A has two 2-unit rows")))

(def ^:private flow-spec
  "{:value :units :as-int true
    :weight :rows
    :scope :d :scopes [:rs-2 :rs-3]
    :where [{:col :d :present true}
            {:col :units :positive-number true}]
    :buckets [{:label \"1\"   :eq 1}
              {:label \"2\"   :eq 2}
              {:label \"3\"   :eq 3}
              {:label \"4-6\" :range [4 6]}
              {:label \"7+\"  :gte 7}]}")

(deftest summarize-runs-in-a-table-flow
  (let [direct (ds/summarize rows (run/eval-cg flow-spec))
        model (run/eval-cg (str "(require '[cg.macros :refer [table->]])"
                                " (table-> :rows (summarize " flow-spec "))"))]
    (after (run/run-model model {:rows (ds/->dataset rows)} {:timeout-ms 60000})
           (fn [via-flow]
             (is (= (mapv :total direct) (mapv :total via-flow)))
             (is (= (mapv :cells direct) (mapv :cells via-flow)))))))

#?(:clj
   (deftest summarize-model-is-serializable
     (let [model (table-> :rows (summarize {:value :units
                                            :buckets [{:label "1" :eq 1}]}))
           printed (pr-str model)]
       (is (= model (edn/read-string printed)) "a fn in the model prints as #object, which EDN cannot read"))))

#?(:cljs (-> (init_wasmts_BANG_)
             (.then (fn [_] (ds/init-arquero!)))
             (.then (fn [_] (run_tests_and_exit_BANG_ "cg.report-test")))))
