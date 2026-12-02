;; Copyright (c) 2025, 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg.run-test
  "Tests for Flow Graph execution engine (cg.run).

   The basic run-model tests -- a source operation, a source with a transform,
   and a data binding -- are in cg.run-exec-test, which runs on both runtimes."
  #?(:clj (:require [clojure.test :refer [deftest is testing]]
                    [clojure.string :as str]
                    [cg.run :as run]
                    [cg.feature :as f]
                    [cg.geo :as geo]
                    [cg.dataset :as dataset]
                    [cg.trace :as trace]
                    [cg.macros :refer [table->]]
                    [cg.test-runner :refer [after collect-events error-message poll]]
                    [sci.core :as sci]
                    [tech.v3.dataset :as ds])
     :cljs (:require [cljs.test :refer [deftest is testing]]
                     ["../../src/cg/run.mjs" :as run]
                     ["../../src/cg/feature.mjs" :as f]
                     ["../../src/cg/geo.mjs" :as geo]
                     ["../../src/cg/dataset.mjs" :as dataset]
                     ["../../src/cg/parser/core.mjs" :as parser]
                     ["./wasmts_setup.mjs" :refer [init_wasmts_BANG_]]
                     ["./test_runner.mjs" :refer [run_tests_and_exit_BANG_ after error-message]]))
  #?(:clj (:import [org.locationtech.jts.geom Geometry TopologyException])))

#?(:clj (set! *warn-on-reflection* true))

;; A host defn with ^:op does not register itself. cg.run/eval-cg registers
;; the ops of .cg code. A test that defines an op in Clojure registers it,
;; before a table-> form names it as a rung.
#?(:clj
   (defn- register-op! [v]
     (run/register-op! (str (:ns (meta v))) (run/var-op-decl v) @v)))

;; Composition model fixtures: a row op that the table op runs over each
;; row, and the table op, whose body is the model.
#?(:clj
   (defn ^:op rc-incr
     {:row-reads #{:n} :row-writes #{:doubled}}
     [^:row parcel-row]
     (assoc! parcel-row :doubled (* 2 (:n parcel-row)))))
#?(:clj (register-op! #'rc-incr))

#?(:clj
   (defn ^:op rc-analyze [^:table rows]
     (table-> :rows (rc-incr))))
#?(:clj (register-op! #'rc-analyze))

;; model->flow fuses a per-row chain of 2 ops or more; only the fused
;; step tags each row's trace events with an :item-id.
#?(:clj
   (defn ^:op rc-incr-more
     {:row-reads #{:doubled} :row-writes #{:doubled}}
     [^:row parcel-row]
     (assoc! parcel-row :doubled (inc (:doubled parcel-row)))))
#?(:clj (register-op! #'rc-incr-more))

#?(:clj
   (defn ^:op rc-analyze-fused [^:table rows]
     (table-> :rows (rc-incr) (rc-incr-more))))
#?(:clj (register-op! #'rc-analyze-fused))

;; A per-row op slow enough that the idle compute workers each take a
;; chunk before one worker can drain the queue.
#?(:clj
   (defn ^:op rc-nap
     {:row-reads #{:doubled} :row-writes #{:napped}}
     [^:row parcel-row]
     (Thread/sleep 5)
     (assoc! parcel-row :napped (* 10 (:doubled parcel-row)))))
#?(:clj (register-op! #'rc-nap))

#?(:clj
   (defn ^:op rc-analyze-napped [^:table rows]
     (table-> :rows (rc-incr) (rc-incr-more) (rc-nap))))
#?(:clj (register-op! #'rc-analyze-napped))

(deftest run-component-runs-a-table-op-once-per-table
  ;; A table op body is a per-row table-> chain. run-component on one
  ;; table must run the body ONCE over the whole table (batched + fused
  ;; internally), not treat the table as a single row. The component is named
  ;; by its bare spelling (what the map node carries) and resolves through the
  ;; same bare-name fallback resolve-operation uses.
  (after (run/run-component "rc-analyze" {:rows (dataset/->dataset [{:n 1} {:n 2} {:n 3}])}
                            {:timeout-ms 30000})
         (fn [out]
           (is (= [2 4 6] (mapv :doubled (dataset/rows out :as-maps)))
               "the body ran per row over the whole table"))))

#?(:clj
   (defn- worker-busy-item-ids
     "The :item-id of each worker-busy-end event whose id is in `ids`. Polls until
   each id of `expected` is in, because recent-events drains the trace channel
   on another thread."
     [ids expected]
     (poll #(->> (trace/recent-events)
                 (filter (fn [e] (= "worker-busy-end" (:kind e))))
                 (keep :item-id)
                 (filter ids)
                 set)
           #(every? % expected)
           40)))

#?(:clj
   (deftest run-component-labels-trace-rows-by-row-id-keys
     ;; The fused per-row chain tags each row's worker-busy events with an
     ;; :item-id. run-model's :row-id-keys opt names the columns to read, in
     ;; order; the default is [:id].
     (testing ":row-id-keys picks the column for the trace :item-id"
       (let [sub (ds/->>dataset [{:n 1 :PID "rk-p1" :id "rk-i1"}
                                 {:n 2 :PID "rk-p2" :id "rk-i2"}])]
         (trace/clear-recent-events!)
         (run/run-component "rc-analyze-fused" {:rows sub}
                            {:timeout-ms 30000 :row-id-keys [:PID :id]})
         (is (= #{"rk-p1" "rk-p2"} (worker-busy-item-ids #{"rk-p1" "rk-p2" "rk-i1" "rk-i2"}
                                                         #{"rk-p1" "rk-p2"})))))
     (testing "with no :row-id-keys, the trace :item-id is :id"
       (let [sub (ds/->>dataset [{:n 1 :LOT_ID "rk-m3" :id "rk-i3"}])]
         (trace/clear-recent-events!)
         (run/run-component "rc-analyze-fused" {:rows sub} {:timeout-ms 30000})
         (is (= #{"rk-i3"} (worker-busy-item-ids #{"rk-m3" "rk-i3"} #{"rk-i3"})))))))

#?(:clj
   (defn- trace-events-of
     "The trace events of `kind` whose :item-id is in `ids`. Polls until one
   event for each id arrives, because recent-events drains the trace
   channel on another thread."
     [kind ids]
     (poll #(filterv (fn [e] (and (= kind (:kind e)) (contains? ids (:item-id e))))
                     (trace/recent-events))
           #(>= (count %) (count ids))
           60)))

#?(:clj
   (deftest fused-chain-runs-each-row-once-on-the-compute-pool
     ;; The fused step splits the rows into one chunk per compute worker and
     ;; runs the whole chain on each row. A downstream study depends on this
     ;; shape: one proc for a chain of rungs, its rows spread over the compute
     ;; workers.
     (let [n     64
           ids   (mapv #(str "fp-" %) (range n))
           sub   (ds/->>dataset (mapv (fn [i id] {:n i :id id}) (range n) ids))
           _     (trace/clear-recent-events!)
           out   (run/run-component "rc-analyze-napped" {:rows sub} {:timeout-ms 30000})
           rows  (dataset/rows out :as-maps)
           busy  (trace-events-of "worker-busy-start" (set ids))]
       (testing "the chain ran on every row, in the input order"
         (is (= ids (mapv :id rows)))
         (is (= (mapv #(* 10 (inc (* 2 %))) (range n)) (mapv :napped rows))))
       (testing "each row ran one time"
         (is (= n (count busy)))
         (is (= (set ids) (set (map :item-id busy)))))
       (testing "more than one compute worker took rows"
         (is (<= 2 (count (set (map :worker-id busy))))
             (pr-str (frequencies (map :worker-id busy)))))
       (testing "the fused chain gives the rows that one proc per op gives"
         (let [step (fn [model d] (run/run-model model {:input d} {:timeout-ms 30000}))
               ;; table-> reads the op names at macro time, so each step is
               ;; written out.
               one-by-one (->> sub
                               (step (table-> :input (rc-incr)))
                               (step (table-> :input (rc-incr-more)))
                               (step (table-> :input (rc-nap))))]
           (is (= (mapv #(select-keys % [:id :n :doubled :napped]) rows)
                  (mapv #(select-keys % [:id :n :doubled :napped])
                        (dataset/rows one-by-one :as-maps)))))))))

#?(:clj
   (defn ^:op rc-needs-valid-other
     {:row-reads #{:other} :row-writes #{:other-ok}}
     [^:row parcel-row]
     (if (.isValid ^Geometry (:other parcel-row))
       (assoc! parcel-row :other-ok true)
       (throw (TopologyException. "invalid :other")))))
#?(:clj (register-op! #'rc-needs-valid-other))

#?(:clj
   (defn ^:op rc-repair-fused [^:table rows]
     (table-> :rows (rc-incr) (rc-needs-valid-other))))
#?(:clj (register-op! #'rc-repair-fused))

#?(:clj
   (defn ^:op rc-repair-alone [^:table rows]
     (table-> :rows (rc-needs-valid-other))))
#?(:clj (register-op! #'rc-repair-alone))

#?(:clj
   (deftest topology-retry-repairs-the-declared-reads
     ;; On a TopologyException, apply-row-chain repairs the geometry keys that
     ;; the op declares in :row-reads, then retries the op one time. Here the
     ;; bad geometry is :other, not :geometry.
     (let [bowtie (f/polygon [[0 0] [10 10] [10 0] [0 10] [0 0]])
           sub    (ds/->>dataset [{:n 1 :id "tr-1" :other bowtie}])]
       (doseq [component ["rc-repair-fused" "rc-repair-alone"]]
         (testing component
           (let [row (first (dataset/rows (run/run-component component {:rows sub}
                                                             {:timeout-ms 30000})
                                          :as-maps))]
             (is (nil? (:error row)) (:error row))
             (is (true? (:other-ok row)))))))))

#?(:clj
   (defn ^:op rc-boom
     {:row-reads #{} :row-writes #{}}
     [^:row _parcel-row]
     (throw (ex-info "boom" {}))))
#?(:clj (register-op! #'rc-boom))

#?(:clj
   (deftest single-per-row-op-row-error-reads-row-id-keys
     ;; A per-row op that runs alone is a fused step of one op. Its row-error
     ;; event must use :row-id-keys too.
     (let [d      (ds/->>dataset [{:PID "rk-p9" :id "rk-i9"}])
           events (collect-events
                   #(run/run-model (table-> :input (rc-boom)) {:input d}
                                   {:timeout-ms 30000 :row-id-keys [:PID]}))]
       (is (some (fn [e] (and (= "row-error" (:kind e)) (= "rk-p9" (:row-id e)))) events)
           (pr-str (filterv #(= "row-error" (:kind %)) events))))))

(deftest filter-serializable-runs-in-table-flow
  ;; (filter :col :pred value) is the serializable form, distinct from the
  ;; fn-taking cg.dataset/filter.
  (let [d (dataset/->dataset [{:zone "a" :n 1} {:zone "b" :n 2} {:zone "c" :n 3}])
        model (run/eval-cg (str "(require '[cg.macros :refer [table->]])"
                                " (table-> :input (filter :zone :in [\"a\" \"b\"]))"))]
    (after (run/run-model model {:input d} {:timeout-ms 15000})
           (fn [out]
             (is (= 2 (dataset/row-count out)) "narrowed to the two matching rows")
             (is (= #{"a" "b"} (set (mapv :zone (dataset/rows out :as-maps))))
                 "kept exactly the :in rows")))))

#?(:clj
   (deftest map-over-groups-runs-each-chunk-and-preserves-keys
     ;; The over-groups executor emits per-group trace events, so the canvas can
     ;; light the map node per group. Each event carries the pid of the map node,
     ;; <model-name>__<node-id>.
     (let [d      (ds/->>dataset [{:zone "a" :n 1} {:zone "a" :n 2} {:zone "b" :n 3}])
           model  (table-> :input (group-by :zone) (map rc-analyze) (into {}))
           _      (trace/clear-recent-events!)
           out    (run/run-model model {:input d}
                                 {:timeout-ms 60000 :name "trace-test-flow"})
           mine?  (fn [e] (boolean (some-> (:pid e)
                                           (str/starts-with? "trace-test-flow__"))))
           ;; recent-events drains the trace channel asynchronously; poll until
           ;; the terminal map-groups-complete lands (it is put after every
           ;; per-group event, so its arrival means the per-group events are in).
           events (poll #(filterv mine? (trace/recent-events))
                        (fn [evs] (some #(= "map-groups-complete" (:kind %)) evs))
                        60)
           of-kind (fn [k] (filterv #(= k (:kind %)) events))]
       (is (map? out) "into demotes the groups container to a keyed map")
       (is (= #{"a" "b"} (set (keys out))) "one result per group, keyed by group")
       (is (= [2 4] (sort (mapv :doubled (dataset/rows (get out "a") :as-maps))))
           "group a's body doubled n per row")
       (is (= [6] (mapv :doubled (dataset/rows (get out "b") :as-maps)))
           "group b's body doubled n per row")
       (is (= 2 (count (of-kind "map-group-complete")))
           "one map-group-complete per group")
       (is (= #{"a" "b"} (set (map :group-key (of-kind "map-group-complete"))))
           "per-group events key by the group-by column value")
       (is (= 1 (count (of-kind "map-groups-start")))
           "one map-groups-start brackets the run")
       (is (= 1 (count (of-kind "map-groups-complete")))
           "one map-groups-complete brackets the run")
       (is (= 2 (:group-count (first (of-kind "map-groups-start"))))
           "map-groups-start reports the group count"))))

#?(:clj
   (deftest copied-dynamic-vars-keep-the-host-root
     ;; cg.dsl copies cg.run into SCI one time, when cg.dsl first loads. If
     ;; that load happens inside a host binding, the copy takes the bound
     ;; value; root-dynamic-vars! gives it the root again.
     (binding [run/*session-file* "bound.cg"
               run/*script-file* "script.cg"]
       (let [sci-ns (sci/create-ns 'cg.run)
             copied {'*session-file* (sci/copy-var run/*session-file* sci-ns)
                     '*script-file*  (sci/copy-var run/*script-file* sci-ns)}]
         (is (= "bound.cg" (deref (get copied '*session-file*)))
             "copy-var takes the bound value")
         ((requiring-resolve 'cg.dsl/root-dynamic-vars!) 'cg.run copied)
         (is (nil? (deref (get copied '*session-file*))))
         (is (nil? (deref (get copied '*script-file*))))))))

;; A fn, because wasmts starts after the module loads. Each op of the cases
;; changes this shape: it has a cut corner, a notch, and a vertex 0.1 off its
;; base.
(defn- table-op-polys []
  (mapv (fn [x]
          (f/polygon (mapv (fn [[a b]] [(+ x a) b])
                           [[0 0] [2 0.1] [4 0] [4 3] [3 4] [2 2] [0 4] [0 0]])))
        [0 10 20]))

(defn- run-table-op [op-fn params]
  (let [test-ds (dataset/->dataset {:id [1 2 3]
                                    :name ["A" "B" "C"]
                                    :geometry (table-op-polys)})
        model {:nodes [{:type :source :id :data-src :data-ref :data}
                       {:type :operation :id :op-1 :fn op-fn :params params
                        :mode :table :execution :table-level}
                       {:type :sink :id :result :output-binding :result}]
               :edges [{:from :data-src :to :op-1 :type :data-flow}
                       {:from :op-1 :to :result :type :data-flow}]
               :config {}}]
    (run/run-model model {:data test-ds} {:timeout-ms 10000})))

(defn- check-table-op!
  "`check`, when given, is true of each output geometry and false of each
   input."
  [[op params geom-type check]]
  (after (run-table-op op params)
         (fn [result]
           (testing (str op)
             (is (= 3 (dataset/row-count result)))
             (is (every? #(dataset/has-column? result %) [:geometry :id :name]))
             (is (every? #(= geom-type (geo/geometry-type %)) (dataset/column result :geometry)))
             (when check
               (is (every? check (dataset/column result :geometry))))))))

;; The boundary of a polygon with no hole is a LinearRing.
(deftest table-mode-maps-a-geometry-op-over-the-geometry-column
  (reduce (fn [p op-case] (after p (fn [_] (check-table-op! op-case))))
          nil
          [['cg.geo/buffer {:distance 5} "Polygon" #(> (geo/area %) 16.0)]
           ['cg.geo/simplify {:tolerance 0.5} "Polygon" #(= 7 (count (f/coordinates %)))]
           ['cg.geo/centroid {} "Point"]
           ['cg.geo/convex-hull {} "Polygon" #(= 15.5 (geo/area %))]
           ['cg.geo/envelope {} "Polygon" #(= 16.0 (geo/area %))]
           ['cg.geo/boundary {} "LinearRing"]]))

#?(:clj
   (deftest a-group-between-two-row-ops-runs-in-order
     ;; plan-fusion fuses the row ops that are next in :nodes. The expansion of
     ;; transform-crs must stay between the two rc-incr rungs.
     (let [pt (doto (f/point -71.06 42.36) (f/set-crs "EPSG:4326"))
           r (run/run-model (table-> :input (rc-incr) (dataset/transform-crs "EPSG:4326" "EPSG:2249") (rc-incr))
                            {:input (dataset/->dataset {:geometry [pt] :n [1]})}
                            {:timeout-ms 60000})
           d (if (sequential? r) (first r) r)]
       (is (> (geo/x (first (dataset/column d :geometry))) 100000.0) "the point is in EPSG:2249")
       (is (= [2] (vec (dataset/column d :doubled)))))))

(deftest a-row-with-no-geometry-keeps-none-in-a-geometry-op
  (let [model (run/eval-cg (str "(require '[cg.macros :refer [table->]])"
                                "(require '[cg.geo :as geo])"
                                "(table-> :input (geo/buffer 1.0))"))]
    (after (run/run-model model {:input (dataset/->dataset {:geometry [(f/point 0 0) nil] :n [1 2]})}
                          {:timeout-ms 30000})
           (fn [r]
             (let [geoms (vec (dataset/column (if (sequential? r) (first r) r) :geometry))]
               (is (= 2 (count geoms)))
               (is (some? (first geoms)))
               (is (nil? (second geoms))))))))

#?(:clj
   (deftest a-map-layer-model-that-fails-prints-its-error
     (let [text (str "(require '[cg.dataset :as ds]) (require '[cg.feature :as f])"
                     " (require '[cg.macros :refer [table->]])\n"
                     "(def pts (ds/->dataset {:geometry [(f/point 0 0)]}))\n"
                     "(def bad (table-> :nope (map-layer {:name \"bad\"})))\n"
                     "(def good (table-> :pts (map-layer {:name \"good\"})))")
           out (with-out-str (run/run-file text {:map-layers true :model "good"}))]
       (is (str/includes? out "map layer bad failed: ") out))))

(def ^:private aggregate-file
  (str "(require '[cg.dataset :as ds])\n(require '[cg.feature :as f])\n(require '[cg.macros :refer [table->]])\n"
                "(def parcels (ds/->dataset {:geometry [(f/point 0 0) (f/point 1 1) (f/point 2 2)] :nb [\"a\" \"a\" \"b\"] :area [1 2 3]}))\n"
                "(def grouped (table-> :parcels (partition-by :nb) (aggregate {:total {:op :sum :over :area}})))"))

#?(:clj
   (deftest an-aggregate-rung-runs-in-a-table-flow
     (let [r (run/run-file aggregate-file {})]
       (is (= {"a" 3 "b" 3}
              (zipmap (dataset/column (:result r) :group) (dataset/column (:result r) :total)))))))

#?(:cljs
   (deftest an-aggregate-rung-fails-at-once-on-js
     (after (error-message #(run/run-file aggregate-file nil))
            #(is (.includes (str %) "aggregate runs on the JVM only") (str %)))))

(deftest test-table-mode-context-store
  (let [points [(f/point 0 0)]
        test-ds (dataset/->dataset {:id [1] :geometry points})

        ctx-id (dataset/register-dataset-context! test-ds {:geom-column :geometry})]

    ;; A context id is a string on JS.
    #?(:clj (is (uuid? ctx-id) "Should return a UUID"))

    (let [ctx (dataset/get-dataset-context ctx-id)]
      (is (= [:id :geometry] (:schema ctx)) "Schema should match columns")
      (is (= :geometry (:geom-column ctx)) "Geometry column should be stored")
      (is (= 1 (:row-count ctx)) "Row count should be stored"))

    (dataset/unregister-dataset-context! ctx-id)
    (is (nil? (dataset/get-dataset-context ctx-id)) "Context should be removed")))

(deftest run-model-leaves-no-dataset-context
  (let [d (dataset/->dataset [{:n 1} {:n 2}])
        before (set (keys @dataset/dataset-context-store))
        added (fn [] (remove before (keys @dataset/dataset-context-store)))
        model (run/eval-cg "(require '[cg.macros :refer [table->]]) (table-> :input (rc-incr))")
        unknown-op (update model :nodes
                           (partial mapv #(cond-> % (= :operation (:type %)) (assoc :fn "nope.ns/f"))))]
    (-> (after (run/run-model model {:input d} {:timeout-ms 15000})
               (fn [out]
                 (is (= [2 4] (mapv :doubled (dataset/rows out :as-maps))))
                 (is (empty? (added)) "a run")
                 (error-message #(run/run-model unknown-op {:input d} {:timeout-ms 15000}))))
        (after (fn [msg]
                 (is (some? msg))
                 (is (empty? (added)) "a run that fails in the build"))))))

;; 64001 rows is more than one batch of the default on both runtimes: 64000
;; rows on the JVM and 1000 on JS.
(deftest a-dataset-splits-into-batches-and-back-in-order
  (let [n-rows 64001
        batches (dataset/dataset->batches (dataset/->dataset {:id (vec (range n-rows))}))
        sizes (mapv dataset/row-count batches)]
    (is (< 1 (count sizes)))
    #?(:cljs (is (= (conj (vec (repeat 64 1000)) 1) sizes)))
    (is (= n-rows (reduce + sizes)))
    (is (= (range n-rows) (dataset/column (dataset/batches->dataset batches) :id)))))

;; On JS, the ops of the host defns above come from CG text.
#?(:cljs
   (def ^:private ops-src
     "(require '[cg.macros :refer [table->]])
      (defn ^:op rc-incr
        {:row-reads #{:n} :row-writes #{:doubled}}
        [^:row parcel-row]
        (assoc! parcel-row :doubled (* 2 (:n parcel-row))))
      (defn ^:op rc-analyze [^:table rows]
        (table-> :rows (rc-incr)))"))

#?(:cljs (-> (init_wasmts_BANG_)
             (.then (fn [_] (dataset/init-arquero!)))
             (.then (fn [_] (parser/init! nil)))
             (.then (fn [_] (run/eval-cg ops-src)))
             (.then (fn [_] (run_tests_and_exit_BANG_ "cg.run-test")))))
