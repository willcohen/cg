;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-app.backend.api-test
  "Integration tests for the backend API endpoints."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.core.async :as async]
            [clojure.java.io :as io]
            [clojure.string]
            [cg-app.backend.api :as api]
            [cg.geo :as geo]
            [cg.run :as run]
            [cg.trace :as trace]
            [cg.dataset :as ds]
            [charred.api :as charred]
            [cheshire.core :as cheshire]
            [nrepl.core :as nrepl]
            [ring.core.protocols :as protocols]))

(set! *warn-on-reflection* true)

(defn- with-session [f]
  (let [sid (get-in (api/session-create {}) [:body :session-id])]
    (try (f sid)
         (finally (api/session-delete {:headers {"x-session-id" sid}})))))

(defn- poll-result
  "The result of the execution `id` after it ends, or after 3 minutes. The
   first run in a JVM also starts the parser. On a busy machine, that run can
   take more than a minute."
  [id]
  (loop [i 0]
    (let [r (api/execution-result {:path-params {:id id}})]
      (if (and (= "running" (get-in r [:body :status])) (< i 1800))
        (do (Thread/sleep 100) (recur (inc i)))
        r))))

(defn- session-execution [sid body]
  (let [start (api/execution-start {:headers {"x-session-id" sid} :body body})]
    (is (= 200 (:status start)) (str "body: " (:body start)))
    (poll-result (get-in start [:body :execution-id]))))

(deftest a-scalar-result-goes-to-the-client
  (with-session
    (fn [sid]
      (let [r (session-execution
               sid {:code (str "(require '[cg.dataset :as ds])\n(require '[cg.feature :as f])\n"
                               "(require '[cg.macros :refer [table->]])\n"
                               "(def shapes (ds/->dataset {:geometry [(f/point 0 0) (f/point 1 1)]}))\n"
                               "(def n (table-> :shapes (ds/row-count)))")
                    :filename "n.cg"})]
        (is (= 2 (get-in r [:body :result :results])) (pr-str (:body r)))))))

(deftest a-report-result-goes-to-the-client-as-a-table
  (with-session
    (fn [sid]
      (let [r (session-execution
               sid {:code (str "(require '[cg.dataset :as ds])\n(require '[cg.feature :as f])\n"
                               "(require '[cg.macros :refer [table->]])\n"
                               "(def shapes (ds/->dataset {:geometry [(f/point 0 0) (f/point 1 1)]"
                               " :n [1 2]}))\n"
                               "(def tally (table-> :shapes (ds/summarize {:value :n :buckets"
                               " [{:label \"one\" :eq 1} {:label \"two\" :eq 2}]})))")
                    :filename "t.cg"})
            table (get-in r [:body :result :results])]
        (is (vector? (:columns table)) (pr-str (:body r)))
        (is (seq (:rows table)) (pr-str table))))))

(deftest a-session-with-a-running-execution-does-not-expire
  (with-session
    (fn [sid]
      (swap! api/executions assoc "running-x" {:id "running-x" :status :running :sid sid})
      (try
        (swap! api/sessions assoc-in [sid :last-access] 0)
        ;; Each route that reads a session expires the old sessions first.
        (with-session (fn [other] (api/session-vars {:headers {"x-session-id" other}})))
        (is (contains? @api/sessions sid))
        (finally (swap! api/executions dissoc "running-x"))))))

(deftest session-vars-list-only-user-vars-test
  (with-session
    (fn [sid]
      (let [r (api/session-load {:headers {"x-session-id" sid}
                                 :body {:code "(def my-model 42)\n;; a last comment, no newline"
                                        :filename "vars.cg"}})]
        (is (= 200 (:status r)))
        (is (= ["my-model"] (mapv :name (get-in r [:body :vars])))
            (pr-str (mapv :qualified (get-in r [:body :vars]))))))))

;; user-vars leaves out a nil var, so `opened` is listed only when
;; session-file gives the file name.
(deftest session-file-is-the-file-name-of-a-unix-or-a-windows-path
  (doseq [filename ["/w/boston.cg" "C:\\w\\boston.cg"]]
    (let [sid (get-in (api/session-create {}) [:body :session-id])
          req (fn [body] {:headers {"x-session-id" sid} :body body})
          r   (api/session-load
               (req {:code (str "(require '[cg.run :as run])\n"
                                "(def opened (when (= \"boston.cg\" (run/session-file)) 1))")
                     :filename filename}))]
      (try
        (is (= ["opened"] (mapv :name (get-in r [:body :vars]))) filename)
        (finally (api/session-delete (req nil)))))))

;; Without it logback logs at DEBUG.
(deftest the-log-config-is-on-the-class-path
  (is (some? (io/resource "logback.xml"))))

(deftest health-endpoint-test
  (is (= {:status 200 :body {:status "ok"}}
         (api/health {}))))

(def ^:private two-models-code
  "(require '[cg.feature :as f] '[cg.geo :as geo])
(require '[cg.macros :refer [item->]])
(def pts [(f/point 0 0) (f/point 1 1)])
(def pt [(f/point 5 5)])
(def first-model (item-> :pts (geo/centroid)))
(def last-model (item-> :pt (geo/buffer 1)))
(def unrelated 42)")

(deftest session-execution-runs-the-last-model-by-default-test
  (testing "the last threading-macro binding runs, though a plain def follows it"
    (with-session
      (fn [sid]
        (let [r (session-execution sid {:code two-models-code})]
          (is (= "complete" (get-in r [:body :status])) (str "body: " (:body r)))
          (is (= 1 (get-in r [:body :result :count])) "last-model reads pt, one point"))))))

(deftest session-execution-runs-the-model-in-opts-test
  (with-session
    (fn [sid]
      (let [r (session-execution sid {:code two-models-code
                                      :opts {:model "first-model"}})]
        (is (= "complete" (get-in r [:body :status])) (str "body: " (:body r)))
        (is (= 2 (get-in r [:body :result :count])) "first-model reads pts, two points")))))

(deftest execution-start-serializes-409-test
  (with-session
    (fn [sid]
      (let [fake-id "test-live-execution"
            ch (async/chan 1)]
        (swap! api/executions assoc fake-id {:id fake-id :chan ch :status :running})
        (try
          (let [response (api/execution-start {:headers {"x-session-id" sid}
                                               :body {:code "(ignored)"}})]
            (is (= 409 (:status response)))
            (is (= fake-id (get-in response [:body :live-execution-id]))))
          (finally
            (swap! api/executions dissoc fake-id)
            (async/close! ch)))))))

(deftest execution-start-failure-recorded-test
  (with-session
    (fn [sid]
      (let [result (session-execution sid {:code "(+ 1 1)"})]
        (is (= "failed" (get-in result [:body :status])))
        (is (re-find #"model binding" (get-in result [:body :result :error])))))))

(def ^:private layer-models-code
  "(require '[cg.dataset :as ds])
(require '[cg.feature :as f])
(require '[cg.geo :as geo])
(require '[cg.macros :refer [table->]])
(def shapes (ds/->dataset {:geometry [(f/point 0 0) (f/point 1 1)] :name [\"a\" \"b\"]}))
(def rings (table-> :shapes (geo/buffer 1) (map-layer {:name \"rings\" :kind :fill})))
(def centers (table-> :shapes (geo/centroid)))
(def broken (table-> :missing (map-layer {:name \"broken\"})))
(def dots (table-> :shapes (map-layer {:name \"dots\" :kind :point})))")

(deftest session-execution-gives-the-map-layers-and-keeps-the-datasets-test
  (with-session
    (fn [sid]
      (let [r (session-execution sid {:code layer-models-code})
            summary (get-in r [:body :result])
            session-results (run/eval-cg* (:sci-ctx (get @api/sessions sid)) "cg.session/results")]
        (is (= "complete" (get-in r [:body :status])) (str "body: " (:body r)))
        (is (= "dots" (:name summary)))
        (is (= 1 (:count summary)) "a map-layer result is one result")
        (is (= "dots" (:var (:results summary))) "the model of the run is a layer")
        (is (= ["rings" "broken"] (mapv :model (:layers summary)))
            "the other map-layer models in source order, with no other model")
        (is (= "fill" (get-in (:result (first (:layers summary))) [:spec :kind])))
        (is (some? (:error (second (:layers summary)))) "a failed layer does not fail the run")
        (is (string? (cheshire/generate-string summary)) "the server can write the result as JSON")
        (is (= #{"dots" "rings"} (set (keys session-results))) "a failed layer keeps nothing")
        (is (ds/dataset? (get session-results "dots")) "the dataset that went into map-layer")
        (is (= 2 (ds/row-count (get session-results "rings"))))
        (is (not-any? #(= "cg.session" (:ns %))
                      (get-in (api/session-vars {:headers {"x-session-id" sid}}) [:body :vars]))
            "the results are not a user var")))))

(deftest session-execution-maps-a-dataset-result-test
  (with-session
    (fn [sid]
      (let [summary (get-in (session-execution sid {:code layer-models-code
                                                    :opts {:model "centers"}})
                            [:body :result])
            gj (charred/read-json (:geojson (:results summary)))]
        (is (= "centers" (:var (:results summary))) "a plain layer named after the model")
        (is (= 2 (count (get gj "features"))))
        (is (empty? (:layers summary)) "only a map-layer model brings the other layers")))))

(deftest execution-start-needs-a-known-session-and-code-test
  (is (= 400 (:status (api/execution-start {:body {:code "1"}}))))
  (is (= 404 (:status (api/execution-start {:headers {"x-session-id" "no-such-session"}
                                            :body {:code "1"}}))))
  (with-session
    (fn [sid]
      (is (= 400 (:status (api/execution-start {:headers {"x-session-id" sid} :body {}})))))))

;; A run reads its file name with run/session-file. run/script-file gives the
;; same name. `opened` is in the session only when the run evaluates there.
(deftest a-session-run-names-the-file-of-a-windows-path
  (with-session
    (fn [sid]
      (let [code (str two-models-code
                      "\n(require '[cg.run :as run])\n(def opened [(run/session-file) (run/script-file)])")
            r (session-execution sid {:code code :filename "C:\\w\\boston.cg"})]
        (is (= "complete" (get-in r [:body :status])) (str "body: " (:body r)))
        (is (= ["boston.cg" "boston.cg"] (run/eval-cg* (:sci-ctx (get @api/sessions sid)) "opened")))))))

(def ^:private printing-op-code
  "A model whose op prints. core.async flow runs each step on a thread of
   its own executor."
  (str "(require '[cg.feature :as f] '[cg.geo :as geo] '[cg.macros :refer [item->]])\n"
       "(defn ^:op shout [^:row p] (println \"printed by an op\") p)\n"
       "(def shouted (item-> [(f/point 0 0) (f/point 10 10)] (shout) (geo/buffer 5)))\n"))

(def ^:private fused-op-code
  "A model whose op prints in a chain of two row ops. The chain fuses into
   one proc, which maps the rows on the workload pool."
  (str "(require '[cg.dataset :as ds] '[cg.feature :as f] '[cg.geo :as geo] '[cg.macros :refer [table->]])\n"
       "(defn ^:op shout [^:row p] (println \"printed by an op\") p)\n"
       "(defn ^:op keep-row [^:row p] p)\n"
       "(def pts (ds/->dataset {:geometry [(f/point 0 0) (f/point 10 10)]}))\n"
       "(def shouted (table-> :pts (shout) (keep-row) (geo/buffer 5)))\n"))

(deftest execution-trace-sse-stream-test
  (with-session
    (fn [sid]
      (let [code (str "(println \"hello from the run\")\n" fused-op-code)
            start (api/execution-start {:headers {"x-session-id" sid} :body {:code code}})
            id (get-in start [:body :execution-id])
            trace-response (api/execution-trace {:path-params {:id id}})
            baos (java.io.ByteArrayOutputStream.)]
        (is (= "text/event-stream" (get-in trace-response [:headers "Content-Type"])))
        ;; Blocks until the sentinel closes the stream.
        (protocols/write-body-to-stream (:body trace-response) trace-response baos)
        (let [out (.toString baos "UTF-8")
              frames (re-seq #"data: \{[^\n]*\}" out)]
          (is (some #(re-find #"\"kind\":\"proc-start\"" %) frames) (str "frames: " (count frames)))
          (is (some #(re-find #"\"kind\":\"proc-complete\"" %) frames))
          (is (re-find #"\"kind\":\"execution-ended\"" (last frames)))
          (is (re-find #"\"outcome\":\"success\"" (last frames)))
          (is (re-find #"\"kind\":\"output\"[^\n]*hello from the run" out) "the printed text of the run")
          (is (re-find #"\"kind\":\"output\"[^\n]*printed by an op" out) "the printed text of an op")
          (is (= 2 (get-in (api/execution-result {:path-params {:id id}}) [:body :result :count]))
              "two input points -> two buffered rows"))))))

(defn- with-project [files f]
  (let [root (str (java.nio.file.Files/createTempDirectory
                   "cg-root" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (try
      (doseq [[path text] files]
        (io/make-parents root path)
        (spit (io/file root path) text))
      (f root)
      (finally
        (run! #(.delete ^java.io.File %) (reverse (file-seq (io/file root))))))))

(def ^:private project-files
  "A project outside the cg folder, which its main file reads by relative paths."
  {"lib/roads.cg" "(ns roads)\n(def lanes 3)\n"
   "data/note.txt" "hello"})

(def ^:private project-main-code
  "(require '[cg.feature :as f] '[cg.geo :as geo] '[cg.run :as run])
(require '[cg.macros :refer [item->]])
(run/load-module \"lib/roads.cg\")
(require '[roads])
(def note (slurp \"data/note.txt\"))
(def pts (mapv (fn [i] (f/point i i)) (range roads/lanes)))
(def model (item-> :pts (geo/buffer 1)))")

(deftest session-execution-resolves-paths-against-the-root-test
  (with-project project-files
    (fn [root]
      (with-session
        (fn [sid]
          (let [r (session-execution sid {:code project-main-code :root root})
                ctx (:sci-ctx (get @api/sessions sid))]
            (is (= "complete" (get-in r [:body :status])) (str "body: " (:body r)))
            (is (= 3 (get-in r [:body :result :count])) "the run sees the def of the module")
            (is (= "hello" (run/eval-cg* ctx "note")) "slurp reads a file under the root")
            (is (= (.getAbsolutePath (io/file root "lib/roads.cg"))
                   (:path (run/eval-cg* ctx "(cg.run/load-module \"lib/roads.cg\")")))
                "a later eval resolves like the last run")))))))

(deftest session-load-resolves-paths-against-the-root-test
  (with-project (assoc project-files "deps.edn" "{:root true}")
    (fn [root]
      (with-session
        (fn [sid]
          (let [ctx (:sci-ctx (get @api/sessions sid))
                read-deps #(run/eval-cg* ctx "(slurp \"deps.edn\")")]
            (is (= (slurp (io/file api/cg-project-root "deps.edn")) (read-deps))
                "with no root, the file of the cg project")
            (let [r (api/session-load {:headers {"x-session-id" sid}
                                       :body {:code project-main-code :filename "main.cg" :root root}})]
              (is (= 200 (:status r)) (str "body: " (:body r)))
              (is (= 3 (count (run/eval-cg* ctx "pts"))))
              (is (= "hello" (run/eval-cg* ctx "note")))
              (is (= "{:root true}" (read-deps)) "the root comes before the cg project"))))))))

(defn- repl-port [sid]
  (let [r (api/session-repl {:headers {"x-session-id" sid}})]
    (is (= 200 (:status r)) (str "body: " (:body r)))
    (get-in r [:body :port])))

(defn- repl-eval [port code]
  (with-open [^java.io.Closeable conn (nrepl/connect :port port)]
    (doall (nrepl/message (nrepl/client conn 10000) {:op "eval" :code code}))))

(deftest session-repl-evaluates-in-the-session-test
  (with-session
    (fn [sid]
      (session-execution sid {:code layer-models-code})
      (let [port (repl-port sid)]
        (is (pos-int? port))
        (is (= port (repl-port sid)) "one server for each session")
        (is (= [2] (nrepl/response-values
                    (repl-eval port "(ds/row-count (get cg.session/results \"dots\"))")))
            "the datasets of the last run")
        (is (= (str ":hi" (System/lineSeparator))
               (apply str (keep :out (repl-eval port "(println :hi)"))))
            "the output goes to the REPL client")
        (repl-eval port "(def from-repl 7)")
        (is (= 7 (run/eval-cg* (:sci-ctx (get @api/sessions sid)) "from-repl"))
            "a REPL def goes into the session")))))

(deftest a-session-with-a-repl-prints-in-a-load-and-in-a-run-test
  (with-session
    (fn [sid]
      (repl-port sid)
      (is (= 200 (:status (api/session-load {:headers {"x-session-id" sid}
                                             :body {:code "(println 1)" :filename "p.cg"}})))
          "outside an nREPL eval, a print goes to *out*")
      (let [start (api/execution-start {:headers {"x-session-id" sid}
                                        :body {:code (str "(println \"hello from the run\")\n"
                                                          printing-op-code)}})
            trace-response (api/execution-trace {:path-params {:id (get-in start [:body :execution-id])}})
            baos (java.io.ByteArrayOutputStream.)]
        (protocols/write-body-to-stream (:body trace-response) trace-response baos)
        (let [out (.toString baos "UTF-8")]
          (is (re-find #"\"kind\":\"output\"[^\n]*hello from the run" out))
          (is (re-find #"\"kind\":\"output\"[^\n]*printed by an op" out) "a flow thread"))))))

(deftest with-out-str-gets-each-print-of-a-session-test
  (with-session
    (fn [sid]
      (is (= (str "x1" (System/lineSeparator) "2" (System/lineSeparator))
             (run/eval-cg* (:sci-ctx (get @api/sessions sid))
                           "(with-out-str (printf \"x%s\" 1) (newline) (println 2) (flush))"))
          "with no REPL"))))

(defn- connect ^java.net.Socket [port]
  (doto (java.net.Socket. "127.0.0.1" (int port)) (.setSoTimeout 5000)))

(defn- clients-of [sid] @(get-in @api/sessions [sid :repl :clients]))

(defn- wait-until
  "True when (pred) holds within 5 s."
  [pred]
  (loop [i 0]
    (cond (pred) true
          (< i 100) (do (Thread/sleep 50) (recur (inc i)))
          :else false)))

(deftest a-connected-repl-client-keeps-the-session-test
  (with-session
    (fn [sid]
      (let [port (repl-port sid)
            client (connect port)
            old! #(swap! api/sessions assoc-in [sid :last-access] 0)]
        (is (wait-until #(seq (clients-of sid))) "the server sees the client")
        (old!)
        (#'api/expire-sessions!)
        (is (contains? @api/sessions sid) "the session stays while the client is connected")
        (.close client)
        (is (wait-until #(empty? (clients-of sid))) "the server sees the client leave")
        (#'api/expire-sessions!)
        (is (contains? @api/sessions sid) "the wait starts again when the client leaves")
        (old!)
        (#'api/expire-sessions!)
        (is (not (contains? @api/sessions sid)) "then it expires")
        (is (thrown? java.net.ConnectException (connect port)) "with its server")))))

(deftest session-delete-stops-the-repl-test
  (let [sid (get-in (api/session-create {}) [:body :session-id])
        port (repl-port sid)
        client (connect port)
        clients (get-in @api/sessions [sid :repl :clients])]
    (is (wait-until #(seq @clients)) "the server sees the client")
    (api/session-delete {:headers {"x-session-id" sid}})
    (is (= -1 (.read (.getInputStream client))) "the open connection closes")
    (is (wait-until #(empty? @clients)) "the server sees the client leave")
    (is (not (contains? @api/sessions sid)) "the client that leaves does not bring the session back")
    (is (thrown? java.net.ConnectException (connect port)))))

(deftest a-session-deleted-during-the-repl-start-stays-deleted-test
  (let [sid (get-in (api/session-create {}) [:body :session-id])
        start @#'api/start-repl-server!
        !port (atom nil)]
    (with-redefs [api/start-repl-server! (fn [ctx left!]
                                           (api/session-delete {:headers {"x-session-id" sid}})
                                           (doto (start ctx left!) (->> :port (reset! !port))))]
      (is (= 404 (:status (api/session-repl {:headers {"x-session-id" sid}})))))
    (is (not (contains? @api/sessions sid)))
    (is (thrown? java.net.ConnectException (connect @!port)) "its server closes")))

(deftest execution-trace-unknown-id-test
  (is (= 404 (:status (api/execution-trace {:path-params {:id "nope"}}))))
  (is (= 404 (:status (api/execution-result {:path-params {:id "nope"}})))))

(deftest execution-tap-never-wedges-global-trace-test
  ;; A fixed-size tap buffer parks the mult on a full tap, and the global
  ;; trace stream then stops for the whole process. The tap must slide.
  (with-session
    (fn [sid]
      (let [code (slurp "app/probes/fixtures/exec-buffer.cg")
            start (api/execution-start {:headers {"x-session-id" sid} :body {:code code}})
            id (get-in start [:body :execution-id])]
        (dotimes [i 5000]
          (trace/emit! "overflow-probe" {:i i}))
        (is (= "complete" (get-in (poll-result id) [:body :status])) "a file with an overlay runs")
        (let [probe (async/chan 8)]
          (trace/tap-trace probe)
          (trace/emit! "post-overflow-probe" {})
          (let [deadline (+ (System/currentTimeMillis) 5000)
                seen (loop []
                       (let [[evt _] (async/alts!! [probe (async/timeout 500)])]
                         (cond
                           (= "post-overflow-probe" (:kind evt)) :delivered
                           (> (System/currentTimeMillis) deadline) :timeout
                           :else (recur))))]
            (trace/untap-trace probe)
            (async/close! probe)
            (is (= :delivered seen))))))))

(def ^:private projjson-4326
  "Trimmed EPSG:4326 PROJJSON. Top-level id is the 4326 code itself."
  (str "{\"type\":\"GeographicCRS\",\"name\":\"WGS 84\","
       "\"datum\":{\"type\":\"GeodeticReferenceFrame\",\"name\":\"World Geodetic System 1984\"},"
       "\"id\":{\"authority\":\"EPSG\",\"code\":4326}}"))

(def ^:private projjson-crs84
  "Trimmed OGC:CRS84 PROJJSON. Authority is OGC and the code is a string."
  (str "{\"type\":\"GeographicCRS\",\"name\":\"WGS 84 (CRS84)\","
       "\"id\":{\"authority\":\"OGC\",\"code\":\"CRS84\"}}"))

(def ^:private projjson-2249
  "Trimmed EPSG:2249 PROJJSON. Its base_crs embeds 4326, which defeats a substring match."
  (str "{\"type\":\"ProjectedCRS\",\"name\":\"NAD83 / Massachusetts Mainland (ftUS)\","
       "\"base_crs\":{\"type\":\"GeographicCRS\",\"name\":\"NAD83\","
       "\"id\":{\"authority\":\"EPSG\",\"code\":4326}},"
       "\"id\":{\"authority\":\"EPSG\",\"code\":2249}}"))

;; A PROJJSON map has no [:properties :name], which the crs member of a
;; GeoJSON file has.
(deftest data-var-reprojects-a-dataset-whose-crs-is-a-projjson-map
  (let [sid (get-in (api/session-create {}) [:body :session-id])
        req (fn [body] {:headers {"x-session-id" sid} :body body})
        crs (charred/read-json (geo/crs->projjson "EPSG:2249") :key-fn keyword)]
    (try
      (api/session-load
       (req {:code (str "(require '[cg.dataset :as ds] '[cg.feature :as f])\n"
                        "(def pts (vary-meta (ds/->dataset [{:id 1 :geometry (f/point 775087.6 2956520.1)}])"
                        " assoc :crs " (pr-str crs) "))")
             :filename "crs.cg"}))
      (let [[x y] (get-in (api/data-var (assoc (req {}) :path-params {:var "pts"}))
                          [:body :features 0 :geometry :coordinates])]
        (is (< -72 x -70) "the longitude of a point in Boston")
        (is (< 42 y 43) "the latitude"))
      (finally (api/session-delete (req nil))))))

;; ds/geojson->dataset puts the crs member of the file on each geometry. PROJ
;; cannot read the member itself.
(deftest data-var-reads-the-crs-member-of-a-geojson-file
  (let [sid (get-in (api/session-create {}) [:body :session-id])
        req (fn [body] {:headers {"x-session-id" sid} :body body})
        served (fn [crs [x y]]
                 (api/session-load
                  (req {:code (str "(require '[cg.dataset :as ds])\n(def pts (ds/geojson->dataset "
                                   (pr-str (charred/write-json-str
                                            {:type "FeatureCollection" :crs crs
                                             :features [{:type "Feature" :properties {:id 1}
                                                         :geometry {:type "Point" :coordinates [x y]}}]}))
                                   " false))")
                        :filename "crs.cg"}))
                 (let [r (api/data-var (assoc (req {}) :path-params {:var "pts"}))]
                   [(:status r) (get-in r [:body :features 0 :geometry :coordinates])]))]
    (try
      (let [[status [x y]] (served {:type "EPSG" :properties {:code 2249}} [775087.6 2956520.1])]
        (is (= 200 status))
        (is (< -72 x -70) "an EPSG member names the CRS of the points")
        (is (< 42 y 43)))
      (is (= [200 [-71.06 42.36]]
             (served {:type "link" :properties {:href "https://example.com/crs" :type "proj4"}}
                     [-71.06 42.36]))
          "a link member names no CRS, and the rows go out as they are")
      (finally (api/session-delete (req nil))))))

(deftest crs-4326?-reads-only-the-top-level-id
  (let [crs-4326? #'api/crs-4326?]
    (testing "compact authority strings"
      (is (true? (crs-4326? "EPSG:4326")))
      (is (true? (crs-4326? "OGC:CRS84")))
      (is (true? (crs-4326? "CRS84")))
      (is (false? (crs-4326? "EPSG:2249")))
      (is (false? (crs-4326? "EPSG:3857"))))

    (testing "PROJJSON whose own id is 4326 or CRS84"
      (is (true? (crs-4326? projjson-4326)))
      (is (true? (crs-4326? projjson-crs84)))
      (is (true? (crs-4326? (clojure.string/replace projjson-4326 "4326" "\"4326\"")))))

    (testing "a projected CRS is never 4326, even though its base_crs is"
      ;; A substring match finds the 4326 of the base_crs. The feed then skips
      ;; reprojection, and survey feet reach the map as degrees.
      (is (clojure.string/includes? projjson-2249 "4326")
          "fixture must contain 4326 somewhere, or it does not test the bug")
      (is (false? (crs-4326? projjson-2249))))

    (testing "non-strings and junk"
      (is (false? (crs-4326? nil)))
      (is (false? (crs-4326? 4326)))
      (is (false? (crs-4326? {:authority "EPSG" :code 4326}))))))
