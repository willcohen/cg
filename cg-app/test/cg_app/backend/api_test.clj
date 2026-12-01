;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-app.backend.api-test
  "Integration tests for the backend API endpoints. They run Flow Graphs built
  from real CG DSL code."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.core.async :as async]
            [clojure.string]
            [cg-app.backend.api :as api]
            [cg.geo :as geo]
            [cg.run :as run]
            [cg.trace :as trace]
            [cg.dataset :as ds]
            [charred.api :as charred]
            [cheshire.core :as cheshire]
            [ring.core.protocols :as protocols]))

(set! *warn-on-reflection* true)

(defn mock-request
  "Create a mock Ring request with given body."
  [body]
  {:request-method :post
   :uri "/api/execute"
   :headers {"content-type" "application/json"}
   :body body})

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

(deftest session-vars-list-only-user-vars-test
  (testing "a loaded file's vars, and none from the cg library namespaces"
    (let [sid (get-in (api/session-create {}) [:body :session-id])
          req (fn [body] {:headers {"x-session-id" sid} :body body})
          r   (api/session-load (req {:code "(def my-model 42)"
                                      :filename "vars.cg"}))]
      (try
        (is (= 200 (:status r)))
        (is (= ["my-model"] (mapv :name (get-in r [:body :vars])))
            (pr-str (mapv :qualified (get-in r [:body :vars]))))
        (finally (api/session-delete (req nil)))))))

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

(deftest health-endpoint-test
  (is (= {:status 200 :body {:status "ok"}}
         (api/health {}))))

(deftest execute-code-def-ending-cg-file-test
  (testing "execute-code runs a def-ending .cg file with a trailing ^:cgproj overlay"
    (let [code (slurp "app/probes/fixtures/exec-buffer.cg")
          response (api/execute-code (mock-request {:code code}))]
      (is (= 200 (:status response))
          (str "body: " (:body response)))
      (is (= "success" (get-in response [:body :status])))
      (is (= 2 (get-in response [:body :count]))
          "two input points -> two buffered rows")
      (is (not (contains? (:body response) :results))
          "raw results are not wire-serializable (JTS) and have no consumers"))))

(def ^:private two-models-code
  "(require '[cg.feature :as f] '[cg.geo :as geo])
(require '[cg.macros :refer [item->]])
(def pts [(f/point 0 0) (f/point 1 1)])
(def pt [(f/point 5 5)])
(def first-model (item-> :pts (geo/centroid)))
(def last-model (item-> :pt (geo/buffer 1)))
(def unrelated 42)")

(deftest execute-code-runs-the-last-model-by-default-test
  (testing "the last threading-macro binding runs, though a plain def follows it"
    (let [response (api/execute-code (mock-request {:code two-models-code}))]
      (is (= 200 (:status response)) (str "body: " (:body response)))
      (is (= 1 (get-in response [:body :count])) "last-model reads pt, one point"))))

(deftest execute-code-runs-the-model-in-opts-test
  (let [response (api/execute-code (mock-request {:code two-models-code
                                                  :opts {:model "first-model"}}))]
    (is (= 200 (:status response)) (str "body: " (:body response)))
    (is (= 2 (get-in response [:body :count])) "first-model reads pts, two points")
    (is (= 1 (#'api/result-count {:a 1 :b 2})) "a map is one result, as on JS")))

(deftest execution-start-returns-id-and-records-result-test
  (testing "start returns an execution-id immediately; summary lands in the registry"
    (let [code (slurp "app/probes/fixtures/exec-buffer.cg")
          response (api/execution-start (mock-request {:code code}))
          id (get-in response [:body :execution-id])]
      (is (= 200 (:status response)) (str "body: " (:body response)))
      (is (string? id))
      (let [result (poll-result id)]
        (is (= "complete" (get-in result [:body :status]))
            (str "body: " (:body result)))
        (is (= 2 (get-in result [:body :result :count]))
            "two input points -> two buffered rows")))))

(deftest execution-start-serializes-409-test
  (testing "409 while another execution is streaming (trace events are global)"
    (let [fake-id "test-live-execution"
          ch (async/chan 1)]
      (swap! api/executions assoc fake-id
             {:id fake-id :chan ch :status :running})
      (try
        (let [response (api/execution-start (mock-request {:code "(ignored)"}))]
          (is (= 409 (:status response)))
          (is (= fake-id (get-in response [:body :live-execution-id]))))
        (finally
          (swap! api/executions dissoc fake-id)
          (async/close! ch))))))

(deftest execution-start-failure-recorded-test
  (testing "a failing execution records :failed with the error, and ends the stream"
    (let [response (api/execution-start (mock-request {:code "(+ 1 1)"}))
          id (get-in response [:body :execution-id])
          result (poll-result id)]
      (is (= 200 (:status response)))
      (is (= "failed" (get-in result [:body :status])))
      (is (re-find #"model binding" (get-in result [:body :result :error]))))))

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

(deftest session-execution-unknown-session-test
  (let [r (api/execution-start {:headers {"x-session-id" "no-such-session"}
                                :body {:code layer-models-code}})]
    (is (= 404 (:status r)))))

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

(deftest execution-trace-sse-stream-test
  (testing "SSE stream carries proc events and terminates with the execution-ended sentinel"
    (let [code (slurp "app/probes/fixtures/exec-buffer.cg")
          start (api/execution-start (mock-request {:code code}))
          id (get-in start [:body :execution-id])
          trace-response (api/execution-trace {:path-params {:id id}})
          baos (java.io.ByteArrayOutputStream.)]
      (is (= 200 (:status trace-response)))
      (is (= "text/event-stream" (get-in trace-response [:headers "Content-Type"])))
      ;; Blocks until the sentinel closes the stream.
      (protocols/write-body-to-stream (:body trace-response) trace-response baos)
      (let [out (.toString baos "UTF-8")
            frames (re-seq #"data: \{[^\n]*\}" out)]
        (is (seq frames) "at least one SSE data frame")
        (is (some #(re-find #"\"kind\":\"proc-start\"" %) frames) (str "frames: " (count frames)))
        (is (some #(re-find #"\"kind\":\"proc-complete\"" %) frames))
        (is (re-find #"\"kind\":\"execution-ended\"" (last frames))
            "sentinel is the final frame")
        (is (re-find #"\"outcome\":\"success\"" (last frames)))))))

(deftest session-execution-sends-its-output-test
  (with-session
    (fn [sid]
      (let [code (str layer-models-code "\n(println \"hello from the run\")")
            start (api/execution-start {:headers {"x-session-id" sid} :body {:code code}})
            id (get-in start [:body :execution-id])
            trace-response (api/execution-trace {:path-params {:id id}})
            baos (java.io.ByteArrayOutputStream.)]
        (protocols/write-body-to-stream (:body trace-response) trace-response baos)
        (is (re-find #"\"kind\":\"output\"[^\n]*hello from the run" (.toString baos "UTF-8")))))))

(deftest execution-trace-unknown-id-test
  (testing "404 for an unknown execution id"
    (is (= 404 (:status (api/execution-trace {:path-params {:id "nope"}}))))
    (is (= 404 (:status (api/execution-result {:path-params {:id "nope"}}))))))

(deftest execution-tap-never-wedges-global-trace-test
  (testing "overflowing an unconsumed execution tap does not stall the trace mult"
    ;; A fixed-size tap buffer parks the mult on a full tap, and the global
    ;; trace stream then stops for the whole process. The tap must slide.
    (let [code (slurp "app/probes/fixtures/exec-buffer.cg")
          start (api/execution-start (mock-request {:code code}))
          id (get-in start [:body :execution-id])]
      (dotimes [i 5000]
        (trace/emit! "overflow-probe" {:i i}))
      (poll-result id)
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
          (is (= :delivered seen)
              "trace mult wedged: fresh tap never received the probe event"))))))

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
      (is (true? (crs-4326? (clojure.string/replace projjson-4326 "4326" "\"4326\""))))
      )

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
