;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-app.ui.execution-test
  "The execution router. The JVM backend streams the SSE trace to the canvas
   bus, the JS backend runs the model in process, and explicit jvm with no backend refuses."
  (:require [cljs.test :as t :refer [deftest is]]
            ["../../../src/cg_app/ui/execution.mjs" :as ex]
            ["../../../../shared/squint/src/cg_gui/run/js.mjs" :as rc]
            ["../../../src/cg_app/ui/runtime.mjs" :as rt]
            ["../../../src/cg_app/ui/state.mjs" :as state]
            ["../../../src/cg_app/ui/session.mjs" :as session]
            ["../../../src/cg_app/ui/loader.mjs" :as loader]))

(def flow-fixture
  #js {:bindings #js [#js {:name "parcels" :body-shape "function_call"}
                      #js {:name "buffered" :body-shape "threading_macro"
                           :ops #js [#js {:qualified-name "geo/buffer"}]}]})

(deftest model-binding-name-picks-last-threading-macro
  (is (= "buffered" (rc/model-binding-name flow-fixture)))
  (is (nil? (rc/model-binding-name #js {:bindings #js [#js {:name "x" :body-shape "function_call"}]})))
  (is (nil? (rc/model-binding-name #js {}))))

(deftest model-names-lists-the-threading-macro-bindings-in-order
  (is (= ["a" "b"]
         (vec (rc/model-names
               #js {:bindings #js [#js {:name "a" :body-shape "threading_macro"}
                                   #js {:name "x" :body-shape "function_call"}
                                   #js {:name "b" :body-shape "threading_macro"}]}))))
  (is (= [] (vec (rc/model-names #js {})))))

(defn- mock-module
  "__listener_count lets tests check that a listener is removed."
  [!runs run-result]
  (let [!listeners (atom [])
        emit-1 (fn [evt] (doseq [f @!listeners] (f evt)))]
    #js {:metadata #js {:split_code_and_metadata
                        (fn [t] #js {:code (str "STRIPPED:" t) :metadata #js {}})}
         :run #js {:run_file (fn [code opts]
                               (swap! !runs conj [code (aget opts "model")])
                               (let [pid (str (aget opts "model") "__buffer-1")]
                                 (emit-1 #js {:kind "proc-start" :pid pid
                                              :v 1 :seq 1 :ts 0 :worker-id "js"})
                                 (emit-1 #js {:kind "proc-complete" :pid pid :ms 1
                                              :v 1 :seq 2 :ts 0 :worker-id "js"})
                                 (js/Promise.resolve #js {:model (aget opts "model")
                                                          :result run-result})))}
         :trace_js #js {:add_trace_listener (fn [f] (swap! !listeners conj f) f)
                        :remove_trace_listener (fn [f]
                                                 (swap! !listeners
                                                        (fn [ls] (filterv (fn [g] (not (identical? g f))) ls)))
                                                 true)
                        :__listener_count (fn [] (count @!listeners))}}))

(defn- stub-window! []
  (let [!posts (atom [])]
    (aset js/globalThis "window"
          #js {:postMessage (fn [msg _] (swap! !posts conj msg))})
    !posts))

(defn- install-mock-es!
  "new EventSource(url) captures itself at globalThis.__es; tests drive
   .onmessage/.onerror by hand and assert .closed."
  []
  (aset js/globalThis "__es" nil)
  (aset js/globalThis "EventSource"
        (js* "function(url){ this.url = url; this.closed = false; this.close = function(){ this.closed = true; }; globalThis.__es = this; }")))

(defn- sleep [ms] (js/Promise. (fn [res _] (js/setTimeout res ms))))

(defn ^:async wait-for-es
  "Poll until the mock EventSource captures itself, because execute-jvm! opens
   it after its session call. One arity only: a multi-arity ^:async fn is
   unsafe in squint."
  [i]
  (if-let [es (aget js/globalThis "__es")]
    es
    (if (> i 100)
      (throw (js/Error. "EventSource never opened"))
      (do (await (sleep 5))
          (await (wait-for-es (inc i)))))))

(defn- frame [m] #js {:data (js/JSON.stringify m)})

;; execute-jvm! runs in the session of the app. A set id makes no
;; session/create fetch.
(reset! session/!session-id "test-session")

(defn- backend-fetch [!req id result]
  (fn [url opts]
    (let [u (str url)
          json (if (.endsWith u "/result")
                 #js {:status "complete" :result result}
                 (do (reset! !req {:url u :headers (aget opts "headers")
                                   :body (js/JSON.parse (aget opts "body"))})
                     #js {:execution-id id}))]
      (js/Promise.resolve #js {:ok true :status 200
                               :json (fn [] (js/Promise.resolve json))}))))

(def ^:private one-point-fc
  (js/JSON.stringify
   #js {:type "FeatureCollection"
        :features #js [#js {:type "Feature" :properties #js {}
                            :geometry #js {:type "Point" :coordinates #js [0 0]}}]}))

(defn- sink [nm kind]
  #js {:layer true :var nm :geojson one-point-fc :spec #js {:kind kind}})
(defn- post-types [posts] (mapv (fn [m] (aget m "type")) posts))

(deftest ^:async execute-js-forwards-trace-events-with-named-pids
  (let [!seen (atom [])
        !runs (atom [])
        mod (mock-module !runs #js [1 2 3])
        r (await (rc/execute-js! mod "TEXT" flow-fixture
                                 (fn [evt] (swap! !seen conj evt))))]
    (is (= 3 (:count r)))
    (is (= [["STRIPPED:TEXT" "buffered"]] @!runs))
    (is (= ["proc-start" "proc-complete"] (mapv (fn [e] (aget e "kind")) @!seen)))
    (let [evt (first @!seen)]
      (is (= "buffered__buffer-1" (aget evt "pid")))
      (is (= "js" (aget evt "worker-id"))))
    (is (= 0 ((aget (aget mod "trace_js") "__listener_count"))))))

(deftest ^:async execute-jvm-streams-trace-to-canvas-bus
  (let [!posts (stub-window!)
        !req (atom nil)]
    (install-mock-es!)
    (set! (.-fetch js/globalThis) (backend-fetch !req "abc-123" #js {:count 2}))
    (rt/set-backend-url! "http://localhost:3000")
    (let [p (ex/execute-jvm! "RAW TEXT" flow-fixture nil "f.cg")
          es (await (wait-for-es 0))]
      (is (= "http://localhost:3000/api/execution/start" (:url @!req)))
      (is (= "test-session" (aget (:headers @!req) "X-Session-Id")))
      (is (= "f.cg" (aget (:body @!req) "filename")))
      (is (= "RAW TEXT" (aget (:body @!req) "code")))
      (is (= "buffered" (aget (aget (:body @!req) "opts") "model"))
          "the backend runs the model the GUI names")
      (is (= "http://localhost:3000/api/execution/abc-123/trace" (aget es "url")))
      (is (= ["cg/run-started"] (post-types @!posts)))
      (is (= "abc-123" (aget (first @!posts) "execution-id")))
      ((aget es "onmessage") (frame #js {:kind "proc-start" :pid "buffered__buffer-1" :seq 2 :v 1}))
      ((aget es "onmessage") (frame #js {:kind "proc-complete" :pid "buffered__buffer-1" :seq 3 :ms 4}))
      ((aget es "onmessage") (frame #js {:kind "execution-ended" :outcome "success" :count 2}))
      (let [r (await p)]
        (is (= 2 (:count r))))
      (is (= true (aget es "closed")))
      (is (= ["cg/run-started" "cg/trace-event" "cg/trace-event" "cg/run-ended"]
             (post-types @!posts)))
      (let [evt (aget (nth @!posts 1) "event")]
        (is (= "proc-start" (aget evt "kind")))
        (is (= "buffered__buffer-1" (aget evt "pid"))))
      (is (= 2 (aget (nth @!posts 3) "count"))))))

(deftest ^:async execute-jvm-error-sentinel-rejects-and-posts-run-error
  (let [!posts (stub-window!)]
    (install-mock-es!)
    (set! (.-fetch js/globalThis) (backend-fetch (atom nil) "e1" nil))
    (let [p (ex/execute-jvm! "X" flow-fixture)
          es (await (wait-for-es 0))]
      ((aget es "onmessage") (frame #js {:kind "execution-ended" :outcome "error" :message "boom"}))
      (try (await p) (is false "should have thrown")
           (catch :default e (is (= "boom" (.-message e)))))
      (is (= true (aget es "closed")))
      (is (= ["cg/run-started" "cg/run-error"] (post-types @!posts))))))

(deftest ^:async execute-jvm-409-surfaces-without-touching-canvas
  (let [!posts (stub-window!)]
    (install-mock-es!)
    (set! (.-fetch js/globalThis)
          (fn [_ _] (js/Promise.resolve
                     #js {:ok false :status 409
                          :json (fn [] (js/Promise.resolve
                                        #js {:error "Another execution is already streaming; trace events are global, so executions serialize"
                                             :live-execution-id "live-1"}))})))
    (try (await (ex/execute-jvm! "X" flow-fixture)) (is false "should have thrown")
         (catch :default e
           (is (.includes (.-message e) "already streaming"))
           (is (.includes (.-message e) "live-1"))))
    (is (nil? (aget js/globalThis "__es")))
    (is (= [] (post-types @!posts)))))

(deftest ^:async execute-jvm-stream-break-rejects-loudly
  (let [!posts (stub-window!)]
    (install-mock-es!)
    (set! (.-fetch js/globalThis) (backend-fetch (atom nil) "e2" nil))
    (let [p (ex/execute-jvm! "X" flow-fixture)
          es (await (wait-for-es 0))]
      ((aget es "onmessage") (frame #js {:kind "proc-start" :pid "buffered__buffer-1" :seq 2}))
      ((aget es "onerror") #js {})
      (try (await p) (is false "should have thrown")
           (catch :default e (is (.includes (.-message e) "interrupted"))))
      (is (= true (aget es "closed")))
      (is (= ["cg/run-started" "cg/trace-event" "cg/run-error"] (post-types @!posts))))))

(deftest ^:async execute-jvm-draws-the-layers-of-the-result
  (stub-window!)
  (install-mock-es!)
  (swap! state/app-state assoc :map-layers #js [])
  (set! (.-fetch js/globalThis)
        (backend-fetch (atom nil) "l-1"
                       #js {:count 1 :name "dots"
                            :results #js [(sink "dots" "point")]
                            :layers #js [#js {:model "rings" :result (sink "rings" "fill")}
                                         #js {:model "broken" :error "no data"}]}))
  (let [p (ex/execute-jvm! "X" flow-fixture)
        es (await (wait-for-es 0))]
    ((aget es "onmessage") (frame #js {:kind "execution-ended" :outcome "success" :count 1}))
    (await p)
    (let [layers (:map-layers @state/app-state)]
      (is (= ["rings" "dots"] (mapv (fn [l] (aget l "var")) layers))
          "the other map-layer models, then the model of the run")
      (is (= "fill" (aget (aget (first layers) "spec") "kind"))))))

(deftest ^:async execute-jvm-renews-an-expired-session
  (stub-window!)
  (install-mock-es!)
  (let [!starts (atom [])]
    (set! (.-fetch js/globalThis)
          (fn [url opts]
            (let [u (str url)
                  start? (.endsWith u "/start")
                  _ (when start? (swap! !starts conj (aget (aget opts "headers") "X-Session-Id")))
                  status (if (and start? (= 1 (count @!starts))) 404 200)
                  json (cond
                         (.endsWith u "/session/create") #js {:session-id "fresh"}
                         (.endsWith u "/result") #js {:status "complete" :result #js {:count 0}}
                         :else #js {:execution-id "r-1"})]
              (js/Promise.resolve #js {:ok (= 200 status) :status status
                                       :json (fn [] (js/Promise.resolve json))}))))
    (reset! session/!session-id "expired")
    (let [p (ex/execute-jvm! "X" flow-fixture)
          es (await (wait-for-es 0))]
      ((aget es "onmessage") (frame #js {:kind "execution-ended" :outcome "success" :count 0}))
      (await p)
      (is (= ["expired" "fresh"] @!starts)))
    (reset! session/!session-id "test-session")))

(defn- load-fixture! [choice]
  (swap! state/app-state assoc
         :loaded-file {:name "f.cg" :text "T"} :flow flow-fixture
         :module-status "loaded" :backend-available false)
  (rt/set-choice! choice false))

(deftest ^:async execute!-refuses-explicit-jvm-when-unreachable
  (when-let [ls (.-localStorage js/globalThis)] (.removeItem ls "cg-runtime"))
  (load-fixture! "jvm")
  (set! (.-fetch js/globalThis) (fn [_ _] (throw (js/Error. "must not fetch on refusal"))))
  (await (ex/execute!))
  (let [e (:exec @state/app-state)]
    (is (= "refused" (:status e)))
    (is (= "jvm" (:runtime e)))
    (is (string? (:message e)))))

(aset js/globalThis "wasmts" #js {:geom #js {}})   ; satisfy ensure-wasmts!

(deftest ^:async execute!-js-backend-through-loader-module
  (let [!posts (stub-window!)]
    (reset! loader/cg-module (mock-module (atom []) #js [1 2]))
    (load-fixture! "js")
    (await (ex/execute!))
    (let [e (:exec @state/app-state)]
      (is (= "ok" (:status e)))
      (is (= "js" (:runtime e)))
      (is (= 2 (:count e))))
    (is (= ["cg/run-started" "cg/trace-event" "cg/trace-event" "cg/run-ended"]
           (post-types @!posts)))
    (is (= 2 (aget (nth @!posts 3) "count")))))

(deftest ^:async execute!-runs-the-selected-model
  (let [!runs (atom [])]
    (stub-window!)
    (reset! loader/cg-module (mock-module !runs #js [1]))
    (swap! state/app-state assoc :run-model "other")
    (load-fixture! "js")
    (await (ex/execute!))
    (swap! state/app-state assoc :run-model nil)
    (is (= "other" (second (first @!runs))))))

(deftest ^:async execute-jvm-sends-the-model-it-is-given
  (stub-window!)
  (install-mock-es!)
  (let [!req (atom nil)]
    (set! (.-fetch js/globalThis) (backend-fetch !req "m-1" #js {:count 1}))
    (let [p (ex/execute-jvm! "RAW" flow-fixture "other")
          es (await (wait-for-es 0))]
      ((aget es "onmessage") (frame #js {:kind "execution-ended" :outcome "success" :count 1}))
      (await p)
      (is (= "other" (aget (aget (:body @!req) "opts") "model"))))))

(deftest ^:async execute!-routes-a-scalar-result-to-the-badge
  (let [!posts (stub-window!)]
    (reset! loader/cg-module (mock-module (atom []) 42))
    ;; a report from an earlier run must not survive under this one
    (state/set-report-result! #js {:title "stale" :columns #js [] :rows #js []})
    (load-fixture! "js")
    (await (ex/execute!))
    (is (= "ok" (:status (:exec @state/app-state))))
    (let [sc (:scalar-result @state/app-state)]
      (is (= "42" (aget sc "text")))
      (is (= "buffered" (aget sc "name"))))
    (is (nil? (:report-result @state/app-state)))
    (is (= ["cg/run-started" "cg/trace-event" "cg/trace-event" "cg/run-ended"]
           (post-types @!posts)))))

(deftest ^:async execute-jvm-routes-a-scalar-result-to-the-badge
  (stub-window!)
  (install-mock-es!)
  (swap! state/app-state assoc :scalar-result nil)
  (set! (.-fetch js/globalThis)
        (backend-fetch (atom nil) "s-1" #js {:count 1 :name "n" :results 2 :layers #js []}))
  (let [p (ex/execute-jvm! "X" flow-fixture)
        es (await (wait-for-es 0))]
    ((aget es "onmessage") (frame #js {:kind "execution-ended" :outcome "success" :count 1}))
    (await p)
    (is (= "2" (some-> (:scalar-result @state/app-state) (aget "text"))))))

(deftest ^:async execute-jvm-sends-the-printed-text-to-the-canvas
  (let [!posts (stub-window!)]
    (install-mock-es!)
    (set! (.-fetch js/globalThis)
          (backend-fetch (atom nil) "o-1" #js {:count 0 :name "n" :results nil :layers #js []}))
    (let [p (ex/execute-jvm! "X" flow-fixture)
          es (await (wait-for-es 0))]
      ((aget es "onmessage") (frame #js {:kind "output" :stream "out" :text "hello\n"}))
      ((aget es "onmessage") (frame #js {:kind "execution-ended" :outcome "success" :count 0}))
      (await p)
      (is (some (fn [m] (and (= "cg/run-output" (aget m "type")) (= "hello\n" (aget m "text"))))
                @!posts)))))

(deftest ^:async execute!-starts-no-second-run
  (let [!runs (atom [])]
    (stub-window!)
    (reset! loader/cg-module (mock-module !runs 42))
    (load-fixture! "js")
    (swap! state/app-state assoc :exec {:status "running" :runtime "js"})
    (await (ex/execute!))
    (is (empty? @!runs))
    (is (= "running" (:status (:exec @state/app-state))))
    (swap! state/app-state assoc :exec nil)))

;; A scalar with no JSON text and no string text: route-result! throws.
(deftest ^:async execute!-posts-run-error-when-route-result-throws
  (let [!posts (stub-window!)]
    (reset! loader/cg-module
            (mock-module (atom []) #js {:n (js/BigInt 1)
                                        :toString (fn [] (throw (js/Error. "no text")))}))
    (load-fixture! "js")
    (await (ex/execute!))
    (is (= "error" (:status (:exec @state/app-state))))
    (is (= "cg/run-error" (last (post-types @!posts))) "the run of the canvas ends")
    (is (= "no text" (aget (last @!posts) "message")))))

(defn ^:async wait-until
  "Polls the thunk `f` until it gives a true value. One arity only, as
   wait-for-es."
  [f i]
  (if (f)
    true
    (if (> i 200)
      (throw (js/Error. "wait-until: no value"))
      (do (await (sleep 5))
          (await (wait-until f (inc i)))))))

;; The canvas must not see the end of a run before its result: the fetch of
;; the result can fail.
(deftest ^:async execute-jvm-ends-the-run-after-its-result
  (let [!posts (stub-window!)
        ok (backend-fetch (atom nil) "r-14" nil)]
    (install-mock-es!)
    (set! (.-fetch js/globalThis)
          (fn [url opts]
            (if (.endsWith (str url) "/result")
              (js/Promise.resolve #js {:ok false :status 500
                                       :json (fn [] (js/Promise.resolve #js {:error "gone"}))})
              (ok url opts))))
    (let [p (ex/execute-jvm! "X" flow-fixture)
          es (await (wait-for-es 0))]
      ((aget es "onmessage") (frame #js {:kind "execution-ended" :outcome "success" :count 1}))
      (try (await p) (is false "should have thrown")
           (catch :default e (is (.includes (.-message e) "HTTP 500"))))
      (is (= ["cg/run-started" "cg/run-error"] (post-types @!posts))
          "the failed fetch ends the run, and no run-ended comes before it"))))

(deftest ^:async a-js-run-that-ends-after-a-load-leaves-the-new-file-alone
  (let [!release (atom nil)
        mod (mock-module (atom []) 42)]
    (stub-window!)
    (aset (aget mod "run") "run_file"
          (fn [_ opts]
            (js/Promise. (fn [res _]
                           (reset! !release (fn [] (res #js {:model (aget opts "model") :result 42})))))))
    (reset! loader/cg-module mod)
    (load-fixture! "js")
    (let [p (ex/execute!)]
      (await (wait-until (fn [] (some? @!release)) 0))
      (state/set-loaded-flow! "g.cg" "U" flow-fixture)
      (@!release)
      (await p)
      (is (nil? (:exec @state/app-state)) "the new file shows no run")
      (is (nil? (:scalar-result @state/app-state)) "the result of the old run does not show"))))

(deftest ^:async a-jvm-run-that-ends-after-a-load-leaves-the-new-file-alone
  (stub-window!)
  (install-mock-es!)
  (set! (.-fetch js/globalThis)
        (backend-fetch (atom nil) "n-15" #js {:count 1 :name "n" :results 2 :layers #js []}))
  (load-fixture! "jvm")
  (swap! state/app-state assoc :backend-available true)
  (let [p (ex/execute!)
        es (await (wait-for-es 0))]
    (state/set-loaded-flow! "g.cg" "U" flow-fixture)
    ((aget es "onmessage") (frame #js {:kind "execution-ended" :outcome "success" :count 1}))
    (await p)
    (is (nil? (:exec @state/app-state)) "the new file shows no run")
    (is (nil? (:scalar-result @state/app-state)) "the result of the old run does not show")
    (swap! state/app-state assoc :backend-available false)))

(.then (js/Promise.resolve (t/run-tests))
       (fn [results]
         (let [fail (or (get results "fail") 0)
               err  (or (get results "error") 0)]
           (when (pos? (+ fail err))
             (.exit js/process 1)))))
