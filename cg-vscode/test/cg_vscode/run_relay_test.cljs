;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-vscode.run-relay-test
  "The canvas messages of a JS run in the CG Map tab."
  (:require [cljs.test :as t :refer [deftest is]]
            ["../../src/cg_vscode/run_relay.mjs" :as relay]))

(def ^:private file "/w/cg/examples/parcel.cg")

(defn- types [msgs] (mapv (fn [m] (aget m "type")) msgs))

(deftest a-run-start-and-its-trace-go-to-the-canvas
  (let [evt #js {:kind "proc-start" :pid "drawn__map-layer-1"}
        [started] (relay/canvas-messages #js {:type "cg/run-started" :model "drawn"} file)
        [trace] (relay/canvas-messages #js {:type "cg/trace-event" :event evt} file)]
    (is (= "cg/run-started" (aget started "type")))
    (is (= file (aget started "file")))
    (is (= "cg/trace-event" (aget trace "type")))
    (is (identical? evt (aget trace "event")))))

(deftest a-run-ends-with-a-line-and-a-success
  (let [msgs (relay/canvas-messages #js {:type "cg/run-ended" :outcome "success" :count 2
                                         :layer "drawn"} file)]
    (is (= ["cg/run-output" "cg/run-ended"] (types msgs)))
    (is (= "success" (aget (second msgs) "outcome")))
    (is (= 2 (aget (second msgs) "count"))))
  (doseq [[end line] [[{:count 2 :layer "drawn"}
                       "ran on the JS backend: 2 results, map layer cgdata-drawn in the CG Map tab\n"]
                      [{:count 1} "ran on the JS backend: 1 result, no map layer\n"]]]
    (is (= line (aget (first (relay/canvas-messages (assoc end :type "cg/run-ended" :outcome "success")
                                                    file))
                      "text")))))

(deftest a-failed-run-gives-the-message-of-the-error
  (let [msg #js {:type "cg/run-error" :message "boom"}]
    (is (identical? msg (first (relay/canvas-messages msg file))))))

(deftest the-other-map-messages-give-nothing
  (doseq [t ["cg/ready" "cg/viewport-settled" "cg/map-error"]]
    (is (= [] (relay/canvas-messages #js {:type t} file)) t)))

(.then (js/Promise.resolve (t/run-tests)) #(js/process.exit (if (t/successful? %) 0 1)))
