;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-gui.map.queue-test
  "The queue of the map page: one job at a time, in order."
  (:require [cljs.test :as t :refer [deftest is]]
            ["../../../src/cg_gui/map/queue.mjs" :as queue]))

(defn- tick [] (js/Promise. (fn [res _] (js/setTimeout res 0))))

(deftest ^:async the-jobs-run-one-at-a-time-in-order
  (let [q (queue/make (js/Promise.resolve "ctx"))
        !release (atom nil)
        hold (fn [_ _] (js/Promise. (fn [res _] (reset! !release res))))
        seen #js []
        job (fn [ctx m] (.push seen #js [ctx m]) (js/Promise.resolve nil))]
    (queue/enqueue! q hold "a")
    (queue/enqueue! q job "b")
    (let [last-job (queue/enqueue! q job "c")]
      (await (tick))
      (is (= [] (mapv vec seen)) "a job waits for the job before it")
      (@!release nil)
      (await last-job))
    (is (= [["ctx" "b"] ["ctx" "c"]] (mapv vec seen)))))

(deftest ^:async a-failed-job-does-not-stop-the-queue
  (let [q (queue/make (js/Promise.resolve "ctx"))
        seen #js []]
    (queue/enqueue! q (fn [_ _] (js/Promise.reject (js/Error. "boom"))) "a")
    (await (queue/enqueue! q (fn [_ m] (.push seen m) (js/Promise.resolve nil)) "b"))
    (is (= ["b"] (vec seen)))))

(.then (js/Promise.resolve (t/run-tests))
       (fn [results]
         (let [fail (or (get results "fail") 0)
               err  (or (get results "error") 0)]
           (when (pos? (+ fail err))
             (.exit js/process 1)))))
