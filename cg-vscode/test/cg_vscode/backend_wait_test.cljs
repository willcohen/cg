;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-vscode.backend-wait-test
  "The wait for a started backend ends when the backend answers, when its
   process ends, or at the deadline."
  (:require [cljs.test :as t :refer [deftest is]]
            ["../../src/cg_vscode/backend_wait.mjs" :as bw]))

(defn- opts
  "Options for wait-for-reachable with a clock that each pause moves 1000 ms."
  [reachable-after alive?]
  (let [!t (atom 0)
        !polls (atom 0)]
    {:reachable? (fn [] (js/Promise.resolve (> (swap! !polls inc) reachable-after)))
     :alive? (fn [] alive?)
     :now (fn [] @!t)
     :pause (fn [] (swap! !t + 1000) (js/Promise.resolve nil))
     :deadline 10000
     :!polls !polls}))

(deftest ^:async a-backend-that-answers-ends-the-wait
  (is (true? (await (bw/wait-for-reachable (opts 2 true))))))

(deftest ^:async a-process-that-ended-ends-the-wait-at-once
  (let [o (opts 1000 false)]
    (is (false? (await (bw/wait-for-reachable o))))
    (is (= 1 @(:!polls o)) "one poll, and no wait to the deadline")))

(deftest ^:async the-deadline-ends-the-wait
  (let [o (opts 1000 true)]
    (is (false? (await (bw/wait-for-reachable o))))
    (is (= 12 @(:!polls o)))))

(.then (js/Promise.resolve (t/run-tests)) #(js/process.exit (if (t/successful? %) 0 1)))
