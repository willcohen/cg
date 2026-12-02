;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-vscode.debounce-test
  "A debounce for each document: two quick edits of one document lint one
   time, and an edit of another document does not cancel it."
  (:require [cljs.test :as t :refer [deftest is]]
            ["../../src/cg_vscode/debounce.mjs" :as debounce]))

(defn- fake-timers
  "A set-timer and a clear-timer that keep the timers in an atom, and a fn
   that fires the timers that are left."
  []
  (let [!timers (atom {})
        !n (atom 0)]
    {:set (fn [f _ms] (let [id (swap! !n inc)] (swap! !timers assoc id f) id))
     :clear (fn [id] (swap! !timers dissoc id))
     :fire! (fn [] (let [fs (vals @!timers)] (reset! !timers {}) (run! (fn [f] (f)) fs)))}))

(deftest two-calls-for-one-key-run-the-last-thunk-once
  (let [{:keys [set clear fire!]} (fake-timers)
        call (debounce/keyed 250 set clear)
        !ran (atom [])]
    (call "a.cg" (fn [] (swap! !ran conj 1)))
    (call "a.cg" (fn [] (swap! !ran conj 2)))
    (fire!)
    (is (= [2] @!ran))))

(deftest a-call-for-another-key-keeps-the-first
  (let [{:keys [set clear fire!]} (fake-timers)
        call (debounce/keyed 250 set clear)
        !ran (atom #{})]
    (call "a.cg" (fn [] (swap! !ran conj "a")))
    (call "b.cg" (fn [] (swap! !ran conj "b")))
    (fire!)
    (is (= #{"a" "b"} @!ran))))

(.then (js/Promise.resolve (t/run-tests)) #(js/process.exit (if (t/successful? %) 0 1)))
