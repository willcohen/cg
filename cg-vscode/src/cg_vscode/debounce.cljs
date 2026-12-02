;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-vscode.debounce
  "A debounce for each key, such as the URI of a document. No vscode require,
   so that a node test loads it.")

(defn keyed
  "A fn of a key and a thunk. It calls the thunk after `ms` with no other call
   for the same key, and a later call for that key replaces the waiting thunk.
   `set-timer` and `clear-timer` are js/setTimeout and js/clearTimeout unless
   a test gives others."
  ([ms] (keyed ms js/setTimeout js/clearTimeout))
  ([ms set-timer clear-timer]
   (let [!timers (atom {})]
     (fn [k thunk]
       (when-let [t (get @!timers k)]
         (clear-timer t))
       (swap! !timers assoc k (set-timer (fn []
                                           (swap! !timers dissoc k)
                                           (thunk))
                                         ms))))))
