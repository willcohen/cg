;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-gui.map.queue
  "The jobs of the map page, one at a time: a run or a REPL form. The trace
   listeners of cg see each run that is on, and the canvas must get the
   messages of one run.")

(defn make
  "A queue whose first job waits for `boot`, a Promise of the context of a
   job."
  [boot]
  (atom boot))

(defn enqueue!
  "Runs (f ctx m) after the jobs before it, and gives a Promise of its end. A
   failure does not stop the queue."
  [q f m]
  (let [p (.then @q
                 (fn [ctx] (.then (.catch (f ctx m) (fn [_] nil)) (fn [_] ctx))))]
    (reset! q p)
    p))
