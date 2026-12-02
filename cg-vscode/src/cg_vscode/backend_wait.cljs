;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-vscode.backend-wait
  "The wait for a JVM backend that the extension started. No vscode require,
   so that a node test loads it.")

(defn ^:async wait-for-reachable
  "Polls until the backend is reachable, its process ends, or the deadline
   passes. Gives a Promise of a boolean. `reachable?` gives a Promise of a
   boolean, `alive?` is false after the process ends, `now` gives epoch ms,
   and `pause` gives a Promise that resolves after the poll interval."
  [{:keys [reachable? alive? now pause deadline] :as opts}]
  (if (await (reachable?))
    true
    (if (or (not (alive?)) (> (now) deadline))
      false
      (do (await (pause))
          (await (wait-for-reachable opts))))))
