;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-vscode.canvases
  "The canvases of each .cg document in the state of the extension. VS Code
   can show one document in two canvases. No vscode require, so that a node
   test loads it.")

(defn opened
  "`state` with `panel` as a canvas of the document `uri-str`. The host posts
   to the last canvas that opened."
  [state uri-str panel]
  (-> state
      (update :editor/flow-editor-uris conj uri-str)
      (update-in [:editor/canvases uri-str] (fn [ps] (conj (or ps []) panel)))
      (assoc-in [:editor/panels uri-str] panel)))

(defn closed
  "`state` with no `panel`. The document keeps its state while another canvas
   shows it."
  [state uri-str panel]
  (let [others (filterv (fn [p] (not (identical? p panel)))
                        (get-in state [:editor/canvases uri-str]))]
    (if (seq others)
      (-> state
          (assoc-in [:editor/canvases uri-str] others)
          (assoc-in [:editor/panels uri-str] (last others)))
      (-> state
          (update :editor/flow-editor-uris disj uri-str)
          (update :editor/canvases dissoc uri-str)
          (update :editor/panels dissoc uri-str)
          (update :editor/overlay-ids dissoc uri-str)
          (update :editor/run-models dissoc uri-str)))))
