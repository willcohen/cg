;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-vscode.canvases-test
  "Two canvases of one document: the close of one keeps the state of the
   document for the other."
  (:require [cljs.test :as t :refer [deftest is]]
            ["../../src/cg_vscode/canvases.mjs" :as canvases]))

(def ^:private uri "file:///w/a.cg")

(def ^:private start {:editor/flow-editor-uris #{} :editor/panels {}})

(defn- with-doc-state [state]
  (-> state
      (assoc-in [:editor/overlay-ids uri] #{"binding-a"})
      (assoc-in [:editor/run-models uri] "m")))

(deftest the-other-canvas-keeps-the-state-of-the-document
  (let [a #js {:name "a"}
        b #js {:name "b"}
        two (with-doc-state (-> start (canvases/opened uri a) (canvases/opened uri b)))]
    (doseq [[gone kept] [[a b] [b a]]]
      (let [s (canvases/closed two uri gone)]
        (is (identical? kept (get-in s [:editor/panels uri])))
        (is (= "m" (get-in s [:editor/run-models uri])))
        (is (some? (get-in s [:editor/overlay-ids uri])))
        (is (contains? (:editor/flow-editor-uris s) uri))))))

(deftest the-last-canvas-takes-the-state-of-the-document
  (let [a #js {:name "a"}
        s (-> start (canvases/opened uri a) with-doc-state (canvases/closed uri a))]
    (is (nil? (get-in s [:editor/panels uri])) "no post goes to a closed canvas")
    (is (nil? (get-in s [:editor/run-models uri])))
    (is (nil? (get-in s [:editor/overlay-ids uri])))
    (is (not (contains? (:editor/flow-editor-uris s) uri)))))

(.then (js/Promise.resolve (t/run-tests)) #(js/process.exit (if (t/successful? %) 0 1)))
