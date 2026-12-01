;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-vscode.commands-test
  "What package.json gives to VS Code. VS Code shows each command, and one
   with no handler fails with \"command not found\". In a folder that is not
   trusted, VS Code keeps the extension off and shows why."
  (:require [cljs.test :as t :refer [deftest is]]
            ["node:fs" :as fs]
            ["node:path" :as path]))

(defn- registered []
  (let [re (js/RegExp. "register-command! [^\"(]*\"(cg\\.[A-Za-z]+)\"" "g")]
    (set (mapcat (fn [f]
                   (map (fn [m] (aget m 1))
                        (.matchAll (fs/readFileSync (path/join "src/cg_vscode" f) "utf8") re)))
                 (filter (fn [f] (.endsWith f ".cljs"))
                         (fs/readdirSync "src/cg_vscode" #js {:recursive true}))))))

(defn- contributed []
  (let [c (.-contributes (js/JSON.parse (fs/readFileSync "package.json" "utf8")))
        ids (fn [entries] (keep (fn [e] (.-command e)) entries))]
    (set (concat (ids (.-commands c))
                 (mapcat ids (js/Object.values (or (.-menus c) #js {})))
                 (ids (or (.-keybindings c) #js []))))))

(deftest each-contributed-command-has-a-handler
  (let [handlers (registered)]
    (is (contains? handlers "cg.openMap") "the scan finds the handlers")
    (doseq [id (contributed)]
      (is (contains? handlers id) id))))

(deftest an-untrusted-folder-keeps-the-extension-off
  (let [u (.. (js/JSON.parse (fs/readFileSync "package.json" "utf8")) -capabilities -untrustedWorkspaces)]
    (is (false? (.-supported u)))
    (is (string? (.-description u)) "VS Code shows the reason")))

(.then (js/Promise.resolve (t/run-tests)) #(js/process.exit (if (t/successful? %) 0 1)))
