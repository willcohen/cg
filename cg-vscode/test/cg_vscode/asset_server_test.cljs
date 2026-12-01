;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-vscode.asset-server-test
  "The asset server of the map webview serves the files of its roots and its
   aliases, and no file outside them."
  (:require [cljs.test :as t :refer [deftest is]]
            ["node:fs" :as fs]
            ["node:http" :as http]
            ["node:os" :as os]
            ["node:path" :as path]
            ["../../src/cg_vscode/asset_server.mjs" :as asset-server]))

(defn- tmp-tree
  "A folder with public/a.mjs, and two files next to public."
  []
  (let [dir (fs/mkdtempSync (path/join (os/tmpdir) "cg-assets-"))
        pub (path/join dir "public")]
    (fs/mkdirSync pub)
    (fs/writeFileSync (path/join pub "a.mjs") "export const a = 1;")
    (fs/writeFileSync (path/join dir "secret.txt") "secret")
    (fs/writeFileSync (path/join dir "worker.mjs") "worker")
    {:dir dir :pub pub}))

(defn- fetch [port url-path]
  (js/Promise.
   (fn [resolve reject]
     (-> (http/get #js {:host "127.0.0.1" :port port :path url-path}
                   (fn [^js res]
                     (let [chunks #js []]
                       (.on res "data" (fn [c] (.push chunks c)))
                       (.on res "end"
                            (fn []
                              (resolve #js {:status (.-statusCode res)
                                            :type (aget (.-headers res) "content-type")
                                            :cors (aget (.-headers res) "access-control-allow-origin")
                                            :body (.toString (js/Buffer.concat chunks) "utf8")}))))))
         (.on "error" reject)))))

(deftest a-file-in-a-root-has-a-url
  (let [pub (path/resolve "public")
        roots {"public" pub}]
    (is (= "/public/a.mjs" (asset-server/url-for roots (path/join pub "a.mjs"))))
    (is (nil? (asset-server/url-for roots (path/resolve "secret.txt"))))))

(deftest ^:async the-server-serves-only-its-roots-and-aliases
  (let [{:keys [dir pub]} (tmp-tree)
        ^js srv (await (asset-server/start! {"public" pub}
                                            {"/public/w.mjs" (path/join dir "worker.mjs")}))
        port (.. srv address -port)]
    (try
      (let [r (await (fetch port "/public/a.mjs"))]
        (is (= 200 (aget r "status")))
        (is (= "text/javascript" (aget r "type")))
        (is (= "*" (aget r "cors")) "a module script of the webview loads with CORS")
        (is (= "export const a = 1;" (aget r "body"))))
      (is (= "worker" (aget (await (fetch port "/public/w.mjs")) "body")) "an alias")
      (doseq [p ["/public/../secret.txt" "/public/%2e%2e/secret.txt" "/public/..%2fsecret.txt"
                 "/other/a.mjs" "/public/missing.mjs" "/public/%E0%A4%A"
                 "/constructor/a.mjs" "/public/a%00.mjs"]]
        (is (= 404 (aget (await (fetch port p)) "status")) p))
      (finally
        (.close srv)
        (fs/rmSync dir #js {:recursive true :force true})))))

(.then (js/Promise.resolve (t/run-tests)) #(js/process.exit (if (t/successful? %) 0 1)))
