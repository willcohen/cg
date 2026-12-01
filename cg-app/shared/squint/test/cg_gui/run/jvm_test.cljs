;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-gui.run.jvm-test
  "The client of the JVM backend with a stub transport."
  (:require [cljs.test :as t :refer [deftest is]]
            ["../../../src/cg_gui/run/jvm.mjs" :as jvm]))

(defn- stub-send
  "A send that records each request in `calls` and answers from `answers`, a
   map of \"METHOD path\" to #js {:status :body}. Any other request gets 500."
  [calls answers]
  (fn [method path headers body]
    (.push calls #js {:method method :path path :headers headers :body body})
    (js/Promise.resolve (or (get answers (str method " " path))
                            #js {:status 500 :body #js {:error "no stub"}}))))

(defn- ok [body] #js {:status 200 :body body})

(deftest ^:async the-dataset-vars-and-the-body-of-a-fetch
  (let [calls #js []
        send (stub-send calls {"GET /api/session/vars"
                               (ok #js {:vars #js [#js {:name "parcels" :type "dataset"}
                                                   #js {:name "m" :type "map"}]})
                               "POST /api/data/parcels" (ok #js {:type "FeatureCollection"})
                               "POST /api/data/big%3F" (ok #js {:type "FeatureCollection"})})]
    (is (= ["parcels"] (vec (:names (await (jvm/dataset-var-names send "s-1"))))))
    (is (= "FeatureCollection"
           (aget (:fc (await (jvm/fetch-dataset send "s-1" "parcels" {:bbox #js [0 0 1 1] :limit 10})))
                 "type")))
    (let [body (aget (aget calls 1) "body")]
      (is (= 10 (aget body "limit")))
      (is (= [0 0 1 1] (vec (aget body "bbox")))))
    (is (some? (:fc (await (jvm/fetch-dataset send "s-1" "big?" {}))))
        "a var name with ? stays in the path")))

(deftest ^:async the-root-of-a-load-and-the-repl-of-a-session
  (let [calls #js []
        send (stub-send calls {"POST /api/session/load" (ok #js {:vars #js []})
                               "POST /api/session/repl" (ok #js {:port 7})})]
    (await (jvm/load-session send "s-1" "(def a 1)" "a.cg" "/w/proj"))
    (is (= "/w/proj" (aget (aget (aget calls 0) "body") "root")))
    (is (= {:port 7} (await (jvm/start-repl send "s-1"))))))

(deftest ^:async with-session-creates-a-session-then-reuses-it
  (let [!sid (atom nil)
        calls #js []
        send (stub-send calls {"POST /api/session/create" (ok #js {:session-id "s-1"})})]
    (is (= "s-1" (await (jvm/with-session send !sid (fn [sid] (js/Promise.resolve sid))))))
    (is (= "s-1" (await (jvm/with-session send !sid (fn [sid] (js/Promise.resolve sid))))))
    (is (= 1 (.-length calls)))))

(deftest ^:async with-session-tries-again-in-a-new-session-on-expiry
  (let [!sid (atom "old")
        seen #js []
        send (stub-send #js [] {"POST /api/session/create" (ok #js {:session-id "new"})})
        r (await (jvm/with-session send !sid
                   (fn [sid]
                     (.push seen sid)
                     (js/Promise.resolve (if (= sid "old") {:expired true} {:ok 7})))))]
    (is (= ["old" "new"] (vec seen)))
    (is (= {:ok 7} r))
    (is (= "new" @!sid))))

(deftest ^:async with-session-gives-an-error-when-the-new-session-expires-too
  (let [send (stub-send #js [] {"POST /api/session/create" (ok #js {:session-id "new"})})]
    (is (= {:error "HTTP 404 in a new session too"}
           (await (jvm/with-session send (atom "old") (fn [_] (js/Promise.resolve {:expired true}))))))))

(.then (js/Promise.resolve (t/run-tests))
       (fn [results]
         (let [fail (or (get results "fail") 0)
               err  (or (get results "error") 0)]
           (when (pos? (+ fail err))
             (.exit js/process 1)))))
