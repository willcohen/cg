;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg.cli-file-test
  "cli/run-model-file gives the name of the file to the run on both runtimes,
   because a .cg file reads it with run/script-file. boston.cg runs its
   analysis only when run/script-file names it."
  #?(:clj (:require [clojure.test :refer [deftest is]]
                    [clojure.java.io :as io]
                    [clojure.string :as str]
                    [cg.cli :as cli]
                    [cg.run :as run]
                    [cg.test-runner :refer [after]])
     :cljs (:require [cljs.test :refer [deftest is]]
                     ["node:fs" :as fs]
                     ["node:os" :as os]
                     ["node:path" :as node-path]
                     ["../../src/cg/cli.mjs" :as cli]
                     ["./wasmts_setup.mjs" :refer [init_wasmts_BANG_]]
                     ["./test_runner.mjs" :refer [run_tests_and_exit_BANG_ after]]))
  #?(:clj (:import (java.nio.file Files)
                   (java.nio.file.attribute FileAttribute))))

#?(:clj (set! *warn-on-reflection* true))

(def ^:private checked-name "script-file-check.cg")

(def ^:private checked-text
  (str "(require '[cg.run :as run])
(require '[cg.feature :as f])
(require '[cg.geo :as geo])
(require '[cg.macros :refer [item->]])
(def named (when-not (= \"" checked-name "\" (run/script-file))
             (throw (ex-info \"run/script-file does not name the file\" {}))))
(def pts [(f/point 0 0)])
(def buffered (item-> :pts (geo/buffer 1)))"))

(defn- checked-file
  "Write the check to a new folder, and give its path."
  []
  #?(:clj (let [dir (Files/createTempDirectory "cg-cli-file-test" (make-array FileAttribute 0))
                f (.toFile (.resolve dir ^String checked-name))]
            (spit f checked-text)
            (.getPath f))
     :cljs (let [dir (fs/mkdtempSync (node-path/join (os/tmpdir) "cg-cli-file-test-"))
                 f (node-path/join dir checked-name)]
             (fs/writeFileSync f checked-text)
             f)))

(defn- delete-checked-file!
  "Delete the file of checked-file and its folder."
  [f]
  #?(:clj (let [f (io/file f)]
            (io/delete-file f true)
            (io/delete-file (.getParentFile f) true))
     :cljs (fs/rmSync (node-path/dirname f) #js {:recursive true :force true})))

(deftest run-model-file-names-the-file-for-the-run
  (let [f (checked-file)]
    (after (cli/run-model-file f)
           (fn [code]
             (delete-checked-file! f)
             (is (= 0 code))
             #?(:clj (is (nil? (run/script-file)) "nil outside a run"))))))


#?(:clj
   (do
     (defn- temp-cg [text]
       (let [f (java.io.File/createTempFile "cli" ".cg")]
         (.deleteOnExit f) (spit f text) (.getPath f)))

     (def ^:private plain-model
       (str "(require '[cg.dataset :as ds])\n(require '[cg.feature :as f])\n"
            "(require '[cg.geo :as geo])\n(require '[cg.macros :refer [table->]])\n"
            "(def shapes (ds/->dataset {:geometry [(f/point 0 0)] :name [\"a\"]}))\n"
            "(def buffered (table-> :shapes (geo/buffer 1.0)))"))

     ;; On the branch each of these exits the JVM of the test run.
     (deftest a-command-on-a-missing-file-gives-its-code
       (is (= 1 (cli/show-model "/nope/missing.cg")))
       (is (= 1 (cli/generate "/nope/missing.cg")))
       (is (false? (cli/validate "/nope/missing.cg")))
       (is (= 1 (cli/generate (temp-cg plain-model) {:binding "nope"}))))

     (deftest show-model-finds-a-binding-by-its-name
       (is (= 0 (cli/show-model (temp-cg plain-model) {:binding "buffered"}))))

     (deftest show-model-reads-a-module-with-an-ns-form
       (is (= 0 (cli/show-model
                 (temp-cg (str "(ns probe.model (:require [cg.dataset :as ds] [cg.feature :as f]"
                               " [cg.geo :as geo] [cg.macros :refer [table->]]))\n"
                               "(def shapes (ds/->dataset {:geometry [(f/point 0 0)] :name [\"a\"]}))\n"
                               "(def buffered (table-> :shapes (geo/buffer 1.0)))"))))))

     (deftest a-ds-rung-generates-with-its-alias
       (is (str/includes?
            (with-out-str
              (cli/generate (temp-cg (str/replace plain-model "(geo/buffer 1.0)"
                                                  "(geo/buffer 1.0) (ds/summarize {:n :count})"))))
            "(ds/summarize")))))

#?(:cljs (-> (init_wasmts_BANG_)
             (.then (fn [_] (run_tests_and_exit_BANG_ "cg.cli-file-test")))))
