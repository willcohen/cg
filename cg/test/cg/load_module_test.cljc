;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

;; run/load-module on both runtimes, with the shape of parcel.cg and
;; zoning.cg: a load cycle, an alias that a require makes after the
;; load-module, a def that reads the other module while it loads, a helper
;; name that both modules define, an op, and clojure.string. On the JS
;; runtime load-module is async, and it registers the op from the parser decl.
;; The module's op also runs as a rung under its module's alias, as
;; parcel.cg's ops do in the zoning chain.
(ns cg.load-module-test
  #?(:clj (:require [clojure.test :refer [deftest is testing use-fixtures]]
                    [cg.run :as run]
                    [cg.geo :as geo]
                    [cg.feature :as feature]
                    [cg.util :as util]
                    [clojure.string :as str]
                    [cg.test-runner :refer [after error-message]])
     :cljs (:require [cljs.test :refer [deftest is testing]]
                     ["../../src/cg/run.mjs" :as run]
                     ["../../src/cg/geo.mjs" :as geo]
                     ["../../src/cg/feature.mjs" :as feature]
                     ["../../src/cg/util.mjs" :as util]
                     ["../../src/cg/parser/core.mjs" :as parser]
                     [clojure.string :as str]
                     ["node:fs" :as fs]
                     ["node:os" :as os]
                     ["node:path" :as node-path]
                     ["./wasmts_setup.mjs" :refer [init_wasmts_BANG_]]
                     ["./test_runner.mjs" :refer [run_tests_and_exit_BANG_ after error-message]]))
  #?(:clj (:import (java.io File)
                   (java.nio.file Files)
                   (java.nio.file.attribute FileAttribute))))

#?(:clj (set! *warn-on-reflection* true))

(def ^:private mod-a "test/fixtures/modules/mod_a.cg")

(def ^:private pair-src
  "(require '[test.mod-a :as a]) (a/pair)")

(def ^:private area-src
  "(require '[test.mod-a :as a]) (require '[cg.feature :as f])
   (a/area-of (f/polygon [[0 0] [10 0] [10 10] [0 10] [0 0]]))")

;; The rung that zoning chain rungs look like: a module op under the
;; module's alias.
(def ^:private rung-src
  "(require '[cg.macros :refer [item->]]) (require '[test.mod-a :as a])
   (item-> :squares (a/area-of))")

(defn- square []
  (feature/polygon [[0 0] [10 0] [10 10] [0 10] [0 0]]))

(defn- check-pair! [pair]
  (is (= ["a" "b" "A" "HELLO"] (vec pair))
      "each module keeps its own helper, and cross-module calls resolve"))

(defn- check-area! [area]
  (is (= (geo/area (feature/polygon [[0 0] [10 0] [10 10] [0 10] [0 0]])) area)))

(defn- check-rung! [result]
  (is (= [(geo/area (square))] (vec result))))

(deftest load-module-with-a-cycle
  (testing "mod_a loads mod_b, which loads mod_a"
    (after (run/load-module mod-a)
           (fn [info]
             (is (= "test.mod-a" (str (:ns-name info))))
             (check-pair! (run/eval-cg pair-src))
             (check-area! (run/eval-cg area-src))))))

(deftest module-op-as-an-item-rung
  (after (run/load-module mod-a)
         (fn [_]
           (after (run/run-model (run/eval-cg rung-src) {:squares [(square)]} {})
                  check-rung!))))

;; A module's rung must get the param names of an op of a module that it
;; loads. On the JS runtime the module compiles before its own load-module
;; calls run, as boston.cg did under a file that loaded it.
(def ^:private rung-user "test/fixtures/modules/mod_rung_user.cg")

(def ^:private scale-src
  "(require '[test.mod-rung-user :as u]) (u/scale-model 3 {:factor 2})")

(deftest a-module-rung-binds-the-params-of-an-op-that-it-loads
  (after (run/load-module rung-user)
         (fn [_]
           (after (run/run-model (run/eval-cg scale-src) {:xs [1 2]} {})
                  #(is (= [6 12] (vec %)))))))

;; cg.cache/version-hash runs on the JS runtime too, because a flow file
;; computes the key of a checkpoint when it loads. The hash differs between
;; the runtimes.
(def ^:private cache-hash-src
  "(require '[cg.cache :as cache]) (cache/version-hash [\"0a1b2c3d\" \"2026-07-31\"])")

(defn- check-hash! [h]
  (is (and (string? h) (= 8 (count h))) "eight hex digits"))

(deftest cache-version-hash-runs-on-both-runtimes
  (after (run/load-module "src/cg/cache.cg")
         (fn [_]
           (let [h (run/eval-cg cache-hash-src)]
             (check-hash! h)
             #?(:clj (is (= "214a0400" h) "the JVM hash of this key"))))))

#?(:clj
   (deftest prune-stale-keeps-the-files-of-a-longer-layer-name
     (let [dir (str (Files/createTempDirectory "cg-prune" (make-array FileAttribute 0)))
           names ["p-zoning-aaaaaaaa.gpkg" "p-zoning-cccccccc.gpkg" "p-zoning-overlay-bbbbbbbb.gpkg"]]
       (doseq [n names] (spit (str dir "/" n) ""))
       (run/load-module "src/cg/cache.cg")
       (run/eval-cg (str "(require '[cg.cache :as cache]) (cache/prune-stale! "
                         (pr-str dir) " \"p-zoning-\" \"cccccccc\")"))
       (is (= #{"p-zoning-cccccccc.gpkg" "p-zoning-overlay-bbbbbbbb.gpkg"}
              (set (.list (java.io.File. dir))))))))

(def ^:private aliased "test/fixtures/modules/mod_alias.cg")

(deftest a-rung-head-uses-an-alias-of-the-module-ns-form
  (-> (after (run/load-module aliased)
             (fn [_]
               (run/run-model (run/eval-cg "(require '[test.mod-alias :as ma]) ma/grown")
                              {:pts (run/eval-cg "(require '[test.mod-alias :as ma]) ma/pts")}
                              {:timeout-ms 20000})))
      (after (fn [r] (is (= 1 (count r)) (pr-str r))))))

;; A module's ns name may carry metadata; the name is the symbol after
;; it.
(def ^:private marked "test/fixtures/modules/mod_marked.cg")

(def ^:private twice-src
  "(require '[test.mod-marked :as mm]) (mm/twice 21)")

(deftest a-marked-module-loads-under-its-name
  (after (run/load-module marked)
         (fn [info]
           (is (= "test.mod-marked" (str (:ns-name info))))
           (is (= 42 (run/eval-cg twice-src))))))

;; A consumer of the library runs in a folder that has no src/cg/. The
;; JVM then reads a library module from the classpath. test/ is a classpath
;; root, and this path is not a file from the working folder.
#?(:clj
   (deftest a-path-that-is-not-a-file-loads-from-the-classpath
     (is (= "test.mod-res" (str (:ns-name (run/load-module "fixtures/modules/mod_res.cg")))))
     (is (= "resource" (run/eval-cg "(require '[test.mod-res :as res]) res/origin")))))

(defn- temp-dir
  "A new folder. Its path has forward slashes, because a test puts it in a
   CG string, where a backslash of win32 is an escape."
  []
  (str/replace #?(:clj (str (Files/createTempDirectory "cg-load-module" (make-array FileAttribute 0)))
                  :cljs (fs/mkdtempSync (node-path/join (os/tmpdir) "cg-load-module")))
               "\\" "/"))

(defn- delete-dir! [dir]
  #?(:clj (doseq [^File f (reverse (file-seq (File. ^String dir)))] (.delete f))
     :cljs (fs/rmSync dir #js {:recursive true :force true})))

(def ^:private made-dirs (atom []))

(defn- temp-dir!
  "A new folder from temp-dir, which delete-temp-dirs! deletes at the end of
   the suite, also after a test that fails or stops the suite."
  []
  (let [d (temp-dir)]
    (swap! made-dirs conj d)
    d))

(defn- delete-temp-dirs! []
  (run! delete-dir! @made-dirs))

#?(:clj (use-fixtures :once (fn [t] (try (t) (finally (delete-temp-dirs!))))))

;; On Node, a path that is not a file from the working folder loads from the
;; cg package, two folders above src/cg/run.mjs.
#?(:cljs
   (deftest a-path-that-is-not-a-file-loads-from-the-package
     (let [dir (temp-dir)
           cwd (js/process.cwd)]
       (js/process.chdir dir)
       (after (.finally (run/load-module "test/fixtures/modules/mod_res.cg")
                        (fn [] (js/process.chdir cwd) (delete-dir! dir)))
              (fn [info]
                (is (= "test.mod-res" (str (:ns-name info))))
                (is (= "resource" (run/eval-cg "(require '[test.mod-res :as res]) res/origin"))))))))

;; A module that fails to load must run again on the next load: when its
;; dep is missing, and when its text does not compile.
(deftest a-module-that-fails-on-a-missing-dep-loads-again
  (let [dir (temp-dir!)
        user (str dir "/user.cg")
        dep (str dir "/dep.cg")]
    (util/write-file! user (str "(ns test.mod-late-user (:require [cg.run :as run]))\n"
                                "(run/load-module \"" dep "\")\n"
                                "(def ran 1)\n"))
    (after (error-message #(run/load-module user))
           (fn [msg]
             (is (some? msg))
             (util/write-file! dep "(ns test.mod-late-dep)\n")
             (after (run/load-module user)
                    (fn [_]
                      (is (= 1 (run/eval-cg "(require '[test.mod-late-user :as u]) u/ran")))))))))

(deftest a-module-that-does-not-compile-loads-again
  (let [bad (str (temp-dir!) "/bad.cg")]
    (util/write-file! bad "(ns test.mod-bad)\n(def fixed 1\n")
    (after (error-message #(run/load-module bad))
           (fn [msg]
             (is (some? msg))
             (util/write-file! bad "(ns test.mod-bad)\n(def fixed 2)\n")
             (after (run/load-module bad)
                    (fn [_]
                      (is (= 2 (run/eval-cg "(require '[test.mod-bad :as b]) b/fixed")))))))))

;; The JVM runs no load-module form in a comment, a #_ form or a (comment ...)
;; form, so JS reads no file for one.
(def ^:private dead-loads
  (str ";; (run/load-module \"no/such/a.cg\")\n"
       "#_(run/load-module \"no/such/b.cg\")\n"
       "(comment (run/load-module \"no/such/c.cg\"))\n"))

(deftest a-module-reads-no-file-for-a-load-that-cannot-run
  (let [user (str (temp-dir!) "/user.cg")]
    (util/write-file! user (str "(ns test.mod-dead-loads (:require [cg.run :as run]))\n"
                                dead-loads
                                "(def ran 1)\n"))
    (after (run/load-module user)
           (fn [_]
             (is (= 1 (run/eval-cg "(require '[test.mod-dead-loads :as u]) u/ran")))))))

(deftest a-run-reads-no-file-for-a-load-that-cannot-run
  (after (run/run-file (str "(require '[cg.run :as run])\n"
                            "(require '[cg.feature :as f])\n"
                            "(require '[cg.geo :as geo])\n"
                            "(require '[cg.macros :refer [item->]])\n"
                            dead-loads
                            "(def pts [(f/point 0 0)])\n"
                            "(def m (item-> :pts (geo/buffer 1)))"))
         #(is (= "m" (:model %)))))


#?(:cljs
   (def ^:private reload-text
     (atom "(ns test.reload)\n(set! (.-cgReloadProbe js/globalThis) 1)\n")))

#?(:cljs
   (deftest an-edited-module-loads-again
     (run/set-module-reader! (fn [_] @reload-text))
     (after (-> (run/load-module "mem/reload.cg")
                (.then (fn [_]
                         (reset! reload-text "(ns test.reload)\n(set! (.-cgReloadProbe js/globalThis) 2)\n")
                         (run/load-module "mem/reload.cg")))
                (.finally (fn [] (run/set-module-reader! nil))))
            (fn [_] (is (= 2 (.-cgReloadProbe js/globalThis)))))))

;; A module can pick the path of its dep at run time. The JS runtime must wait
;; for that load too, or the defs of the dep read as undefined.
(deftest a-module-path-can-be-any-form
  (after (run/load-module "test/fixtures/modules/mod_expr_user.cg")
         (fn [_] (is (= 7 (run/eval-cg "(require '[test.mod-expr-user :as u]) u/got"))))))

;; A module names a module of its own folder by its file name. A path from
;; the project root still names the same module.
(deftest a-module-loads-a-module-of-its-folder
  (after (run/load-module "test/fixtures/modules/near/near_user.cg")
         (fn [_] (is (= [11 7] (vec (run/eval-cg "(require '[test.near-user :as u]) u/got")))))))

#?(:cljs (-> (init_wasmts_BANG_)
             (.then (fn [_] (parser/init! nil)))
             (.then (fn [_] (run_tests_and_exit_BANG_ delete-temp-dirs! "cg.load-module-test")))))
