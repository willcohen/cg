;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg.pool-terminate-test
  "After terminate-cg-workers!, init-cg-workers! refuses with a message. A
   suite of its own, because it ends the pool of its process."
  #?(:cljs (:require [cljs.test :refer [deftest is]]
                     ["../../src/cg/run.mjs" :as run]
                     ["./pool_setup.mjs" :refer [init_cg_pool_BANG_]]
                     ["./test_runner.mjs" :refer [run_tests_and_exit_BANG_ after error-message]])))

#?(:clj (set! *warn-on-reflection* true))

#?(:cljs
   (deftest a-second-pool-after-terminate-refuses
     (after (-> (run/terminate-cg-workers!)
                (.then (fn [_] (error-message #(init_cg_pool_BANG_ {})))))
            (fn [msg]
              (is (some? msg) "a second init throws")
              (is (.includes (str msg) "terminated its worker pool") (str msg))))))

#?(:cljs (-> (init_cg_pool_BANG_ {})
             (.then (fn [_] (run_tests_and_exit_BANG_ "cg.pool-terminate-test")))))
