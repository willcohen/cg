;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg.wasmts-setup
  "One-time wasmts setup for the dual-runtime .cljc test suites. cljs side
   only.

   wasmts must start before any cg module that builds a geometry. wasmts fills
   globalThis.wasmts on import, but it initializes asynchronously. A geometry
   call that runs too early fails, because globalThis.wasmts.geom is not
   defined. Because of this, each suite awaits this fn in its footer, before
   run-tests.

   JVM callers do not use this ns, because JTS is on the classpath."
  #?(:cljs (:require ["node:fs" :as fs]
                     ["node:path" :as node-path]
                     ["node:url" :as node-url])))

#?(:clj (set! *warn-on-reflection* true))

#?(:cljs
   (def wasmts-js-path
     "The wasmts loader bundle. wasmts-assets gives a worker the file: URL of
      this path. Paths resolve against process.cwd(). Run the test suites from
      the module root."
     (node-path/resolve "node_modules/@wcohen/wasmts/dist/wasmts.js")))

#?(:cljs
   (def wasmts-wasm-path
     (node-path/resolve "node_modules/@wcohen/wasmts/dist/wasmts.js.wasm")))

#?(:cljs
   (defn wasmts-assets
     "The loader URL and the .wasm bytes, with the keys cg.run/init-cg-workers!
      uses. A worker is a separate JS context. It cannot see the main-thread
      fetch shim below. Because of this, it needs the bytes. The URL is a
      file: URL, because Node reads C: as a scheme."
     []
     {:wasmts-js-url      (.-href (node-url/pathToFileURL wasmts-js-path))
      :wasmts-wasm-binary (fs/readFileSync wasmts-wasm-path)}))

#?(:cljs
   (defn ^:async init-wasmts!
     "Install globalThis.wasmts (single-threaded, main-thread). Idempotent:
      a second call returns the already-loaded module."
     []
     (if (and (.-wasmts js/globalThis) (.. js/globalThis -wasmts -geom))
       js/globalThis.wasmts
       (let [wasm-bin   (fs/readFileSync wasmts-wasm-path)
             orig-fetch (.-fetch js/globalThis)]
         (set! (.-__filename js/globalThis) wasmts-js-path)
         (set! (.-fetch js/globalThis)
               (fn [url]
                 (if (and url
                          (or (.endsWith url ".wasm")
                              (.includes url "wasmts.js.wasm")))
                   (js/Promise.resolve
                    #js {:ok true
                         :arrayBuffer
                         (fn []
                           (js/Promise.resolve
                            (.slice (.-buffer wasm-bin)
                                    (.-byteOffset wasm-bin)
                                    (+ (.-byteOffset wasm-bin)
                                       (.-byteLength wasm-bin)))))})
                   (.call orig-fetch js/globalThis url))))
         (await (js/import "@wcohen/wasmts/dist/wasmts.js"))
         ;; The module sets globalThis.wasmts.geom once its wasm is ready.
         (loop [ms 0]
           (when (and (not (some-> (.-wasmts js/globalThis) .-geom)) (< ms 30000))
             (await (js/Promise. (fn [resolve] (js/setTimeout resolve 20))))
             (recur (+ ms 20))))
         (when-not (and (.-wasmts js/globalThis) (.. js/globalThis -wasmts -geom))
           (throw (js/Error. "wasmts failed to initialize (globalThis.wasmts.geom missing)")))
         js/globalThis.wasmts))))
