;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-vscode.exec-webview
  "The 'CG Map' webview tab. It runs a .cg on the shared JS backend of the web app
   and shows its dataset output on a MapLibre map."
  (:require ["vscode" :as vscode]
            ["path" :as path]
            [cg-vscode.asset-server :as asset-server]
            [cg-vscode.exec-html :as exec-html]
            [cg-vscode.extension.lifecycle :as lc]
            [cg-vscode.extract :as extract]
            [cg-vscode.modules :as modules]
            ["../../../cg-app/shared/squint/src/cg_gui/run/lane.mjs" :as lane]
            [cg-vscode.run-relay :as relay]
            [cg-vscode.run-status :as run-status]
            [cg-vscode.runtime :as runtime]
            [cg-vscode.runtime.jvm-client :as jvm]
            [cg-vscode.doc :as doc]))

(defonce ^:private !panel (atom nil))
(defonce ^:private !ready (atom false))
(defonce ^:private !last-run (atom nil))
;; {:uri :file} of each JS run in the tab, oldest first. The run messages go
;; to the canvas of the first one.
(defonce ^:private !run-docs (atom []))
(defonce ^:private !map-session (atom nil))
(defonce ^:private !jvm-port (atom nil))
(defonce ^:private !last-vars (atom nil))
;; A newer viewport refetch supersedes one in flight.
(defonce ^:private !refetch-gen (atom 0))

(defn- resolve-dirs [^js extension-uri]
  (let [repo (path/resolve (.-fsPath extension-uri) "..")]
    {:public-dir (path/join repo "cg-app" "shared" "ui" "public")
     :wasmts-dir (path/join repo "cg" "node_modules" "@wcohen" "wasmts" "dist")
     :cg-dist-dir (path/join repo "cg" "dist")
     :grammar-dir (path/join repo "cg" "node_modules" "@yogthos" "tree-sitter-clojure")}))

(defn- post-pending! [^js panel]
  (when-let [^js m @!last-run]
    (.. panel -webview (postMessage m))))

(defn- post-status! [^js panel ^js text]
  (when (identical? panel @!panel)
    (.. panel -webview (postMessage #js {:type "cg/status" :text text}))))

(defn- stash-and-post! [^js panel ^js msg]
  (when (identical? panel @!panel)
    (reset! !last-run msg)
    (when @!ready (post-pending! panel))))

(defn- post-needs-backend!
  "The :unsupported route: the .cg needs the JVM backend (load-module or file I/O)
   and the backend is not reachable."
  [^js panel ^js channel ^js cg-uri]
  (reset! !last-run nil)
  (let [msg (str (.-fsPath cg-uri)
                 " needs the JVM backend (it uses run/load-module or local-file "
                 "I/O), but the CG backend is unreachable — start it with "
                 "`bb backend:dev`.")]
    (when channel (.appendLine channel (str "CG map: " msg)))
    (vscode/window.showWarningMessage (str "CG map: " msg))
    (post-status! panel "needs the JVM backend, which is unreachable (bb backend:dev)")))

(defn- post-refused!
  "The :refused route: the runtime choice is `jvm` and the backend is down.
   There is no fallback to JS."
  [^js panel ^js channel]
  (reset! !last-run nil)
  (let [msg "runtime is set to jvm but the CG backend is unreachable — start it with `bb backend:dev`."]
    (when channel (.appendLine channel (str "CG map: " msg)))
    (vscode/window.showErrorMessage (str "CG map: " msg))
    (post-status! panel "jvm runtime selected — backend unreachable")))

(defn- ensure-map-session!
  "The JVM session id of the tab, created when there is none. Promise<sid>."
  [port]
  (if-let [sid @!map-session]
    (js/Promise.resolve sid)
    (-> (jvm/create-session port)
        (.then (fn [sid] (reset! !map-session sid) sid)))))

(defn- render-jvm-result!
  "Posts the result of run->layers: cg/layers on success, or shows :error. The
   caller handles :expired."
  [^js panel ^js channel result]
  (if (:error result)
    (do (when channel (.appendLine channel (str "CG map (JVM): run FAILED — " (:error result))))
        (vscode/window.showErrorMessage (str "CG map (JVM) run failed: " (:error result))))
    (let [layers (:layers result)
          warnings (:warnings result)]
      (when (and channel warnings (pos? (.-length warnings)))
        (.forEach warnings (fn [w] (.appendLine channel (str "CG map (JVM): " w)))))
      (if (and layers (pos? (.-length layers)))
        (do (stash-and-post! panel #js {:type "cg/layers" :layers layers})
            (when channel (.appendLine channel (str "CG map (JVM): " (.-length layers) " layer(s)"))))
        (do (post-status! panel "run ok — no geometry dataset vars to map. This file defines functions only; open a file that defs dataset layers.")
            (when channel (.appendLine channel "CG map (JVM): run ok — no geometry dataset vars. This file defines functions only; open a file that defs dataset layers.")))))))

(defn- remember-fetched-vars!
  "A viewport refetch fetches these vars again."
  [result]
  (let [layers (:layers result)]
    (when (and layers (pos? (.-length layers)))
      (reset! !last-vars (.map layers (fn [^js l] (aget l "var")))))))

(defn ^:async run-jvm-feed!
  "Runs the active .cg on the JVM backend: creates or reuses the tab session, calls
   run->layers, retries one time when the session expired (404), then renders."
  [^js panel ^js channel port text filename]
  (reset! !jvm-port port)
  ;; session/load has no response timeout, and a first load can take minutes.
  ;; Tell the user before the wait.
  (when channel
    (.appendLine channel
                 "CG map (JVM): loading session — cached layers arrive in seconds; a first-run full analysis takes minutes"))
  (post-status! panel "loading session (a first-run full analysis takes minutes)")
  (try
    (let [sid (await (ensure-map-session! port))
          r (await (jvm/run->layers port sid text filename {:limit jvm/default-row-limit}))]
      (if (:expired r)
        (do (reset! !map-session nil)
            (let [sid2 (await (ensure-map-session! port))
                  r2 (await (jvm/run->layers port sid2 text filename {:limit jvm/default-row-limit}))]
              (remember-fetched-vars! r2)
              (render-jvm-result! panel channel r2)))
        (do (remember-fetched-vars! r)
            (render-jvm-result! panel channel r))))
    (catch :default e
      (when channel (.appendLine channel (str "CG map (JVM): " (.-message e))))
      (vscode/window.showErrorMessage (str "CG map (JVM) failed: " (.-message e))))))

(defn ^:async handle-viewport-settled!
  "Fetches the last vars of the live JVM session for the new viewport `bbox`,
   with no new run. Only the result of the latest call renders."
  [^js panel ^js channel bbox]
  (let [sid  @!map-session
        port @!jvm-port
        vars @!last-vars]
    (when (and sid port vars (pos? (.-length vars)))
      (swap! !refetch-gen inc)
      (let [gen @!refetch-gen]
        (try
          (let [r (await (jvm/refetch-layers port sid vars {:bbox bbox :limit jvm/default-row-limit}))]
            (cond
              (:expired r)
              (do (reset! !map-session nil)
                  (when channel
                    (.appendLine channel "CG map (JVM): session expired on viewport refetch — re-run to reload")))
              (not= gen @!refetch-gen) nil
              :else (render-jvm-result! panel channel r)))
          (catch :default e
            (when channel
              (.appendLine channel (str "CG map (JVM) viewport refetch failed: " (.-message e))))))))))

(defn- post-js-run! [!state ^js panel ^js cg-uri text flow]
  (let [uri-str (str cg-uri)
        file (.-fsPath cg-uri)]
    ;; The stash keeps only the last message for a page that is not ready.
    (if @!ready
      (swap! !run-docs conj {:uri uri-str :file file})
      (reset! !run-docs [{:uri uri-str :file file}]))
    (stash-and-post! panel #js {:type "cg/run" :text text :flow flow
                                :model (get-in @!state [:editor/run-models uri-str])
                                :file (path/basename file)})))

(defn ^:async route-and-run!
  "Starts the JVM backend when the run can need it, then runs the .cg on
   the route that lane/route-map-run picks."
  [^js panel ^js channel !state ^js cg-uri text flow]
  (let [needs-jvm? (lane/flow-needs-jvm? flow)]
    (when (or needs-jvm? (runtime/wants-jvm?))
      (await (runtime/ensure-backend! !state channel)))
    (let [{:keys [resolved reachable port]} (await (runtime/resolve-map-target !state))
          lane (lane/route-map-run
                {:needs-jvm? needs-jvm?
                 :backend-reachable? reachable
                 :resolved-runtime (if (= "jvm" resolved) :jvm :js)})]
      (when channel
        (.appendLine channel (str "CG map: " (.-fsPath cg-uri) " → route " lane
                                  " (resolved=" resolved ", reachable=" reachable ")")))
      (cond
        (= lane :js)  (post-js-run! !state panel cg-uri text flow)
        (= lane :jvm) (do (reset! !run-docs [])
                          (await (run-jvm-feed! panel channel port text
                                                (path/basename (.-fsPath cg-uri)))))
        (= lane :unsupported) (post-needs-backend! panel channel cg-uri)
        (= lane :refused)     (post-refused! panel channel)))))

(defn- resolve-run!
  "Reads and parses the active .cg, then routes it to a backend. Posts a status
   when no .cg is in view."
  [^js panel ^js channel !state]
  (let [^js cg-uri (doc/active-cg-uri)]
    (if-not cg-uri
      (do (reset! !last-run nil)
          (post-status! panel "no .cg in view — open one and re-run CG: Open Map"))
      (-> (vscode/workspace.openTextDocument cg-uri)
          (.then (fn [^js doc]
                   (let [text (.getText doc)]
                     (-> (extract/extract-models text)
                         (.then (fn [flow]
                                  (route-and-run! panel channel !state cg-uri text flow)))))))
          (.catch (fn [^js e]
                    (when channel (.appendLine channel (str "CG map: parse failed — " (.-message e))))
                    (vscode/window.showErrorMessage
                     (str "CG map: parse failed for " (.-fsPath cg-uri) ": " (.-message e)))))))))

(defn ^:async answer-module-read!
  "Answers cg/read-module of the page with the text of the module, resolved
   against the bb root of the document of the run, as `bb run` resolves it."
  [^js panel ^js msg]
  (let [id (.-id msg)
        p (.-path msg)
        answer (fn [extra]
                 (.. panel -webview
                     (postMessage (js/Object.assign #js {:type "cg/module-text" :id id :path p}
                                                    extra))))]
    (try
      (let [uri-str (:uri (first @!run-docs))
            ^js document (when uri-str
                           (await (vscode/workspace.openTextDocument (vscode/Uri.parse uri-str))))
            abs (when document (modules/resolve-module-path document p))
            text (when abs (modules/read-text-safe! abs))]
        (if text
          (answer #js {:text text})
          (answer #js {:error (str "load-module " p ": no such file under the bb root of the .cg")})))
      (catch :default e
        (answer #js {:error (str "load-module " p ": " (.-message e))})))))

(defn- relay!
  "`end?` closes the run."
  [!state ^js msg end?]
  (when-let [{:keys [uri file]} (first @!run-docs)]
    (doseq [m (relay/canvas-messages msg file)]
      (run-status/post! !state uri m))
    (when end? (swap! !run-docs (fn [ds] (vec (rest ds)))))))

(defn- handle-message!
  "Handles a message from the webview. The messages of a JS run also go to the
   canvas of its document."
  [!state ^js panel ^js channel ^js msg]
  (case (.-type msg)
    "cg/ready"            (do (reset! !ready true)
                              (post-pending! panel))
    "cg/read-module"      (answer-module-read! panel msg)
    "cg/viewport-settled" (handle-viewport-settled! panel channel (.-bbox msg))
    ("cg/run-started" "cg/trace-event") (relay! !state msg false)
    "cg/run-ended"        (do (.appendLine channel (str "CG map: run ok — " (.-count msg) " result(s)"
                                                        (if (.-layer msg)
                                                          (str ", layer cgdata-" (.-layer msg))
                                                          ", no map layer (report/scalar/no geometry)")))
                              (relay! !state msg true))
    "cg/run-error"        (do (.appendLine channel (str "CG map: run FAILED — " (.-message msg)))
                              (relay! !state msg true)
                              (vscode/window.showErrorMessage (str "CG map run failed: " (.-message msg))))
    ;; Before cg/ready, only the boot failure has no :level, and a run that
    ;; waits for the boot never starts. A console line of the page has a :level.
    "cg/map-error"        (if (or @!ready (.-level msg))
                            (.appendLine channel (str "CG map: page " (or (.-level msg) "error")
                                                      ": " (.-error msg)))
                            (do (.appendLine channel (str "CG map: map init FAILED — " (.-error msg)))
                                (relay! !state #js {:type "cg/run-error"
                                                    :message (str "the CG Map tab did not start: " (.-error msg))}
                                        true)))
    nil))

(defn- serve-html! [^js webview roots port {:keys [public-dir wasmts-dir grammar-dir]}]
  (let [origin (str "http://localhost:" port)]
    (set! (.-options webview)
          #js {:enableScripts true
               :localResourceRoots #js []
               :portMapping #js [#js {:webviewPort port :extensionHostPort port}]})
    (set! (.-html webview)
          (exec-html/build-html
           {:asset-uri  (fn [abs] (str origin (asset-server/url-for roots abs)))
            :csp-source origin
            :nonce      (lc/make-nonce)
            :public-dir public-dir
            :wasmts-dir wasmts-dir
            :parser-wasm (path/join grammar-dir "tree-sitter-clojure.wasm")}))))

(defn- build-panel! [!state keep-focus?]
  (let [^js context (:extension/context @!state)
        ^js channel (:runtime/output-channel @!state)
        {:keys [public-dir wasmts-dir grammar-dir cg-dist-dir] :as dirs} (resolve-dirs (.-extensionUri context))
        ^js panel (vscode/window.createWebviewPanel
                   "cg.mapView"
                   "CG Map"
                   #js {:viewColumn vscode/ViewColumn.Beside
                        :preserveFocus (boolean keep-focus?)}
                   #js {:retainContextWhenHidden true})
        ^js webview (.-webview panel)
        roots {"public" public-dir "wasmts" wasmts-dir "grammar" grammar-dir}
        ;; cg.run finds the worker module next to the bundle.
        server (asset-server/start! roots {"/public/cg-wasmts-handler.mjs"
                                          (path/join cg-dist-dir "cg-wasmts-handler.mjs")})]
    (-> server
        (.then (fn [^js srv] (serve-html! webview roots (.. srv address -port) dirs)))
        (.catch (fn [^js e] (vscode/window.showErrorMessage (str "CG map: the page did not load: " (.-message e))))))
    (.onDidReceiveMessage webview (fn [^js msg] (handle-message! !state panel channel msg)))
    (.onDidDispose panel (fn [] (.then server (fn [^js srv] (.close srv)) (fn [_] nil))
                          (reset! !panel nil) (reset! !ready false)
                          (reset! !last-run nil) (reset! !run-docs []) (reset! !map-session nil)
                          (reset! !jvm-port nil) (reset! !last-vars nil)
                          (reset! !refetch-gen 0)))
    panel))

(defn- ensure-panel!
  "The map tab, created when there is none. `keep-focus?` leaves the focus in
   the active editor."
  [!state keep-focus?]
  (or @!panel
      (let [panel (build-panel! !state keep-focus?)]
        (when-let [^js channel (:runtime/output-channel @!state)]
          (.appendLine channel "CG map: opening..."))
        (reset! !ready false)
        (reset! !panel panel))))

(defn open-map-webview!
  "The command handler. Reveals the map tab or creates it, then runs the active
   .cg."
  [!state & _]
  (let [^js channel (:runtime/output-channel @!state)
        existing @!panel
        ^js panel (ensure-panel! !state false)]
    (when existing (.reveal panel vscode/ViewColumn.Beside))
    (resolve-run! panel channel !state)))

(defn ^:async run-document!
  "Runs `document` on the JS backend in the CG Map tab. The tab opens beside the
   canvas and leaves it the focus."
  [!state ^js document]
  (let [text (.getText document)
        ^js uri (.-uri document)]
    (try
      (let [flow (await (extract/extract-models text))
            existing @!panel
            ^js panel (ensure-panel! !state true)]
        (when (and existing (not (.-visible panel)))
          (.reveal panel vscode/ViewColumn.Beside true))
        (post-js-run! !state panel uri text flow))
      (catch :default e
        (run-status/post! !state (str uri)
                          #js {:type "cg/run-error"
                               :message (str "the parser failed: " (.-message e))})))))

(defn- run-active-js!
  "Runs the .cg in view on the JS backend, in the CG Map tab."
  [!state]
  (if-let [^js uri (doc/active-cg-uri)]
    (-> (vscode/workspace.openTextDocument uri)
        (.then (fn [^js document] (run-document! !state document))))
    (when-let [^js channel (:runtime/output-channel @!state)]
      (.appendLine channel "CG: Run (JS) — no .cg in view"))))

(defn register-run-commands!
  "`CG: Eval (JS)` and `CG: Run`. The JS backend is the CG Map tab, because only
   a webview loads wasmts the way the web app does."
  [!state]
  (lc/register-command! !state "cg.evalJs" run-active-js!)
  (lc/register-command! !state "cg.runEval"
                        (fn [state]
                          (if (= "jvm" (or (:runtime/resolved @state) (:runtime/choice @state)))
                            (runtime/run-eval-jvm! state)
                            (run-active-js! state)))))
