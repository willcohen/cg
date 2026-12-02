;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-gui.map.page
  "The page of the cg-vscode CG Map tab. It runs a .cg on the JS backend,
   draws the layers of a run or of cg/layers, and evaluates the forms of the
   JS REPL. `post` sends a message to the host."
  (:require [cg-gui.map.core :as mc]
            [cg-gui.map.legend :as lg]
            [cg-gui.map.popup :as popup]
            [cg-gui.map.queue :as queue]
            [cg-gui.run.js :as run-js]
            [cg-gui.run-status :as rs]))

(defn- status! [text]
  (when-let [e (js/document.getElementById "cg-exec-status")]
    (set! (.-textContent e) text)))

(defn- error-text [e]
  (str (or (when e (.-message e)) e)))

(defn- console-text
  "The text of one console argument: the head of the stack of an error,
   because its message alone does not locate it."
  [x]
  (cond
    (instance? js/Error x) (-> (or (.-stack x) (.-message x)) (.split "\n") (.slice 0 5) (.join "\n"))
    (string? x) x
    :else (try (js/JSON.stringify x) (catch :default _ (str x)))))

;; True while a run is on: its console.log text is the output of the run. The
;; map libraries also log, and their text is not.
(def ^:private !in-run (atom false))

(defn- forward-errors!
  "Posts the errors and the warnings of the page, and its console.log lines
   during a run, to the host. Only the webview developer tools show the
   console of the page."
  [post]
  (let [send (fn [level xs]
               (post #js {:type "cg/map-error" :level level
                          :error (.join (.map xs console-text) " ")}))]
    (.addEventListener js/window "error"
                       (fn [^js e] (send "error" #js [(or (.-error e) (.-message e))])))
    (.addEventListener js/window "unhandledrejection"
                       (fn [^js e] (send "error" #js [(.-reason e)])))
    ;; The browser logs a CSP violation without console.error.
    (.addEventListener js/document "securitypolicyviolation"
                       (fn [^js e]
                         (send "error" #js [(str "CSP violation: " (.-violatedDirective e)
                                                 " blocked " (.-blockedURI e))])))
    (doseq [level ["error" "warn" "log"]]
      (let [original (aget js/console level)]
        (aset js/console level
              (fn [& xs]
                (.apply original js/console (to-array xs))
                (when (or (not= "log" level) @!in-run)
                  (send level (to-array xs)))))))))

;; load-module reads a module through the host, because the page cannot read
;; the files of the workspace.
(def ^:private module-waits (js/Map.))
(def ^:private !module-seq (atom 0))

(defn- module-reader [post]
  (fn read-module [path]
    (js/Promise.
     (fn [res rej]
       (let [id (swap! !module-seq inc)]
         (.set module-waits id #js {:res res :rej rej})
         (post #js {:type "cg/read-module" :id id :path path}))))))

(defn- answer-module! [^js m]
  (when-let [^js w (.get module-waits (.-id m))]
    (.delete module-waits (.-id m))
    (if (string? (.-text m))
      ((.-res w) (.-text m))
      ((.-rej w) (js/Error. (or (.-error m) (str "load-module " (.-path m) ": no file")))))))

(defn- timeout [ms msg]
  (js/Promise. (fn [_ rej] (js/setTimeout (fn [] (rej (js/Error. msg))) ms))))

(defn- ^:async start-map!
  "The map, or a failure after 25 s, because a basemap can fail to answer."
  [post]
  (let [m (await (js/Promise.race
                  #js [(js/Promise. (fn [res _] (mc/ensure-map! nil res)))
                       (timeout 25000 "map init timed out (basemap unreachable?)")]))]
    (mc/install-viewport-refetch! m (fn [bbox] (post #js {:type "cg/viewport-settled" :bbox bbox})) 300)
    m))

(defn- when-styled [^js m]
  (js/Promise. (fn [res _]
                 (if (.isStyleLoaded m)
                   (res m)
                   (.once m "idle" (fn [] (res m)))))))

;; The legend keeps the map and the layers of the last draw, because each
;; choice in it draws the legend again from the state of map-core.
(def ^:private !legend (atom nil))
;; group -> true for a folded group. A group starts unfolded.
(def ^:private !folded-groups (atom #js {}))
;; #js {:kind "var" or "group" :vars :group} of the drag in progress.
(def ^:private !drag (atom nil))

(declare render-legend!)

(defn- redraw-legend! []
  (when-let [^js l @!legend]
    (render-legend! (.-m l) (.-layers l))))

(defn- checkbox [checked? on-change]
  (let [cb (popup/el "input" nil nil)]
    (set! (.-type cb) "checkbox")
    (set! (.-checked cb) checked?)
    (.addEventListener cb "change" (fn [_] (on-change (.-checked cb))))
    cb))

(defn- caret [folded? on-click]
  (let [b (popup/el "button" "cg-map-legend-caret" (if folded? "▸" "▾"))]
    (.setAttribute b "type" "button")
    (.setAttribute b "aria-expanded" (str (not folded?)))
    (.addEventListener b "click" (fn [_] (on-click (not folded?))))
    b))

;; The empty name stands for no value, as in the filter of legend/hidden-filter.
(defn- row-key [^js row]
  (let [v (aget row "value")] (if (some? v) (str v) "")))

(defn- legend-row [^js m var-name kind hidden categorical? ^js row]
  (let [sw   (popup/el "span" "cg-map-swatch" nil)
        n    (aget row "count")
        k    (row-key row)
        off? (.includes hidden k)
        li   (popup/el "li" (str "cg-map-legend-row" (when off? " is-hidden")) nil)]
    (.setAttribute sw "data-kind" kind)
    (.setProperty (.-style sw) "--cg-swatch" (aget row "swatch-color"))
    (popup/append! li
                   #js [(when categorical?
                          (checkbox (not off?)
                                    (fn [on?]
                                      (mc/set-hidden-values!
                                       m var-name
                                       (if on?
                                         (.filter hidden (fn [h] (not= h k)))
                                         (.concat hidden #js [k])))
                                      (redraw-legend!))))
                        sw
                        (popup/el "span" "cg-map-legend-label" (aget row "label"))
                        (popup/el "span" "cg-map-legend-count"
                                  (when (number? n) (.toLocaleString n "en-US")))])))

;; The JVM fetch stops at the row limit, and map-core shows a truncated layer
;; only from street zoom.
(defn- truncation-note [^js l]
  (let [total (some-> l (aget "total-rows"))
        shown (some-> l (aget "returned-rows"))]
    (when (and (number? total) (number? shown) (< shown total))
      (popup/el "div" "cg-map-legend-title"
                (str "showing " shown " of " total " rows (zoom to street level for all)")))))

(defn- drop-side
  "\"before\" or \"after\": the half of the element `el` under the pointer."
  [^js e ^js el]
  (let [r (.getBoundingClientRect el)]
    (if (< (.-clientY e) (+ (.-top r) (/ (.-height r) 2))) "before" "after")))

(defn- clear-drop! [^js el]
  (.remove (.-classList el) "cg-drop-before" "cg-drop-after"))

(defn- drop-target!
  "Makes `el` a drop target. (accepts? drag) tells if the drag can drop
   here. A drop puts the vars of the drag before `before`, or before
   `after` on the lower half: the var after the target, nil at the end."
  [^js el accepts? before after]
  (.addEventListener el "dragover"
                     (fn [^js e]
                       (when (and @!drag (accepts? @!drag))
                         (.preventDefault e)
                         (.stopPropagation e)
                         (clear-drop! el)
                         (.add (.-classList el) (str "cg-drop-" (drop-side e el))))))
  (.addEventListener el "dragleave" (fn [_] (clear-drop! el)))
  (.addEventListener el "drop"
                     (fn [^js e]
                       (when-let [^js d @!drag]
                         (when (accepts? d)
                           (.preventDefault e)
                           (.stopPropagation e)
                           (clear-drop! el)
                           (when-let [^js l @!legend]
                             (let [target (if (= "before" (drop-side e el)) before after)]
                               (mc/set-order! (.-m l) (lg/move-before (mc/view-order) (.-vars d) target))))
                           (reset! !drag nil)
                           (redraw-legend!))))))

(defn- drag-source! [^js el drag]
  (.setAttribute el "draggable" "true")
  (.addEventListener el "dragstart"
                     (fn [^js e]
                       (.stopPropagation e)
                       (reset! !drag drag)
                       (set! (.-effectAllowed (.-dataTransfer e)) "move")
                       (.setData (.-dataTransfer e) "text/plain" (.join (.-vars drag) ","))))
  (.addEventListener el "dragend" (fn [_] (reset! !drag nil))))

(defn- layer-section
  "The section of the var `var-name` with its legend `legend`. `group` is
   its group or nil, `after` the var after it in its drop scope."
  [^js m ^js legend ^js view group after layers]
  (let [var-name     (aget legend "var")
        rows         (aget legend "rows")
        categorical? (some? (aget legend "title"))
        folded?      (true? (aget view "collapsed"))
        hidden       (or (aget view "hidden") #js [])
        sec          (popup/el "section" "cg-map-legend-layer" nil)
        head         (popup/el "div" "cg-map-legend-head" nil)]
    (.setAttribute sec "data-layer" var-name)
    (popup/append! head
                   #js [(caret folded? (fn [f] (mc/set-collapsed! var-name f) (redraw-legend!)))
                        (popup/append! (popup/el "label" "cg-map-legend-name" nil)
                                       #js [(checkbox (not (false? (aget view "visible")))
                                                      (fn [on?]
                                                        (mc/set-var-visible! m var-name on?)
                                                        (redraw-legend!)))
                                            (js/document.createTextNode var-name)])])
    (drag-source! sec #js {:kind "var" :vars #js [var-name] :group group})
    (drop-target! sec (fn [d] (lg/accepts-drop? group d)) var-name after)
    (popup/append! sec
                   #js [head
                        (when-not folded?
                          (when-let [t (aget legend "title")]
                            (popup/el "div" "cg-map-legend-title" t)))
                        (truncation-note (.find layers (fn [l] (= var-name (aget l "var")))))
                        (when-not folded?
                          (popup/append! (popup/el "ul" "cg-map-legend-rows" nil)
                                         (.map rows (fn [row]
                                                      (legend-row m var-name (aget legend "layer-type")
                                                                  hidden categorical? row)))))])))

(defn- group-section [^js m by-var vars ^js item after layers]
  (let [g       (aget item "group")
        members (aget item "vars")
        folded? (true? (aget @!folded-groups g))
        state   (lg/group-state vars members)
        cb      (checkbox (= "all" state)
                          (fn [on?]
                            (.forEach members (fn [v] (mc/set-var-visible! m v on?)))
                            (redraw-legend!)))
        sec     (popup/el "section" "cg-map-legend-group" nil)
        head    (popup/el "div" "cg-map-legend-head cg-map-legend-group-head" nil)]
    (set! (.-indeterminate cb) (= "some" state))
    (.setAttribute sec "data-group" g)
    (popup/append! head
                   #js [(caret folded? (fn [f] (aset @!folded-groups g f) (redraw-legend!)))
                        (popup/append! (popup/el "label" "cg-map-legend-name" nil)
                                       #js [cb (js/document.createTextNode g)])
                        (popup/el "span" "cg-map-legend-count" (str (.-length members)))])
    (drag-source! sec #js {:kind "group" :vars members :group nil})
    (drop-target! sec (fn [d] (lg/accepts-drop? nil d)) (aget members 0) after)
    (popup/append! sec
                   #js [head
                        (when-not folded?
                          (popup/append! (popup/el "div" "cg-map-legend-group-body" nil)
                                         (.map members
                                               (fn [v i]
                                                 (layer-section m (aget by-var v) (aget vars v) g
                                                                (or (aget members (inc i)) after)
                                                                layers)))))])))

(defn- index-by-var
  "The legends `legends` (mc/legends) by var name."
  [legends]
  (let [out #js {}]
    (.forEach legends (fn [l] (aset out (aget l "var") l)))
    out))

(defn- render-legend!
  "The legend of `layers` in the order and with the choices of the legend
   state of map-core: an item for each group and for each var with no
   group."
  [^js m layers]
  (reset! !legend #js {:m m :layers layers})
  (when-let [box (js/document.getElementById "cg-map-legend")]
    (let [by-var (index-by-var (mc/legends layers))
          vars   (mc/view-vars)
          order  (.filter (mc/view-order) (fn [v] (and (aget by-var v) (aget vars v))))
          items  (lg/legend-items order vars)]
      (.replaceChildren box)
      (popup/append! box
                     (.map items
                           (fn [item i]
                             (let [after (some-> (aget items (inc i)) (aget "vars") (aget 0))]
                               (if (some? (aget item "group"))
                                 (group-section m by-var vars item after layers)
                                 (let [v (aget (aget item "vars") 0)]
                                   (layer-section m (aget by-var v) (aget vars v) nil after layers)))))))
      (set! (.-hidden box) (zero? (.-length order))))))

(defn- ^:async draw! [map-ready layers]
  (let [m (await (when-styled (await map-ready)))]
    (mc/sync-layers! m layers)
    (render-legend! m layers)))

(defn- show-layers! [{:keys [map-ready post]} layers text]
  (.then (draw! map-ready layers)
         (fn [_] (status! text))
         (fn [e]
           (status! (str "map draw failed: " (error-text e)))
           (post #js {:type "cg/map-error" :error (error-text e)}))))

;; The run ends before the draw, and the next run does not wait for the draw,
;; because a basemap that does not answer holds the draw for 25 s.
(defn- ^:async run-cg! [{:keys [post mod urls read-module] :as ctx} ^js m]
  (status! (str "running " (or (.-model m) ".cg") "..."))
  (reset! !in-run true)
  (try
    (let [r (await (run-js/run-js! mod (.-text m) (.-flow m)
                                   {:post post :urls urls :read-module read-module
                                    :model (.-model m) :file (.-file m)}))
          ;; run-js! posts the end of its own failure. A failure of the
          ;; layers posts its end here, and the outer catch posts none.
          layers (try (run-js/run-result->layers mod r)
                      (catch :default e
                        (post #js {:type "cg/run-error" :message (error-text e)})
                        (throw e)))
          layer-var (run-js/run-layer-var mod r)
          n (aget r "count")]
      (post #js {:type "cg/run-ended" :outcome "success" :count n :layer layer-var})
      (cond
        layer-var
        (show-layers! ctx layers (str "run layer: cgdata-" layer-var " (" (rs/count-text n "result") ")"))

        (pos? (.-length layers))
        (show-layers! ctx layers (str "run ok (" (rs/count-text n "result")
                                      "), with the map layers of other models"))

        :else
        (status! (str "run ok (" (rs/count-text n "result") "), no map layer"))))
    (catch :default e
      (status! (str "run failed: " (error-text e))))
    (finally
      (reset! !in-run false))))

(defn- ^:async repl-eval! [{:keys [mod read-module post]} ^js m]
  (let [r (await (run-js/repl-eval! mod (.-code m) read-module))]
    (aset r "type" "cg/repl-result")
    (aset r "id" (.-id m))
    (post r)))

(defn- ^:async boot!
  "Gives the context of a job."
  [^js opts]
  (let [post (.-post opts)
        _ (await (run-js/ensure-wasmts! nil))
        mod (await (js* "import(~{})" (.-cgBundle opts)))
        map-ready (start-map! post)]
    (.catch map-ready (fn [e] (post #js {:type "cg/map-error" :error (error-text e)})))
    (status! "ready, waiting for a .cg run")
    (post #js {:type "cg/ready"})
    {:post post :mod mod :urls (.-urls opts) :map-ready map-ready
     :read-module (module-reader post)}))

(defn start!
  "Starts the page. opts: post, cgBundle (the URL of the cg browser bundle)
   and urls (the wasmts-js and proj-db URLs that the worker pool loads)."
  [^js opts]
  (forward-errors! (.-post opts))
  (let [post (.-post opts)
        boot (boot! opts)
        jobs (queue/make boot)]
    (.catch boot (fn [e] (post #js {:type "cg/map-error" :error (error-text e)})))
    (.addEventListener js/window "message"
                       (fn [^js e]
                         (let [m (.-data e)]
                           (case (when m (.-type m))
                             "cg/run" (queue/enqueue! jobs run-cg! m)
                             "cg/repl-eval" (queue/enqueue! jobs repl-eval! m)
                             "cg/layers" (let [ls (.-layers m)
                                               text (str (.-length ls) " layer(s) from the JVM session")]
                                           (.then boot (fn [ctx] (show-layers! ctx ls text))))
                             "cg/status" (status! (.-text m))
                             "cg/module-text" (answer-module! m)
                             nil))))))
