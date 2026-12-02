;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-gui.map.core-test
  "The viewport fns of the shared map core, which drive the refetch of a JVM session."
  (:require [cljs.test :as t :refer [deftest is]]
            ["../../../src/cg_gui/map/core.mjs" :as mc]))

(defn- fake-map [on-spy]
  #js {:on (fn [ev h] (aset on-spy ev h))
       :getBounds (fn [] #js {:getWest (fn [] 10.2) :getSouth (fn [] 20.2)
                              :getEast (fn [] 10.4) :getNorth (fn [] 20.6)})})

(deftest viewport-bbox-is-west-south-east-north
  (let [bbox (mc/viewport-bbox (fake-map #js {}))]
    (is (= [10.2 20.2 10.4 20.6] (vec bbox)))))

(deftest install-viewport-refetch-registers-moveend
  (let [spy #js {}]
    (mc/install-viewport-refetch! (fake-map spy) (fn [_bbox] nil) 300)
    (is (fn? (aget spy "moveend")))))

(deftest a-layer-can-hide-the-basemap-buildings
  (let [layers #js {"building" #js {:id "building" :source-layer "building"}
                    "road"     #js {:id "road" :source-layer "transportation"}}
        calls  #js {}
        m      #js {:getLayersOrder    (fn [] #js ["road" "building"])
                    :getLayer          (fn [id] (aget layers id))
                    :setLayoutProperty (fn [id k v] (aset calls id (str k "=" v)))}]
    (is (mc/replaces-basemap-buildings? #js [#js {:spec #js {"replaces-basemap-buildings" true}}]))
    (is (not (mc/replaces-basemap-buildings? #js [#js {:spec #js {:kind "fill"}} #js {:spec nil}])))
    (mc/show-basemap-buildings! m false)
    (is (= "visibility=none" (aget calls "building")))
    (is (nil? (aget calls "road")))))

;; The click hits a building, which has no :link-key, then a shed of parcel
;; 123. The sheds and the curbs share the focus, each by its own property.
(deftest a-click-focuses-the-parcel-in-each-linked-layer
  (let [infos   #js {"buildings" #js {:spec #js {:kind "fill"}}
                     "sheds"     #js {:spec #js {"link-key" "parcel-id"}}
                     "curbs"     #js {:spec #js {"link-key" "parcel-id"}}}
        feats   #js [#js {:layer #js {:id "cgdata-buildings"} :properties #js {}}
                     #js {:layer #js {:id "cgdata-sheds"} :properties #js {"parcel-id" 123}}]
        filters #js {}
        m       #js {:getLayer  (fn [id] (contains? #{"cgdata-sheds" "cglabel-sheds" "cgdata-curbs"} id))
                     :setFilter (fn [id f] (aset filters id (if f (js/JSON.stringify f) "none")))}]
    (is (= "123" (mc/focus-value feats infos)))
    (mc/apply-focus! m infos "123")
    (is (= "[\"==\",[\"to-string\",[\"get\",\"parcel-id\"]],\"123\"]" (aget filters "cgdata-sheds")))
    (is (= "[\"==\",[\"to-string\",[\"get\",\"parcel-id\"]],\"123\"]" (aget filters "cgdata-curbs")))
    (is (nil? (aget filters "cgdata-buildings")) "a layer with no :link-key keeps each feature")
    (mc/apply-focus! m infos nil)
    (is (= "none" (aget filters "cglabel-sheds")))))

(deftest a-hidden-value-goes-with-the-focus
  (let [infos   #js {"sheds" #js {:spec  #js {"link-key" "parcel-id"}
                                  :style #js {:mode "categorical" :category-property "status"}}}
        filters #js {}
        shown   #js {}
        m       #js {:getLayer          (fn [id] (= "cgdata-sheds" id))
                     :getLayersOrder    (fn [] #js [])
                     :setFilter         (fn [id f] (aset filters id (if f (js/JSON.stringify f) "none")))
                     :setLayoutProperty (fn [id _ v] (aset shown id v))}
        hide    "[\"!\",[\"in\",[\"to-string\",[\"get\",\"status\"]],[\"literal\",[\"closed\"]]]]"]
    (mc/set-view! #js {:vars #js {"sheds" #js {:visible false :hidden #js ["closed"]}} :order nil})
    (mc/apply-focus! m infos "7")
    (is (= (str "[\"all\",[\"==\",[\"to-string\",[\"get\",\"parcel-id\"]],\"7\"]," hide "]")
           (aget filters "cgdata-sheds")))
    (mc/apply-focus! m infos nil)
    (is (= hide (aget filters "cgdata-sheds")) "the hidden value stays with no focus")
    (mc/apply-visibility! m)
    (is (= "none" (aget shown "cgdata-sheds")))
    (mc/set-view! nil)))

;; The map holds the land, two fills under the buildings of the basemap,
;; their outlines and one line above them, and a place label on top.
(deftest the-map-draws-the-layers-in-the-legend-order
  (let [order (atom #js ["land" "cgdata-f1" "cgdata-f2" "building" "cgcase-f1" "cghi-f1"
                         "cgcase-f2" "cghi-f2" "cgcase-l1" "cghi-l1" "cgdata-l1" "place-label"])
        m     #js {:getLayersOrder (fn [] (.slice @order))
                   :getLayer       (fn [id] (.includes @order id))
                   :moveLayer      (fn [id before]
                                     (let [o (.filter @order (fn [x] (not= x id)))
                                           i (if before (.indexOf o before) (.-length o))]
                                       (.splice o i 0 id)
                                       (reset! order o)))}
        kinds #js {"f1" "fill" "f2" "fill" "l1" "line"}]
    (mc/apply-order! m #js ["f1" "l1" "f2"] (fn [v] (aget kinds v)))
    (is (= ["land" "cgdata-f2" "cgdata-f1" "building" "cgcase-f2" "cghi-f2" "cgcase-f1" "cghi-f1"
            "cgcase-l1" "cghi-l1" "cgdata-l1" "place-label"]
           (vec @order))
        "f1 goes over f2, and each fill stays under the line and the basemap buildings")))

;; A layer that replaces the basemap buildings gives them back when the
;; legend hides it.
(deftest a-hidden-layer-does-not-replace-the-basemap-buildings
  (let [infos #js {"footprints" #js {:spec #js {"replaces-basemap-buildings" true}}
                   "sheds"      #js {:spec #js {:kind "fill"}}}]
    (is (mc/replaces-basemap-buildings? (mc/shown-infos infos #js {:vars #js {}})))
    (is (not (mc/replaces-basemap-buildings?
              (mc/shown-infos infos #js {:vars #js {"footprints" #js {:visible false}}}))))))

(.then (js/Promise.resolve (t/run-tests))
       (fn [results]
         (let [fail (or (get results "fail") 0)
               err  (or (get results "error") 0)]
           (when (pos? (+ fail err))
             (.exit js/process 1)))))
