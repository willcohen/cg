;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-gui.map.legend
  "The state of the map legend, with no DOM and no map. The state is #js
   {:vars #js {var view} :order [var] or nil}. A view is #js {:visible
   :collapsed :hidden :group}. A var takes the start state of its map-layer
   spec on its first draw, and keeps the choices of the user after. The order
   is top first, and nil until the user moves a layer.")

(defn spec-view
  "The view of a var on its first draw, from its map-layer `spec`."
  [spec]
  #js {:visible   (not (false? (some-> spec (aget "visible"))))
       :collapsed (true? (some-> spec (aget "collapsed")))
       :hidden    (js/Array.from (or (some-> spec (aget "hidden")) #js []))
       :group     (or (some-> spec (aget "group")) nil)})

(defn merge-view
  "The state after a draw of `layers` (each #js {:var :spec}). A new var
   takes spec-view. A var of the state keeps its view, with the group of its
   spec. A var that the draw does not hold leaves the state."
  [state layers]
  (let [old  (or (some-> state (aget "vars")) #js {})
        vars #js {}]
    (.forEach layers
              (fn [l]
                (let [v    (aget l "var")
                      spec (aget l "spec")
                      prev (aget old v)]
                  (aset vars v (if prev
                                 (js/Object.assign #js {} prev
                                                   #js {:group (or (some-> spec (aget "group")) nil)})
                                 (spec-view spec))))))
    #js {:vars  vars
         :order (some-> state (aget "order") (.filter (fn [v] (some? (aget vars v)))))}))

(defn accepts-drop?
  "True when an item of the group `group` (nil for the top level) takes the
   dragged item `d` (#js {:kind :group}) before it. A var of no group and a
   group take an item of the top level. A var of a group takes a var of
   its group, so it moves only in its group."
  [group ^js d]
  (if (nil? group)
    (nil? (.-group d))
    (and (= "var" (.-kind d)) (= group (.-group d)))))

(defn- group-of [vars v]
  (some-> (aget vars v) (aget "group")))

(defn- grouped
  "`order` with the members of each group together, at the place of the
   first member of the group."
  [order vars]
  (let [out  #js []
        seen #js {}]
    (.forEach order
              (fn [v]
                (let [g (group-of vars v)]
                  (cond
                    (nil? g) (.push out v)
                    (not (aget seen g))
                    (do (aset seen g true)
                        (.forEach order (fn [w] (when (= g (group-of vars w)) (.push out w)))))))))
    out))

(defn view-order
  "The order of the legend and of the draw, top first. With no order of the
   user, the last var of `layers` is on top. With one, a var that it does
   not hold goes on top. The members of each group stay together."
  [state layers]
  (let [dflt  (.reverse (.map layers (fn [l] (aget l "var"))))
        user  (aget state "order")
        order (if user
                (.concat (.filter dflt (fn [v] (not (.includes user v)))) user)
                dflt)]
    (grouped order (aget state "vars"))))

(defn legend-items
  "The items of the legend for the grouped `order`: #js {:group :vars} for
   each group, and #js {:group nil :vars [var]} for each var with no group."
  [order vars]
  (let [out #js []]
    (.forEach order
              (fn [v]
                (let [g    (group-of vars v)
                      prev (aget out (dec (.-length out)))]
                  (if (and (some? g) prev (= g (aget prev "group")))
                    (.push (aget prev "vars") v)
                    (.push out #js {:group g :vars #js [v]})))))
    out))

(defn move-before
  "`order` with the vars `moving`, in their order, before the var `target`,
   or at the end when `target` is nil or not in the order. A drop on one of
   the vars that move leaves `order` as it is."
  [order moving target]
  (if (and (some? target) (.includes moving target))
    order
    (let [others (.filter order (fn [v] (not (.includes moving v))))
          i      (if (some? target) (.indexOf others target) -1)]
      (if (neg? i)
        (.concat others moving)
        (.concat (.slice others 0 i) moving (.slice others i))))))

(defn group-state
  "\"all\", \"none\" or \"some\": the visible vars of `members`."
  [vars members]
  (let [shown (.-length (.filter members (fn [v] (true? (some-> (aget vars v) (aget "visible"))))))]
    (cond
      (= shown (.-length members)) "all"
      (zero? shown)                "none"
      :else                        "some")))

(defn draw-classes
  "The vars of `order` (top first) by class, bottom first, because each
   move puts a layer on top of its class: #js {:fills :others}. A fill
   stays under each line and point. `kind-of` gives the layer type of a
   var."
  [order kind-of]
  (let [bottom-first (.reverse (.slice order))]
    #js {:fills  (.filter bottom-first (fn [v] (= "fill" (kind-of v))))
         :others (.filter bottom-first (fn [v] (not= "fill" (kind-of v))))}))

(defn anchor-above
  "The id of the layer just above the top layer of `members` in `ids`, the
   layers of the map bottom first. nil when that member is on top or no
   member is on the map."
  [ids members]
  (let [top (loop [i (dec (.-length ids))]
              (cond
                (neg? i) -1
                (.includes members (aget ids i)) i
                :else (recur (dec i))))]
    (when (and (>= top 0) (< (inc top) (.-length ids)))
      (aget ids (inc top)))))

(defn hidden-filter
  "The filter that drops the features whose `prop` is one of `hidden`, or
   nil when none is hidden or the layer has no category. A feature with no
   value has the empty name, because to-string of null is empty."
  [prop hidden]
  (when (and (some? prop) hidden (pos? (.-length hidden)))
    #js ["!" #js ["in" #js ["to-string" #js ["get" prop]] #js ["literal" hidden]]]))

(defn all-filter
  "The filter that keeps a feature that each of `a` and `b` keeps. nil
   keeps each feature."
  [a b]
  (cond
    (and a b) #js ["all" a b]
    a         a
    :else     b))
