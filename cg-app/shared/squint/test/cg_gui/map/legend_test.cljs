;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-gui.map.legend-test
  "The state of the legend: the start state of a spec, the merge of a draw,
   the order with its groups, the classes of the draw and the filter of the
   hidden values."
  (:require [cljs.test :as t :refer [deftest is testing]]
            ["../../../src/cg_gui/map/legend.mjs" :as lg]))

(defn- layer [v spec] #js {:var v :spec spec})

(defn- plain [x] (js/JSON.parse (js/JSON.stringify x)))

(deftest a-new-var-takes-the-start-state-of-its-spec
  (is (= {"visible" true "collapsed" false "hidden" [] "group" nil}
         (plain (lg/spec-view nil))))
  (is (= {"visible" false "collapsed" true "hidden" ["closed"] "group" "Streets"}
         (plain (lg/spec-view #js {:visible false :collapsed true :hidden #js ["closed"]
                                   :group "Streets"})))))

(deftest a-draw-keeps-the-choices-of-the-user
  (let [s0 (lg/merge-view nil #js [(layer "a" #js {:hidden #js ["x"] :group "G"}) (layer "b" nil)])
        _  (aset (aget (aget s0 "vars") "a") "visible" false)
        _  (aset (aget (aget s0 "vars") "a") "hidden" #js [])
        _  (aset s0 "order" #js ["a" "b"])
        s1 (lg/merge-view s0 #js [(layer "a" #js {:hidden #js ["x"] :group "H"}) (layer "c" nil)])]
    (testing "the view of a var stays, and its group follows the spec"
      (is (= {"visible" false "collapsed" false "hidden" [] "group" "H"}
             (plain (aget (aget s1 "vars") "a")))))
    (testing "a var that the draw does not hold leaves the state and the order"
      (is (nil? (aget (aget s1 "vars") "b")))
      (is (= ["a"] (vec (aget s1 "order")))))
    (testing "a new var takes its spec"
      (is (true? (aget (aget (aget s1 "vars") "c") "visible"))))))

(deftest the-order-is-top-first-with-each-group-together
  (let [layers #js [(layer "a" #js {:group "G"}) (layer "b" nil) (layer "c" #js {:group "G"})
                    (layer "d" nil)]
        s      (lg/merge-view nil layers)]
    (testing "the last drawn var is on top, and a group stands at its first member"
      (is (= ["d" "c" "a" "b"] (vec (lg/view-order s layers)))))
    (testing "the order of the user wins, and a new var goes on top"
      (aset s "order" #js ["b" "a" "c"])
      (is (= ["d" "b" "a" "c"] (vec (lg/view-order s layers)))))
    (testing "the items of the legend: one for each group, one for each var with no group"
      (is (= [{"group" nil "vars" ["d"]} {"group" nil "vars" ["b"]} {"group" "G" "vars" ["a" "c"]}]
             (plain (lg/legend-items (lg/view-order s layers) (aget s "vars"))))))))

(deftest a-move-puts-the-vars-before-the-target
  (is (= ["b" "a" "c"] (vec (lg/move-before #js ["a" "b" "c"] #js ["b"] "a"))))
  (is (= ["a" "c" "b"] (vec (lg/move-before #js ["a" "b" "c"] #js ["b"] nil))) "nil is the end")
  (is (= ["c" "a" "b"] (vec (lg/move-before #js ["a" "b" "c"] #js ["c"] "a"))))
  (is (= ["c" "a" "b"] (vec (lg/move-before #js ["a" "b" "c"] #js ["a" "b"] nil)))
      "a group moves as a block")
  (is (= ["a" "b" "c"] (vec (lg/move-before #js ["a" "b" "c"] #js ["b"] "b")))
      "a drop on itself does not send it to the end")
  (is (= ["a" "b" "c"] (vec (lg/move-before #js ["a" "b" "c"] #js ["a" "b"] "b")))
      "a group dropped on one of its members stays"))

(deftest a-group-checkbox-is-all-none-or-some
  (let [vars #js {:a #js {:visible true} :b #js {:visible false} :c #js {:visible true}}]
    (is (= "all" (lg/group-state vars #js ["a" "c"])))
    (is (= "none" (lg/group-state vars #js ["b"])))
    (is (= "some" (lg/group-state vars #js ["a" "b"])))))

(deftest the-draw-moves-each-class-bottom-first
  (let [kinds #js {:f1 "fill" :l1 "line" :f2 "fill" :p1 "circle"}
        c     (lg/draw-classes #js ["l1" "f1" "p1" "f2"] (fn [v] (aget kinds v)))]
    (is (= ["f2" "f1"] (vec (aget c "fills"))) "the fills in their order, under each line")
    (is (= ["p1" "l1"] (vec (aget c "others"))))))

(deftest the-anchor-is-the-layer-above-the-top-member
  (is (= "roads" (lg/anchor-above #js ["land" "cgdata-a" "cgdata-b" "roads"] #js ["cgdata-a" "cgdata-b"])))
  (is (nil? (lg/anchor-above #js ["land" "cgdata-a"] #js ["cgdata-a"])) "nil: the member is on top")
  (is (nil? (lg/anchor-above #js ["land"] #js ["cgdata-a"])) "nil: no member is on the map"))

(deftest a-hidden-value-is-a-filter
  (is (nil? (lg/hidden-filter "status" #js [])))
  (is (nil? (lg/hidden-filter nil #js ["x"])) "a layer of one color has no category")
  (is (= ["!" ["in" ["to-string" ["get" "status"]] ["literal" ["closed" ""]]]]
         (plain (lg/hidden-filter "status" #js ["closed" ""])))
      "the empty name drops a feature with no value, because to-string of null is empty")
  (testing "it goes with the focus filter"
    (is (= ["all" ["==" 1 1] ["!" 2]] (plain (lg/all-filter #js ["==" 1 1] #js ["!" 2]))))
    (is (= ["!" 2] (plain (lg/all-filter nil #js ["!" 2]))))
    (is (nil? (lg/all-filter nil nil)))))

(deftest a-var-of-a-group-takes-only-a-var-of-its-group
  (let [item (fn [kind group] #js {:kind kind :group group})]
    (is (lg/accepts-drop? nil (item "group" nil)))
    (is (lg/accepts-drop? nil (item "var" nil)))
    (is (not (lg/accepts-drop? nil (item "var" "Zoning"))))
    (is (lg/accepts-drop? "Zoning" (item "var" "Zoning")))
    (is (not (lg/accepts-drop? "Zoning" (item "var" "Lots"))))
    (is (not (lg/accepts-drop? "Zoning" (item "group" nil))))))

(.then (js/Promise.resolve (t/run-tests))
       (fn [results]
         (let [fail (or (get results "fail") 0)
               err  (or (get results "error") 0)]
           (when (pos? (+ fail err))
             (.exit js/process 1)))))
