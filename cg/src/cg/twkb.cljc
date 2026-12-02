;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg.twkb
  "TWKB, the Tiny Well-known Binary format, and its text in base64. A
   coordinate is an integer: the value times 10 to the power of the
   precision, rounded. Each point is the difference from the point before,
   as a zigzag varint. Thus a geometry is approximately 4 to 8 bytes for
   each point.

   The code uses only integer arithmetic on doubles and one rounding of
   each value, and no bit operator, because a bit operator on JS has 32
   bits. Thus the JVM and JS give the same bytes. The geometries are
   points, lines, polygons and their multi forms, in 2 dimensions."
  (:require [cg.feature :as f]
            [cg.geo :as geo]
            [cg.math :as math]))

#?(:clj (set! *warn-on-reflection* true))

(def ^:private type-codes
  {"Point" 1 "LineString" 2 "Polygon" 3 "MultiPoint" 4 "MultiLineString" 5 "MultiPolygon" 6})

(def ^:private empty-flag 16)

(defn- zigzag [n] (if (neg? n) (- (* -2 n) 1) (* 2 n)))

(defn- unzigzag [z] (if (odd? z) (/ (- -1 z) 2) (/ z 2)))

(defn- push-varint
  "`out` with the unsigned varint of the integer `v` at its end."
  [out v]
  (loop [out out v (double v)]
    (if (< v 128)
      (conj out (long v))
      (recur (conj out (long (+ 128 (mod v 128)))) (Math/floor (/ v 128))))))

(defn- polygon-rings
  [p]
  (into [(geo/coordinates (geo/exterior-ring p))]
        (map #(geo/coordinates (geo/interior-ring-n p %)) (range (geo/num-interior-ring p)))))

(defn- push-points
  "[out prev] with the points `pts` at the end of `out`, each the difference
   from `prev`, the integer point before."
  [[out prev] pts scale]
  (reduce (fn [[o [lx ly]] p]
            (let [x (math/round (* scale (nth p 0)))
                  y (math/round (* scale (nth p 1)))]
              [(-> o (push-varint (zigzag (- x lx))) (push-varint (zigzag (- y ly)))) [x y]]))
          [out prev] pts))

(defn- push-counted
  "[out prev] with the count of `pts`, then the points."
  [[out prev] pts scale]
  (push-points [(push-varint out (count pts)) prev] pts scale))

(defn- push-polygon
  [state p scale]
  (let [rings (polygon-rings p)]
    (reduce #(push-counted %1 %2 scale) [(push-varint (first state) (count rings)) (second state)] rings)))

(defn- parts [g] (mapv #(geo/geometry-n g %) (range (geo/num-geometries g))))

(defn encode
  "The TWKB bytes of the geometry `g`, a vector of integers 0 to 255, with
   `precision` decimal digits (-7 to 7)."
  [g precision]
  (let [kind   (geo/geometry-type g)
        code   (or (get type-codes kind)
                   (throw (ex-info (str "TWKB has no " kind) {:type kind})))
        scale  (math/pow 10.0 precision)
        header [(long (+ code (* 16 (zigzag precision))))]]
    (if (geo/empty? g)
      (conj header empty-flag)
      (let [start [(conj header 0) [0 0]]]
        (first
         (case kind
           "Point"           (push-points start [(first (geo/coordinates g))] scale)
           "LineString"      (push-counted start (geo/coordinates g) scale)
           "Polygon"         (push-polygon start g scale)
           "MultiPoint"      (push-points [(push-varint (first start) (geo/num-geometries g)) [0 0]]
                                          (map #(first (geo/coordinates %)) (parts g)) scale)
           "MultiLineString" (reduce #(push-counted %1 (geo/coordinates %2) scale)
                                     [(push-varint (first start) (geo/num-geometries g)) [0 0]]
                                     (parts g))
           "MultiPolygon"    (reduce #(push-polygon %1 %2 scale)
                                     [(push-varint (first start) (geo/num-geometries g)) [0 0]]
                                     (parts g))))))))

(defn- read-varint
  "[value next-index] of the unsigned varint at `i` of `bs`."
  [bs i]
  (loop [i i v 0 m 1]
    (let [b (long (nth bs i))]
      (if (< b 128)
        [(+ v (* b m)) (inc i)]
        (recur (inc i) (+ v (* (- b 128) m)) (* m 128))))))

(defn- read-points
  "[points next-index prev] of `n` points at `i`."
  [bs i n prev scale]
  (loop [k 0 i i [lx ly] prev acc []]
    (if (< k n)
      (let [[dx i] (read-varint bs i)
            [dy i] (read-varint bs i)
            x (+ lx (unzigzag dx))
            y (+ ly (unzigzag dy))]
        (recur (inc k) i [x y] (conj acc [(/ x scale) (/ y scale)])))
      [acc i [lx ly]])))

(defn- read-counted
  [bs i prev scale]
  (let [[n i] (read-varint bs i)]
    (read-points bs i n prev scale)))

(defn- read-polygon
  "[polygon next-index prev]."
  [bs i prev scale]
  (let [[n i] (read-varint bs i)
        [rings i prev] (loop [k 0 i i prev prev acc []]
                         (if (< k n)
                           (let [[pts i prev] (read-counted bs i prev scale)]
                             (recur (inc k) i prev (conj acc pts)))
                           [acc i prev]))]
    [(f/polygon (first rings) (vec (rest rings))) i prev]))

(defn- read-many
  "[items next-index] of `n` items of `read-one`, a fn of [i prev] that
   gives [item next-index prev]."
  [n i read-one]
  (loop [k 0 i i prev [0 0] acc []]
    (if (< k n)
      (let [[item i prev] (read-one i prev)]
        (recur (inc k) i prev (conj acc item)))
      [acc i])))

(defn decode
  "The geometry of the TWKB bytes `bs`. Throws on an empty geometry, a
   bounding box, a size, an id list or more dimensions, which encode does
   not give."
  [bs]
  (let [h         (nth bs 0)
        code      (mod h 16)
        precision (unzigzag (long (math/floor (/ h 16))))
        meta-byte (nth bs 1)
        scale     (math/pow 10.0 precision)]
    (when-not (zero? meta-byte)
      (throw (ex-info "TWKB metadata that decode does not take" {:metadata meta-byte})))
    (case (long code)
      1 (let [[pts] (read-points bs 2 1 [0 0] scale)] (f/point (nth (first pts) 0) (nth (first pts) 1)))
      2 (f/linestring (first (read-counted bs 2 [0 0] scale)))
      3 (first (read-polygon bs 2 [0 0] scale))
      4 (let [[n i] (read-varint bs 2)
              [pts] (read-points bs i n [0 0] scale)]
          (f/multi-point (mapv (fn [[x y]] (f/point x y)) pts)))
      5 (let [[n i] (read-varint bs 2)]
          (f/multi-linestring (mapv f/linestring (first (read-many n i #(read-counted bs %1 %2 scale))))))
      6 (let [[n i] (read-varint bs 2)]
          (f/multi-polygon (first (read-many n i #(read-polygon bs %1 %2 scale)))))
      (throw (ex-info "TWKB type that decode does not take" {:type code})))))

(def ^:private alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(def ^:private alphabet-index
  (into {} (map-indexed (fn [i c] [(str c) i])) alphabet))

(defn- digit [i] (let [i (long i)] (subs alphabet i (inc i))))

(defn base64
  "The base64 text of the bytes `bs`, with = padding."
  [bs]
  (apply str
         (mapcat (fn [group]
                   (let [[a b c] group
                         n (+ (* a 65536) (* (or b 0) 256) (or c 0))]
                     [(digit (math/floor (/ n 262144)))
                      (digit (mod (math/floor (/ n 4096)) 64))
                      (if b (digit (mod (math/floor (/ n 64)) 64)) "=")
                      (if c (digit (mod n 64)) "=")]))
                 (partition-all 3 bs))))

(defn unbase64
  "The bytes of the base64 text `s`."
  [s]
  (vec (mapcat (fn [group]
                 (let [vals (map #(get alphabet-index %) (remove #(= "=" %) group))
                       n    (reduce (fn [acc v] (+ (* acc 64) v)) 0 vals)
                       k    (count vals)
                       n    (* n (math/pow 64 (- 4 k)))
                       bs   [(math/floor (/ n 65536)) (mod (math/floor (/ n 256)) 256) (mod n 256)]]
                   (map long (take (dec k) bs))))
               (partition-all 4 (map str s)))))

(defn ->text
  "The base64 TWKB text of `g` with `precision` decimal digits."
  [g precision]
  (base64 (encode g precision)))

(defn <-text
  "The geometry of a base64 TWKB text."
  [s]
  (decode (unbase64 s)))
