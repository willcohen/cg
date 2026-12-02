;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg.grid
  "Grids of square cells over a polygon: the largest rectangle that fits,
   the routes over the free cells, and the lanes of a given width.

   A grid is in a frame: an origin, a unit axis u, and a unit axis n at a
   right angle to u. The frame coordinates of a point are s along u and t
   along n. Cell (i, j) covers s from i to i + 1 cells and t from j to
   j + 1 cells. A cell is free when its center is in the zone of the grid.

   The functions use only + - * /, sqrt, floor and ceil on doubles. Thus a
   grid gives the same result on the JVM and on JS. A tie goes to the
   smaller coordinates. The cells and the routes are arrays, and each loop
   is compiled code. In SCI, one step of a loop with aget and aset took 4
   microseconds."
  (:require [cg.geo :as geo]
            [cg.feature :as f]))

#?(:clj (set! *warn-on-reflection* true))

(def ^:private sqrt2 (Math/sqrt 2.0))

(defn frame
  "A frame at `origin` [x y]. The axis u has the direction [dx dy]. The
   axis n is at a right angle to u, on the :left side of u (the default) or
   on the :right side."
  ([origin direction] (frame origin direction :left))
  ([origin direction side]
   (let [dx  (double (nth direction 0))
         dy  (double (nth direction 1))
         len (Math/sqrt (+ (* dx dx) (* dy dy)))
         ux  (/ dx len)
         uy  (/ dy len)]
     {:origin [(double (nth origin 0)) (double (nth origin 1))]
      :u      [ux uy]
      :n      (if (= side :right) [uy (- ux)] [(- uy) ux])})))

(defn to-frame
  "The frame coordinates [s t] of the point `p` [x y]."
  [fr p]
  (let [o  (:origin fr) u (:u fr) n (:n fr)
        dx (- (double (nth p 0)) (double (nth o 0)))
        dy (- (double (nth p 1)) (double (nth o 1)))]
    [(+ (* dx (double (nth u 0))) (* dy (double (nth u 1))))
     (+ (* dx (double (nth n 0))) (* dy (double (nth n 1))))]))

(defn from-frame
  "The point [x y] at the frame coordinates `st` [s t]."
  [fr st]
  (let [o (:origin fr) u (:u fr) n (:n fr)
        s (double (nth st 0))
        t (double (nth st 1))]
    [(+ (double (nth o 0)) (* s (double (nth u 0))) (* t (double (nth n 0))))
     (+ (double (nth o 1)) (* s (double (nth u 1))) (* t (double (nth n 1))))]))

(defn- rings
  "The coordinates of each ring of each polygon of `g`."
  [g]
  (vec (mapcat (fn [p]
                 (cons (geo/coordinates (geo/exterior-ring p))
                       (map (fn [i] (geo/coordinates (geo/interior-ring-n p i)))
                            (range (geo/num-interior-ring p)))))
               (geo/polygons g))))

(defn- lines
  "The coordinates of each line of `g`: the lines, the points, and the
   rings of the polygons."
  [g]
  (if (or (nil? g) (geo/empty? g))
    []
    (let [kind (geo/geometry-type g)]
      (cond
        (= kind "Polygon") (rings g)
        (or (= kind "LineString") (= kind "LinearRing") (= kind "Point")) [(geo/coordinates g)]
        :else (vec (mapcat (fn [i] (lines (geo/geometry-n g i))) (range (geo/num-geometries g))))))))

(defn- frame-segments
  "The segments of the polylines `cs` in the frame `fr`, as a flat array of
   s1 t1 s2 t2. A polyline of one point gives a segment of no length."
  [fr cs]
  (double-array
   (vec (mapcat (fn [line]
                  (let [ps (mapv #(to-frame fr %) line)]
                    (if (= 1 (count ps))
                      (let [p (first ps)] [(nth p 0) (nth p 1) (nth p 0) (nth p 1)])
                      (mapcat (fn [i]
                                (let [a (nth ps i) b (nth ps (inc i))]
                                  [(nth a 0) (nth a 1) (nth b 0) (nth b 1)]))
                              (range (dec (count ps)))))))
                cs))))

(defn- segment-distance2
  "The square of the distance from the point (s, t) to segment k of `segs`."
  ^double [^doubles segs ^long k ^double s ^double t]
  (let [b  (* 4 k)
        ax (aget segs b) ay (aget segs (+ b 1))
        dx (- (aget segs (+ b 2)) ax)
        dy (- (aget segs (+ b 3)) ay)
        l2 (+ (* dx dx) (* dy dy))
        q  (if (> l2 0.0)
             (max 0.0 (min 1.0 (/ (+ (* (- s ax) dx) (* (- t ay) dy)) l2)))
             0.0)
        ex (- s (+ ax (* q dx)))
        ey (- t (+ ay (* q dy)))]
    (+ (* ex ex) (* ey ey))))

(defn- min-distance2
  "The square of the distance from (s, t) to the nearest segment of `segs`.
   The search stops at a value under `stop2`. -1 when there is no segment."
  ^double [^doubles segs ^double s ^double t ^double stop2]
  (let [m (quot (alength segs) 4)]
    (loop [k 0 best -1.0]
      (if (and (< k m) (or (< best 0.0) (>= best stop2)))
        (let [d (segment-distance2 segs k s t)]
          (recur (inc k) (if (or (< best 0.0) (< d best)) d best)))
        best))))

(defn- sort-prefix!
  "Sort the first `n` values of `xs` in place."
  [^doubles xs n]
  (let [n (long n)]
    (loop [i 1]
      (when (< i n)
        (let [v (aget xs i)
              j (loop [j (dec i)]
                  (if (and (>= j 0) (> (aget xs j) v))
                    (do (aset xs (inc j) (aget xs j))
                        (recur (dec j)))
                    j))]
          (aset xs (inc (long j)) v)
          (recur (inc i)))))))

(defn- rasterize!
  "Set to 1 each cell of `free` whose center is in the rings of `segs`, by
   the even-odd rule. A scan line through the centers of a row crosses a
   segment when one end is at or under the line and the other end is over
   it. Thus a vertex on the line counts one time."
  [^longs free ^doubles segs i0 j0 cols rows cell]
  (let [i0 (long i0) j0 (long j0) cols (long cols) rows (long rows) cell (double cell)
        m  (quot (alength segs) 4)
        xs (double-array (max 1 m) 0.0)]
    (dotimes [r rows]
      (let [tc (* (+ (double (+ j0 r)) 0.5) cell)
            nx (loop [k 0 nx 0]
                 (if (< k m)
                   (let [b  (* 4 k)
                         s1 (aget segs b) t1 (aget segs (+ b 1))
                         s2 (aget segs (+ b 2)) t2 (aget segs (+ b 3))]
                     (if (if (<= t1 tc) (> t2 tc) (<= t2 tc))
                       (do (aset xs nx (+ s1 (/ (* (- tc t1) (- s2 s1)) (- t2 t1))))
                           (recur (inc k) (inc nx)))
                       (recur (inc k) nx)))
                   nx))]
        (sort-prefix! xs nx)
        (loop [p 0]
          (when (< (inc p) nx)
            (let [c0 (max 0 (- (long (Math/ceil (- (/ (aget xs p) cell) 0.5))) i0))
                  c1 (min cols (- (long (Math/ceil (- (/ (aget xs (inc p)) cell) 0.5))) i0))]
              (loop [c c0]
                (when (< c c1)
                  (aset free (+ (* r cols) c) 1)
                  (recur (inc c))))
              (recur (+ p 2)))))))))

(defn- segment-bounds
  "[s0 t0 s1 t1], the bounds of the segments `segs`, or nil."
  [^doubles segs]
  (when (pos? (alength segs))
    (loop [k 0 s0 (aget segs 0) t0 (aget segs 1) s1 (aget segs 0) t1 (aget segs 1)]
      (if (< k (alength segs))
        (let [s (aget segs k) t (aget segs (inc k))]
          (recur (+ k 2) (min s0 s) (min t0 t) (max s1 s) (max t1 t)))
        [s0 t0 s1 t1]))))

(defn- over-segments
  "The grid of `fr` with the cells from (i0, j0), cols by rows, free inside
   the rings `segs`."
  [segs fr cell i0 j0 cols rows]
  (let [free (long-array (* (long cols) (long rows)) 0)]
    (rasterize! free segs i0 j0 cols rows cell)
    {:frame fr :cell (double cell) :i0 i0 :j0 j0 :cols cols :rows rows :free free :segs segs}))

(defn grid
  "A grid over the polygon or multipolygon `zone` in the frame `fr`, with
   square cells of `cell` units. `opts`:
   - :extent [s0 t0 s1 t1], the part of the frame to cover. The grid has
     each cell that overlaps it. The default is the bounds of the zone.
   Gives {:frame :cell :i0 :j0 :cols :rows :free :segs}. Cell (i0, j0) is
   the first cell. :free has 1 for a free cell and 0 for another cell, row
   by row. :segs holds the segments of the zone boundary in the frame."
  ([zone fr cell] (grid zone fr cell nil))
  ([zone fr cell opts]
   (let [cell (double cell)
         segs (frame-segments fr (rings zone))
         ext  (or (:extent opts) (segment-bounds segs))
         i0   (if ext (long (Math/floor (/ (double (nth ext 0)) cell))) 0)
         j0   (if ext (long (Math/floor (/ (double (nth ext 1)) cell))) 0)
         cols (if ext (max 0 (- (long (Math/ceil (/ (double (nth ext 2)) cell))) i0)) 0)
         rows (if ext (max 0 (- (long (Math/ceil (/ (double (nth ext 3)) cell))) j0)) 0)]
     (over-segments segs fr cell i0 j0 cols rows))))

(defn grid-like
  "A grid over `zone` with the frame, the cell and the cells of the grid
   `g`. The free cells of two such grids are at the same index."
  [g zone]
  (let [{:keys [frame cell i0 j0 cols rows]} g]
    (over-segments (frame-segments frame (rings zone)) frame cell i0 j0 cols rows)))

(defn- center
  "The frame coordinates [s t] of the center of cell `k` of `g`."
  [g k]
  (let [cols (long (:cols g)) k (long k) cell (double (:cell g))]
    [(* (+ (double (+ (long (:i0 g)) (rem k cols))) 0.5) cell)
     (* (+ (double (+ (long (:j0 g)) (quot k cols))) 0.5) cell)]))

(defn- center-distance2
  "The square of the distance from the center of cell `k` of `g` to the
   nearest segment of `segs`, or -1 when there is no segment."
  [g segs k]
  (let [st (center g k)]
    (min-distance2 segs (nth st 0) (nth st 1) -1.0)))

(defn rect->polygon
  "The polygon of the rectangle `rect` {:s :t :w :h} of the frame `fr`: s
   and t are its first corner, w its size along u, and h its size along n."
  [fr rect]
  (let [s (double (:s rect)) t (double (:t rect))
        w (double (:w rect)) h (double (:h rect))
        a (from-frame fr [s t])]
    (f/polygon [a (from-frame fr [(+ s w) t]) (from-frame fr [(+ s w) (+ t h)])
                (from-frame fr [s (+ t h)]) a])))

;; The stack method gives, for each bar, the widest rectangle of its height.
;; Each rectangle under the histogram is in one of these, with the same
;; height or less. Thus the best of them is the best rectangle.
(defn- each-bar-rectangle
  "Call (f left width height) for the widest rectangle of each bar of the
   histogram `hs` (the first `n` values), with `stack` as scratch space."
  [^longs hs n ^longs stack f]
  (let [n (long n)]
    (loop [i 0 sp 0]
      (when (<= i n)
        (let [h  (if (< i n) (aget hs i) 0)
              sp (long (loop [sp sp]
                   (if (and (pos? sp) (>= (aget hs (aget stack (dec sp))) h))
                     (let [top  (aget stack (dec sp))
                           sp   (dec sp)
                           left (if (pos? sp) (inc (aget stack (dec sp))) 0)]
                       (when (pos? (aget hs top))
                         (f left (- i left) (aget hs top)))
                       (recur sp))
                     sp)))]
          (when (< i n) (aset stack sp i))
          (recur (inc i) (inc sp)))))))

(defn- cells-for
  "The count of cells of `cell` units that holds `len` units: the length
   rounded up, with no count for a part of 1e-9 of a cell."
  [len cell]
  (if len (long (Math/ceil (- (/ (double len) (double cell)) 1.0e-9))) 0))

(defn base-rectangle
  "The largest rectangle of free cells on the first row of `g`. For each
   column, the free run is the count of free cells from the first row up
   to the first cell that is not free. The rectangle is under the free
   runs. `opts`: :min-width (along u) and :min-height (along n), in units.
   Gives {:s :t :w :h :area} in the frame, or nil. On a tie of area, the
   rectangle with the smaller s wins, then the wider one."
  ([g] (base-rectangle g nil))
  ([g opts]
   (let [{:keys [cell i0 j0]} g
         cols (long (:cols g)) rows (long (:rows g))
         ^longs free (:free g)
         cell (double cell)
         min-w (cells-for (:min-width opts) cell)
         min-h (cells-for (:min-height opts) cell)
         runs  (long-array (max 1 cols) 0)
         best  (long-array 3 -1)]
     (dotimes [c cols]
       (aset runs c (long (loop [r 0]
                            (if (and (< r rows) (== 1 (aget free (+ (* r cols) c)))) (recur (inc r)) r)))))
     (each-bar-rectangle
      runs cols (long-array (inc cols) 0)
      (fn [left width height]
        (let [left (long left) width (long width) height (long height)
              area (* width height)
              barea (* (aget best 1) (aget best 2))]
          (when (and (>= width min-w) (>= height min-h)
                     (or (neg? (aget best 0))
                         (> area barea)
                         (and (== area barea)
                              (or (< left (aget best 0))
                                  (and (== left (aget best 0)) (< height (aget best 2)))))))
            (aset best 0 left) (aset best 1 width) (aset best 2 height)))))
     (when-not (neg? (aget best 0))
       (let [w (* cell (double (aget best 1))) h (* cell (double (aget best 2)))]
         {:s (* cell (double (+ (long i0) (aget best 0)))) :t (* cell (double j0))
          :w w :h h :area (* w h)})))))

(defn- fit
  "[w h area] of the largest rectangle in a free rectangle of `w` by `h`
   units, under `opts` (see largest-rectangle), or nil. The long side
   becomes shorter first: to the aspect, then to the area. When the square
   of the short side is over the area, the result is the square of the
   area."
  [w h opts]
  (let [w (double w) h (double h)
        short-side (min w h)
        long-side  (max w h)
        min-side   (double (or (:min-side opts) 0.0))
        aspect     (:max-aspect opts)
        cap        (:max-area opts)
        long-side  (if aspect (min long-side (* (double aspect) short-side)) long-side)
        [a b area] (cond
                     (< short-side min-side) nil
                     (or (nil? cap) (<= (* short-side long-side) (double cap)))
                     [short-side long-side (* short-side long-side)]
                     (<= (* short-side short-side) (double cap))
                     [short-side (/ (double cap) short-side) (double cap)]
                     :else
                     (let [side (Math/sqrt (double cap))]
                       (when (>= side min-side) [side side (double cap)])))]
    (when area
      (if (>= w h) [b a area] [a b area]))))

(defn largest-rectangle
  "The largest rectangle of free cells of `g`, with its sides on the axes
   of the frame. `opts`, in units:
   - :min-side, the smallest side
   - :max-aspect, the largest ratio of the long side to the short side
   - :max-area, the largest area.
   A rectangle of free cells that is too long or too large gives a smaller
   rectangle at its first corner (see fit). Gives {:s :t :w :h :area} in
   the frame, or nil. On a tie of area, the smaller t wins, then the
   smaller s, then the shorter long side."
  ([g] (largest-rectangle g nil))
  ([g opts]
   (let [{:keys [cell i0 j0]} g
         cols (long (:cols g)) rows (long (:rows g))
         ^longs free (:free g)
         cell (double cell)
         hs    (long-array (max 1 cols) 0)
         stack (long-array (inc cols) 0)
         best  (volatile! nil)]
     (dotimes [r rows]
       (dotimes [c cols]
         (aset hs c (if (== 1 (aget free (+ (* r cols) c))) (inc (aget hs c)) 0)))
       (each-bar-rectangle
        hs cols stack
        (fn [left width height]
          (when-let [[w h area] (fit (* cell (double width)) (* cell (double height)) opts)]
            (let [bottom (inc (- r (long height)))
                  b @best]
              (when (or (nil? b)
                        (> area (:area b))
                        (and (== area (:area b))
                             (or (< bottom (:row b))
                                 (and (== bottom (:row b))
                                      (or (< (long left) (:col b))
                                          (and (== (long left) (:col b))
                                               (< (max w h) (max (:w b) (:h b)))))))))
                (vreset! best {:row bottom :col (long left) :w w :h h :area area})))))))
     (when-let [b @best]
       {:s (* cell (double (+ (long i0) (long (:col b)))))
        :t (* cell (double (+ (long j0) (long (:row b)))))
        :w (:w b) :h (:h b) :area (:area b)}))))

(defn- heap-less?
  "True when the entry (d1, v1) of a heap goes before (d2, v2)."
  [^double d1 ^long v1 ^double d2 ^long v2]
  (or (< d1 d2) (and (== d1 d2) (< v1 v2))))

(defn- heap-push!
  "Add the entry (d, v) to the binary heap of `hk`, `hv` and the size in
   `hn`."
  [^doubles hk ^longs hv ^longs hn d v]
  (let [d (double d) v (long v) i0 (aget hn 0)]
    (aset hn 0 (inc i0))
    (loop [i i0]
      (let [p (long (quot (dec i) 2))]
        (if (and (pos? i) (heap-less? d v (aget hk p) (aget hv p)))
          (do (aset hk i (aget hk p))
              (aset hv i (aget hv p))
              (recur p))
          (do (aset hk i d)
              (aset hv i v)))))))

(defn- heap-pop!
  "Remove the first entry of the heap (see heap-push!)."
  [^doubles hk ^longs hv ^longs hn]
  (let [n (dec (aget hn 0))
        d (aget hk n)
        v (aget hv n)]
    (aset hn 0 n)
    (loop [i 0]
      (let [l (inc (* 2 i))
            r (inc l)
            c (long (cond (>= l n) -1
                          (and (< r n) (heap-less? (aget hk r) (aget hv r) (aget hk l) (aget hv l))) r
                          :else l))]
        (if (and (>= c 0) (heap-less? (aget hk c) (aget hv c) d v))
          (do (aset hk i (aget hk c))
              (aset hv i (aget hv c))
              (recur c))
          (do (aset hk i d)
              (aset hv i v)))))))

(def ^:private neighbor-rows (long-array [-1 -1 -1 0 0 1 1 1]))
(def ^:private neighbor-cols (long-array [-1 0 1 -1 1 -1 0 1]))

(defn route-distances
  "The length of the shortest route over the free cells of `g` from
   `seeds`, a geometry, to the center of each cell. A route goes from a
   cell to each of its 8 neighbors. It does not cut the corner of a cell
   that is not free. The routes start at each free cell whose center is
   `:reach` or less from the lines of the seeds (the default is one cell),
   with the distance from the center to the seeds. Gives a double array,
   row by row, with -1 for a cell that no route reaches. The heap holds 9
   entries for each cell."
  ([g seeds] (route-distances g seeds nil))
  ([g seeds opts]
   (let [{:keys [frame cell]} g
         cols  (long (:cols g)) rows (long (:rows g))
         ^longs free (:free g)
         cell  (double cell)
         diag  (* cell (double sqrt2))
         n     (* cols rows)
         reach (double (or (:reach opts) cell))
         segs  (frame-segments frame (lines seeds))
         dist  (double-array n -1.0)
         done  (long-array n 0)
         hk    (double-array (inc (* 9 n)) 0.0)
         hv    (long-array (inc (* 9 n)) 0)
         hn    (long-array 1 0)
         ^longs drs neighbor-rows
         ^longs dcs neighbor-cols]
     (dotimes [k n]
       (when (== 1 (aget free k))
         (let [d2 (center-distance2 g segs k)]
           (when (and (>= d2 0.0) (<= d2 (* reach reach)))
             (let [d (Math/sqrt d2)]
               (aset dist k d)
               (heap-push! hk hv hn d k))))))
     (loop []
       (when (pos? (aget hn 0))
         (let [d (aget hk 0) k (aget hv 0)]
           (heap-pop! hk hv hn)
           (when (zero? (aget done k))
             (aset done k 1)
             (let [r (quot k cols) c (rem k cols)]
               (dotimes [q 8]
                 (let [dr (aget drs q) dc (aget dcs q)
                       r2 (+ r dr) c2 (+ c dc)]
                   (when (and (>= r2 0) (< r2 rows) (>= c2 0) (< c2 cols))
                     (let [m (+ (* r2 cols) c2)]
                       (when (and (== 1 (aget free m))
                                  (zero? (aget done m))
                                  (or (zero? dr) (zero? dc)
                                      (and (== 1 (aget free (+ (* r2 cols) c)))
                                           (== 1 (aget free (+ (* r cols) c2))))))
                         (let [nd (+ d (if (or (zero? dr) (zero? dc)) cell diag))
                               old (aget dist m)]
                           (when (or (< old 0.0) (< nd old))
                             (aset dist m nd)
                             (heap-push! hk hv hn nd m))))))))))
           (recur))))
     dist)))

(defn route-near
  "The routes of `dist` (see route-distances) to the free cells of `g`
   whose center is `reach` or less from the lines of `target`, a geometry.
   Gives {:cells :reached :min :max}: the count of these cells, the count
   that a route reaches, and the shortest and the longest of those routes.
   :min and :max are nil when no route reaches a cell."
  [g ^doubles dist target reach]
  (let [{:keys [frame]} g
        ^longs free (:free g)
        n     (alength free)
        reach (double reach)
        segs  (frame-segments frame (lines target))]
    (loop [k 0 cells 0 reached 0 lo -1.0 hi -1.0]
      (if (< k n)
        (if (== 1 (aget free k))
          (let [d2 (center-distance2 g segs k)]
            (if (and (>= d2 0.0) (<= d2 (* reach reach)))
              (let [d (aget dist k)]
                (if (>= d 0.0)
                  (recur (inc k) (inc cells) (inc reached)
                         (if (or (< lo 0.0) (< d lo)) d lo)
                         (if (> d hi) d hi))
                  (recur (inc k) (inc cells) reached lo hi)))
              (recur (inc k) cells reached lo hi)))
          (recur (inc k) cells reached lo hi))
        {:cells cells :reached reached
         :min (when (>= lo 0.0) lo) :max (when (>= hi 0.0) hi)}))))

(defn- nearest-target-cell
  "The free cell of `g` with the shortest route of `dist` whose center is
   `reach` or less from the segments `segs`, or -1 when no route reaches
   such a cell."
  [g ^doubles dist segs reach]
  (let [^longs free (:free g)
        n     (alength free)
        reach (double reach)]
    (loop [k 0 best -1]
      (if (< k n)
        (recur (inc k)
               (if (and (== 1 (aget free k)) (>= (aget dist k) 0.0)
                        (or (neg? best) (< (aget dist k) (aget dist best))))
                 (let [d2 (center-distance2 g segs k)]
                   (if (and (>= d2 0.0) (<= d2 (* reach reach))) k best))
                 best))
        best))))

(defn- path-from
  "The route of `dist` from the cell `start` of `g` back to a start cell of
   the routes, as a line through the centers of the cells. Each step goes
   to the neighbor that gives the route of the cell. nil for a route of one
   cell."
  [g ^doubles dist start]
  (let [{:keys [frame]} g
        cols  (long (:cols g)) rows (long (:rows g))
        ^longs free (:free g)
        cell  (double (:cell g))
        diag  (* cell (double sqrt2))
        n     (* cols rows)
        ^longs drs neighbor-rows
        ^longs dcs neighbor-cols
        back  (fn [k]
                (let [k (long k) r (quot k cols) c (rem k cols) d (aget dist k)]
                  (loop [q 0 best -1 bv 0.0]
                    (if (< q 8)
                      (let [dr (aget drs q) dc (aget dcs q) r2 (+ r dr) c2 (+ c dc)]
                        (if (and (>= r2 0) (< r2 rows) (>= c2 0) (< c2 cols))
                          (let [m  (+ (* r2 cols) c2)
                                dm (aget dist m)
                                ok (and (== 1 (aget free m)) (>= dm 0.0)
                                        (or (zero? dr) (zero? dc)
                                            (and (== 1 (aget free (+ (* r2 cols) c)))
                                                 (== 1 (aget free (+ (* r cols) c2))))))
                                v  (+ dm (if (or (zero? dr) (zero? dc)) cell diag))]
                            (if (and ok (<= v (+ d 1.0e-9)) (or (neg? best) (< v bv)))
                              (recur (inc q) m v)
                              (recur (inc q) best bv)))
                          (recur (inc q) best bv)))
                      best))))
        ks    (loop [k start acc [start] steps 0]
                (let [p (long (back k))]
                  (if (and (>= p 0) (< steps n))
                    (recur p (conj acc p) (inc steps))
                    acc)))]
    (when (> (count ks) 1)
      (f/linestring (mapv #(from-frame frame (center g %)) ks)))))

(defn route-path
  "The route of `dist` (see route-distances) to `target`, a geometry, as a
   line through the centers of the cells: from the free cell of `g` that is
   `reach` or less from the lines of the target and has the shortest
   route, back to a start cell. Each step goes to the neighbor that gives
   the route of the cell. nil when no route reaches such a cell."
  [g ^doubles dist target reach]
  (let [start (nearest-target-cell g dist (frame-segments (:frame g) (lines target)) reach)]
    (when-not (neg? start)
      (path-from g dist start))))

(defn within-route
  "The grid `g` with only the free cells whose route of `dist` (see
   route-distances, on a grid with the same cells) is `max-dist` or less."
  [g ^doubles dist max-dist]
  (let [^longs free (:free g)
        n  (alength free)
        mx (double max-dist)
        out (long-array n 0)]
    (dotimes [k n]
      (let [d (aget dist k)]
        (when (and (== 1 (aget free k)) (>= d 0.0) (<= d mx))
          (aset out k 1))))
    (assoc g :free out)))

(defn- eroded
  "The grid `g` with only the free cells whose center is `r` or more from
   the boundary of the zone of `g`."
  [g r]
  (let [^longs free (:free g)
        ^doubles segs (:segs g)
        n  (alength free)
        r2 (* (double r) (double r))
        out (long-array n 0)]
    (dotimes [k n]
      (when (== 1 (aget free k))
        (let [st (center g k)
              d2 (min-distance2 segs (nth st 0) (nth st 1) r2)]
          (when (or (< d2 0.0) (>= d2 r2))
            (aset out k 1)))))
    (assoc g :free out)))

(defn lane-route
  "A lane `width` wide over the free cells of `g`, from the geometry `from`
   to the geometry `to`: {:length :path}, the length of the shortest route
   of the lane and its line through the centers of the cells (route-path).
   The lane exists when the free cells that are half the width or more from
   the boundary of the zone connect a cell near `from` to a cell near `to`.
   Near is half the width plus one cell. The center of the lane stops half
   the width from `to`. nil when no lane exists."
  [g from to width]
  (let [r     (/ (double width) 2.0)
        reach (+ r (double (:cell g)))
        e     (eroded g r)
        d     (route-distances e from {:reach reach})
        k     (nearest-target-cell e d (frame-segments (:frame e) (lines to)) reach)]
    (when-not (neg? k)
      {:length (aget ^doubles d (long k)) :path (path-from e d k)})))
