(ns asset-tools.merge
  "Making do with fewer tiles: where two tiles look nearly alike, one is used
  for both. JVM only.

  How alike they look depends on the colors they're drawn in, so it's measured
  in the palettes each tile is really used with: how far off an average pixel
  would be, 0 for the same and about 1 for black instead of white. That's the
  square root of the average square, so a few pixels that are very wrong count
  for more than many that are slightly off.

  It goes one step at a time, always the one that changes the whole picture
  least (so a tile used once gives way to one used often). A tile is always
  compared with what was first drawn there, so small changes don't add up to a
  big one. No tile is invented: what's left are tiles of the picture.")

(defn fewer
  "`tiles` is a vector of tiles, each a vector of 64 numbers 0 to 3. `uses` is, for each,
  {palette times} (palette is a number), and `differs` a function of [palette
  a b]: how different two of its colors look, squared. Options:

    :limit      how far off a replaced tile may be (see above)
    :max-tiles  stop when there are this many

  An empty tile (all 0) is never replaced. Returns {:becomes [n ...], the
  number of the tile to use for each, :tiles how many are left, :furthest how
  far off the one that changed most is}."
  [tiles uses differs {:keys [limit max-tiles]}]
  (let [n (count tiles)
        limit (double (if limit (* limit limit) Double/MAX_VALUE))
        enough (long (or max-tiles 1))
        apart (into {} (for [p (distinct (mapcat keys uses))]
                         [p (double-array (for [a (range 4), b (range 4)] (differs p a b)))]))
        pixels (mapv long-array tiles)
        ;; total: how much the picture changes if y stands in for x; most: how far off the worst use of it is
        total (make-array Double/TYPE n n)
        most (make-array Double/TYPE n n)
        fixed? (boolean-array (map #(every? zero? %) tiles))
        gone? (boolean-array n)
        becomes (int-array (range n))]
    (doseq [x (range n), [p times] (nth uses x)]
      (let [^doubles apart (apart p), ^longs a (nth pixels x), times (double times)
            ^doubles total-x (aget ^objects total x), ^doubles most-x (aget ^objects most x)]
        (dotimes [y n]
          (let [^longs b (nth pixels y)
                off (loop [i 0, sum 0.0]
                      (if (< i 64)
                        (recur (inc i) (+ sum (aget apart (+ (* 4 (aget a i)) (aget b i)))))
                        (/ sum 64.0)))]
            (aset total-x y (+ (aget total-x y) (* times off)))
            (aset most-x y (Math/max (aget most-x y) off))))))
    (loop [left n, furthest 0.0]
      (let [best (when (> left enough)
                   (loop [x 0, bx -1, by -1, low Double/MAX_VALUE]
                     (if (= x n)
                       (when (>= bx 0) [bx by])
                       (if (or (aget gone? x) (aget fixed? x))
                         (recur (inc x) bx by low)
                         (let [^doubles total-x (aget ^objects total x), ^doubles most-x (aget ^objects most x)
                               y (long (loop [y 0, at -1, low low]
                                         (cond
                                           (= y n) at
                                           (and (not= x y) (not (aget gone? y))
                                                (<= (aget most-x y) limit) (< (aget total-x y) low))
                                           (recur (inc y) y (aget total-x y))
                                           :else (recur (inc y) at low))))]
                           (if (neg? y)
                             (recur (inc x) bx by low)
                             (recur (inc x) x y (aget total-x y))))))))]
        (if-let [[x y] best]
          (let [x (int x), y (int y)
                ^doubles total-x (aget ^objects total x), ^doubles total-y (aget ^objects total y)
                ^doubles most-x (aget ^objects most x), ^doubles most-y (aget ^objects most y)
                off (aget most-x y)]
            (aset gone? x true)
            (dotimes [i n]
              (when (= x (aget becomes i)) (aset becomes i y))
              (aset total-y i (+ (aget total-y i) (aget total-x i)))
              (aset most-y i (Math/max (aget most-y i) (aget most-x i))))
            (recur (dec left) (Math/max furthest off)))
          {:becomes (vec becomes) :tiles left :furthest (Math/sqrt furthest)})))))
