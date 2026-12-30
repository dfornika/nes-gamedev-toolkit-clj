(ns asset-tools.scale
  "Making a picture smaller (or bigger) before its colors are reduced. JVM only.

  Each new pixel covers a patch of the old picture, whole pixels or parts of
  them. What color it gets is up to `how`:

  - :average blends the colors in the patch, by how much of it each covers.
    Shading comes out smooth, and thin lines faint.
  - :common takes the color that covers most of the patch, and of equals the
    darkest. Colors stay as they were and edges crisp, but a line thinner than
    half a new pixel can break up or vanish.")

(defn- spans
  "For each of `n` new pixels, the old ones it covers: [[old-pixel share] ...]."
  [n old]
  (let [step (/ old n)]
    (vec (for [i (range n)
               :let [from (* i step), to (* (inc i) step)]]
           (vec (for [p (range (long (Math/floor from)) (min old (long (Math/ceil to))))]
                  [p (double (- (min to (inc p)) (max from p)))]))))))

(defn- to-light [v] (Math/pow (/ v 255.0) 2.2))
(defn- from-light [v] (int (Math/round (* 255.0 (Math/pow v (/ 1 2.2))))))

(defn- average
  "`patch` is [[[r g b a] share] ...]. See-through pixels add no color. Blended as light, as eyes do."
  [patch]
  (let [all (reduce + (map second patch))
        solid (reduce + (map (fn [[[_ _ _ a] n]] (* a n)) patch))]
    (if (zero? solid)
      [0 0 0 0]
      (conj (mapv (fn [i] (from-light (/ (reduce + (map (fn [[p n]] (* (to-light (nth p i)) (nth p 3) n)) patch)) solid)))
                  (range 3))
            (int (Math/round (double (/ solid all))))))))

(defn- common [patch]
  (let [covers (reduce (fn [m [p n]] (update m (if (zero? (nth p 3)) [0 0 0 0] p) (fnil + 0.0) n)) {} patch)
        ;; parts of pixels don't add up exactly, so round them before comparing
        rank (fn [[[r g b a] n]] [(- (Math/round (* 1e6 n))) (if (zero? a) 1000 (+ (* 0.3 r) (* 0.59 g) (* 0.11 b)))])]
    (key (first (sort-by rank covers)))))

(defn scaled
  "`image` (as from asset-tools.pictures/read-image) at `factor` times its size
  (1/2, 0.75), to the nearest whole pixel."
  [{:keys [width height pixels] :as image} factor how]
  (when-not (and (number? factor) (pos? factor))
    (throw (ex-info (str "A scale is a number more than 0, like 0.5, not " (pr-str factor)) {})))
  (let [color (or ({:average average :common common} how)
                  (throw (ex-info (str "Ways to scale are :average and :common, not " (pr-str how)) {})))
        size (fn [n] (max 1 (Math/round (double (* n factor)))))
        w (size width), h (size height)]
    (if (= [w h] [width height])
      image
      (let [across (spans w width), down (spans h height)]
        {:width w :height h
         :pixels (vec (for [ys down]
                        (vec (for [xs across]
                               (color (for [[y ny] ys, [x nx] xs] [(get-in pixels [y x]) (* nx ny)]))))))}))))
