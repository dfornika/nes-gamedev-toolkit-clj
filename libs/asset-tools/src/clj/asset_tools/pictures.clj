(ns asset-tools.pictures
  "Pictures drawn freehand (a house, a statue, a big tree) made into
  background blocks. JVM only: it runs when you prepare a game's art, and
  writes EDN, which the game reads.

  With a tilesheet (asset-tools.sheets) you draw one 16x16 cell at a time. Here
  you draw the whole thing, anywhere on a canvas of any size, and this does
  the squaring up:

  - The canvas around the thing is left out: whatever is see-through, or is
    the color of the canvas's top left corner and can be reached from the
    canvas's edge without crossing the drawing. So a white house on a white
    canvas is fine, as long as its outline has no gaps.
  - So is anything standing apart from it: only the biggest thing on the
    canvas is taken, or the one at the point you say, if there are two
    houses on it. (Draw the player next to the house, for scale.)
  - It's slid a few pixels, if that helps, to where the most of its 8x8 tiles
    are the same as each other. A game has 256 tiles for all its background,
    and big pictures eat them.
  - Each 16x16 block gets the first of the picture's palettes that has all
    its colors (or the backdrop's). Nothing is repainted: if there's no
    such palette, that's a problem, and `mark!` draws where.

  What comes out ({:size :rows :palettes}) is the picture as text, . 1 2 3 a
  pixel, and the name of the palette of each block (nil where the block's empty)."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [asset-tools.ase :as ase]
            [cartridj.palette :as palette]
            [asset-tools.png :as png])
  (:import [java.awt Color Font Graphics2D]
           [java.awt.image BufferedImage]
           [javax.imageio ImageIO]))

(defn read-image
  "A picture file, .png or Aseprite's .ase or .aseprite, as asset-tools.png/read-image gives it."
  [file]
  (if (re-find #"(?i)\.(ase|aseprite)$" (str file))
    (ase/read-image file)
    (png/read-image file)))

(defn- spread
  "Every place that can be reached from `starts` by way of `neighbors`, staying where `ok?`."
  [starts neighbors ok?]
  (loop [seen (transient (set starts)), todo (vec starts)]
    (if (empty? todo)
      (persistent! seen)
      (let [new (remove #(or (contains? seen %) (not (ok? %))) (neighbors (peek todo)))]
        (recur (reduce conj! seen new) (into (pop todo) new))))))

(defn- beside [[x y]] [[(dec x) y] [(inc x) y] [x (dec y)] [x (inc y)]])
(defn- around [[x y]] (for [dx [-1 0 1], dy [-1 0 1] :when (not= 0 dx dy)] [(+ x dx) (+ y dy)]))

(defn things
  "The things drawn on an image's canvas, biggest first: each {[x y] [r g b a]}."
  [{:keys [width height pixels]}]
  (let [at (fn [[x y]] (get-in pixels [y x]))
        canvas (at [0 0])
        clear? (fn [p] (zero? (nth p 3)))
        empty-looking? (fn [xy] (when-let [p (at xy)] (or (clear? p) (= canvas p))))
        edge (concat (for [x (range width), y [0 (dec height)]] [x y])
                     (for [y (range height), x [0 (dec width)]] [x y]))
        outside (spread (filter empty-looking? edge) beside empty-looking?)
        drawn (set (for [y (range height), x (range width)
                         :when (and (not (outside [x y])) (not (clear? (at [x y]))))]
                     [x y]))]
    (loop [left drawn, found []]
      (if (empty? left)
        (sort-by (comp - count) found)
        (let [thing (spread [(first left)] around left)]
          (recur (reduce disj left thing) (conj found (into {} (map (juxt identity at)) thing))))))))

(defn- bounds [thing]
  (let [xs (map first (keys thing)) ys (map second (keys thing))]
    [(apply min xs) (apply min ys) (inc (apply max xs)) (inc (apply max ys))]))

(defn- blocks-for [pixels] (quot (+ pixels 15) 16))

(defn- placed
  "`thing` with its top left corner `dx` `dy` pixels into the first block, as
  a grid (rows of pixels, nil for nothing) `cols` by `rows` blocks."
  [thing [x0 y0] [dx dy] [cols rows]]
  (vec (for [y (range (* 16 rows))]
         (vec (for [x (range (* 16 cols))]
                (thing [(+ x0 (- x dx)) (+ y0 (- y dy))]))))))

(defn- cut
  "The `size` square of `grid` at column `c`, row `r` (counted in squares), as rows."
  [grid size c r]
  (mapv #(subvec % (* size c) (* size (inc c))) (subvec grid (* size r) (* size (inc r)))))

(defn- squares [grid size]
  (for [r (range (quot (count grid) size)), c (range (quot (count (first grid)) size))]
    [[c r] (cut grid size c r)]))

(defn- best-placed
  "The placing of `thing` that takes the fewest blocks, and of those the
  fewest different tiles."
  [thing]
  (let [[x0 y0 x1 y1] (bounds thing)
        w (- x1 x0), h (- y1 y0)
        size [(blocks-for w) (blocks-for h)]
        spare (fn [blocks pixels] (min 7 (- (* 16 blocks) pixels)))   ; (8 further on, the tiles are the same)
        grids (for [dy (range (inc (spare (second size) h))), dx (range (inc (spare (first size) w)))]
                (placed thing [x0 y0] [dx dy] size))]
    (apply min-key (fn [grid] (count (distinct (map second (squares grid 8)))))
           ;; min-key takes the last of equals: this way round, that's the least slid
           (reverse grids))))

(defn- hex [[r g b]] (format "#%02x%02x%02x" r g b))

(defn- describe
  "A color in words: as it is in the file, and the NES's number for it."
  [rgb table]
  (let [n (palette/nearest rgb table)]
    (str (hex rgb) (if (= rgb (table n)) (format " ($%02X)" n) " (not an NES color)"))))

(defn picture
  "Make a picture's blocks from an image (see the namespace docstring).
  `names` are the palettes it may use, in order; `palettes` is {name [c1 c2 c3]}
  and `backdrop` a color. `at`, if it's there, is a pixel [x y] of the thing
  that's wanted. Returns

    :size       [columns rows], in blocks
    :rows       the picture as text
    :palettes   a row at a time, the name of each block's palette, or nil
    :tiles      how many different 8x8 tiles it takes
    :problems   [{:at [column row] :message}], empty if there are none
    :grid       the pixels as drawn, for `mark!`"
  [image names palettes backdrop & [at]]
  (let [table palette/rgb-palette-aseprite
        thing (or (first (cond->> (things image) at (filter #(contains? % at))))
                  (throw (ex-info (str "There's nothing drawn " (if at (str "at " (pr-str at)) "on the canvas")) {})))
        grid (best-placed thing)
        size [(quot (count (first grid)) 16) (quot (count grid) 16)]
        backdrop-rgb (table (palette/color backdrop))
        rgbs (into {} (for [n names]
                        [n (mapv (comp table palette/color)
                                 (or (palettes n) (throw (ex-info (str "There's no palette " (pr-str n)) {}))))]))
        ;; what each pixel is in a palette: \1 \2 \3, or \. for the backdrop (nil if neither)
        digit (fn [colors p]
                (if (nil? p)
                  \.
                  (let [rgb (subvec p 0 3), i (.indexOf ^java.util.List colors rgb)]
                    (cond (not= 255 (nth p 3)) nil
                          (>= i 0) (nth "123" i)
                          (= rgb backdrop-rgb) \.))))
        results (into {}
                      (for [[at block] (squares grid 16)
                            :let [used (distinct (apply concat block))
                                  fits (first (filter (fn [n] (every? #(digit (rgbs n) %) used)) names))
                                  drawn (remove nil? used)]]
                        [at (cond
                              (empty? drawn) {:rows (vec (repeat 16 (apply str (repeat 16 \.))))}
                              fits {:palette fits
                                    :rows (mapv (fn [row] (apply str (map #(digit (rgbs fits) %) row))) block)}
                              (some #(< (nth % 3) 255) drawn) {:problem "it has partly see-through pixels"}
                              :else {:problem (str "no palette of " (pr-str (vec names)) " has all its colors: "
                                                   (str/join ", " (map #(describe (subvec % 0 3) table) drawn)))})]))
        [cols rows] size
        problems (vec (for [r (range rows), c (range cols) :let [p (:problem (results [c r]))] :when p]
                        {:at [c r] :message p}))]
    (cond-> {:size size :problems problems :grid grid}
      (empty? problems)
      (assoc :rows (vec (for [r (range rows), y (range 16)]
                          (apply str (for [c (range cols)] (get-in results [[c r] :rows y])))))
             :palettes (vec (for [r (range rows)] (vec (for [c (range cols)] (:palette (results [c r]))))))
             :tiles (count (distinct (map second (squares grid 8))))))))

(defn mark!
  "Draw a picture (what `picture` returned) at `file`, a PNG, four times its
  size, with the blocks' grid over it, their columns and rows numbered along the
  edges, and a red box round every block that has a problem."
  [file {:keys [size grid problems]} backdrop]
  (let [scale 4, block (* 16 scale), margin 24
        [cols rows] size
        [r g b] (palette/rgb-palette-aseprite (palette/color backdrop))
        image (BufferedImage. (+ margin (* block cols) 4) (+ margin (* block rows) 4) BufferedImage/TYPE_INT_RGB)
        ^Graphics2D pen (.createGraphics image)]
    (.setColor pen (Color. (int r) (int g) (int b)))
    (.fillRect pen margin margin (* block cols) (* block rows))
    (doseq [[y row] (map-indexed vector grid), [x p] (map-indexed vector row) :when p
            :let [[r g b] p]]
      (.setColor pen (Color. (int r) (int g) (int b)))
      (.fillRect pen (+ margin (* scale x)) (+ margin (* scale y)) scale scale))
    (.setColor pen (Color. 255 0 255 110))
    (doseq [c (range (inc cols))] (.fillRect pen (+ margin (* block c)) margin 1 (* block rows)))
    (doseq [r (range (inc rows))] (.fillRect pen margin (+ margin (* block r)) (* block cols) 1))
    (.setColor pen Color/WHITE)
    (.setFont pen (Font. "SansSerif" Font/PLAIN 13))
    (doseq [c (range cols)] (.drawString pen (str c) (int (+ margin (* block c) 28)) (int 16)))
    (doseq [r (range rows)] (.drawString pen (str r) (int 6) (int (+ margin (* block r) 36))))
    (.setColor pen Color/RED)
    (doseq [{[c r] :at} problems, i (range 4)]
      (.drawRect pen (+ margin (* block c) i) (+ margin (* block r) i) (- block (* 2 i)) (- block (* 2 i))))
    (.dispose pen)
    (io/make-parents file)
    (ImageIO/write image "png" (io/file file))))

(defn import-pictures
  "Make every picture of `specs`, [{:id :file :palettes :at :backdrop}], with files relative
  to `dir`. (:at and :backdrop are optional: a picture for a screen with another backdrop says which.) Draws each one marked (see `mark!`) in the folder `marked`, then
  returns {id {:size :rows :palettes :tiles}}, or throws with everything that's wrong."
  [{:keys [dir specs palettes backdrop marked]}]
  (let [made (vec (for [{:keys [id file at] names :palettes own :backdrop} specs
                        :let [backdrop (or own backdrop)
                              f (io/file dir file)
                              _ (when-not (.exists f)
                                  (throw (ex-info (str (pr-str id) ": its picture isn't there: " f) {})))
                              p (picture (read-image f) names palettes backdrop at)
                              out (io/file marked (str (name id) ".png"))]]
                    (do (mark! out p backdrop)
                        (assoc p :id id :marked (str out)))))
        bad (filter (comp seq :problems) made)]
    (when (seq bad)
      (throw (ex-info (str "These pictures can't be used:"
                           (apply str (for [{:keys [id problems marked]} bad]
                                        (str "\n" (pr-str id) " (the red boxes in " marked " show where)"
                                             (apply str (for [{[c r] :at m :message} problems]
                                                          (str "\n  column " c ", row " r ": " m)))))))
                      {:problems (into {} (map (juxt :id :problems)) bad)})))
    (into {} (for [p made] [(:id p) (select-keys p [:size :rows :palettes :tiles])]))))

(defn write-pictures!
  "Write what `import-pictures` found to `out`, as EDN that's easy to look at."
  [out pictures header]
  (spit out
        (str header "{"
             (str/join "\n\n "
                       (for [[id {:keys [size rows palettes]}] (sort-by key pictures)]
                         (str (pr-str id)
                              "\n {:size " (pr-str size)
                              "\n  :palettes\n  [" (str/join "\n   " (map pr-str palettes)) "]"
                              "\n  :rows\n  [" (str/join "\n   " (map pr-str rows)) "]}")))
             "}\n")))
