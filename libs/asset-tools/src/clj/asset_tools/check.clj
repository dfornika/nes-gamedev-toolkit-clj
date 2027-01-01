(ns asset-tools.check
  "Will this art fit the NES? Looks at picture files, or a whole folder of them, and
  says everything that's in the way, with where it is. It changes nothing. JVM only.

  The importers stop at the first thing that's wrong. This is for before them: while
  drawing, or to see how far an asset pack is from usable (asset-tools.convert can
  repaint a picture that isn't).

  In libs/asset-tools:

    clojure -X:check :in '\"../../resources/assets\"' :out '\"target/check.png\"'

  For each file it says

  - which colors aren't the NES's (in Aseprite's table), with the nearest that is, and
    how many pixels are half see-through
  - as sprites: how many different tiles (mirror images count once), and which 8x8
    tiles have over three colors
  - as a background: how many different tiles, which 16x16 blocks have over three colors
    beside the backdrop, and whether four palettes are enough for all of them
  - animation tags that overlap. (Aseprite stretches a tag when a frame is added at its
    end, so `walk` can come to have all of `jump` in it)

  and with :out it draws every frame of every file, larger, on the backdrop, with the
  tiles that have too many colors boxed in red.

    :backdrop  the color behind everything (a name or number, as in cartridj.palette).
               Without it, whichever of the picture's own colors works out best
    :swap      {color color} to draw some in place of others, as another palette
               would: '{0x15 0x11} shows a red character in blue
    :scale     how much larger to draw (default 4)"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [asset-tools.ase :as ase]
            [asset-tools.animations :as animations]
            [cartridj.palette :as palette])
  (:import [java.awt Color Font Graphics2D]
           [java.awt.image BufferedImage]
           [javax.imageio ImageIO]))

(def ^:private nes-rgb (set palette/rgb-palette-aseprite))
(defn- hex [[r g b]] (format "#%02X%02X%02X" r g b))
(defn- nearest [[r g b]] (palette/rgb-palette-aseprite (palette/nearest [r g b] palette/rgb-palette-aseprite)))

(defn- squares
  "An image's squares, `size` pixels a side (or less at its right and bottom): {[column row] rows of [r g b], or nil where see-through}."
  [{:keys [width height pixels]} size]
  (into (sorted-map-by (fn [[a b] [c d]] (compare [b a] [d c])))
        (for [r (range (quot (+ height size -1) size)), c (range (quot (+ width size -1) size))]
          [[c r] (mapv (fn [row] (mapv (fn [[r g b a]] (when (>= a 128) [r g b]))
                                       (subvec row (* c size) (min width (* (inc c) size)))))
                       (subvec pixels (* r size) (min height (* (inc r) size))))])))

(defn- colors-in [square] (disj (into #{} cat square) nil))

(defn- same-flipped [tile]
  (let [across (mapv (comp vec rseq) tile)]
    (first (sort-by pr-str [tile across (vec (rseq tile)) (vec (rseq across))]))))

(defn fewest-palettes
  "The fewest palettes of three colors so that each of `sets` (sets of up to three) is inside one,
  as sets, or nil if that's more than `most`."
  [sets most]
  (let [sets (distinct sets)
        ;; the biggest first, without those inside another
        needed (sort-by (comp - count) (remove (fn [s] (some #(and (not= s %) (every? % s)) sets)) sets))
        place (fn place [palettes [s & more] limit]
                (if-not s
                  palettes
                  (or (some (fn [i]
                              (let [together (into (nth palettes i) s)]
                                (when (<= (count together) 3) (place (assoc palettes i together) more limit))))
                            (range (count palettes)))
                      (when (< (count palettes) limit) (place (conj palettes s) more limit)))))]
    (some #(place [] needed %) (range (inc most)))))

(defn- as-background
  "How the images do as backgrounds, all with one backdrop."
  [images backdrop]
  (let [blocks (for [[i image] (map-indexed vector images), [at square] (squares image 16)]
                 {:frame i :at at :colors (colors-in square)})
        try-with (fn [back]
                   (let [sets (map #(assoc % :colors (disj (:colors %) back)) blocks)
                         over (filter #(> (count (:colors %)) 3) sets)]
                     {:backdrop back :over (vec over)
                      :palettes (when (empty? over) (fewest-palettes (map :colors sets) 4))}))
        ;; (nil: the backdrop is a color the picture hasn't got)
        choices (if backdrop [backdrop] (cons nil (into (sorted-set) (mapcat :colors) blocks)))]
    (first (sort-by (fn [{:keys [over palettes]}] [(count over) (if palettes (count palettes) 5)]) (map try-with choices)))))

(defn check-images
  "Check some pictures that belong together (a file's frames), as asset-tools.pictures/read-image
  gives them. Returns {:off-colors {[r g b] {:count :frame :at :nearest}} :half how many pixels are half see-through
  :sprite {:tiles n :over [{:frame :at :colors}]} :background {:tiles n :over [...] :backdrop
  :palettes, or nil if four aren't enough}}. Frames count from 0; :at is in pixels for :off-colors, and in
  tiles (8x8) or blocks (16x16) otherwise."
  ([images] (check-images images {}))
  ([images {:keys [backdrop]}]
   (let [backdrop (some-> backdrop palette/color palette/rgb-palette-aseprite)
         tiles (for [[i image] (map-indexed vector images), [at square] (squares image 8)] {:frame i :at at :tile square})]
     {:off-colors (reduce (fn [found [i x y [r g b a]]]
                            (let [c [r g b]]
                              (if (or (zero? a) (nes-rgb c))
                                found
                                (update found c #(if % (update % :count inc) {:count 1 :frame i :at [x y] :nearest (nearest c)})))))
                          {}
                          (for [[i {:keys [pixels]}] (map-indexed vector images)
                                [y row] (map-indexed vector pixels), [x p] (map-indexed vector row)] [i x y p]))
      :half (count (for [{:keys [pixels]} images, row pixels, [_ _ _ a] row :when (< 0 a 255)] a))
      :sprite {:tiles (count (distinct (map (comp same-flipped :tile) tiles)))
               :over (vec (for [{:keys [frame at tile]} tiles :let [colors (colors-in tile)] :when (> (count colors) 3)]
                            {:frame frame :at at :colors colors}))}
      :background (assoc (as-background images backdrop) :tiles (count (distinct (map :tile tiles))))})))

(defn overlapping
  "The pairs of tags, {name [first last]}, with frames in common."
  [tags]
  (let [tags (sort-by val tags)]
    (for [[i [a [_ a-to]]] (map-indexed vector tags), [b [b-from _]] (drop (inc i) tags) :when (<= b-from a-to)] [a b])))

(defn check-file
  "A file checked: what `check-images` returns, and :file, :images, :tags and :overlapping; or :file and :unreadable."
  [file options]
  (try
    (let [{:keys [images tags]} (animations/read-frames file nil)]
      (assoc (check-images images options) :file (str file) :images images :tags tags :overlapping (overlapping tags)))
    (catch clojure.lang.ExceptionInfo e {:file (str file) :unreadable (ex-message e)})))

(defn- some-of [n all say] (str (str/join ", " (map say (take n all))) (when (> (count all) n) (str " and " (- (count all) n) " more"))))

(defn report
  "What `check-file` found, as text."
  [{:keys [file images unreadable off-colors half sprite background tags overlapping]}]
  (let [n (count images)
        place (fn [{:keys [frame at]}] (str (when (> n 1) (str "frame " (inc frame) " ")) (pr-str at)))
        {:keys [width height]} (first images)
        line (fn [& parts] (str "  " (apply str parts) "\n"))]
    (if unreadable
      (str file "\n" (line "can't be read: " unreadable))
      (str file ": " width "x" height (when (> n 1) (str ", " n " frames")) "\n"
           (when (seq off-colors)
             (line (count off-colors) " colors aren't the NES's: "
                   (some-of 4 (sort-by (comp - :count val) off-colors)
                            (fn [[c {:keys [count nearest] :as where}]] (str (hex c) " (" count " pixels, first at " (place where) "; nearest " (hex nearest) ")")))))
           (when (pos? half) (line half " pixels are half see-through"))
           (when (seq overlapping)
             (line "tags overlap: " (some-of 4 overlapping (fn [pair] (str/join " and " (for [t pair :let [[from to] (tags t)]] (str (name t) " (" (inc from) " to " (inc to) ")")))))))
           (line "as sprites: " (:tiles sprite) " tiles"
                 (if (seq (:over sprite))
                   (str "; over three colors in " (count (:over sprite)) ", [column row]: " (some-of 6 (:over sprite) place))
                   ", and the colors fit"))
           (line "as a background: " (:tiles background) " tiles" (when (> (:tiles background) 256) " (there's room for 256)")
                 (cond (seq (:over background)) (str "; over three colors in " (count (:over background)) " blocks, [column row]: " (some-of 6 (:over background) place))
                       (:palettes background) (str ", " (let [n (count (:palettes background))] (str n (if (= 1 n) " palette" " palettes"))))
                       :else "; each block fits, but they need over four palettes between them")
                 (when-let [back (:backdrop background)] (str " with the backdrop " (hex back))))))))

(defn- rgb ^Color [[r g b]] (Color. (int r) (int g) (int b)))

(defn write-picture!
  "Draw every frame of each checked file (see the namespace docstring)."
  [out checked {:keys [backdrop swap scale] :or {scale 4}}]
  (let [scale (int scale)
        as-rgb (comp palette/rgb-palette-aseprite palette/color)
        swap (into {} (map (fn [[a b]] [(as-rgb a) (as-rgb b)])) swap)
        back (if backdrop (as-rgb backdrop) [116 116 116])
        gap 8, label 18, most 1600
        ;; frames side by side, in as many rows as they need
        laid (reduce (fn [{:keys [y width] :as so-far} {:keys [images] :as file}]
                       (let [fw (+ gap (* scale (:width (first images)))), fh (+ gap (* scale (:height (first images))))
                             across (max 1 (min (count images) (quot most fw)))]
                         (-> so-far
                             (update :files conj (assoc file :y y :fw fw :fh fh :across across))
                             (assoc :y (+ y label (* fh (quot (+ (count images) across -1) across))) :width (max width (+ gap (* fw across)) 240)))))
                     {:y gap :width 0 :files []} (remove :unreadable checked))
        picture (BufferedImage. (int (:width laid)) (int (max 1 (:y laid))) BufferedImage/TYPE_INT_RGB)
        ^Graphics2D g (.createGraphics picture)]
    (.setColor g (rgb [40 40 44])) (.fillRect g 0 0 (.getWidth picture) (.getHeight picture))
    (.setFont g (Font. Font/SANS_SERIF Font/PLAIN 12))
    (doseq [{:keys [file images y fw fh across sprite]} (:files laid)]
      (.setColor g Color/WHITE) (.drawString g (.getName (io/file file)) (int gap) (int (+ y 12)))
      (doseq [[i {:keys [width height pixels]}] (map-indexed vector images)
              :let [left (+ gap (* fw (mod i across))), top (+ y label (* fh (quot i across)))]]
        (.setColor g (rgb back)) (.fillRect g left top (* scale width) (* scale height))
        (doseq [py (range height), px (range width) :let [[r gr b a] (get-in pixels [py px])] :when (>= a 128)]
          (.setColor g (rgb (get swap [r gr b] [r gr b]))) (.fillRect g (+ left (* scale px)) (+ top (* scale py)) scale scale))
        (.setColor g Color/RED)
        (doseq [{[c r] :at} (filter #(= i (:frame %)) (:over sprite))]
          (.drawRect g (+ left (* 8 scale c)) (+ top (* 8 scale r)) (dec (* 8 scale)) (dec (* 8 scale))))))
    (.dispose g)
    (io/make-parents (io/file out))
    (ImageIO/write picture "png" (io/file out))))

(defn files-in
  "The pictures at `path`: itself, or all those in it if it's a folder."
  [path]
  (let [f (io/file path)]
    (when-not (.exists f) (throw (ex-info (str "There's no " path) {})))
    (sort (filter #(re-find #"(?i)\.(png|ase|aseprite)$" (str %)) (filter #(.isFile ^java.io.File %) (file-seq f))))))

(defn check!
  "Check the file or folder `:in`, print what's found, and draw it if there's an `:out` (see the namespace docstring)."
  [{:keys [in out] :as options}]
  (when-not in (throw (ex-info "Say what to check, :in (a picture, or a folder of them)" {})))
  (let [checked (mapv #(check-file % options) (files-in (str in)))]
    (doseq [c checked] (print (report c)))
    (flush)
    (when (and out (some :images checked))
      (write-picture! out checked options)
      (println "drew" (str out)))))
