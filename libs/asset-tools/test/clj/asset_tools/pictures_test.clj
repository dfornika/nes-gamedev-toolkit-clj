(ns asset-tools.pictures-test
  "Cutting freehand pictures into blocks, on small ones made here, and
  reading them from Aseprite files (also made here, a byte at a time)."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [asset-tools.ase :as ase]
            [cartridj.palette :as palette]
            [asset-tools.pictures :as pictures])
  (:import [java.io ByteArrayOutputStream File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.zip DeflaterOutputStream]))

(def palettes {:stone [0x2D :white :black] :wood [:light-orange :brown :black]})
(defn- rgba [color] (conj (vec (palette/rgb-palette-aseprite (palette/color color))) 255))
(def colors {\w (rgba :white) \g (rgba 0x2D) \k (rgba :black) \o (rgba :light-orange) \G (rgba :green)
             \r (rgba :red) \h [255 255 255 128] \space [0 0 0 0]})

(defn- canvas
  "An image `w` by `h` of the color `ground`, with `drawings` ([x y rows]) on it."
  [w h ground & drawings]
  {:width w :height h
   :pixels (reduce (fn [pixels [x0 y0 rows]]
                     (reduce (fn [pixels [x y ch]] (assoc-in pixels [(+ y0 y) (+ x0 x)] (colors ch)))
                             pixels
                             (for [[y row] (map-indexed vector rows), [x ch] (map-indexed vector row)] [x y ch])))
                   (vec (repeat h (vec (repeat w (colors ground)))))
                   drawings)})

(defn- box
  "A `w` by `h` box with a black outline, filled with `ch`."
  [w h ch]
  (vec (for [y (range h)]
         (apply str (for [x (range w)] (if (or (#{0 (dec w)} x) (#{0 (dec h)} y)) \k ch))))))

(deftest the-thing-on-the-canvas
  (testing "white inside an outline is kept, and the white round it isn't"
    (let [{:keys [size rows palettes problems]}
          (pictures/picture (canvas 64 48 \w [20 9 (box 16 16 \w)]) [:stone] palettes :green)]
      (is (= [1 1] size) "wherever it is on the canvas, it takes the fewest blocks")
      (is (= [] problems))
      (is (= [[:stone]] palettes))
      (is (= "3333333333333333" (first rows)))
      (is (= "3222222222222223" (second rows)))))
  (testing "smaller things standing apart from it are left out"
    (is (= [2 1] (:size (pictures/picture (canvas 64 48 \w [20 9 (box 32 16 \g)] [4 4 (box 5 9 \r)]) [:stone] palettes :green)))))
  (testing "...unless one of them is the one you point at"
    (let [two (canvas 64 48 \w [20 9 (box 32 16 \g)] [1 1 (box 16 30 \g)])]
      (is (= [1 2] (:size (pictures/picture two [:stone] palettes :green [5 5]))))
      (is (thrown-with-msg? Exception #"nothing drawn at \[60 40\]" (pictures/picture two [:stone] palettes :green [60 40])))))
  (testing "a see-through canvas works too, and so does the backdrop's color"
    (let [{:keys [rows]} (pictures/picture (canvas 40 40 \space [3 5 (box 16 16 \G)]) [:stone] palettes :green)]
      (is (= "3..............3" (second rows)))))
  (testing "an empty canvas says so"
    (is (thrown-with-msg? Exception #"nothing drawn" (pictures/picture (canvas 16 16 \w) [:stone] palettes :green)))))

(deftest it-is-slid-to-save-tiles
  ;; 24 pixels wide in two blocks: 8 to spare. With its wide stripe on the grid, more tiles are the same
  (let [thing (vec (repeat 16 (str (apply str (repeat 3 \g)) (apply str (repeat 16 \k)) (apply str (repeat 5 \g)))))
        {:keys [tiles rows]} (pictures/picture (canvas 60 40 \w [7 7 thing]) [:stone] palettes :green)]
    (is (= (count (distinct (for [y [0 8], x (range 0 32 8)] (mapv #(subs % x (+ x 8)) (subvec rows y (+ y 8))))))
           tiles))
    (is (= 3 tiles) "five pixels along: an edge, the stripe (twice), an edge; where it was drawn, four")
    (is (= ".....11133333333" (subs (first rows) 0 16)))))

(deftest palettes-and-problems
  (testing "each block gets the first palette with all its colors"
    (is (= [[:stone :wood]]
           (:palettes (pictures/picture (canvas 64 48 \w [0 9 (mapv str (box 16 16 \g) (box 16 16 \o))])
                                        [:stone :wood] palettes :green)))))
  (testing "a block with colors from two is a problem, and says where, and which colors"
    (let [half (mapv str (box 8 16 \g) (box 8 16 \o))
          {:keys [problems rows]} (pictures/picture (canvas 64 48 \w [0 9 (mapv str (box 16 16 \g) half)])
                                                    [:stone :wood] palettes :green)]
      (is (nil? rows))
      (is (= [[1 0]] (map :at problems)))
      (is (re-find #"#ffa200 \(\$27\)" (:message (first problems))))))
  (testing "half see-through pixels"
    (is (re-find #"see-through"
                 (:message (first (:problems (pictures/picture (canvas 40 40 \space [2 2 (box 16 16 \h)]) [:stone] palettes :green))))))))

;; ---------------------------------------------------------------------------
;; Aseprite files

(defn- le [n size] (mapv #(bit-and (bit-shift-right n (* 8 %)) 0xFF) (range size)))
(defn- squeeze [bytes]
  (let [out (ByteArrayOutputStream.)]
    (with-open [z (DeflaterOutputStream. out)] (.write z (byte-array (map unchecked-byte bytes))))
    (map #(bit-and % 0xFF) (.toByteArray out))))
(defn- chunk [type data] (concat (le (+ 6 (count data)) 4) (le type 2) data))
(defn- layer [flags kind level] (chunk 0x2004 (concat (le flags 2) (le kind 2) (le level 2) (repeat 6 0) [255 0 0 0] (le 0 2))))
(defn- cel [layer x y w h pixels]
  (chunk 0x2005 (concat (le layer 2) (le x 2) (le y 2) [255] (le 2 2) (repeat 7 0) (le w 2) (le h 2) (squeeze pixels))))
(defn- palette-chunk [rgbas]
  (chunk 0x2019 (concat (le (count rgbas) 4) (le 0 4) (le (dec (count rgbas)) 4) (repeat 8 0)
                        (mapcat #(concat (le 0 2) %) rgbas))))

(defn- ase-file! [w h & chunks]
  (let [frame (concat (le 0xF1FA 2) (le (count chunks) 2) (le 100 2) [0 0] (le (count chunks) 4) (apply concat chunks))
        frame (concat (le (+ 4 (count frame)) 4) frame)
        header (concat (le (+ 128 (count frame)) 4) (le 0xA5E0 2) (le 1 2) (le w 2) (le h 2) (le 8 2) (le 1 4) (repeat 10 0) [0] (repeat 99 0))
        file (doto (File/createTempFile "picture" ".ase") .deleteOnExit)]
    (io/copy (byte-array (map unchecked-byte (concat header frame))) file)
    file))

(deftest aseprite-files
  (let [red [255 0 0 255] blue [0 0 255 255] none [0 0 0 0]
        file (ase-file! 3 2
                        (palette-chunk [[9 9 9 255] red blue])
                        (layer 1 0 0)                        ; 0: showing
                        (layer 0 0 0)                        ; 1: hidden
                        (layer 0 1 0)                        ; 2: a hidden group...
                        (layer 1 0 1)                        ; 3: ...and a layer in it
                        (layer 1 0 0)                        ; 4: showing, on top
                        (cel 0 0 0 3 1 [1 1 0])
                        (cel 1 0 0 3 2 [2 2 2 2 2 2])
                        (cel 3 0 0 3 2 [2 2 2 2 2 2])
                        (cel 4 1 0 3 2 [2 0 2 0 2 2]))]     ; (hangs off the right)
    (is (= {:width 3 :height 2 :pixels [[red blue none] [none none blue]]} (ase/read-image file))
        "the visible layers, in order, color 0 see-through"))
  (is (thrown-with-msg? Exception #"isn't an Aseprite file"
                        (ase/read-image (doto (File/createTempFile "not-one" ".ase") (spit (apply str (repeat 200 "no"))))))))

(deftest files-in-and-out
  (let [dir (.toFile (Files/createTempDirectory "pictures-test" (make-array FileAttribute 0)))
        black [0 0 0 255] green (rgba :green)
        file (ase-file! 16 16 (palette-chunk [green black green]) (layer 1 0 0) (cel 0 0 0 16 16 (repeat 256 1)))
        specs [{:id :slab :file (.getName ^File file) :palettes [:stone]}]
        options {:dir (.getParent ^File file) :specs specs :palettes palettes :backdrop :green :marked dir}]
    (testing "a picture that fills its whole canvas is all canvas"
      (is (thrown-with-msg? Exception #"nothing drawn" (pictures/import-pictures options))))
    (let [file (ase-file! 20 20 (palette-chunk [green black [1 2 3 255]]) (layer 1 0 0) (cel 0 2 2 16 16 (repeat 256 1)))
          options (assoc-in options [:specs 0 :file] (.getName ^File file))
          made (pictures/import-pictures options)
          out (io/file dir "pictures.edn")]
      (pictures/write-pictures! out made ";; generated\n")
      (is (= {:slab {:size [1 1] :palettes [[:stone]] :rows (vec (repeat 16 "3333333333333333"))}}
             (edn/read-string (slurp out))))
      (is (.exists (io/file dir "slab.png")))
      (testing "one for a screen with another backdrop says so: here the black is see-through"
        (let [made (pictures/import-pictures (update-in options [:specs 0] assoc :palettes [:stone] :backdrop :black))
              wood (assoc-in options [:palettes :stone] [0x2D :white :brown])]
          (is (= "3333333333333333" (first (:rows (:slab made)))) "a palette with black in it has that first")
          (is (= "................" (-> (pictures/import-pictures (assoc-in wood [:specs 0 :backdrop] :black)) :slab :rows first)))
          (is (thrown? Exception (pictures/import-pictures wood)) "and on green it has no color"))))
    (testing "mistakes name the picture and the marked file"
      (let [file (ase-file! 20 20 (palette-chunk [green black [1 2 3 255]]) (layer 1 0 0) (cel 0 2 2 16 16 (repeat 256 2)))]
        (is (thrown-with-msg? Exception #"(?s):slab.*slab\.png.*column 0, row 0.*#010203 \(not an NES color\)"
                              (pictures/import-pictures (assoc-in options [:specs 0 :file] (.getName ^File file)))))))))
