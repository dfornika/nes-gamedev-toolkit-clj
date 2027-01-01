(ns asset-tools.convert-test
  "Converting pixel art to the NES's colors, on small pictures made here."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [asset-tools.convert :as convert]
            [cartridj.palette :as palette]
            [asset-tools.pictures :as pictures]
            [asset-tools.png :as png]
            [asset-tools.sheets :as sheets])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def clear [0 0 0 0])
(defn- nes [color] (conj (palette/rgb-palette-aseprite (palette/color color)) 255))

(defn- image
  "A picture of 16x16 blocks: `block-colors` is rows of blocks, each a vector of
  colors, drawn as stripes down the block."
  [block-colors]
  (let [pixels (vec (for [row block-colors, _ (range 16)]
                      (vec (for [colors row, x (range 16)] (nth colors (mod x (count colors)))))))]
    {:width (count (first pixels)) :height (count pixels) :pixels pixels}))

(def as-is {:vivid 1 :stretch? false})

(defn- valid?
  "Whether every block uses only its palette's colors and the backdrop."
  [{:keys [colors block-palettes palettes backdrop]}]
  (every? true? (for [[y row] (map-indexed vector colors), [x c] (map-indexed vector row) :when c]
                  (contains? (conj (set (palettes (get-in block-palettes [(quot y 16) (quot x 16)]))) backdrop) c))))

(deftest nes-colors-are-left-alone
  (let [made (convert/convert (image [[[(nes :red) (nes :white) (nes :black)] [(nes :green) (nes :azure) (nes 0x10)]]]) as-is)]
    (is (= [2 1] (:size made)))
    (is (empty? (:worst made)))
    (is (= (mapv palette/color [:red :white :black :red]) (mapv #(if (= % 0x20) 0x30 %) (subvec (first (:colors made)) 0 4)))
        "(white and $20 are nearly the same)")
    (is (valid? made))))

(deftest anything-fits-the-hardware
  (let [random (java.util.Random. 1)
        color (fn [] [(.nextInt random 256) (.nextInt random 256) (.nextInt random 256) 255])
        blocks (vec (for [_ (range 3)] (vec (for [_ (range 5)] (vec (repeatedly 7 color))))))
        made (convert/convert (image blocks) {})]
    (is (<= (count (:palettes made)) 4))
    (is (every? #(= 3 (count %)) (:palettes made)))
    (is (<= (count (distinct (apply concat (:palettes made)))) 8))
    (is (valid? made))
    (is (apply >= (map :change (:worst made))))))

(deftest see-through
  (let [made (convert/convert (image [[[clear] [(nes :red) [255 0 0 100] [255 0 0 200]]]]) as-is)]
    (is (= [[nil 0]] (:block-palettes made)) "an empty block needs no palette")
    (is (= [nil (palette/color :red) nil] (subvec (first (:colors made)) 15 18)) "less than half there is see-through")
    (is (some? (get-in made [:colors 0 18]))))
  (testing "nothing drawn at all"
    (is (= [] (:palettes (convert/convert (image [[[clear]]]) {}))))))

(deftest palettes-you-give-are-kept
  (let [picture (image [[[(nes :red)] [(nes :green)]]])
        made (convert/convert picture (assoc as-is :palettes [[:azure :white :gray]]))]
    (is (= (mapv palette/color [:azure :white :gray]) (first (:palettes made))))
    (is (empty? (:worst made)) "and the slots left are used for the rest"))
  (is (= 1 (count (:palettes (convert/convert (image [[[(nes :red)]]]) {:palettes [[:azure :white :gray]] :max-palettes 1})))))
  (is (thrown-with-msg? Exception #"2 palettes given" (convert/convert (image [[[clear]]]) {:max-palettes 1 :palettes [[1 2 3] [4 5 6]]})))
  (is (thrown-with-msg? Exception #"three colors" (convert/convert (image [[[clear]]]) {:palettes [[1 2]]}))))

(deftest colors-you-choose
  (let [made (convert/convert (image [[[[200 40 40 255] [240 240 240 255]]]]) {:choices {"#c82828" :green}})]
    (is (= (palette/color :green) (get-in made [:colors 0 0]))))
  (is (thrown-with-msg? Exception #"like \"#2b2b45\"" (convert/convert (image [[[clear]]]) {:choices {"red" :green}}))))

(deftest regions
  (let [picture (image [[[(nes :red)] [(nes :green)]]])]
    (is (= [1 1] (:size (convert/convert picture {:region [16 0 9 16]}))) "made up to whole blocks")
    (is (= (palette/color :green) (get-in (convert/convert picture (assoc as-is :region [16 0 16 16])) [:colors 0 0])))
    (is (thrown-with-msg? Exception #"isn't in the picture" (convert/convert picture {:region [20 0 16 16]})))))

(deftest scaled-first
  (let [made (convert/convert (image [[[(nes :red)] [(nes :green)]] [[(nes :green)] [(nes :red)]]]) (assoc as-is :scale 0.5))]
    (is (= [1 1] (:size made)))
    (is (= (mapv palette/color [:red :green]) (map #(get-in made [:colors 0 %]) [0 8])))))

(deftest fewer-tiles
  (let [random (java.util.Random. 2)
        picture (update (image [[[(nes :red)] [(nes :red)]] [[(nes :green)] [clear]]]) :pixels
                        (fn [rows] (mapv (fn [row] (mapv #(if (and (= % (nes :red)) (< (.nextInt random 64) 2)) (nes :white) %) row)) rows)))
        plain (convert/convert picture as-is)
        some-merged (convert/convert picture (assoc as-is :merge 0.3))
        two (convert/convert picture (assoc as-is :max-tiles 3))]
    (is (= (:tiles plain) (:tiles-before plain) (:tiles-before some-merged)))
    (is (> (:tiles plain) (:tiles some-merged)))
    (is (<= 0.01 (:furthest some-merged) 0.3))
    (is (= 3 (:tiles two)))
    (is (= 3 (count (distinct (for [y (range 0 32 8), x (range 0 32 8)]
                                (mapv #(subvec % x (+ x 8)) (subvec (:colors two) y (+ y 8)))))))
        "and the picture really has that many")
    (is (every? valid? [some-merged two]))
    (is (every? nil? (map #(get-in two [:colors % 31]) (range 16 32))) "see-through stays see-through"))
  (is (thrown-with-msg? Exception #":merge is a number" (convert/convert (image [[[clear]]]) {:merge 5})))
  (is (thrown-with-msg? Exception #":max-tiles is" (convert/convert (image [[[clear]]]) {:max-tiles 0}))))

(deftest what-it-writes-can-be-imported
  (let [dir (.toFile (Files/createTempDirectory "convert" (make-array FileAttribute 0)))
        file (io/file dir "art.png")
        out (str (io/file dir "nes"))
        ;; a picture in no NES colors, as a file
        _ (convert/write-png! file (convert/convert (image [[[[180 120 90 255] [90 60 60 255] [220 210 180 255] [40 40 60 255]]
                                                              [[90 140 200 255] [40 40 60 255]]]]) {}))
        before (slurp file)]
    (with-out-str (convert/convert-file! {:in (str file) :out out}))
    (is (= before (slurp file)) "the original isn't touched")
    (let [{:keys [palettes block-palettes backdrop]} (read-string (slurp (str out ".edn")))
          named (zipmap [:p0 :p1 :p2 :p3] palettes)
          cells (sheets/import-cells {:dir dir :sheets {:art {:png "nes.png"}} :palettes named :backdrop backdrop
                                      :assets (for [c [0 1]] {:id c :palette (nth [:p0 :p1 :p2 :p3] (get-in block-palettes [0 c]))
                                                              :source {:sheet :art :cell [c 0]}})})]
      (is (= #{[0 0] [1 0]} (set (keys (:art cells)))) "asset-tools.sheets takes it as it is, without :nearest?")
      (is (empty? (:problems (pictures/picture (png/read-image (str out ".png")) (keys named) named backdrop)))))
    (is (.exists (io/file (str out "-compare.png"))))
    (is (thrown-with-msg? Exception #"write over the original" (convert/convert-file! {:in (str file) :out (str (io/file dir "art"))})))))

(deftest sprites
  (let [k [0 0 0 255], r [220 60 90 255], w [255 255 255 255], n [0 0 0 0]
        ;; 16x8: the left tile black and red, the right black and white, each with a hole
        image {:width 16 :height 8
               :pixels (vec (repeat 8 (vec (concat [n] (repeat 3 k) (repeat 4 r) (repeat 4 k) (repeat 3 w) [n]))))}
        options {:block 8 :solid? true :vivid 1 :stretch? false :max-palettes 2
                 :backdrop 0x0F :palettes [[0x0F 0x00 0x30] [0x0F 0x15 0x36]]}
        {:keys [block-palettes colors size]} (convert/convert image options)]
    (is (= [2 1] size))
    (is (= [[1 0]] block-palettes) "each 8x8 tile has a palette of its own")
    (is (= (concat [nil] (repeat 3 0x0F) (repeat 4 0x15) (repeat 4 0x0F) (repeat 3 0x30) [nil]) (first colors)))
    (testing "the backdrop isn't used, even for its own color"
      (let [made (convert/convert image (assoc options :backdrop 0x30))]
        (is (= 0x30 (get-in made [:colors 0 13])) "(from the palette)")
        (is (= [[1 0]] (:block-palettes made)))))
    (is (thrown? Exception (convert/convert image (assoc options :block 4))))))
