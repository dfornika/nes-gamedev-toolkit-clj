(ns asset-tools.animations-test
  "Animated characters, from files made here: sheets, and an Aseprite file a byte at a time."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [asset-tools.animations :as animations]
            [asset-tools.ase :as ase]
            [cartridj.palette :as palette])
  (:import [java.io File]
           [java.nio ByteBuffer ByteOrder]
           [java.nio.file Files]))

(def colors {\r 0x15 \s 0x36 \k 0x0F \b 0x11})
(defn- rgb [ch] (palette/rgb-palette-aseprite (colors ch)))

(defn- sheet
  "A PNG file of `rows` of characters, each a square 4 pixels a side (. is see-through)."
  [& rows]
  (let [w (* 4 (count (first rows))), h (* 4 (count rows))
        picture (java.awt.image.BufferedImage. w h java.awt.image.BufferedImage/TYPE_INT_ARGB)]
    (doseq [y (range h), x (range w)
            :let [ch (get-in (vec rows) [(quot y 4) (quot x 4)])] :when (not= ch \.)
            :let [[r g b] (if (= ch \x) [1 2 3] (rgb ch))]]
      (.setRGB picture x y (unchecked-int (bit-or 0xFF000000 (bit-shift-left r 16) (bit-shift-left g 8) b))))
    (let [file (doto (File/createTempFile "sheet" ".png") .deleteOnExit)]
      (javax.imageio.ImageIO/write picture "png" file)
      (str file))))

(defn- aseprite
  "An Aseprite file of 8x8 frames, each filled with one color, and its tags [[name from to] ...]."
  [frames tags]
  (let [b (.order (ByteBuffer/allocate 4096) ByteOrder/LITTLE_ENDIAN)
        u8 #(.put b (unchecked-byte %)), u16 #(.putShort b (unchecked-short %)), u32 #(.putInt b (unchecked-int %))
        zeros #(dotimes [_ %] (u8 0))
        sized (fn [body] (let [at (.position b)] (u32 0) (body) (.putInt b at (- (.position b) at))))
        chunk (fn [type body] (sized #(do (u16 type) (body))))]
    (sized (fn []
             (u16 0xA5E0) (u16 (count frames)) (u16 8) (u16 8) (u16 32) (u32 1) (zeros 110)
             (doseq [[i [ch ms]] (map-indexed vector frames)]
               (sized (fn []
                        (u16 0xF1FA) (u16 (if (zero? i) 3 1)) (u16 ms) (zeros 6)
                        (when (zero? i)
                          (chunk 0x2004 #(do (u16 1) (zeros 10) (u8 255) (zeros 3) (u16 0)))
                          (chunk 0x2018 #(do (u16 (count tags)) (zeros 8)
                                             (doseq [[^String n from to] tags]
                                               (u16 from) (u16 to) (zeros 13) (u16 (count n)) (.put b (.getBytes n))))))
                        (chunk 0x2005 #(do (u16 0) (u16 0) (u16 0) (u8 255) (u16 0) (zeros 7) (u16 8) (u16 8)
                                           (dotimes [_ 64] (doseq [c (rgb ch)] (u8 c)) (u8 255)))))))))
    (let [file (doto (File/createTempFile "animated" ".aseprite") .deleteOnExit)
          bytes (byte-array (.position b))]
      (.rewind b) (.get b bytes)
      (Files/write (.toPath file) bytes (make-array java.nio.file.OpenOption 0))
      (str file))))

(deftest an-aseprite-file
  (let [file (aseprite [[\r 100] [\s 50] [\k 1000]] [["walk" 0 1] ["fall over" 2 2]])
        {:keys [palettes tiles characters]} (animations/characters [{:name :hero :file file}])]
    (is (= {:times [100 50 1000] :tags [{:name "walk" :from 0 :to 1} {:name "fall over" :from 2 :to 2}]} (ase/read-animation file)))
    (is (= {:hero [0x0F 0x15 0x36]} palettes) "darkest first")
    (is (= [[1 1] [[0] [1] [2]] [6 3 60]] ((juxt :size #(map :tiles (:frames %)) #(map :time (:frames %))) (:hero characters))))
    (is (= {:walk [0 2] :fall-over [2 1]} (get-in characters [:hero :tags])))
    (is (= ["22222222" "33333333" "11111111"] (map first tiles)))))

(deftest a-sheet
  (let [file (sheet "r..r.."
                    "....ss")
        wanted [{:name :it :file file :cell [8 8] :tags {:go [0 1]}}]
        {:keys [tiles characters]} (animations/characters wanted)]
    (is (= 2 (count tiles)) "a tile and its mirror image are one")
    (is (= [[[0] [0]] [[0] [0x40]] [[1] [0]]] (map (juxt :tiles :flips) (get-in characters [:it :frames]))))
    (is (= {:go [0 2]} (get-in characters [:it :tags])))
    (testing "unless the game can't flip them"
      (let [{:keys [tiles characters]} (animations/characters wanted {:flips? false})]
        (is (= 3 (count tiles)))
        (is (= [[0] [1] [2]] (map :tiles (get-in characters [:it :frames]))))))
    (testing "and it can be written and read"
      (let [made (animations/characters wanted)
            out (doto (File/createTempFile "made" ".edn") .deleteOnExit)]
        (animations/write-edn! out made)
        (is (= made (edn/read-string (slurp out))))))))

(deftest sharing-a-palette
  (let [a (sheet "rs" "rs"), b (sheet "kk" "rr"), c (sheet "bb" "bb")]
    (is (= {:both [0x0F 0x15 0x36]}
           (:palettes (animations/characters [{:name :a :file a :palette :both} {:name :b :file b :palette :both}]))))
    (is (thrown-with-msg? Exception #"The palette :all would need 4 colors.*#4161FB \(sheet"
                          (animations/characters (for [[n f] {:a a :b b :c c}] {:name n :file f :palette :all}))))))

(deftest mistakes
  (is (thrown-with-msg? Exception #"x4 y0: #010203 isn't a NES color. The nearest is #000000"
                        (animations/characters [{:name :x :file (sheet "rx" "rr")}])))
  (is (thrown-with-msg? Exception #"12x8, which isn't a whole number"
                        (animations/characters [{:name :x :file (sheet "rrr" "rrr") :cell [8 8]}])))
  (is (thrown-with-msg? Exception #"multiples of 8" (animations/characters [{:name :x :file (sheet "rrr" "rrr")}])))
  (is (thrown-with-msg? Exception #":go is frames 0 to 4, and it has 0 to 0"
                        (animations/characters [{:name :x :file (sheet "rr" "rr") :tags {:go [0 4]}}]))))

(deftest poses
  (let [palettes [[0x0F 0x15 0x36] [0x0F 0x11 0x36]]
        ;; 16x8 each: one tile and its mirror image; a blue one and nothing
        file (sheet "krrk" "krrk" "bb.." "bb..")
        made (animations/poses {:file file :cell [16 8] :palettes palettes})]
    (is (= [16 8] (:size made)))
    (is (= [[{:x 0 :y 0 :tile 0 :flips 0 :palette 0} {:x 8 :y 0 :tile 0 :flips 0x40 :palette 0}]
            [{:x 0 :y 0 :tile 0 :flips 0 :palette 1}]]
           (map :sprites (:poses made))))
    (is (= [[(vec (repeat 8 "11112222"))] [(vec (repeat 8 "22222222"))]] (map :tiles (:poses made)))
        "each picture's tiles are numbered from 0")
    (is (thrown-with-msg? Exception #"fits none of the palettes"
                          (animations/poses {:file (sheet "rb" "rb") :palettes palettes})))
    (is (thrown-with-msg? Exception #"needs 2 tiles, and there's room for 1"
                          (animations/poses {:file (sheet "kkrk" "kkrk") :palettes palettes :most 1})))))
