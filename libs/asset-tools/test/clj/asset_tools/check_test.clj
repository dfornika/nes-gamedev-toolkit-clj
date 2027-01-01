(ns asset-tools.check-test
  "Saying what's wrong with pictures, on small ones made here."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [asset-tools.check :as check]
            [asset-tools.png :as png]
            [cartridj.palette :as palette])
  (:import [java.io File]))

(defn- nes [n] (conj (vec (palette/rgb-palette-aseprite n)) 255))
(def colors {\. [0 0 0 0] \a (nes 0x15) \b (nes 0x36) \c (nes 0x11) \d (nes 0x28) \e (nes 0x0F)
             \x [1 2 3 255] \h [1 2 3 100]})
(defn- image [w h & marks]
  (let [blank (vec (repeat h (vec (repeat w [0 0 0 0]))))]
    {:width w :height h
     :pixels (reduce (fn [p [x y ch]] (assoc-in p [y x] (colors ch))) blank marks)}))

(deftest colors-that-arent-the-nes's
  (let [{:keys [off-colors half]} (check/check-images [(image 8 8) (image 8 8 [3 2 \x] [4 2 \x] [5 5 \h])])]
    (is (= {[1 2 3] {:count 3 :frame 1 :at [3 2] :nearest [0 0 0]}} off-colors))
    (is (= 1 half))))

(deftest sprites
  (let [{{:keys [tiles over]} :sprite} (check/check-images [(image 16 8 [0 0 \a] [15 0 \a])
                                                            (image 16 8 [8 0 \a] [9 0 \b] [10 0 \c] [11 0 \d])])]
    (is (= 3 tiles) "a mirror image isn't another tile; the empty one is")
    (is (= [{:frame 1 :at [1 0]}] (map #(select-keys % [:frame :at]) over)))))

(deftest backgrounds
  (testing "four colors in a block are fine if one's the backdrop, which it finds"
    (let [{{:keys [over palettes backdrop]} :background}
          (check/check-images [(image 32 16 [0 0 \a] [1 0 \b] [2 0 \c] [3 0 \e] [16 0 \d] [17 0 \e])])]
      (is (= [] over))
      (is (= (take 3 (nes 0x0F)) backdrop))
      (is (= 2 (count palettes)))))
  (testing "or says where, for the one it's told"
    (let [{{:keys [over]} :background}
          (check/check-images [(image 32 16 [16 0 \a] [17 0 \b] [18 0 \c] [19 0 \e])] {:backdrop 0x28})]
      (is (= [[1 0]] (map :at over))))))

(deftest palettes
  (is (= 2 (count (check/fewest-palettes [#{1 2} #{2 3} #{4 5 6} #{1 3}] 4))))
  (is (= 2 (count (check/fewest-palettes [#{1 2} #{3 4} #{1 5} #{3 6}] 4))) "the ones that go together")
  (is (nil? (check/fewest-palettes [#{1 2 3} #{4 5 6}] 1))))

(deftest tags
  (is (= [[:idle :walk]] (check/overlapping {:idle [0 7] :walk [4 7] :jump [8 9]})))
  (is (= [] (check/overlapping {:idle [0 3] :walk [4 7]}))))

(deftest files
  (let [dir (doto (io/file (System/getProperty "java.io.tmpdir") (str "check-test-" (System/nanoTime))) .mkdirs)
        picture (java.awt.image.BufferedImage. 8 8 java.awt.image.BufferedImage/TYPE_INT_ARGB)
        out (io/file dir "out" "seen.png")]
    (.setRGB picture 0 0 (unchecked-int 0xFFDB4161))
    (javax.imageio.ImageIO/write picture "png" (io/file dir "red.png"))
    (spit (io/file dir "broken.aseprite") (apply str (repeat 200 "no")))
    (spit (io/file dir "notes.txt") "not a picture")
    (let [said (with-out-str (check/check! {:in (str dir) :out (str out) :swap {0x15 0x11} :backdrop 0x0B}))]
      (is (str/includes? said "red.png: 8x8"))
      (is (re-find #"broken.aseprite\n  can't be read" said) "and it goes on to the rest")
      (is (not (str/includes? said "notes.txt"))))
    (let [seen (set (apply concat (:pixels (png/read-image (str out)))))]
      (is (seen (nes 0x11)) "drawn in the color swapped in")
      (is (not (seen (nes 0x15))))
      (is (seen (nes 0x0B))))
    (doseq [^File f (reverse (file-seq dir))] (.delete f))))
