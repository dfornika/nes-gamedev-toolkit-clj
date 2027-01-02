(ns jukebox.core
  "A jukebox: plays tunes (jukebox.tunes), and turns each part of one on and off, to
  hear it by itself. For trying out cartridj.music, and tunes for other games.

    up, down   choose a part
    A          turn it on or off
    B          hear only that one; and again, all of them
    Select     the next tune
    Start      stop, and play from the beginning

  It turns a part off at the sound chip (:snd-chn has a bit for each channel), so the
  player doesn't know, and the tune carries on underneath. A part that's turned on
  again is heard from its next note."
  (:require [zeropage.gen :as gen]
            [cartridj.font :as font]
            [cartridj.palette :as palette]
            [cartridj.runtime :as rt]
            [cartridj.tileset :as tileset]
            [jukebox.tunes :as tunes]))

(def variables
  [[:tune :u8]
   [:playing :bool]
   [:arrow-y :u8]
   [:part :u8 {:doc "Which one the arrow's at"}]
   [:channels :u8 {:doc "A bit for each part that's on, as the sound chip has them"}]])

(def tiles
  (tileset/tileset [[:font font/tiles]
                    [:arrow ["11......"
                             "1111...."
                             "111111.."
                             "11111111"
                             "111111.."
                             "1111...."
                             "11......"
                             "........"]]]))

(def palettes
  (palette/palettes {:backdrop :black
                     :background [[:white :light-gray :gray]]
                     :sprites [[:light-orange :white :white]]}))

(def title-size 12)
(def part-names ["PULSE 1" "PULSE 2" "TRIANGLE" "NOISE"])
(def first-row 12)
(defn- row [part] (+ first-row (* 2 part)))

(defn- letters [size string]
  (let [tiles (font/encode string)]
    (when (> (count tiles) size) (throw (ex-info (str "Too long for the screen: " string) {})))
    (into (vec tiles) (repeat (- size (count tiles)) 0))))

(def tables
  {:bits [1 2 4 8]
   :titles (mapcat (fn [[_ title _]] (letters title-size title)) tunes/all)
   :title-at (map #(* title-size %) (range (count tunes/all)))})

(def ^:private song-names (mapv first tunes/all))

(defn start-tune
  "Play tune number :tune."
  []
  [(gen/move :playing [:imm 1])
   (for [[i song] (map-indexed vector song-names)]
     [[:lda :tune] [:cmp [:imm i]]
      (gen/when-flag :equal (rt/play-song song))])])

(def draw
  [;; the tune's name
   [:ldy :tune] [:ldx :title-at :y] [:txa] [:tay]
   (apply rt/queue (rt/tile-address 10 7)
          (for [i (range title-size)] [[:lda [:+ :titles i] :y]]))
   ;; ON or OFF for each part
   (for [i (range (count part-names))
         :let [[on off] [(letters 3 "ON") (letters 3 "OFF")]
               which (gen/if-flag :zero
                                  (apply rt/queue (rt/tile-address 20 (row i)) (map #(vector :imm %) off))
                                  (apply rt/queue (rt/tile-address 20 (row i)) (map #(vector :imm %) on)))]]
     [[:lda :channels] [:and [:imm (bit-shift-left 1 i)]] which])
   ;; the arrow
   [:lda :part] [:asl :a] [:asl :a] [:asl :a] [:asl :a]
   [:clc] [:adc [:imm (dec (* 8 first-row))]] [:sta :arrow-y]
   (rt/sprite {:x [:imm 48] :y :arrow-y :tile (tileset/tile tiles :arrow)})])

(def playing
  {:enter [(rt/draw-screen
            (rt/clear-background)
            (rt/text 12 3 "JUKEBOX")
            (rt/text 4 7 "TUNE:")
            (for [[i part-name] (map-indexed vector part-names)]
              (rt/text 8 (row i) part-name))
            (rt/text 4 22 "A: ON OR OFF  B: ONLY IT")
            (rt/text 4 24 "SELECT: NEXT TUNE")
            (rt/text 4 26 "START: STOP OR PLAY"))
           (gen/move :channels [:imm 0x0F])
           (start-tune)]
   :update [(rt/when-pressed :down
                             [:inc :part] [:lda :part] [:and [:imm 3]] [:sta :part])
            (rt/when-pressed :up
                             [:dec :part] [:lda :part] [:and [:imm 3]] [:sta :part])
            (rt/when-pressed :a
                             [:ldy :part] [:lda :bits :y] [:eor :channels] [:sta :channels])
            (rt/when-pressed :b
                             [:ldy :part] [:lda :bits :y]
                             [:cmp :channels]
                             (gen/when-flag :equal [:lda [:imm 0x0F]])
                             [:sta :channels])
            (gen/move :snd-chn :channels)
            (rt/when-pressed :select
                             [:inc :tune] [:lda :tune] [:cmp [:imm (count song-names)]]
                             (gen/when-flag :equal (gen/move :tune [:imm 0]))
                             (start-tune))
            (rt/when-pressed :start
                             [:lda :playing]
                             (gen/if-flag :zero
                                          (start-tune)
                                          [(rt/stop-music) (gen/move :playing [:imm 0])]))
            draw]})

(defn build []
  (rt/program
   {:name "jukebox.nes"
    :states [[:playing playing]]
    :initial :playing
    :variables variables
    :tiles (:tiles tiles)
    :palettes palettes
    :tables tables
    :songs (into {} (for [[song-name _ song] tunes/all] [song-name song]))}))
