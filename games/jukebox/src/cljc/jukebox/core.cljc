(ns jukebox.core
  "A jukebox: plays tunes (jukebox.tunes), and turns each part of one on and off, to
  hear it by itself. For trying out cartridj.music, and tunes for other games.

    up, down   choose a part
    A          turn it on or off
    B          hear only that one; and again, all of them
    right      play the next sound effect, over the tune
    left       the same one again
    Select     the next tune
    Start      stop, and play from the beginning

  It turns a part off at the sound chip (:snd-chn has a bit for each channel), so the
  player doesn't know, and the tune carries on underneath. A part that's turned on
  again is heard from its next note."
  (:require [zeropage.gen :as gen]
            [cartridj.font :as font]
            [cartridj.music :as music]
            [cartridj.palette :as palette]
            [cartridj.runtime :as rt]
            [cartridj.tileset :as tileset]
            [jukebox.tunes :as tunes]))

(def variables
  [[:tune :u8]
   [:playing :bool]
   [:arrow-y :u8]
   [:part :u8 {:doc "Which one the arrow's at"}]
   [:effect :u8]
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

(def effects
  "[[title effect] ...]: some on each channel that the music lends out."
  [["JUMP"  {:channel :pulse1 :hz 220 :duty 2 :decay 3 :sweep {:period 2 :shift 3 :up? true}}]
   ["COIN"  {:channel :pulse2 :hz 988 :duty 2 :decay 3 :sweep {:period 7 :shift 2 :up? true}}]
   ["HIT"   {:channel :noise :pitch 10 :decay 2}]
   ["FALL"  {:channel :pulse1 :hz 523 :duty 2 :decay 14 :sweep {:period 7 :shift 3}}]
   ["BOOM"  {:channel :noise :pitch 13 :decay 8}]
   ["TICK"  {:channel :pulse1 :hz 880 :duty 1 :volume 4 :length 5}]])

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
   :effect-titles (mapcat (fn [[title _]] (letters title-size title)) effects)
   :title-at (map #(* title-size %) (range (max (count tunes/all) (count effects))))})

(def ^:private song-names (mapv first tunes/all))

(defn start-tune
  "Play tune number :tune."
  []
  [(gen/move :playing [:imm 1])
   (for [[i song] (map-indexed vector song-names)]
     [[:lda :tune] [:cmp [:imm i]]
      (gen/when-flag :equal (rt/play-song song))])])

(defn- play-this-effect
  "Play effect number :effect."
  []
  (for [[i [_ effect]] (map-indexed vector effects)]
    [[:lda :effect] [:cmp [:imm i]]
     (gen/when-flag :equal (music/play-effect effect))]))

(def draw
  [;; the tune's name
   [:ldy :tune] [:ldx :title-at :y] [:txa] [:tay]
   (apply rt/queue (rt/tile-address 10 7)
          (for [i (range title-size)] [[:lda [:+ :titles i] :y]]))
   ;; the sound effect's
   [:ldy :effect] [:ldx :title-at :y] [:txa] [:tay]
   (apply rt/queue (rt/tile-address 11 9)
          (for [i (range title-size)] [[:lda [:+ :effect-titles i] :y]]))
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
            (rt/text 4 9 "SOUND:")
            (for [[i part-name] (map-indexed vector part-names)]
              (rt/text 8 (row i) part-name))
            (rt/text 4 21 "RIGHT: SOUND  LEFT: AGAIN")
            (rt/text 4 23 "A: ON OR OFF  B: ONLY IT")
            (rt/text 4 25 "SELECT: NEXT TUNE")
            (rt/text 4 27 "START: STOP OR PLAY"))
           (gen/move :channels [:imm 0x0F])
           (gen/move :effect [:imm (dec (count effects))])    ; (so the first is next)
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
            (rt/when-pressed :right
                             [:inc :effect] [:lda :effect] [:cmp [:imm (count effects)]]
                             (gen/when-flag :equal (gen/move :effect [:imm 0]))
                             (play-this-effect))
            (rt/when-pressed :left (play-this-effect))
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
