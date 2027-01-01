(ns cartridj.mmc3-test
  "An MMC3 cartridge, built by cartridj.mmc3/mmc3 and run on NES.cljs's
  console and its MMC3, which counts lines as the chip does."
  (:require [cljs.test :refer [deftest is testing]]
            [nes.machine :as machine]
            [nes.cartridge :as cartridge]
            [nes.ppu.memory :as memory]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub]
            [cartridj.chr :as chr]
            [cartridj.hardware :as hw]
            [cartridj.mmc3 :as mmc3]
            [cartridj.runtime :as rt]
            [cartridj.screen :as screen]
            [cartridj.tall :as tall]))

(def program
  "Asks for an interrupt 100 lines down, and turns the picture, which is all red, gray there."
  {:code [[:label :reset]
          [:ldx [:imm 0x40]] [:stx :apu-frame]
          [:ldx [:imm 0xFF]] [:txs]
          [:label :warm-1] [:bit :ppustatus] [:bpl :warm-1]
          [:label :warm-2] [:bit :ppustatus] [:bpl :warm-2]
          [:lda [:imm 0x3F]] [:sta :ppuaddr] [:lda [:imm 0]] [:sta :ppuaddr]
          [:lda [:imm 0x16]] [:sta :ppudata]
          [:lda [:imm 0]] [:sta :ppuaddr] [:sta :ppuaddr]
          [:lda [:imm 0x88]] [:sta :ppuctrl]
          [:cli]
          [:label :done] [:jmp :done]
          [:label :nmi]
          [:lda [:imm 0x1E]] [:sta :ppumask]
          (mmc3/interrupt-after 100)
          [:rti]
          [:label :irq]
          [:pha]
          mmc3/no-interrupt
          [:inc 0x10]
          [:lda [:imm 0x1F]] [:sta :ppumask]
          [:pla]
          [:rti]
          ;; the first byte of each 8 KB of program
          [:org 0xA000] [:db 0xB1]
          [:org 0xC000] [:db 0xC2]
          [:org 0xE000] [:db 0xD3]]
   :vectors {:nmi :nmi :reset :reset :irq :irq}
   :symbols hw/registers
   :chr (vec (repeat 8192 0))})

(defn- running
  ([] (running (mmc3/mmc3 program)))
  ([built]
   (let [m (machine/create (js/Uint8Array.from (clj->js (:rom built))))]
     (dotimes [_ 6] (machine/frame! m))
     m)))

(defn- ram [m addr] (aget ^js (:ram m) addr))

(defn- picture-of [m] (machine/picture! m (js/Uint32Array. (* 256 240))))

(deftest the-file
  (let [{:keys [rom prg labels]} (mmc3/mmc3 program)]
    (is (= (+ 16 32768 8192) (count rom)))
    (is (= [2 1 0x40] (subvec (vec rom) 4 7)) "32 KB of program, 8 KB of tiles, mapper 4")
    (is (= [0xB1 0xC2 0xD3] (map #(nth prg %) [0x2000 0x4000 0x6000])))
    (is (<= 0xE000 (:mmc3-reset labels)) "it starts in the bank that's always there")
    (is (= rom (:rom (mmc3/mmc3 program))) "building twice gives the same bytes")))

(deftest the-banks-are-in-order
  (let [m (running)]
    (is (= [0xB1 0xC2 0xD3] (map #(machine/peek-cpu m %) [0xA000 0xC000 0xE000])))))

(deftest it-interrupts-at-the-line
  (let [m (running)
        pixels (machine/picture! m (js/Uint32Array. (* 256 240)))
        row (fn [y] (set (for [x (range 256)] (aget pixels (+ x (* 256 y))))))
        before (aget ^js (:ram m) 0x10)]
    (machine/frame! m)
    (is (= (inc before) (aget ^js (:ram m) 0x10)) "once a picture")
    (is (= 1 (count (row 98)) (count (row 101))))
    (is (= (row 0) (row 98)) "nothing changes before the line")
    (is (not= (row 98) (row 101)) "and it has after")
    (is (= (row 101) (row 239)))))


;; ---------------------------------------------------------------------------
;; Switching banks

(def banked
  "`peek-bank` leaves the first byte of the bank numbered in A at $20 + X."
  (assoc program
         :code [[:label :reset]
                [:ldx [:imm 0xFF]] [:txs]
                (for [[i bank] (map-indexed vector [0 :bank/red :bank/green :bank/blue])]
                  [[:lda [:imm bank]] [:ldx [:imm i]] [:jsr :peek-bank]])
                [:lda [:imm 3]] [:sta 0x30]
                [:label :done] [:jmp :done]
                [:label :nmi] [:rti]
                [:label :irq] [:rti]]
         :fixed [[:label :peek-bank]
                 mmc3/switch-bank
                 [:lda 0x8000] [:sta 0x20 :x]
                 [:lda [:imm 0]] mmc3/switch-bank
                 [:rts]]
         :banks [[:red [[:label :red-data] [:db 0x11]]]
                 [:green [[:label :green-data] [:db 0x22]]]
                 [:blue [[:label :blue-data] [:db 0x33]]]]))

(deftest banks-switch
  (let [{:keys [rom banks labels] :as built} (mmc3/mmc3 banked)
        m (running built)]
    (is (= [[:red 2] [:green 3] [:blue 4]] (map (juxt :name :number) banks)))
    (is (= (+ 16 (* 8 8192) 8192) (count rom)) "seven banks, rounded up to eight")
    (is (<= 0xC000 (:peek-bank labels)) "what switches banks isn't in the part that's switched")
    (is (= [(nth (:prg built) 0) 0x11 0x22 0x33] (map #(ram m %) (range 0x20 0x24))))
    (is (= 3 (ram m 0x30)) "and the program carried on")))

(deftest the-most-banks
  (let [banks (for [i (range 60)] [(keyword (str "b" i)) [[:db (+ 100 i)]]])
        m (running (mmc3/mmc3 (assoc banked
                                     :banks banks
                                     :code [[:label :reset]
                                            [:ldx [:imm 0xFF]] [:txs]
                                            [:lda [:imm :bank/b0]] [:ldx [:imm 0]] [:jsr :peek-bank]
                                            [:lda [:imm :bank/b59]] [:ldx [:imm 1]] [:jsr :peek-bank]
                                            [:label :done] [:jmp :done]
                                            [:label :nmi] [:rti]
                                            [:label :irq] [:rti]])))]
    (is (= [100 159] [(ram m 0x20) (ram m 0x21)]))
    (is (thrown-with-msg? js/Error #"4, 8, 16, 32 or 64" (mmc3/mmc3 (assoc banked :banks (conj banks [:more [[:db 1]]])))))))

(deftest tiles-switch
  (let [;; 32 pieces of 1 KB, each all its own number
        chr (vec (mapcat #(repeat 1024 %) (range 32)))
        showing (fn [code]
                  (let [m (running (mmc3/mmc3 (assoc program :chr chr
                                                     :code [[:label :reset] [:ldx [:imm 0xFF]] [:txs]
                                                            code
                                                            [:label :done] [:jmp :done]
                                                            [:label :nmi] [:rti]
                                                            [:label :irq] [:rti]])))]
                    (mapv #(memory/video-read (:cart m) (* 1024 %)) (range 8))))]
    (is (= [0 1 2 3 4 5 6 7] (showing [])) "at reset, the first 8 KB")
    (is (= [20 21 22 23 4 5 6 7] (showing [[:lda [:imm 5]] (sub/call mmc3/select-tiles)])))
    (is (= [0 1 30 31 4 5 6 7] (showing [[:lda [:imm 30]] (mmc3/switch-tiles 0x0800)])))
    (is (= [0 1 2 3 4 17 6 9] (showing [[:lda [:imm 17]] (mmc3/switch-tiles 0x1400)
                                        [:lda [:imm 9]] (mmc3/switch-tiles 0x1C00)])))
    (is (thrown-with-msg? js/Error #"Tiles are switched at" (mmc3/switch-tiles 0x0400)))))

(deftest mirroring
  (doseq [wanted [:vertical :horizontal]]
    (is (= wanted (cartridge/current-mirroring (:cart (running (mmc3/mmc3 (assoc program :mirroring wanted)))) :other)))))

;; ---------------------------------------------------------------------------
;; A whole game on one: cartridj.runtime

(def ^:private solid (chr/tile (repeat 8 "11111111")))
(def ^:private stripes (chr/tile (repeat 8 "1.2.3.1.")))
(def ^:private metatiles {:air {:tiles [0 0 0 0]} :post {:tiles [1 2 1 2] :palette 0}})

(def ^:private level-rows
  ;; posts every 8 columns in the top three rows, and every 5 in the rest
  (vec (for [row (range 15)]
         (apply str (for [col (range 48)]
                      (cond (< row 3) (if (zero? (mod col 8)) "#" ".")
                            (= row 3) "."
                            :else (if (zero? (mod col 5)) "#" ".")))))))

(def ^:private game
  {:name "split.nes"
   :mapper :mmc3
   :split {:line 64 :x :far/x}
   :variables [[:far {:x :u16}] [:copied-a [:array 4 :u8]] [:copied-b [:array 4 :u8]]]
   :tiles [chr/blank solid stripes]
   :sprite-tiles [solid]
   :tile-banks [[:other [solid chr/blank chr/blank]]]
   :palettes (vec (take 32 (cycle [0x0F 0x16 0x2A 0x12])))
   :metatiles metatiles
   :levels {:posts (screen/level {:metatiles metatiles :legend {\. :air \# :post} :rows level-rows})}
   :bank-tables {:one {:table-a [1 2 3 4]} :two {:filler (vec (repeat 200 0x02)) :table-b [5 6 7 8]}}
   ;; clocks the chip's line counter (by changing the PPU's address) with another bank in
   ;; place of the first 8 KB, which is all $02: a 6502 stops dead if it runs one
   :fixed [[:label :count-lines]
           [:lda [:imm :bank/two]] mmc3/switch-bank
           [:ldx [:imm 250]]
           [:label :count-more]
           [:lda [:imm 0x10]] [:sta :ppuaddr] [:lda [:imm 0]] [:sta :ppuaddr]
           [:sta :ppuaddr] [:sta :ppuaddr]
           [:dex] [:bne :count-more]
           [:lda [:imm 0]] mmc3/switch-bank
           [:rts]]
   :initial :level
   :states [[:level {:enter [(rt/draw-screen (rt/level :posts))]
                     :update [(rt/when-pressed :start (rt/transition :copying))]}]
            [:copying {:enter [(rt/draw-screen
                                [:jsr :count-lines]
                                (rt/copy-from-bank :one :table-a :copied-a 4)
                                (rt/copy-from-bank :two :table-b :copied-b 4)
                                (rt/show-tiles :other :mmc3))]}]]})

(def ^:private built (delay (rt/program game)))
(defn- at [name] (get (:symbols @built) name))
(defn- poke16! [m name v]
  (aset ^js (:ram m) (at name) (bit-and v 0xFF))
  (aset ^js (:ram m) (inc (at name)) (bit-shift-right v 8)))

(deftest a-game-with-a-split
  (let [m (running @built)
        line (fn [pic y from n] (vec (for [x (range from (+ from n))] (aget pic (+ x (* 256 y))))))
        still (picture-of m)]
    (is (< 1 (count (set (line still 20 0 256)))) "there's something to scroll")
    (doseq [[far camera] [[0 0] [3 7] [50 100] [129 31] [8 255]]]
      (poke16! m :far/x far)
      (poke16! m :camera/x camera)
      (dotimes [_ 3] (machine/frame! m))
      (let [pic (picture-of m)
            wrong (for [y (concat (range 8 63) (range 64 232))
                        :let [shift (if (< y 64) far camera), n (- 256 shift)]
                        :when (not= (line pic y 0 n) (line still y shift n))]
                    y)]
        (is (= [] (vec wrong)) (str "lines in the wrong place, with the top at " far " and the rest at " camera))))))

(deftest banks-and-a-split-together
  (let [m (running @built)
        state #(ram m (at :rt/state))]
    (is (<= 0xC000 (:irq (:labels @built))) "the interrupt's handler is always there")
    (is (= 0 (state)))
    (machine/button! m 1 :start true)
    (dotimes [_ 4] (machine/frame! m))
    (is (= 1 (state)))
    (is (= [1 2 3 4] (map #(ram m (+ (at :copied-a) %)) (range 4))))
    (is (= [5 6 7 8] (map #(ram m (+ (at :copied-b) %)) (range 4))))
    (is (= (first solid) (memory/video-read (:cart m) 0)) "the other tiles are showing")
    (let [frame (ram m (at :rt/frame))]
      (machine/frame! m)
      (is (= (bit-and 0xFF (inc frame)) (ram m (at :rt/frame))) "and it's still running"))))

;; ---------------------------------------------------------------------------
;; Screens and levels in banks

(defn- two-pictures
  "A screen, and then a level when Start's pressed; kept in `bank` if there is one. Or `in-ram?`, the
  level's copied there from the program."
  [mapper bank & [in-ram?]]
  (let [legend {\. :air \# :post}
        in-bank #(if bank (assoc % :bank bank) %)
        level (in-bank (screen/level {:metatiles metatiles :legend legend :rows level-rows}))]
    (rt/program
     (-> (dissoc game :split :fixed :tile-banks)
         (assoc :mapper mapper
                :levels {:posts level}
                :screens {:still (in-bank (screen/screen {:metatiles metatiles :legend legend :rows (mapv #(subs % 0 16) level-rows)}))}
                :initial :still
                :states [[:still {:enter [(rt/draw-screen (if bank (rt/banked-background :still) (rt/background :still)))]
                                  :update [(rt/when-pressed :start (rt/transition :level))]}]
                         [:level {:enter [(rt/draw-screen
                                           (when (and (or bank in-ram?) (= mapper :mmc3)) mmc3/turn-on-ram)
                                           (if bank (rt/banked-level :posts level mmc3/ram) (rt/level :posts))
                                           (when in-ram? (rt/changeable-level :posts level mmc3/ram)))]
                                  :update [(rt/follow (gen/wide :far/x) 0 :posts)]}]])))))

(deftest screens-and-levels-in-banks
  (doseq [mapper [:mmc3 :mmc1], bank [:one :pictures]]       ; (:one has a table in it too)
    (testing (str mapper " " bank)
      (let [pictures (fn [built]
                       (let [m (running built)
                             poke! (fn [v] (let [a (get (:symbols built) :far/x)]
                                             (aset ^js (:ram m) a (bit-and v 0xFF)) (aset ^js (:ram m) (inc a) (bit-shift-right v 8))))
                             still (vec (picture-of m))]
                         (poke! 0)
                         (machine/button! m 1 :start true)
                         (dotimes [_ 20] (machine/frame! m))
                         (into [still] (for [x [0 300 700 200]]
                                         (do (poke! x) (dotimes [_ 40] (machine/frame! m)) (vec (picture-of m)))))))
            at-home (two-pictures mapper nil)
            banked (two-pictures mapper bank)
            wanted (pictures at-home)]
        (is (< 3 (count (set wanted))) "they're different pictures")
        (is (= (map hash wanted) (map hash (pictures banked))) "the same as if they weren't in a bank")
        (is (= (map hash wanted) (map hash (pictures (two-pictures mapper nil true)))) "nor if the level's copied to RAM")
        (is (nil? (:screen/still (:labels banked))))
        (is (nil? (:level-ids/posts (:labels banked))))
        (when (= mapper :mmc3)
          (is (> (:free banked) (+ 1000 (:free at-home))) "and there's more room for the program"))))))

(deftest blocks-change-however-wide-the-level-is
  ;; the same code breaks a block on both levels, which are 48 and 80 blocks wide
  (let [blocks {:air {:tiles [0 0 0 0]} :post {:tiles [1 2 1 2] :palette 0 :kind :solid}}
        rows (fn [columns] (mapv (fn [row] (apply str (for [col (range columns)] (if (and (= row 9) (zero? (mod col 5))) "#" ".")))) (range 15)))
        level (fn [columns] (assoc (screen/level {:metatiles blocks :legend {\. :air \# :post} :rows (rows columns)}) :bank :maps))
        levels {:narrow (level 48) :wide (level 80)}
        number #(screen/metatile-number blocks %)
        state (fn [name & then]
                [name {:enter [(gen/move16 :at [:imm (* 16 35)])
                               (rt/follow (gen/wide :at) 120 name)
                               (rt/draw-screen mmc3/turn-on-ram (rt/banked-level name (levels name) mmc3/ram))]
                       :update [(rt/when-pressed :a
                                  (rt/when-block (number :post) [(gen/wide :at) 3 [:imm 144] 2]
                                    (rt/change-block (number :air) :empty)
                                    [:sta :broken-in]
                                    (gen/add :broken [:imm 1])))
                                (rt/when-pressed :b (rt/redraw-column :broken-in))
                                then]}])
        built (rt/program (-> (dissoc game :split :fixed :tile-banks :bank-tables)
                              (assoc :metatiles blocks :levels levels
                                     :variables [[:at :u16] [:broken-in :u8] [:broken :u8]]
                                     :initial :narrow
                                     :states [(state :narrow (rt/when-pressed :start (rt/transition :wide))) (state :wide)])))
        m (running built)
        var-at #(ram m (get (:symbols built) %))
        press! (fn [button] (doseq [down? [true false]] (machine/button! m 1 button down?) (dotimes [_ 3] (machine/frame! m))))
        map-of (fn [from columns] (mapv #(machine/peek-cpu m (+ 0x6000 from %)) (range (* 16 columns))))]
    (doseq [[name columns broken] [[:narrow 48 1] [:wide 80 2]]]
      (testing (str name)
        (when (= name :wide) (press! :start))
        (dotimes [_ 10] (machine/frame! m))                ; (until it's drawn)
        (let [kinds (map-of 0 columns), ids (map-of (* 16 columns) columns)
              place (+ (* 16 35) 9)
              before (vec (picture-of m))]
          (is (= [1 (number :post)] [(nth kinds place) (nth ids place)]))
          (press! :a)
          (is (= [broken 35] [(var-at :broken) (var-at :broken-in)]))
          (is (= (assoc kinds place 0) (map-of 0 columns)) "it's not solid now, and nothing else has changed")
          (is (= (assoc ids place (number :air)) (map-of (* 16 columns) columns)))
          (press! :a)
          (is (= broken (var-at :broken)) "there's nothing there to break again")
          (press! :b)
          (let [after (picture-of m)
                changed (for [y (range 240), x (range 256) :when (not= (aget after (+ x (* 256 y))) (nth before (+ x (* 256 y))))] [x y])]
            (is (seq changed))
            (is (every? (fn [[x y]] (and (<= 120 x 135) (<= 144 y 159))) changed) "only that block's gone from the picture")))))))

(defn- tall-rows "No two places are alike." [n]
  (for [r (range n)] (apply str (for [c (range 16)] (if (zero? (mod (+ (* r r) (* 5 c) n) 7)) "#" ".")))))

(defn- two-tall
  "Two tall levels, the second when Start's pressed; kept in `bank` if there is one. The camera follows :at."
  [mapper bank]
  (let [level #(tall/level {:metatiles metatiles :legend {\. :air \# :post} :rows (tall-rows %)})
        [low high] (if bank (map #(assoc (level %) :bank bank) [34 90]) (tall/stack (level 34) (level 90)))
        state (fn [name a-level top & then]
                {:enter [(gen/move :at [:imm 120])
                         (rt/draw-screen
                          (when (and bank (= mapper :mmc3)) mmc3/turn-on-ram)
                          (if bank (rt/banked-tall-level name a-level [:imm top]) (tall/start a-level [:imm top])))]
                 :update [(tall/follow a-level :at {:above 100 :below 140 :most 6
                                                    :up (gen/add :at [:imm 16]) :down (gen/subtract :at [:imm 16])})
                          then]})]
    (rt/program
     (-> (dissoc game :split :fixed :tile-banks :levels)
         (assoc :mapper mapper
                :variables [[:at :u8]]
                :tall-levels {:low low :high high}
                :initial :low
                :states [[:low (state :low low 10 (rt/when-pressed :start (rt/transition :high)))]
                         [:high (state :high high 70)]])))))

(deftest tall-levels-in-banks
  (doseq [mapper [:mmc3 :mmc1]]
    (testing (str mapper)
      (let [at-home (two-tall mapper nil), banked (two-tall mapper :maps)
            pictures (fn [built]
                       (let [m (running built)
                             at (:at (:symbols built))
                             look (fn [y frames] (dotimes [_ frames] (aset ^js (:ram m) at y) (machine/frame! m)) (hash (vec (picture-of m))))
                             low [(look 120 20) (look 60 30) (look 200 60)]]
                         (machine/button! m 1 :start true)
                         (into low [(look 120 20) (look 40 60) (look 40 60) (look 200 70) (look 200 200)
                                    (hash (for [i (range 256)] (ram m (+ i (:tall-kinds (:symbols built))))))])))
            wanted (pictures at-home)]
        (is (< 6 (count (set wanted))) "they're different pictures")
        (is (= wanted (pictures banked)) "the same as if they weren't in a bank, and so's what's solid")
        (is (nil? (:tall-level/ids (:labels banked))))
        (when (= mapper :mmc3)
          (is (> (:free banked) (+ 4500 (:free at-home))))))))
  (testing "they go in a bank together or not at all, and have to fit in RAM"
    (let [level (fn [n] (tall/level {:metatiles metatiles :legend {\. :air \# :post} :rows (tall-rows n)}))
          in-bank #(assoc % :bank :maps)]
      (is (= 204 (tall/table-rows {:a (in-bank (level 30)) :b (in-bank (level 203))})))
      (is (thrown-with-msg? js/Error #"204 rows is too high" (tall/table-rows {:a (in-bank (level 204))})))
      (is (thrown-with-msg? js/Error #"they all need one" (tall/table-rows {:a (in-bank (level 30)) :b (level 30)})))
      (is (thrown-with-msg? js/Error #"aren't to be made with" (tall/table-rows (zipmap [:a :b] (map in-bank (tall/stack (level 30) (level 30))))))))))

(deftest game-mistakes
  (is (thrown-with-msg? js/Error #"with a :bank need an :mmc1 or :mmc3" (two-pictures :nrom :one)))
  (is (thrown-with-msg? js/Error #"too wide to keep in 8 KB of RAM: 240 columns" (rt/banked-level :wide {:columns 240} mmc3/ram)))
  (is (thrown-with-msg? js/Error #":split needs an :mmc3" (rt/program (assoc game :mapper :mmc1))))
  (is (thrown-with-msg? js/Error #"multiple of 8" (rt/program (assoc-in game [:split :line] 60))))
  (is (thrown-with-msg? js/Error #"repeat every 32 columns: row 1 doesn't at column 40"
                        (rt/program (assoc game :levels {:posts (screen/level {:metatiles metatiles :legend {\. :air \# :post}
                                                                              :rows (update level-rows 1 #(str (subs % 0 40) "." (subs % 41)))})}))))
  (is (thrown-with-msg? js/Error #":select-tiles, which is for an MMC1"
                        (rt/program (assoc-in game [:states 1 1 :enter] [(rt/draw-screen (rt/show-tiles :other))])))))

(deftest mistakes
  (is (thrown-with-msg? js/Error #"KB of tiles" (mmc3/mmc3 (assoc program :chr (vec (repeat 12288 0))))))
  (is (thrown-with-msg? js/Error #"1 to 239" (mmc3/interrupt-after 240)))
  (is (thrown-with-msg? js/Error #"No :irq" (mmc3/mmc3 (update program :vectors dissoc :irq))))
  (is (thrown-with-msg? js/Error #"both bank" (mmc3/mmc3 (assoc program :banks [[:a [[:label :same] [:db 1]]]
                                                                              [:b [[:label :same] [:db 2]]]]))))
  (is (thrown-with-msg? js/Error #"holds 8192" (mmc3/mmc3 (assoc program :banks [[:big [[:db (vec (repeat 8193 0))]]]]))))
  (is (thrown-with-msg? js/Error #"need 5 in all" (mmc3/mmc3 (assoc program :prg-banks 4 :banks [[:a [[:db 1]]]])))))
