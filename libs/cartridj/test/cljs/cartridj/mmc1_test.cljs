(ns cartridj.mmc1-test
  "An MMC1 cartridge, built by cartridj.mmc1/mmc1 and run on NES.cljs's
  own MMC1 (nes.cartridge), so the bank switching is the real thing,
  not a stand-in."
  (:require [cljs.test :refer [deftest is testing]]
            [nes.cartridge :as cartridge]
            [nes.ppu.memory :as memory]
            [nes.rom :as nes-rom]
            [zeropage.cpu :as cpu]
            [zeropage.harness :as harness]
            [zeropage.sub :as sub]
            [cartridj.mmc1 :as mmc1]))

(def program
  "Reads the first byte of two banks, and of the first one again after
  coming back to it, and leaves them in $10, $11, $12 and $13."
  {:code [[:label :reset]
          [:lda :first-data] [:sta 0x10]          ; the first bank is showing after reset
          [:lda [:imm :bank/second]] (sub/call mmc1/select-bank)
          [:lda :second-data] [:sta 0x11]
          [:lda [:imm :bank/third]] (sub/call mmc1/select-bank)
          [:lda :third-data] [:sta 0x12]
          [:lda [:imm :bank/first]] (sub/call mmc1/select-bank)
          [:lda :first-data] [:sta 0x13]
          [:label :done] [:jmp :done]
          [:label :nmi] [:rti]
          [:label :irq] [:rti]]
   :banks [[:first [[:label :first-data] [:db 0xA1]]]
           [:second [[:label :second-data] [:db 0xB2]]]
           [:third [[:label :third-data] [:db 0xC3]]]]
   :vectors {:nmi :nmi :reset :reset :irq :irq}
   :chr (vec (repeat 8192 0))})

(defn- machine-for
  "A CPU on an MMC1 cartridge of `rom` (bytes), with 2 KB of RAM."
  [rom]
  (let [cart (cartridge/load (js/Uint8Array.from (clj->js rom)))
        ram (js/Uint8Array. 0x800)
        m (harness/machine [] 0 {:bus (fn [_]
                                        {:read (fn [addr]
                                                 (if (< addr 0x2000)
                                                   (aget ram (bit-and addr 0x7FF))
                                                   (or (cartridge/cpu-read cart addr) 0)))
                                         :write (fn [addr v]
                                                  (if (< addr 0x2000)
                                                    (aset ram (bit-and addr 0x7FF) v)
                                                    (cartridge/cpu-write! cart addr v)))})})]
    (assoc m :cart cart :ram ram)))

(deftest the-file
  (let [{:keys [rom banks]} (mmc1/mmc1 program)
        header (nes-rom/parse-header (js/Uint8Array.from (clj->js rom)))]
    (is (= {:mapper 1 :prg-banks 4 :chr-banks 1} (select-keys header [:mapper :prg-banks :chr-banks])))
    (is (= (+ 16 (* 4 16384) 8192) (count rom)))
    (is (= [[:first 0] [:second 1] [:third 2]] (map (juxt :name :number) banks)))
    (is (= rom (:rom (mmc1/mmc1 program))) "building twice gives the same bytes")))

(deftest banks-switch
  (let [{:keys [rom labels]} (mmc1/mmc1 program)
        m (machine-for rom)]
    (cpu/jump-to-reset-vector! (:cpu m))
    (harness/run-until! m (:done labels) 100000)
    (let [at #(aget (:ram m) %)]
      (is (= [0xA1 0xB2 0xC3 0xA1] (map at [0x10 0x11 0x12 0x13]))
          "each bank's byte shows at $8000 when it's switched in"))))

(deftest the-last-bank-never-moves
  (let [{:keys [rom]} (mmc1/mmc1 program)
        cart (cartridge/load (js/Uint8Array.from (clj->js rom)))
        vectors #(mapv (partial cartridge/cpu-read cart) [0xFFFA 0xFFFB 0xFFFC 0xFFFD])]
    (let [before (vectors)]
      (doseq [bank [1 2 3 0]]
        (doseq [i (range 5)] (cartridge/cpu-write! cart 0xE000 (bit-and 1 (bit-shift-right bank i))))
        (is (= before (vectors)) (str "with bank " bank " switched in"))))))

(deftest tiles-switch
  (let [;; four sets of 4 KB, each all its own number
        chr (vec (mapcat #(repeat 4096 %) [10 11 12 13]))
        {:keys [rom labels]} (mmc1/mmc1 (assoc program :chr chr
                                               :code [[:label :reset]
                                                      [:lda [:imm 1]] [:sta 0x10]
                                                      [:label :before] [:lda [:imm 3]] (sub/call mmc1/select-tiles)
                                                      [:label :done] [:jmp :done]
                                                      [:label :nmi] [:rti]
                                                      [:label :irq] [:rti]]))
        m (machine-for rom)
        showing #(mapv (partial memory/video-read (:cart m)) [0x0000 0x0FFF 0x1000 0x1FFF])]
    (cpu/jump-to-reset-vector! (:cpu m))
    (harness/run-until! m (:before labels) 100000)
    (is (= [10 10 11 11] (showing)) "at reset, the first two sets")
    (harness/run-until! m (:done labels) 100000)
    (is (= [13 13 11 11] (showing)) "then another as the first table, and the second as it was"))
  (is (thrown-with-msg? js/Error #"KB of tiles" (mmc1/mmc1 (assoc program :chr (vec (repeat 12288 0)))))))

(deftest mirroring-comes-from-the-chip
  (doseq [[wanted shown] {:vertical :vertical :horizontal :horizontal}]
    (let [{:keys [rom labels]} (mmc1/mmc1 (assoc program :mirroring wanted))
          m (machine-for rom)]
      (cpu/jump-to-reset-vector! (:cpu m))
      (harness/run-until! m (:done labels) 100000)
      (is (= shown (cartridge/current-mirroring (:cart m) :other))))))

(deftest mistakes
  (is (thrown-with-msg? js/Error #"both bank"
                        (mmc1/mmc1 (assoc program :banks [[:a [[:label :same] [:db 1]]]
                                                         [:b [[:label :same] [:db 2]]]]))))
  (is (thrown-with-msg? js/Error #"2, 4, 8 or 16"
                        (mmc1/mmc1 (assoc program :prg-banks 3))))
  (is (thrown-with-msg? js/Error #"holds 16384"
                        (mmc1/mmc1 (assoc program :banks [[:big [[:db (vec (repeat 16385 0))]]]])))))
