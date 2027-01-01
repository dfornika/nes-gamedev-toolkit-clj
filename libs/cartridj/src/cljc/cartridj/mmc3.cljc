(ns cartridj.mmc3
  "MMC3 (mapper 4) cartridges. The chip does three things:

  - PRG ROM in 8 KB banks, up to 64 of them (512 KB). The program has 32 KB,
    as on an NROM cartridge, and any others take turns at $8000-$9FFF,
    in place of the program's first 8 KB.
  - tiles, up to 256 KB, switched in pieces of 1 or 2 KB: so some can
    change (animated water, say) while the rest stay.
  - it counts the picture's lines, and can interrupt the CPU partway down. That's
    how the runtime's :split scrolls the top and bottom of the picture
    differently.

  The chip is told which bank goes where with two writes, which bank register
  and then the number. An interrupt between the two that did the same would mix them
  up, so don't switch banks both in an interrupt (the NMI handler is one) and
  outside it. (The runtime's own handlers don't switch any.)

  - most boards have 8 KB of RAM at $6000 too: see `turn-on-ram`. (Keeping it with a
    battery isn't here yet.)

  See https://www.nesdev.org/wiki/MMC3, `mmc3`, and cartridj.runtime/program's :mapper."
  (:require [zeropage.asm :as asm]
            [zeropage.sub :as sub]
            [cartridj.rom :as rom]))

(def prg-bank-size 8192)

(def ^:private bank-select 0x8000)
(def ^:private bank-data 0x8001)
(def ^:private mirroring-register 0xA000)
(def ^:private ram-protect 0xA001)
(def ^:private irq-latch 0xC000)
(def ^:private irq-reload 0xC001)
(def ^:private irq-off 0xE000)
(def ^:private irq-on 0xE001)

;; ---------------------------------------------------------------------------
;; Switching banks

(defn- write-register
  "Code that puts A in one of the chip's bank registers (0 to 7). A is left as it was."
  [register]
  [[:pha]
   [:lda [:imm register]]                ; (bits 6 and 7 clear: the layout that `mmc3` sets up)
   [:sta bank-select]
   [:pla]
   [:sta bank-data]])

(def switch-bank
  "Code that switches the program bank at $8000-$9FFF to the one numbered in A, written out where
  it's put, for a routine in the last two banks (see `mmc3`'s :fixed). Bank 0 is the program's
  own, to switch back to. A is left as it was."
  (write-register 6))

(defn switch-tiles
  "Code that puts other tiles in part of a pattern table: the piece that starts at `address`
  in the PPU's memory. A is which, counting in 1 KB (64 tiles) from the start of the
  cartridge's tiles. Two pieces are 2 KB, and take an even number:

    $0000 $0800                2 KB each: half the first pattern table
    $1000 $1400 $1800 $1C00    1 KB each: a quarter of the second

  Do it with the picture off or in vertical blank, or the tiles change partway
  down the picture. A is left as it was."
  [address]
  (write-register (or ({0x0000 0, 0x0800 1, 0x1000 2, 0x1400 3, 0x1800 4, 0x1C00 5} address)
                      (throw (ex-info (str "Tiles are switched at $0000, $0800, $1000, $1400, $1800 or $1C00, not "
                                           (pr-str address))
                                      {:address address})))))

(def select-tiles
  "Subroutine: show the 4 KB of tiles numbered in A as the first pattern table (tiles
  0 to 255). What cartridj.mmc1/select-tiles does, for this chip; see also
  `switch-tiles`. A is changed."
  (sub/sub :select-tiles-mmc3 "Show the 4 KB of tiles numbered in A as the first pattern table."
           [[:asl :a] [:asl :a]
            (switch-tiles 0x0000)
            [:ora [:imm 2]]
            (switch-tiles 0x0800)]))

(defn copy-from-bank
  "Code for a routine, to go in the last two banks (see `mmc3`'s :fixed), that
  copies bytes out of another bank. Call it with JSR :copy-from-bank:

    A    the bank to copy from
    X    how many bytes (0 means 256)
    the zero-page pointer `from` ($8000 up: where the bytes are in that
    bank) and the pointer `to` (anywhere in RAM)

  It switches the bank in, copies, and switches bank 0 back in. A, X and Y
  are changed. Call it with the NMI off (inside `draw-screen`, say): the
  NMI handler may be in bank 0, which isn't there meanwhile."
  [from to]
  [[:label :copy-from-bank]
   switch-bank
   [:ldy [:imm 0]]
   [:label :copy-from-bank-loop]
   [:lda [:ind from] :y]
   [:sta [:ind to] :y]
   [:iny]
   [:dex]
   [:bne :copy-from-bank-loop]
   [:lda [:imm 0]]
   switch-bank
   [:rts]])

(def ram "Where the cartridge's RAM is, once `turn-on-ram` has run: 8 KB." 0x6000)

(def turn-on-ram
  "Code that makes the cartridge's RAM readable and writable. What's in it to begin with
  could be anything. Uses A."
  [[:lda [:imm 0x80]] [:sta ram-protect]])

(defn- mirroring-bit [mirroring]
  (or ({:vertical 0 :horizontal 1} mirroring)
      (throw (ex-info (str "Mirroring is :horizontal or :vertical, not " (pr-str mirroring)) {}))))

(defn mirror
  "Code that changes the mirroring (:horizontal or :vertical) from what the cartridge
  started with. Uses A."
  [mirroring]
  [[:lda [:imm (mirroring-bit mirroring)]]
   [:sta mirroring-register]])

;; ---------------------------------------------------------------------------
;; The interrupt

(defn interrupt-after
  "Code that asks for an interrupt partway down the next picture: near the
  end of scanline `line` - 1, counting from 0 (so after `line` lines). For
  vertical blank. The chip counts lines by watching the PPU fetch tiles, so
  the background's have to come from the first pattern table and the
  sprites' from the second, and the picture has to be on. Uses A."
  [line]
  (when-not (<= 1 line 239)
    (throw (ex-info (str "An interrupt comes after 1 to 239 lines, not " (pr-str line)) {:line line})))
  ;; The line before the picture starts counts too: it loads the counter.
  ;; (Any write will do for all but the first.)
  [[:lda [:imm line]]
   [:sta irq-latch]
   [:sta irq-reload]
   [:sta irq-off]
   [:sta irq-on]])

(def no-interrupt
  "Code that turns the interrupt off, and lets go of one that's waiting.
  An interrupt handler has to do this, or it's interrupted again as soon as
  it returns. Changes nothing but the chip."
  [[:sta irq-off]])

;; ---------------------------------------------------------------------------
;; The cartridge

(def ^:private reset-at
  "Where the cartridge's own reset code is: in the last 8 KB bank, the only one
  sure to be there when the power comes on, just before the vectors."
  0xFFC0)

(defn- reset-code [mirroring start]
  (let [set-up (asm/genlabel "bank")
        banks (asm/genlabel "banks")]
    [[:label :mmc3-reset]
     [:sei]
     [:sta irq-off]
     [:ldx [:imm 7]]
     [:label set-up]
     [:stx bank-select]                  ; (bits 6 and 7 clear: the plain layout)
     [:lda banks :x]
     [:sta bank-data]
     [:dex]
     [:bpl set-up]
     (mirror mirroring)
     [:jmp start]
     ;; two of 2 KB and four of 1 KB make 8 KB of tiles, in order; then the
     ;; program's first two banks (its last two are always there)
     [:label banks]
     [:db [0 2 4 5 6 7 0 1]]]))

(defn mmc3
  "Assemble a program and pack it into an MMC3 cartridge (see the
  namespace docstring).

    :code       the program, as for cartridj.rom/nrom, from $8000: 32 KB, less 64
                bytes at the end for the cartridge's own reset code and the vectors
    :banks      [[name forms] ...]: what goes in each other bank, 8 KB at most,
                as assembler forms, starting at $8000. Their labels are
                known to :code, whichever bank they're in, so the same label in
                two banks is an error. Each bank's number is a symbol,
                :bank/name, for `switch-bank`; they count from 2. (The program's
                four banks are the cartridge's first two and last two)
    :fixed      assembler forms for code that has to be in the program's second half
                ($C000 up), which is always there, because it switches banks (see
                `copy-from-bank`). They go after the program and its
                subroutines; a program too small to reach there is
                padded out to it. They can't call subroutines
    :prg-banks  how many banks in all (default: the :banks and four more,
                rounded up to a power of two): 4, 8, 16, 32 or 64
    :chr        the tiles: 8, 16, 32, 64, 128 or 256 KB. At reset the first 8 KB
                is showing; `select-tiles` and `switch-tiles` change that
    :vectors, :symbols, :memory, :mirroring   as for `nrom`

  While another bank is switched in, the program's first 8 KB isn't there: so switch
  from code in :fixed, and with the NMI off if its handler is in that 8 KB. The same goes
  for the interrupt: if one can come meanwhile, its handler belongs in :fixed.

  Before :code runs, a short routine of the cartridge's own (:mmc3-reset) sets
  the chip up. :vectors' :reset is where that goes next, with interrupts
  off (as the CPU starts): a program that wants them has a CLI of its own.

  Returns what `nrom` returns (without :source), plus :banks, [{:name :number
  :labels :size}], :mapper, :mirroring and :chr, and :free, how many of the program's bytes are
  left. :prg is the program's 32 KB, as
  the CPU sees it at reset."
  [{:keys [code banks fixed vectors symbols memory chr prg-banks mirroring]
    :or {symbols {} mirroring :horizontal}}]
  (doseq [v [:nmi :reset :irq]]
    (when-not (get vectors v)
      (throw (ex-info (str "No " v " in :vectors. The CPU needs all three: :nmi, :reset and :irq.") {}))))
  (mirroring-bit mirroring)
  (when-not (#{8192 16384 32768 65536 131072 262144} (count chr))
    (throw (ex-info (str "An MMC3 cartridge has 8, 16, 32, 64, 128 or 256 KB of tiles, not " (count chr) " bytes") {})))
  (let [wanted (+ 4 (count banks))
        prg-banks (or prg-banks (first (filter #(>= % wanted) [4 8 16 32 64])))]
    (when-not (#{4 8 16 32 64} prg-banks)
      (throw (ex-info (str "An MMC3 cartridge has 4, 8, 16, 32 or 64 banks of PRG ROM, not " (pr-str prg-banks)
                           " (" wanted " are needed: four are for the program)")
                      {:prg-banks prg-banks})))
    (when (< prg-banks wanted)
      (throw (ex-info (str (count banks) " banks and the program's four need " wanted " in all, but :prg-banks is " prg-banks) {})))
    (when-let [clash (some #(when (contains? symbols %) %) (keys (:symbols memory)))]
      (throw (ex-info (str clash " is both a variable and one of the :symbols") {:name clash})))
    (let [{assembled :banks :keys [owner symbols]}
          (rom/switchable-banks banks 2 prg-bank-size (merge symbols (:symbols memory)))
          {:keys [code subroutines]} (sub/link code)
          _ (when-let [other (some #{:select-bank :select-tiles} (map :name subroutines))]
              (throw (ex-info (str "This program calls " other ", which is for an MMC1 cartridge (cartridj.mmc1). "
                                   "cartridj.mmc3 has its own; (show-tiles name :mmc3) uses that")
                              {:subroutine other})))
          assemble-with (fn [pad]
                          (asm/assemble (asm/flatten-forms
                                         [code
                                          (when pad [:org 0xC000])
                                          [:label :mmc3-fixed] fixed
                                          [:label :mmc3-end]
                                          [:org reset-at]
                                          (reset-code mirroring (:reset vectors))
                                          [:org 0xFFFA]
                                          [:dw (:nmi vectors) :mmc3-reset (:irq vectors)]])
                                        {:org 0x8000 :symbols symbols}))
          first-try (assemble-with false)
          ;; (padding only matters if there's something to keep out of the first half)
          {:keys [bytes labels listing]} (if (and (seq (asm/flatten-forms [fixed]))
                                                  (< (:mmc3-fixed (:labels first-try)) 0xC000))
                                           (assemble-with true)
                                           first-try)
          bytes (vec bytes)
          ;; (the padding, if there is any, comes before :mmc3-fixed)
          free (+ (- reset-at (:mmc3-end labels)) (max 0 (- (:mmc3-fixed labels) (:mmc3-fixed (:labels first-try)))))]
      {:rom (rom/ines {:prg (-> (subvec bytes 0 (* 2 prg-bank-size))
                                (into (mapcat :bytes) assembled)
                                (into (repeat (* prg-bank-size (- prg-banks wanted)) 0xFF))
                                (into (subvec bytes (* 2 prg-bank-size))))
                       :chr chr :mapper 4 :mirroring mirroring})
       :prg bytes
       :labels labels
       :listing listing
       :symbols symbols
       :memory memory
       :subroutines subroutines
       :mapper 4
       :mirroring mirroring
       :chr chr
       :free free
       :banks (mapv #(select-keys % [:name :number :labels :size]) assembled)
       :label-banks owner})))
