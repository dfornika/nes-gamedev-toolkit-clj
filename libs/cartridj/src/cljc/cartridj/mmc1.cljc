(ns cartridj.mmc1
  "MMC1 (mapper 1) cartridges: PRG ROM in 16 KB banks, the last fixed at
  $C000 and the others switched in at $8000. See `mmc1`.

  (This is its own namespace, not part of cartridj.rom, on purpose: label
  names made by `asm/genlabel` carry a counter that every macro expansion
  anywhere advances, so adding code to a namespace the games load shifts
  the names in their prebuilt .debug.edn files, which nes-cljs keeps
  copies of and CI compares.)"
  (:require [zeropage.asm :as asm]
            [zeropage.sub :as sub]
            [cartridj.rom :as rom]))

(defn- write-register
  "Code that puts A's low five bits into one of the MMC1's registers
  (`address`: $8000 control, $A000 and $C000 tiles, $E000 program bank).
  The chip takes a register a bit at a time: five writes of bit 0, lowest
  bit first. A is shifted along the way, so it's gone afterwards."
  [address]
  [[:sta address] [:lsr :a] [:sta address] [:lsr :a] [:sta address]
   [:lsr :a] [:sta address] [:lsr :a] [:sta address]])

(def switch-bank
  "Code that switches the program bank at $8000-$BFFF to the one numbered in A, written out where it's
  put, for a routine in the last bank (see `mmc1`'s :fixed). As for `select-bank`, not where an
  interrupt that uses the chip could land in the middle. A is changed."
  (write-register 0xE000))

(def select-bank
  "Subroutine: switch the program bank at $8000-$BFFF to the one numbered
  in A. A is changed. Don't call it from the NMI handler, or anywhere an
  interrupt could land in the middle of it: the five writes would get
  mixed up with the interrupt's own. A game that switches banks in its
  NMI and its main loop both should switch back before the NMI returns."
  (sub/sub :select-bank "Switch the program bank at $8000 to the one in A."
           (write-register 0xE000)))

(def select-tiles
  "Subroutine: show the 4 KB of tiles numbered in A as the first pattern
  table (tiles 0 to 255), on a cartridge with more than 8 KB of them (see
  `mmc1`'s :chr). A is changed. As for `select-bank`: not where an interrupt
  that uses the chip could land in the middle, and with the picture off, or
  the tiles change under it."
  (sub/sub :select-tiles "Show the 4 KB of tiles numbered in A as the first pattern table."
           (write-register 0xA000)))

(defn copy-from-bank
  "Code for a routine, to go in the last bank (see mmc1's :fixed), that
  copies bytes out of another bank. Call it with JSR :copy-from-bank:

    A    the bank to copy from
    X    how many bytes (0 means 256)
    the zero-page pointer `from` ($8000 up: where the bytes are in that
    bank) and the pointer `to` (anywhere in RAM)

  It switches the bank in, copies, and switches bank 0 back in. A, X and Y
  are changed. Call it with the NMI off (inside `draw-screen`, say): the
  NMI handler is in bank 0, which isn't there meanwhile."
  [from to]
  [[:label :copy-from-bank]
   (write-register 0xE000)
   [:ldy [:imm 0]]
   [:label :copy-from-bank-loop]
   [:lda [:ind from] :y]
   [:sta [:ind to] :y]
   [:iny]
   [:dex]
   [:bne :copy-from-bank-loop]
   [:lda [:imm 0]]
   (write-register 0xE000)
   [:rts]])

(defn- pad-bank
  "`bytes` filled out with $FF to a whole 16 KB bank, or an error if they
  don't fit."
  [bytes label]
  (when (> (count bytes) rom/prg-bank-size)
    (throw (ex-info (str "Bank " (pr-str label) " is " (count bytes) " bytes: a bank holds " rom/prg-bank-size) {:bank label})))
  (into (vec bytes) (repeat (- rom/prg-bank-size (count bytes)) 0xFF)))

(defn mmc1
  "Assemble a program and pack it into an MMC1 cartridge (mapper 1).

  An MMC1 cartridge has PRG ROM in 16 KB banks: 2, 4, 8 or 16 of them
  (32 to 256 KB). The last one is always at $C000-$FFFF, which is where the
  vectors are, so that's where the program's code goes. The others take
  turns at $8000-$BFFF: the program picks which one is showing with
  `select-bank` (it starts with the first). That makes them the place for
  what the game has lots of and only needs one piece of at a time: screen
  maps, tunes, text. Code can be in them too, but it can only be reached
  while its bank is switched in.

    :code       the program, as for `nrom`. It goes in the last bank, so it
                (and the subroutines it calls) has 16 KB between them (but see :home)
    :banks      [[name forms] ...]: what goes in each of the other banks,
                as assembler forms, starting at $8000. Their labels are
                known to :code, whichever bank they're in, so a label
                means the same in every bank only if it's in just one:
                the same label in two banks is an error. Each bank's
                number is also a symbol, :bank/name, for `select-bank`
    :home       true for a program too big for the last bank: :code then
                starts at $8000, in a bank of its own (bank 0, the one
                showing at reset) and runs on into the last one, 32 KB in
                all, just as on an NROM cartridge. The code in bank 0 is
                only there while bank 0 is: `select-bank` away from it
                from code in the last bank only, and with the NMI off, or
                not calling anything in bank 0. The :banks are then
                numbered from 1
    :fixed      assembler forms for code that has to be in the last bank,
                because it switches banks (see `copy-from-bank`). They go
                after the program and its subroutines; a program too
                small to reach the last bank is padded out to it. They
                can't call subroutines
    :prg-banks  how many banks in all (default: the :banks and one more,
                rounded up to a power of two)
    :chr        the tiles, as for `nrom`, or more than 8 KB of them (16, 32, 64
                or 128). Then they're switched 4 KB at a time: at reset the
                first 4 KB is the first pattern table and the next 4 KB the second,
                and `select-tiles` changes the first
    :vectors, :symbols, :memory, :mirroring   as for `nrom`

  Before :code runs, a short routine of the cartridge's own (:mmc1-reset)
  sets the chip up: program mode with the last bank fixed, the tiles,
  :mirroring, and the first bank at $8000. :vectors' :reset is where it
  goes next.

  Returns what `nrom` returns, plus :banks, [{:name :number :labels
  :size}], :mapper, :mirroring and :chr. :prg is the last bank, or with
  :home the program's whole 32 KB, as the CPU sees it at reset (the
  cartridj.rom-edn and test harness view). :source is there only for a
  :home program with no :banks, the one case cartridj.rom-edn can
  rebuild."
  [{:keys [code banks fixed vectors symbols memory chr prg-banks mirroring home]
    :or {symbols {} mirroring :horizontal}}]
  (doseq [v [:nmi :reset :irq]]
    (when-not (get vectors v)
      (throw (ex-info (str "No " v " in :vectors. The CPU needs all three: :nmi, :reset and :irq.") {}))))
  (when-not (#{:horizontal :vertical} mirroring)
    (throw (ex-info (str "Mirroring is :horizontal or :vertical, not " (pr-str mirroring)) {})))
  (when-not (#{8192 16384 32768 65536 131072} (count chr))
    (throw (ex-info (str "An MMC1 cartridge has 8, 16, 32, 64 or 128 KB of tiles, not " (count chr) " bytes") {})))
  (let [first-number (if home 1 0)
        tile-banks? (> (count chr) 8192)
        wanted (+ (count banks) (if home 2 1))
        prg-banks (or prg-banks (first (filter #(>= % wanted) [2 4 8 16])))]
    (when-not (#{2 4 8 16} prg-banks)
      (throw (ex-info (str "An MMC1 cartridge has 2, 4, 8 or 16 banks of PRG ROM, not " (pr-str prg-banks)
                           " (" wanted " are needed: the last bank is for the code)")
                      {:prg-banks prg-banks})))
    (when (< prg-banks wanted)
      (throw (ex-info (str (count banks) " banks and the code's need " wanted " in all, but :prg-banks is " prg-banks) {})))
    (when-let [clash (some #(when (contains? symbols %) %) (keys (:symbols memory)))]
      (throw (ex-info (str clash " is both a variable and one of the :symbols") {:name clash})))
    (let [symbols (merge symbols (:symbols memory)
                         (into {} (map-indexed (fn [i [n _]] [(keyword "bank" (name n)) (+ i first-number)]) banks)))
          assembled (vec (for [[i [n forms]] (map-indexed vector banks)
                               :let [{:keys [bytes labels]} (asm/assemble forms {:org 0x8000 :symbols symbols})]]
                           {:name n :number (+ i first-number) :bytes (pad-bank bytes n) :size (count bytes) :labels labels}))
          owner (reduce (fn [seen {:keys [name labels]}]
                          (reduce (fn [seen label]
                                    (if-let [other (get seen label)]
                                      (throw (ex-info (str "The label " label " is in both bank " other " and bank " name) {:label label}))
                                      (assoc seen label name)))
                                  seen (remove asm/generated-label? (keys labels))))
                        {} assembled)
          ;; (only the labels the code can use: the generated ones are each bank's own)
          symbols (merge symbols (into {} (comp (mapcat :labels) (remove (comp asm/generated-label? key))) assembled))
          control (bit-or 0x0C (if (= mirroring :vertical) 2 3)   ; last bank fixed
                          (if tile-banks? 0x10 0))                ; tiles 4 KB at a time, or all 8
          linked (sub/link code)
          subroutines (:subroutines linked)
          control-code [[:label :mmc1-reset]
                        [:lda [:imm 0x80]]     ; start the shift register over
                        [:sta 0x8000]
                        [:lda [:imm control]]
                        (write-register 0x8000)
                        (when tile-banks?
                          [[:lda [:imm 0]] (write-register 0xA000)
                           [:lda [:imm 1]] (write-register 0xC000)])
                        [:lda [:imm 0]]
                        (write-register 0xE000)
                        [:jmp (:reset vectors)]]
          ;; the bank-switching code and the reset routine, after everything else:
          ;; with :home that's the last bank, unless the program is small
          forms-with (fn [pad]
                       (asm/flatten-forms [(:code linked)
                                           (when pad [:org 0xC000])
                                           [:label :mmc1-fixed] fixed
                                           control-code
                                           [:org 0xFFFA]
                                           [:dw (:nmi vectors) :mmc1-reset (:irq vectors)]]))
          assemble-with (fn [forms] (asm/assemble forms {:org (if home 0x8000 0xC000) :symbols symbols}))
          code (forms-with false)
          {:keys [labels] :as first-try} (assemble-with code)
          [code {:keys [bytes labels listing]}] (if (and home (< (:mmc1-fixed labels) 0xC000))
                                                  (let [padded (forms-with true)] [padded (assemble-with padded)])
                                                  [code first-try])
          home-bank (when home (pad-bank (subvec (vec bytes) 0 rom/prg-bank-size) :home))
          last-bank (pad-bank (if home (subvec (vec bytes) rom/prg-bank-size) bytes) :code)]
      (cond->
       {:rom (rom/ines {:prg (-> (vec home-bank)
                                 (into (mapcat :bytes assembled))
                                 (into (repeat (* rom/prg-bank-size (- prg-banks wanted)) 0xFF))
                                 (into last-bank))
                        :chr chr :mapper 1 :mirroring mirroring})
        :prg (if home (into home-bank last-bank) last-bank)
        :labels labels
        :listing listing
        :symbols symbols
        :memory memory
        :subroutines subroutines
        :mapper 1
        :mirroring mirroring
        :chr chr
        :banks (mapv #(select-keys % [:name :number :labels :size]) assembled)
        :label-banks owner}
        (and home (empty? banks))
        (assoc :source {:org 0x8000 :symbols symbols :code (asm/canonical-labels code)
                        :cartridge {:mapper 1 :mirroring mirroring}
                        :chr chr})))))
