(ns cartridj.rom
  "Building NES ROM files (.nes, the iNES format) from machine code and
  graphics.

  A cartridge has two ROM chips. PRG ROM holds the program, which the CPU
  sees at the top of its address space. CHR ROM holds the graphics (see
  cartridj.chr), which the PPU reads directly. An iNES file is a
  16-byte header describing the cartridge, then the two chips' contents.

  The simplest cartridge, 'NROM' (mapper 0), has no bank switching: 16 KB
  or 32 KB of PRG ROM and 8 KB of CHR ROM, all visible all the time. With
  16 KB the program sits at $C000-$FFFF (and appears again at $8000).

  The CPU finds the program through three 'vectors', addresses stored in
  the last six bytes of memory:

    $FFFA  NMI    where to go at the start of each vertical blank
    $FFFC  RESET  where to start at power on and reset
    $FFFE  IRQ    where to go on an interrupt request"
  (:require [zeropage.asm :as asm]
            [zeropage.sub :as sub]))

(def prg-bank-size 16384)
(def chr-bank-size 8192)

(defn ines
  "An iNES file, as a vector of bytes.

    :prg        PRG ROM bytes: a multiple of 16 KB
    :chr        CHR ROM bytes: a multiple of 8 KB (empty for CHR RAM)
    :mapper     the iNES mapper number (default 0, NROM)
    :mirroring  :horizontal (default) or :vertical: how the two screens of
                background memory are arranged, which decides which way a
                game can scroll smoothly"
  [{:keys [prg chr mapper mirroring] :or {mapper 0 mirroring :horizontal chr []}}]
  (when (or (empty? prg) (pos? (mod (count prg) prg-bank-size)))
    (throw (ex-info (str "PRG ROM must be a multiple of 16384 bytes, not " (count prg)) {})))
  (when (pos? (mod (count chr) chr-bank-size))
    (throw (ex-info (str "CHR ROM must be a multiple of 8192 bytes, not " (count chr)) {})))
  (when-not (#{:horizontal :vertical} mirroring)
    (throw (ex-info (str "Mirroring is :horizontal or :vertical, not " (pr-str mirroring)) {})))
  (let [header [0x4E 0x45 0x53 0x1A                      ; "NES" and $1A
                (quot (count prg) prg-bank-size)
                (quot (count chr) chr-bank-size)
                ;; the mapper number is split across two bytes
                (bit-or (bit-shift-left (bit-and mapper 0x0F) 4)
                        (if (= mirroring :vertical) 1 0))
                (bit-and mapper 0xF0)
                0 0 0 0 0 0 0 0]]
    (-> header (into prg) (into chr))))

(defn nrom
  "Assemble a program and pack it into an NROM cartridge.

    :code       the program (see zeropage.asm). Subroutines it calls
                (see zeropage.sub) are put after it
    :vectors    {:nmi label :reset label :irq label}
    :symbols    names for addresses, as for asm/assemble
    :memory     the game's variables, from cartridj.memory/allocate:
                their names are added to the symbols
    :chr        8 KB of CHR ROM (see cartridj.chr/bank)
    :prg-size   16384 (default) or 32768
    :mirroring  as for `ines`

  Returns {:rom the .nes file's bytes, :prg just the program,
  :labels, :listing (from the assembler), :symbols, :memory,
  :subroutines [{:name :doc} ...], and :source: everything the assembler
  was given ({:org :symbols :code}), for cartridj.rom-edn}."
  [{:keys [code vectors symbols memory chr prg-size mirroring]
    :or {prg-size prg-bank-size symbols {} mirroring :horizontal}}]
  (when-not (#{16384 32768} prg-size)
    (throw (ex-info "An NROM cartridge has 16384 or 32768 bytes of PRG ROM" {:prg-size prg-size})))
  (doseq [v [:nmi :reset :irq]]
    (when-not (get vectors v)
      (throw (ex-info (str "No " v " in :vectors. The CPU needs all three: :nmi, :reset and :irq.") {}))))
  (when-let [clash (some #(when (contains? symbols %) %) (keys (:symbols memory)))]
    (throw (ex-info (str clash " is both a variable and one of the :symbols") {:name clash})))
  (let [symbols (merge symbols (:symbols memory))
        {:keys [code subroutines]} (sub/link code)
        org (- 0x10000 prg-size)
        code (asm/flatten-forms [code
                                 [:org 0xFFFA]
                                 [:dw (:nmi vectors) (:reset vectors) (:irq vectors)]])
        {:keys [bytes labels listing]} (asm/assemble code {:org org :symbols symbols})]
    {:rom (ines {:prg bytes :chr chr :mapper 0 :mirroring mirroring})
     :prg bytes
     :labels labels
     :listing listing
     :symbols symbols
     :memory memory
     :subroutines subroutines
     :source {:org org :symbols symbols :code code
              :cartridge {:mapper 0 :mirroring mirroring}
              :chr chr}}))

;; ---------------------------------------------------------------------------
;; MMC1 (mapper 1)

(defn- write-register
  "Code that puts A's low five bits into one of the MMC1's registers
  (`address`: $8000 control, $A000 and $C000 tiles, $E000 program bank).
  The chip takes a register a bit at a time: five writes of bit 0, lowest
  bit first. A is shifted along the way, so it's gone afterwards."
  [address]
  [[:sta address] [:lsr :a] [:sta address] [:lsr :a] [:sta address]
   [:lsr :a] [:sta address] [:lsr :a] [:sta address]])

(def select-bank
  "Subroutine: switch the program bank at $8000-$BFFF to the one numbered
  in A. A is changed. Don't call it from the NMI handler, or anywhere an
  interrupt could land in the middle of it: the five writes would get
  mixed up with the interrupt's own. A game that switches banks in its
  NMI and its main loop both should switch back before the NMI returns."
  (sub/sub :select-bank "Switch the program bank at $8000 to the one in A."
           (write-register 0xE000)))

(defn- pad-bank
  "`bytes` filled out with $FF to a whole 16 KB bank, or an error if they
  don't fit."
  [bytes label]
  (when (> (count bytes) prg-bank-size)
    (throw (ex-info (str "Bank " (pr-str label) " is " (count bytes) " bytes: a bank holds " prg-bank-size) {:bank label})))
  (into (vec bytes) (repeat (- prg-bank-size (count bytes)) 0xFF)))

(defn mmc1
  "Assemble a program and pack it into an MMC1 cartridge (mapper 1).

  An MMC1 cartridge has PRG ROM in 16 KB banks: 2, 4, 8 or 16 of them
  (32 to 256 KB). The last one is always at $C000-$FFFF, which is where the
  vectors are, so that's where the program's code goes. The others take
  turns at $8000-$BFFF: the program picks which one is showing with
  `select-bank` (it starts with the first). That makes them the place for
  what the game has lots of and only needs one piece of at a time: room
  maps, tunes, text. Code can be in them too, but it can only be reached
  while its bank is switched in.

    :code       the program, as for `nrom`. It goes in the last bank, so it
                (and the subroutines it calls) has 16 KB between them
    :banks      [[name forms] ...]: what goes in each of the other banks,
                as assembler forms, starting at $8000. Their labels are
                known to :code, whichever bank they're in, so a label
                means the same in every bank only if it's in just one:
                the same label in two banks is an error. Each bank's
                number is also a symbol, :bank/name, for `select-bank`
    :prg-banks  how many banks in all (default: the :banks and one more,
                rounded up to a power of two)
    :vectors, :symbols, :memory, :chr, :mirroring   as for `nrom`

  Before :code runs, a short routine of the cartridge's own (:mmc1-reset)
  sets the chip up: program mode with the last bank fixed, 8 KB of tiles,
  :mirroring, and the first bank at $8000. :vectors' :reset is where it
  goes next.

  Returns what `nrom` returns, plus :banks, [{:name :number :labels
  :size}]. (There's no :source: cartridj.rom-edn only knows NROM.)"
  [{:keys [code banks vectors symbols memory chr prg-banks mirroring]
    :or {symbols {} mirroring :horizontal}}]
  (doseq [v [:nmi :reset :irq]]
    (when-not (get vectors v)
      (throw (ex-info (str "No " v " in :vectors. The CPU needs all three: :nmi, :reset and :irq.") {}))))
  (when-not (#{:horizontal :vertical} mirroring)
    (throw (ex-info (str "Mirroring is :horizontal or :vertical, not " (pr-str mirroring)) {})))
  (let [wanted (inc (count banks))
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
                         (into {} (map-indexed (fn [i [n _]] [(keyword "bank" (name n)) i]) banks)))
          assembled (vec (for [[i [n forms]] (map-indexed vector banks)
                               :let [{:keys [bytes labels]} (asm/assemble forms {:org 0x8000 :symbols symbols})]]
                           {:name n :number i :bytes (pad-bank bytes n) :size (count bytes) :labels labels}))
          owner (reduce (fn [seen {:keys [name labels]}]
                          (reduce (fn [seen label]
                                    (if-let [other (get seen label)]
                                      (throw (ex-info (str "The label " label " is in both bank " other " and bank " name) {:label label}))
                                      (assoc seen label name)))
                                  seen (keys labels)))
                        {} assembled)
          symbols (merge symbols (into {} (mapcat :labels assembled)))
          control (bit-or 0x0C (if (= mirroring :vertical) 2 3))   ; last bank fixed, 8 KB tiles
          {:keys [code subroutines]} (sub/link [[:label :mmc1-reset]
                                                [:lda [:imm 0x80]]     ; start the shift register over
                                                [:sta 0x8000]
                                                [:lda [:imm control]]
                                                (write-register 0x8000)
                                                [:lda [:imm 0]]
                                                (write-register 0xE000)
                                                [:jmp (:reset vectors)]
                                                code])
          code (asm/flatten-forms [code
                                   [:org 0xFFFA]
                                   [:dw (:nmi vectors) :mmc1-reset (:irq vectors)]])
          {:keys [bytes labels listing]} (asm/assemble code {:org 0xC000 :symbols symbols})
          fixed (pad-bank bytes :code)]
      {:rom (ines {:prg (into (vec (mapcat :bytes assembled))
                              (concat (repeat (* prg-bank-size (- prg-banks wanted)) 0xFF) fixed))
                   :chr chr :mapper 1 :mirroring mirroring})
       :prg fixed
       :labels labels
       :listing listing
       :symbols symbols
       :memory memory
       :subroutines subroutines
       :banks (mapv #(select-keys % [:name :number :labels :size]) assembled)
       :label-banks owner})))
