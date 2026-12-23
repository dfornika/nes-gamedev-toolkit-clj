(ns cartridj.debug-info
  "The names in a built game, saved as a file an emulator can read beside
  the .nes file: what the assembler called each place in the code, what
  the allocator put at each address in RAM, and what each subroutine and
  variable is for. With it, nes-cljs's inspectors say `STA player.x`
  instead of `STA $04`, and its Lens tab shows the game's variables.

  This is to the .nes file what ca65's .dbg file is to its ROMs: the
  assembler knows the names, the emulator only sees bytes, so the names
  travel separately, as data.

  The file is EDN:

    {:name        \"hopper.nes\"
     :labels      {:main 0x8012 ...}             ; from the assembler
     :memory      {:variables [{:name :kind :type :addr :size :doc} ...]
                   :symbols   {:player/x 0x04 ...}} ; from cartridj.memory/allocate
     :subroutines [{:name :doc} ...]
     :sha1        \"1f8a...\"}   ; optional: which build of the game this is

  :sha1 is the SHA-1 of the .nes file without its 16-byte header, as hex.
  Addresses move from one build to the next, so with it an emulator can tell
  that a names file and a ROM aren't from the same one.

  nes-cljs reads it in nes.inspect.debug-info.")

(defn data
  "The parts of `built` (what a game's `build` returns) that go in the
  file. Labels in a cartridge's other banks (:label-banks: see
  cartridj.mmc1) are left out: they're at the same addresses as the
  program's code, so an address couldn't say which it meant."
  [{:keys [name labels memory subroutines sha1 label-banks]}]
  (cond-> {:labels (into {} (remove #(contains? label-banks (key %))) labels)}
    sha1 (assoc :sha1 sha1)
    name (assoc :name name)
    memory (assoc :memory (select-keys memory [:variables :symbols]))
    (seq subroutines) (assoc :subroutines (mapv #(select-keys % [:name :doc]) subroutines))))

(defn edn
  "`built`'s names as EDN text, to save beside its .nes file."
  [built]
  (pr-str (data built)))
