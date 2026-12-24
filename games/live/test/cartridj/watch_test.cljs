(ns cartridj.watch-test
  "Rebuilding on a change and swapping in, as the browser's watcher does
  when a file is saved: Star Hopper's source is 'saved' five times (no
  change, a faster run in new colours, a mistake, put back, a bigger
  cartridge) and the running game is checked after each. The faster
  version's picture is checked against the reference frames that
  cartridj.hotswap-test saved for the same swap made by hand: a save
  should give exactly what (hot-swap! ...) gives."
  (:require [cljs.test :refer [deftest is testing]]
            [cartridj.frames :as frames]
            [cartridj.frames-test :refer [reference-dir]]
            [cartridj.hotswap :as hotswap]
            [cartridj.hotswap-test :as hotswap-test]
            [cartridj.watch :as watch]
            [hopper.core :as hopper]
            [nes.cartridge :as cart]))

(def ^:private to-swap
  "As in cartridj.hotswap-test: start a game and run right for a while."
  [[30 #{}] [2 #{:start}] [40 #{:right}]])

(defn- bigger
  "`build` claiming 16 KB more program: a cartridge it can't be swapped into."
  [build]
  (update build :rom
          (fn [rom] (let [rom (vec rom), chr-at (+ 16 (* 0x4000 (nth rom 4)))]
                      (-> (subvec rom 0 chr-at)
                          (into (repeat 0x4000 0))
                          (into (subvec rom chr-at))
                          (update 4 inc))))))

(defn- ram [m] (vec (array-seq (:ram m))))

(defn- var-at [m build k] (aget (:ram m) (get-in build [:memory :symbols k])))

(defn- check-reference! [pic name]
  ;; never written from here: these are cartridj.hotswap-test's frames
  (let [[[_ {:keys [differences written file]}]] (seq (frames/check-frames! {20 pic} reference-dir name false))]
    (is (not written) (str file " should already be there (cartridj.hotswap-test saves it)"))
    (is (= 0 differences) (str file " differs in " differences " pixels"))))

(deftest save-and-swap
  (let [;; the source file, as the watcher's build function sees it: each
        ;; "save" puts a new function here
        source (atom hopper/build)
        original (hopper/build)
        m (frames/machine (:rom original))
        control (frames/machine (:rom original))   ; the same game, never swapped
        w (watch/watcher {:build #(@source) :playing original :swap (watch/machine-swap m)})
        main (get-in original [:labels :main])]
    (doseq [x [m control]] (frames/run! x to-swap))

    (testing "a save that changes nothing the game builds: nothing happens"
      (is (= {:result :unchanged} (watch/rebuild! w)))
      (is (= (ram control) (ram m)) "the game is just as it was")
      (is (identical? original (watch/playing w))))

    (testing "a save with a faster run and new colours: swapped in, carrying on"
      (reset! source (constantly hotswap-test/faster-hopper))
      (let [state (var-at m original :rt/state)
            {:keys [result report]} (watch/rebuild! w)]
        (is (= :swapped result))
        (is (empty? (:defaulted report)) (str "nothing lost: " (:defaulted report)))
        (is (identical? hotswap-test/faster-hopper (watch/playing w)))
        (is (= 1 state) "playing")
        (is (= state (var-at m hotswap-test/faster-hopper :rt/state)) "still playing"))
      ;; the control as cartridj.hotswap-test has it: at the same frame
      ;; boundary the swap waited for
      (hotswap/to-frame-boundary! control main)
      (let [pics (frames/frames m [[20 #{:right}]] [20])
            control-pics (frames/frames control [[20 #{:right}]] [20])]
        (testing "exactly as a swap by hand: the same pictures"
          (check-reference! (pics 20) "hotswap-faster")
          (check-reference! (control-pics 20) "hotswap-control"))))

    (testing "a save with a mistake in it: the game plays on, unchanged"
      (reset! source #(throw (ex-info "No such colour: :mauve" {})))
      (let [before (ram m)
            frame (var-at m hotswap-test/faster-hopper :rt/frame)]
        (is (= {:result :build-failed :error "No such colour: :mauve"} (watch/rebuild! w)))
        (is (= before (ram m)) "not touched")
        (is (identical? hotswap-test/faster-hopper (watch/playing w)))
        (frames/run! m [[10 #{:right}]])
        (is (not= frame (var-at m hotswap-test/faster-hopper :rt/frame)) "still running")))

    (testing "the mistake put right, and the change undone: back to the first build"
      (reset! source hopper/build)
      (let [state (var-at m hotswap-test/faster-hopper :rt/state)
            {:keys [result report]} (watch/rebuild! w)
            frame (var-at m original :rt/frame)]
        (is (= :swapped result))
        (is (= state (var-at m original :rt/state)) "in the same state as before the save")
        (is (empty? (:defaulted report)))
        (is (= (:rom original) (:rom (watch/playing w))))
        (testing "the cartridge holds the first build's program again"
          (let [rom (:rom original)
                n (* 0x4000 (nth rom 4))]
            (is (= (subvec (vec rom) 16 (+ 16 n))
                   (vec (array-seq (cart/prg (:cart m))))))))
        (frames/run! m [[20 #{}]])
        (is (not= frame (var-at m original :rt/frame)) "still running")
        (is (= (vec (array-seq (:palette (:ppu control))))
               (vec (array-seq (:palette (:ppu m)))))
            "in the first build's colours, as the unswapped game")))

    (testing "a save that makes the cartridge bigger: refused, the game plays on"
      (reset! source #(bigger (hopper/build)))
      (let [before (ram m)
            {:keys [result error]} (watch/rebuild! w)]
        (is (= :refused result))
        (is (re-find #"different size" error))
        (is (= before (ram m)) "not touched")
        (is (= (:rom original) (:rom (watch/playing w))))))

    (testing "the watcher keeps a log of what each save did"
      (is (= [:unchanged :swapped :build-failed :swapped :refused]
             (mapv :result (:log @w)))))))
