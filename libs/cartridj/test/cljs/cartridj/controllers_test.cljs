(ns cartridj.controllers-test
  "Two controllers (cartridj.runtime's :controllers 2), on NES.cljs's console."
  (:require [cljs.test :refer [deftest is]]
            [nes.machine :as machine]
            [cartridj.chr :as chr]
            [cartridj.runtime :as rt]
            [zeropage.gen :as gen]))

(def ^:private game
  {:name "pads.nes" :controllers 2
   :variables [[:jumps {:one :u8 :two :u8}]]
   :tiles [chr/blank] :palettes (vec (repeat 32 0x0F))
   :initial :on
   :states [[:on {:update [(rt/when-pressed :a (gen/add :jumps/one [:imm 1]))
                           (rt/swap-controllers)
                           (rt/when-pressed :a (gen/add :jumps/two [:imm 1]))
                           (rt/swap-controllers)]}]]})

(deftest each-has-its-own
  (let [built (rt/program game)
        m (machine/create (js/Uint8Array.from (clj->js (:rom built))))
        at #(aget ^js (:ram m) (get (:symbols built) %))
        go (fn [n one two]
             (doseq [b [:a :b :select :start :up :down :left :right]]
               (machine/button! m 1 b (contains? one b))
               (machine/button! m 2 b (contains? two b)))
             (dotimes [_ n] (machine/frame! m))
             (mapv at [:pad/held :pad2/held :jumps/one :jumps/two]))]
    (go 10 #{} #{})
    (is (= [0x80 0x01 1 0] (go 5 #{:a} #{:right})) "held is held, and pressed is once")
    (is (= [0x00 0xC0 1 1] (go 5 #{} #{:a :b})))
    (is (= [0x80 0x80 2 1] (go 5 #{:a} #{:a})) "the second has been down all along")
    (is (= [0 0 2 1] (go 5 #{} #{})))))

(deftest mistakes
  (is (thrown-with-msg? js/Error #":controllers is 1 or 2" (rt/program (assoc game :controllers 4))))
  (is (not (contains? (:symbols (rt/program (-> (dissoc game :controllers) (assoc :states [[:on {}]])))) :pad2/held))))
