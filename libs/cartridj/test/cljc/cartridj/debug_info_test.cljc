(ns cartridj.debug-info-test
  (:require [clojure.test :refer [deftest is testing]]
            [cartridj.debug-info :as debug-info]))

(deftest the-names-file
  (let [built {:name "a.nes" :rom [1 2 3] :labels {:main 0x8000 :nmi 0xC000}
               :memory {:variables [] :symbols {} :free 3}}]
    (is (= {:name "a.nes" :labels {:main 0x8000 :nmi 0xC000} :memory {:variables [] :symbols {}}}
           (debug-info/data built)))
    (testing "says which build it's for, if it's told"
      (is (= "abc" (:sha1 (debug-info/data (assoc built :sha1 "abc"))))))
    (testing "leaves out labels in other banks, at the addresses of the program's own"
      (is (= {:main 0x8000 :nmi 0xC000}
             (:labels (debug-info/data (-> built
                                           (assoc-in [:labels :words] 0x8000)
                                           (assoc :label-banks {:words :text})))))))))
