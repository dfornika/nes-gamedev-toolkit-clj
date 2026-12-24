(ns cartridj.watch
  "Rebuilding a game and swapping it into the running one, each time its
  source changes: the loop that `cartridj.live` runs in the browser when a
  file is saved, kept here apart from the browser so it can be tested
  headless (see cartridj.watch-test).

    (def w (watcher {:build #(hopper.core/build)    ; builds from the source as it is now
                     :playing built                 ; what the console is running
                     :swap (machine-swap m)}))      ; how to put a new build in
    ;; ...the source changes...
    (rebuild! w)   ; => {:result :swapped :report {...}}

  Each `rebuild!` builds the game again and compares it with the one
  that's playing:

    :unchanged     the same ROM, byte for byte (a save that changed a
                   comment, or another game): nothing is done
    :swapped       a new ROM, swapped in with cartridj.hotswap: the game
                   carries on where it was, with the new code
    :build-failed  the build threw: the game plays on as it was, and the
                   next save that builds is compared with it
    :refused       the new build can't be swapped in (a bigger cartridge,
                   another mapper): the game plays on as it was

  The result also has :error (a message) when there was one, and :report
  (cartridj.hotswap/swap!'s) when there was a swap. The watcher keeps the
  last results in its :log.

  Nothing here watches files: in the browser, shadow-cljs does (it
  recompiles and reloads a namespace when its file is saved, then calls
  `cartridj.live`'s after-load hook, which calls `rebuild!`)."
  (:require [cartridj.hotswap :as hotswap]))

(def ^:private log-size 50)

(defn watcher
  "A watcher (an atom) for a running game:

    :build    a function of no arguments that builds the game from its
              source as it is when called, e.g. #(hopper.core/build): a
              function, not a build, so that it sees the reloaded code
    :playing  the build the console is running now
    :swap     a function (swap old-build new-build) that puts new-build into
              the console, returning a report, or throws if it can't:
              `machine-swap` for a console of your own, or cartridj.live's
              for the one in the page"
  [{:keys [build playing swap]}]
  (atom {:build build :playing playing :swap swap :log []}))

(defn machine-swap
  "A :swap for `watcher` that hot-swaps into the console `m` (a
  nes.machine). `opts` as for cartridj.hotswap/swap! ({:restart? true} to
  enter the current state again)."
  ([m] (machine-swap m {}))
  ([m opts]
   (fn [old new] (hotswap/swap! m old new opts))))

(defn- attempt
  "Build, compare, swap: the result, with the new build under :built."
  [{:keys [build playing] swap-fn :swap}]
  (let [built (try (build)
                   (catch :default e {::error (or (ex-message e) (str e))}))]
    (cond
      (::error built)
      {:result :build-failed :error (::error built)}

      (= (:rom built) (:rom playing))
      {:result :unchanged}

      :else
      (try
        {:result :swapped :report (swap-fn playing built) :built built}
        (catch :default e
          {:result :refused :error (or (ex-message e) (str e)) :built built})))))

(defn rebuild!
  "Build the game again and, if its ROM has changed, swap it into the
  running one. Returns the result (see the namespace docstring)."
  [w]
  (let [{:keys [built] :as outcome} (attempt @w)
        result (dissoc outcome :built)]
    (swap! w (fn [st]
               (cond-> (update st :log #(vec (take-last log-size (conj % result))))
                 (= :swapped (:result result)) (assoc :playing built))))
    result))

(defn playing
  "The build that `w` last saw swapped in (or started with)."
  [w]
  (:playing @w))
