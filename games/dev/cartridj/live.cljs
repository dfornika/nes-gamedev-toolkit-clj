(ns cartridj.live
  "Save a game's source and see the change in the running game, which
  keeps its state: the player where they were, the score as it was. Only
  in the :live build (npm run live), and only once you start it:

    npm run live                       ; build and serve http://localhost:9500
    npx shadow-cljs cljs-repl live     ; (with the page open) a REPL in it

    (cartridj.live/watch! #(hopper.core/build))   ; play it, and watch
    ;; ...edit games/hopper/src/cljc/hopper/core.cljc, save...
    (cartridj.live/unwatch!)                       ; stop watching
    (cartridj.live/log)                            ; what each save did

  How: the :live build has every game in it (the :app build doesn't), so
  shadow-cljs recompiles and reloads a game's namespace when its file is
  saved, then calls `rebuild!` (an after-load hook). That builds the game
  again with the build function given to `watch!` and, if the ROM changed,
  swaps it in with cartridj.workbench's `hot-swap!` (see cartridj.watch
  for what can happen). Messages go to the browser's console.

  Pass `watch!` a function that calls the game's `build` (#(...)), not
  `build` itself: the function looks `build` up each time, so it sees the
  reloaded code. Options:

    :restart?             enter the current state again after each swap
                          (see cartridj.hotswap/swap!)
    :restart-if-refused?  when a build can't be swapped in (a bigger
                          cartridge), start it afresh with play! instead

  Needs NES.cljs's own console, as `hot-swap!` does."
  (:require [cartridj.watch :as watch]
            [cartridj.workbench :as workbench]
            ;; every game, so that saving its files reloads it here
            [alienscape.core]
            [catch.core]
            [hello.core]
            [hopper.core]
            [jukebox.core]
            [ladder.core]
            [platform-kit.core]
            [poco.core]
            [shroomie.core]
            [star-run.core]
            [tower.core]))

;; The watcher, while watching: {:watcher (cartridj.watch/watcher) :opts}
(defonce ^:private watching (atom nil))

(defn- page-swap
  "A :swap for cartridj.watch/watcher: into the console in the page."
  [{:keys [restart? restart-if-refused?]}]
  (fn [_old new]
    (try
      (workbench/hot-swap! new {:restart? (boolean restart?)})
      (catch :default e
        (if restart-if-refused?
          (do (workbench/play! new)
              {:restarted (ex-message e)})
          (throw e))))))

(defn watch!
  "Play the game that `build` (a function of no arguments) builds, and
  rebuild it and swap it in each time a file is saved. Options as in the
  namespace docstring."
  ([build] (watch! build {}))
  ([build opts]
   (let [built (build)]
     (workbench/play! built)
     (reset! watching {:watcher (watch/watcher {:build build :playing built :swap (page-swap opts)})
                       :opts opts})
     (str "Watching " (or (:name built) "the game") ": save a file to swap the change in"))))

(defn unwatch!
  "Stop watching. The game plays on as it is."
  []
  (reset! watching nil)
  "Stopped watching")

(defn log
  "What the last saves did (see cartridj.watch), newest last."
  []
  (some-> @watching :watcher deref :log))

(defn- say [result]
  (let [{:keys [result error report]} result
        tag "cartridj.live:"]
    (case result
      :unchanged nil
      :swapped (if (:restarted report)
                 (js/console.warn tag "couldn't swap the new build in, so it started afresh:" (:restarted report))
                 (js/console.log (str tag " swapped the new build in"
                                      (when (seq (:defaulted report))
                                        (str " (these start again at 0: " (pr-str (:defaulted report)) ")")))))
      :build-failed (js/console.warn tag "the build failed, so the game plays on as it was:" error)
      :refused (js/console.warn tag "couldn't swap the new build in, so the game plays on as it was:" error)
      nil)))

(defn ^:dev/after-load rebuild!
  "After shadow-cljs reloads code (a file was saved): rebuild the watched
  game and swap it in, if watching."
  []
  (when-let [{:keys [watcher]} @watching]
    (say (watch/rebuild! watcher))))
