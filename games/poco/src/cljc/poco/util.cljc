(ns poco.util
  #?(:clj (:require [clojure.java.io :as io]
                    [clojure.edn :as edn]))
  #?(:cljs (:require-macros [poco.util :refer [inline-edn-resource]])))

#?(:clj
   (defn- slurp-resource
     "The text of the resource at `path`. In a shadow-cljs build (`env` is the
  macro's &env) it's read with shadow-cljs's own function, which notes that the
  namespace was made from it: so when the art is imported again, the
  namespace is compiled again, and the game in the browser has the new art."
     [env path]
     (let [tracked (when (:ns env)
                     (try (requiring-resolve 'shadow.resource/slurp-resource)
                          (catch java.io.FileNotFoundException _ nil)))]   ; (some other ClojureScript build)
       (if tracked
         (tracked env path)
         (slurp (io/resource path))))))

#?(:clj
   (defmacro inline-edn-resource
     "The data in the EDN file at `path` (on the classpath), read when this is compiled."
     [path]
     (when-not (io/resource path)
       (throw (ex-info (str "Resource not found: " path) {:path path})))
     (edn/read-string (slurp-resource &env path))))
