(ns build
  "Builds the documentation site into target/site: clojure -X build/site

  The pages are Markdown files in pages/. The reference is made here, from
  the docstrings of the libraries in libs/, so it's always what the code
  says. (Only what loads on the JVM: the ClojureScript tools, for tests and
  hot-swapping, are described in pages/testing.md.)"
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [org.commonmark.ext.gfm.tables TablesExtension]
           [org.commonmark.ext.heading.anchor HeadingAnchorExtension]
           [org.commonmark.parser Parser]
           [org.commonmark.renderer.html HtmlRenderer]))

(def out "target/site")
(def repo "https://github.com/dfornika/nes-gamedev-toolkit-clj")

(def nav
  [["index" "NES toolkit"]
   ["getting-started" "Getting started"]
   ["first-game" "Your first game"]
   ["zeropage" "6502 code"]
   ["cartridj" "Building a game"]
   ["testing" "Testing"]
   ["samples" "Sample games"]
   ["reference/index" "Reference"]])

(defn- escape [s]
  (str/escape (str s) {\& "&amp;" \< "&lt;" \> "&gt;" \" "&quot;"}))

(defn- layout
  "A whole page. `path` is where it goes, without the .html; `body` is HTML."
  [path title body]
  (let [root (if (str/includes? path "/") "../" "")]
    (str "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n"
         "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n"
         "<title>" (escape title) (when-not (= path "index") " · NES toolkit") "</title>\n"
         "<link rel=\"icon\" href=\"data:,\">\n"
         "<link rel=\"stylesheet\" href=\"" root "style.css\">\n</head>\n<body>\n<header><nav>"
         (str/join "\n" (for [[p label] nav]
                          (str "<a href=\"" root p ".html\"" (when (= p path) " aria-current=\"page\"") ">" label "</a>")))
         "\n<a href=\"" repo "\">GitHub</a></nav></header>\n<main>\n" body "\n</main>\n</body>\n</html>\n")))

(defn- write! [path title body]
  (let [f (io/file out (str path ".html"))]
    (io/make-parents f)
    (spit f (layout path title body))))

;; ---------------------------------------------------------------------------
;; Pages

(def ^:private markdown->html
  (let [extensions [(TablesExtension/create) (HeadingAnchorExtension/create)]
        parser (.build (.extensions (Parser/builder) extensions))
        renderer (.build (.extensions (HtmlRenderer/builder) extensions))]
    (fn [text]
      (-> (.render renderer (.parse parser text))
          ;; the same links work in the .md files, on GitHub, and here
          (str/replace #"href=\"([a-z-]+)\.md(#[^\"]*)?\"" "href=\"$1.html$2\"")
          (str/replace "src=\"../images/" "src=\"images/")
          (str/replace "<table>" "<div class=\"table\"><table>")
          (str/replace "</table>" "</table></div>")))))

(defn- page! [path]
  (let [text (slurp (str "pages/" path ".md"))
        [_ title] (re-find #"(?m)^# (.*)$" text)]
    (write! path title (markdown->html text))))

;; ---------------------------------------------------------------------------
;; Reference

(def ^:private libraries
  [["zeropage" "../libs/zeropage/src/cljc"]
   ["cartridj" "../libs/cartridj/src/cljc"]
   ["cartridj" "../libs/cartridj/src/clj"]
   ["art-tools" "../libs/art-tools/src/clj"]])

(defn- namespaces
  "The library's namespaces that have something in them:
  {:ns :library :file (its path in the repository) :vars (in source order)}"
  [[library dir]]
  (for [f (sort (file-seq (io/file dir)))
        :when (re-find #"\.cljc?$" (.getName f))
        :let [path (subs (.getPath f) (inc (count dir)))
              ns-name (-> path (str/replace #"\.cljc?$" "") (str/replace "/" ".") (str/replace "_" "-") symbol)
              _ (require ns-name)
              ;; (a defprotocol's functions have no line of their own)
              vars (->> (vals (ns-publics ns-name))
                        (filter (comp :doc meta))
                        (sort-by (juxt (comp #(or % 0) :line meta) (comp str :name meta))))]
        :when (seq vars)]
    {:ns ns-name :library library :file (str/replace-first (.getPath f) "../" "") :vars vars}))

(defn- prose [lines]
  (-> (str/join " " (map str/trim lines)) escape (str/replace #"`([^`]+)`" "<code>$1</code>")))

(defn- doc-html
  "A docstring as HTML. They're laid out as plain text, so go by the shape of
  each block (between blank lines): plain lines are a paragraph, lines that
  start with - are a list, and anything with other indenting (an example, a
  table) stays exactly as it was typed."
  [doc]
  (str/join
   "\n"
   (for [block (str/split (str/replace doc #"\n  " "\n") #"\n\s*\n")
         :let [lines (str/split-lines block)]]
     (cond
       (not-any? #(re-find #"^\s|\S   " %) lines)
       (if (some #(str/starts-with? % "- ") (rest lines))
         (str "<pre>" (escape block) "</pre>")
         (str "<p>" (prose lines) "</p>"))

       (and (str/starts-with? block "- ") (every? #(re-find #"^(- |  \S)" %) lines))
       (str "<ul>"
            (str/join (for [item (str/split block #"\n- ")]
                        (str "<li>" (prose (str/split-lines (str/replace item #"^- " ""))) "</li>")))
            "</ul>")

       :else (str "<pre>" (escape block) "</pre>")))))

(defn- first-sentence [doc]
  (-> (str/replace doc #"\s+" " ") (str/split #"(?<=[.:])\s" 2) first (str/replace #":$" ".")))

(defn- namespace-page! [{:keys [ns file vars]}]
  (write! (str "reference/" ns) ns
          (str "<h1>" ns "</h1>\n"
               "<p class=\"source\"><a href=\"" repo "/blob/main/" file "\">Source</a></p>\n"
               (some-> (find-ns ns) meta :doc doc-html)
               "\n<h2>Contents</h2>\n<ul class=\"contents\">"
               (str/join (for [v vars :let [n (escape (:name (meta v)))]]
                           (str "<li><a href=\"#" n "\"><code>" n "</code></a></li>")))
               "</ul>\n"
               (str/join "\n"
                         (for [v vars
                               :let [{:keys [name doc arglists line]} (meta v), n (escape name)]]
                           (str "<section class=\"var\" id=\"" n "\"><h2><a href=\"#" n "\">" n "</a></h2>"
                                (str/join (for [args arglists]
                                            (str "<p class=\"args\"><code>" (escape (pr-str (list* name args))) "</code></p>")))
                                (doc-html doc)
                                (when line
                                  (str "<p class=\"source\"><a href=\"" repo "/blob/main/" file "#L" line "\">Source</a></p>"))
                                "</section>"))))))

(defn- reference! []
  (let [all (mapcat namespaces libraries)]
    (run! namespace-page! all)
    (write! "reference/index" "Reference"
            (str "<h1>Reference</h1>\n<p>Every namespace, from the docstrings in the source.</p>\n"
                 (str/join
                  (for [library (distinct (map :library all))]
                    (str "<h2>" library "</h2>\n<div class=\"table\"><table>"
                         (str/join (for [{:keys [ns]} (sort-by :ns (filter #(= library (:library %)) all))]
                                     (str "<tr><td><a href=\"" ns ".html\"><code>" ns "</code></a></td><td>"
                                          (escape (first-sentence (:doc (meta (find-ns ns)) ""))) "</td></tr>\n")))
                         "</table></div>\n")))))))

;; ---------------------------------------------------------------------------
;; Checks

(defn- check-first-game!
  "The game in pages/first-game.md, put together from its pieces, builds."
  []
  (let [code (->> (slurp "pages/first-game.md") (re-seq #"(?s)```clojure\n(.*?)```") (map second) (str/join "\n"))
        f (io/file "target/first-game/core.cljc")]
    (io/make-parents f)
    (spit f code)
    (load-file (.getPath f))
    (let [size (count (:rom ((requiring-resolve 'my-game.core/build))))]
      (when-not (= size (+ 16 16384 8192))
        (throw (ex-info (str "The game in pages/first-game.md is " size " bytes") {}))))))

(defn- check-links!
  "Every link and image in the site leads to a file in it, and every
  #place to an id on that page."
  []
  (let [pages (filter #(str/ends-with? (.getName %) ".html") (file-seq (io/file out)))
        broken (for [f pages
                     [_ link] (re-seq #"(?:href|src)=\"([^\"]*)\"" (slurp f))
                     :when (not (re-find #"^(https?|data):" link))
                     :let [[_ path anchor] (re-matches #"([^#]*)(?:#(.*))?" link)
                           target (if (= path "") f (io/file (.getParentFile f) path))]
                     :when (not (and (.isFile target)
                                     (or (nil? anchor) (str/includes? (slurp target) (str "id=\"" anchor "\"")))))]
                 (str (.getName f) " -> " link))]
    (when (seq broken)
      (throw (ex-info (str "Broken links:\n  " (str/join "\n  " (distinct broken))) {})))
    (count pages)))

(defn- copy! [from to]
  (io/make-parents to)
  (io/copy from to))

(defn site
  "Build the site into target/site."
  [_]
  (doseq [f (reverse (file-seq (io/file out)))] (io/delete-file f true))
  (doseq [[path] nav :when (not= path "reference/index")] (page! path))
  (reference!)
  (copy! (io/file "style.css") (io/file out "style.css"))
  (doseq [f (.listFiles (io/file "images"))]
    (copy! f (io/file out "images" (.getName f))))
  (check-first-game!)
  (println "Built" (check-links!) "pages in" out))
