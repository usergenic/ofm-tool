(ns ofm-tool.cli
  "CLI entrypoints for ofm-tool tasks."
  (:require [clojure.string :as str]
            [ofm-tool.core :as core]))

(defn- path-with-root
  "Join repo root and relative path for display. e.g. '.' + 'README.md' -> './README.md'"
  [root path]
  (cond (str/blank? path) root
        (= root ".") (str "./" path)
        (str/ends-with? root "/") (str root path)
        :else (str root "/" path)))

(defn- exclude-globs-from-opts
  "Normalize :exclude from opts to a seq of glob strings (may be one or many)."
  [opts]
  (let [raw (:exclude opts)]
    (cond (nil? raw) []
          (string? raw) (if (str/blank? raw) [] [raw])
          (sequential? raw) (into [] (remove str/blank?) (map str raw))
          :else [(str raw)])))

(defn find-docs
  "Find docs under repo root. Optionally filter with --frontmatter <expr>
   (Clojure expression with % as the frontmatter data map). Optionally
   exclude paths matching globs via one or more --exclude <glob>. Prints
   each matching doc path (root + relative path) to stdout, one per line."
  [opts]
  (let [root (or (:root opts) ".")
        raw (:frontmatter opts)
        predicate-str (cond (nil? raw) nil
                            (string? raw) (str/trim raw)
                            :else (str raw))
        exclude-globs (exclude-globs-from-opts opts)
        repo {:root root}
        load-opts (when (seq exclude-globs) {:exclude-globs exclude-globs})
        docs (core/load-docs repo load-opts)]
    (let [matching (if (or (nil? predicate-str) (str/blank? predicate-str))
                     docs
                     (let [pred (eval (read-string (str "(fn [%] " predicate-str ")")))
                           fm-data (fn [doc]
                                     (core/data-from-frontmatter
                                      (core/get-frontmatter (:source doc))))]
                       (filter (fn [doc] (pred (fm-data doc))) docs)))]
      (run! println (map #(path-with-root root (:path %)) matching)))))
