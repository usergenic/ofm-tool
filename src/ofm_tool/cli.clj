(ns ofm-tool.cli
  "CLI entrypoints for ofm-tool tasks."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [ofm-tool.core :as core])
  (:import [java.nio.file Paths]))

(defn- exclude-globs-from-opts
  "Normalize :exclude from opts to a seq of glob strings (may be one or many)."
  [opts]
  (let [raw (:exclude opts)]
    (cond (nil? raw) []
          (string? raw) (if (str/blank? raw) [] [raw])
          (sequential? raw) (into [] (remove str/blank?) (map str raw))
          :else [(str raw)])))

(defn find-docs
  "Find .md files under root. Optionally --exclude <glob> (repeatable).
   Prints each path to stdout (one per line), prefixed with the root as given."
  [opts]
  (let [root (or (:root opts) ".")
        exclude-globs (exclude-globs-from-opts opts)
        find-opts (when (seq exclude-globs) {:exclude-globs exclude-globs})
        paths (core/find-paths root find-opts)
        root-str (str root)
        root-abs (.toAbsolutePath (.normalize (Paths/get root-str (into-array String []))))]
    (run! (fn [p]
            (let [doc-path (Paths/get p (into-array String []))
                  rel (.relativize root-abs doc-path)
                  rel-str (.toString rel)]
              (println (if (str/blank? rel-str)
                         root-str
                         (str root-str (when-not (str/ends-with? root-str "/") "/") rel-str)))))
          paths)))

(defn- filter-paths-from-opts-or-stdin
  "Return a seq of path strings from opts :path (vector) or from stdin (one per line)."
  [opts]
  (let [from-opts (seq (if (sequential? (:path opts))
                        (into [] (remove str/blank?) (map str (:path opts)))
                        (when-let [p (:path opts)] [(str p)])))]
    (or from-opts
        (seq (str/split-lines (slurp *in*))))))

(defn filter-docs
  "Filter docs by --frontmatter predicate. Paths from positional args or stdin.
   Emits each matching path to stdout (one per line) for piping."
  [opts]
  (let [raw (:frontmatter opts)
        predicate-str (cond (nil? raw) nil
                            (string? raw) (str/trim raw)
                            :else (str raw))]
    (when (str/blank? predicate-str)
      (throw (ex-info "Missing --frontmatter (or -f)" {})))
    (let [paths (seq (remove str/blank? (map str/trim (filter-paths-from-opts-or-stdin opts))))
          pred (eval (read-string (str "(fn [%] " predicate-str ")")))]
      (run! (fn [path]
              (let [doc (core/read-doc path)]
                (when doc
                  (let [fm-data (core/data-from-frontmatter (core/get-frontmatter (:source doc)))]
                    (if (nil? fm-data)
                      (binding [*out* *err*]
                        (println "warning: skipping" path "(invalid YAML frontmatter)"))
                      (when (pred fm-data)
                        (println path)))))))
            paths))))

(defn- paths-from-opts-or-stdin
  "Return a seq of path strings from opts :path (vector) or from stdin (one per line)."
  [opts]
  (let [from-opts (seq (if (sequential? (:path opts))
                        (into [] (remove str/blank?) (map str (:path opts)))
                        (when-let [p (:path opts)] [(str p)])))]
    (or from-opts
        (seq (str/split-lines (slurp *in*))))))

(defn update
  "Update frontmatter in markdown file(s). Path(s) from positional arg(s) or stdin.
   Use --merge-frontmatter \"key: value\" (YAML fragment) to merge into frontmatter.
   Reads each file, merges the given YAML into existing frontmatter, writes back."
  [opts]
  (let [paths (seq (remove str/blank? (map str/trim (paths-from-opts-or-stdin opts))))
        merge-str (str/trim (or (:merge-frontmatter opts) (:m opts) ""))]
    (when (str/blank? merge-str)
      (throw (ex-info "Missing --merge-frontmatter (or -m)" {})))
    (when (empty? paths)
      (throw (ex-info "No file path(s) provided (positional arg or stdin)" {})))
    (let [merge-data (core/data-from-frontmatter merge-str)
          _ (when (empty? merge-data)
              (throw (ex-info "Invalid or empty --merge-frontmatter YAML" {})))]
      (run! (fn [path]
              (let [f (io/file path)]
                (when-not (.exists f)
                  (throw (ex-info (str "File not found: " path) {:path path})))
                (let [source (slurp f)
                      existing (core/data-from-frontmatter (core/get-frontmatter source))
                      full-data (if (map? existing)
                                  (merge existing merge-data)
                                  merge-data)
                      new-fm (core/update-frontmatter (core/get-frontmatter source) full-data)
                      new-source (core/set-frontmatter source new-fm)]
                  (spit f new-source))))
            paths))))
