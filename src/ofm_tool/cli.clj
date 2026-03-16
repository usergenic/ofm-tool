(ns ofm-tool.cli
  "CLI entrypoints for ofm-tool tasks."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [ofm-tool.core :as core]
            [ofm-tool.dql :as dql])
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

;;; ---------------------------------------------------------------------------
;;; dataview (DQL over vault)
;;; ---------------------------------------------------------------------------
;;;
;;; The `dataview` task evaluates a DQL query over a vault rooted at
;;; --vault-root/-r. It currently supports emitting results as JSONL, where
;;; each line is one JSON object row from the query result.

(defn- json-escape-string
  "Minimal JSON string escaping for common characters."
  [s]
  (-> (str s)
      (str/replace "\\" "\\\\")
      (str/replace "\"" "\\\"")
      (str/replace "\b" "\\b")
      (str/replace "\f" "\\f")
      (str/replace "\n" "\\n")
      (str/replace "\r" "\\r")
      (str/replace "\t" "\\t")))

(defn- to-json
  "Serialize a Clojure value to a JSON string (minimal subset sufficient for DQL rows)."
  [v]
  (cond
    (nil? v) "null"
    (true? v) "true"
    (false? v) "false"
    (number? v) (str v)
    (string? v) (str "\"" (json-escape-string v) "\"")
    (keyword? v) (to-json (name v))
    (map? v)
    (str "{"
         (str/join
          ","
          (for [[k val] v
                :let [k-str (if (keyword? k) (name k) (str k))]]
            (str "\"" (json-escape-string k-str) "\":" (to-json val))))
         "}")
    (sequential? v)
    (str "[" (str/join "," (map to-json v)) "]")
    :else
    ;; Fallback: stringify and encode as JSON string
    (to-json (str v))))

(defn dataview
  "Run a Dataview Query Language (DQL) query over a vault.

   Options:
   - :vault-root / :r   - vault root directory (defaults to \".\")
   - :source-path / :s  - path of the document containing the query (optional,
                          currently unused but reserved for future features)
   - :query / :q        - DQL query string (required)
   - :format / :f       - output format, currently only \"jsonl\" (default).

   For \"jsonl\", each result row from the query is emitted as a JSON object
   on its own line."
  [opts]
  (let [vault-root (or (:vault-root opts) (:r opts) ".")
        query-str  (or (:query opts) (:q opts))
        format*    (some-> (or (:format opts) (:f opts) "jsonl")
                           str/lower-case
                           str/trim)]
    (when (str/blank? (str query-str))
      (throw (ex-info "Missing --query (or -q)" {})))
    (when-not (= format* "jsonl")
      (throw (ex-info (str "Unsupported --format: " format* ". Only \"jsonl\" is supported currently.")
                      {:format format*})))
    (let [root-str (str vault-root)
          ;; Use canonical root path so that relativizing against canonical
          ;; doc paths from core/find-paths yields stable vault-relative paths.
          root-canon (.getCanonicalPath (io/file root-str))
          root-path  (.toAbsolutePath (.normalize (Paths/get root-canon (into-array String []))))
          ;; Load docs under vault-root and normalize their :path to be
          ;; vault-root-relative strings so DQL FROM \"some/path\" behaves
          ;; like Dataview (paths are rooted at the vault root).
          doc-paths (core/find-paths root-str)
          docs      (map (fn [abs-path]
                           (when-let [{:keys [source]} (core/read-doc abs-path)]
                             (let [doc-path (Paths/get abs-path (into-array String []))
                                   rel      (.relativize root-path doc-path)
                                   rel-str  (.toString rel)
                                   f        (io/file abs-path)
                                   mtime    (.lastModified f)]
                               {:path          rel-str
                                :source        source
                                :file-metadata {"mtime" mtime
                                                "ctime" mtime}})))
                         doc-paths)
          ;; Filter out any nils in case read-doc failed for some path.
          docs      (remove nil? docs)
          ast       (dql/parse-query query-str)
          rows      (dql/query query-str docs)
          ;; For TASK queries, project down to the fields we want to expose
          ;; on the CLI: body, checked, and file; check-mark is only included
          ;; when it is something other than a space or \"x\".
          rows      (if (= :task (:type ast))
                      (map (fn [t]
                             (cond-> {"body"   (get t "body")
                                      "checked" (get t "checked")
                                      "file"    (get t "file")}
                               (not (#{" " "x"} (str (get t "check-mark"))))
                               (assoc "check-mark" (get t "check-mark"))))
                           rows)
                      rows)]
      (doseq [row rows]
        (println (to-json row))))))
