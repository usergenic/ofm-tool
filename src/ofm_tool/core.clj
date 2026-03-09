(ns ofm-tool.core
  "Utility functions for manipulating Obsidian-flavored Markdown (OFM) files."
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [clj-yaml.core :as yaml])
  (:import [java.nio.file FileSystems Files FileVisitOption LinkOption Paths]))

;;; ---------------------------------------------------------------------------
;;; Model
;;; ---------------------------------------------------------------------------
;;;
;;; A document is the source string (single source of truth). Frontmatter and
;;; body are derived on demand via get-frontmatter and get-body; they are
;;; not stored.

;;; ---------------------------------------------------------------------------
;;; Derive frontmatter and body from source (private)
;;; ---------------------------------------------------------------------------

(defn- parts-from-source
  "Given source string, return {:frontmatter string-or-nil :body string}."
  [source]
  (let [source (str source)
        lines (str/split source #"\r?\n" -1)
        first-line (str/trim (first lines))]
    (if (= first-line "---")
      (let [rest-lines (rest lines)
            close-idx (first (keep-indexed
                              (fn [i line]
                                (when (= (str/trim line) "---") i))
                              rest-lines))]
        (if close-idx
          {:frontmatter (str/join "\n" (take close-idx rest-lines))
           :body        (str/join "\n" (drop (inc close-idx) rest-lines))}
          {:frontmatter nil
           :body        source}))
      {:frontmatter nil
       :body        source})))

(defn- source-from-parts
  "Build source string from frontmatter and body."
  [frontmatter body]
  (if (and frontmatter (not (str/blank? frontmatter)))
    (str "---\n" frontmatter "\n---\n" body)
    (str body)))

;;; ---------------------------------------------------------------------------
;;; Get: document -> value (derived)
;;; ---------------------------------------------------------------------------

(defn get-frontmatter
  "Return the frontmatter string, or nil if the document has none.
   Derived from the document source on each call."
  [doc]
  (:frontmatter (parts-from-source doc)))

(defn get-body
  "Return the body (content after the frontmatter block, or full source if no
   frontmatter). Derived from the document source on each call."
  [doc]
  (:body (parts-from-source doc)))

;;; ---------------------------------------------------------------------------
;;; Sections (heading + body, partitioned by heading level)
;;; ---------------------------------------------------------------------------

(defn- atx-heading?
  "True if line is an ATX-style heading (# to ######)."
  [line]
  (boolean (re-matches #"^#{1,6}\s.+" line)))

(defn- atx-level
  "Return heading level (1-6) for ATX line, or nil."
  [line]
  (when-let [m (re-matches #"^(#{1,6})\s.+" line)]
    (count (second m))))

(defn- setext-underline-level
  "Return 1 for = underline, 2 for - underline, nil otherwise.
   Line of only = or - (with optional trailing spaces)."
  [line]
  (cond
    (re-matches #"^=+\s*$" line) 1
    (re-matches #"^-+\s*$" line) 2
    :else nil))

(defn- find-headings
  "Return [{:line-start i :line-end j :level N :source string} ...] for body."
  [lines]
  (let [n (count lines)]
    (loop [i 0 acc []]
      (if (>= i n)
        acc
        (let [line (nth lines i)]
          (cond
            ;; Setext: line i+1 is underline, line i is heading
            (and (< (inc i) n)
                 (setext-underline-level (nth lines (inc i)))
                 (not (atx-heading? line))
                 (not (str/blank? line)))
            (let [underline (nth lines (inc i))
                  level (setext-underline-level underline)
                  source (str line "\n" underline)]
              (recur (+ i 2) (conj acc {:line-start i :line-end (inc i)
                                        :level level :source source})))
            ;; ATX heading
            (atx-heading? line)
            (recur (inc i) (conj acc {:line-start i :line-end i
                                      :level (atx-level line) :source line}))
            :else
            (recur (inc i) acc)))))))

(defn- lines->body
  [lines start end]
  (if (>= start end)
    ""
    (str/join "\n" (subvec lines start end))))

(defn- line-end-col
  "Return the column of the last character on a line (1-based), or 0 for empty."
  [lines line-idx]
  (let [line (nth lines line-idx)]
    (count line)))

(defn get-sections
  "Return a list of section maps for the document body. Each section has
   :heading (string or nil), :body (string), and :span (map with
   \"start-line\", \"start-column\", \"end-line\", \"end-column\", all 1-based).
   Heading is nil for content before the first heading. Body is the source below
   the heading until the next heading of the same level. Body may contain deeper
   headings. Sections are partitioned by the topmost heading level present."
  [doc]
  (let [body (get-body doc)
        lines (vec (str/split body #"\r?\n" -1))
        headings (find-headings lines)
        n (count lines)]
    (if (empty? headings)
      [{:heading nil :body body
        :span {"start-line" 1 "start-column" 1
               "end-line" n "end-column" (line-end-col lines (dec n))}}]
      (let [min-level (apply min (map :level headings))
            top-headings (sort-by :line-start (filter #(= (:level %) min-level) headings))]
        (loop [sections []
               [h & rest] top-headings
               prev-end 0]
          (if (nil? h)
            sections
            (let [intro (when (and (= prev-end 0) (< 0 (:line-start h)))
                          {:heading nil
                           :body (lines->body lines 0 (:line-start h))
                           :span {"start-line" 1 "start-column" 1
                                  "end-line" (:line-start h)
                                  "end-column" (line-end-col lines (dec (:line-start h)))}})
                  body-start (inc (:line-end h))
                  next-h (first rest)
                  body-end (if next-h (:line-start next-h) n)
                  span-end-line (dec body-end)
                  section {:heading (:source h)
                           :body (lines->body lines body-start body-end)
                           :span {"start-line" (inc (:line-start h))
                                  "start-column" 1
                                  "end-line" (inc span-end-line)
                                  "end-column" (if (< span-end-line n)
                                                 (line-end-col lines span-end-line)
                                                 0)}}
                  new-sections (cond-> sections
                                 intro (conj intro)
                                 true (conj section))]
              (recur new-sections rest (inc (:line-end h))))))))))

;;; ---------------------------------------------------------------------------

(defn data-from-frontmatter
  "Parse frontmatter string as YAML and return the result as a recursive
   map (or other structure for top-level arrays). Returns {} for nil or
   blank frontmatter. Returns nil on parse error (invalid YAML)."
  [frontmatter]
  (if (or (nil? frontmatter) (str/blank? frontmatter))
    {}
    (try
      (yaml/parse-string frontmatter)
      (catch Exception _
        nil))))

;;; ---------------------------------------------------------------------------
;;; update-frontmatter (merge data into frontmatter, preserve key order)
;;; ---------------------------------------------------------------------------

(defn- ordered-merge
  "Build result from data (the full desired state), preserving key order from
   original where keys overlap. Keys in original but not in data are omitted.
   New keys from data are appended in sorted order. Recursively merges nested maps."
  [original data]
  (cond
    (and (map? original) (map? data))
    (let [orig-keys (keys original)
          data-keys (keys data)
          keys-in-both (filter (set data-keys) orig-keys)
          new-keys (sort (set/difference (set data-keys) (set orig-keys)))
          all-keys (concat keys-in-both new-keys)]
      (into (array-map)
            (for [k all-keys
                  :let [ov (get original k)
                        dv (get data k)
                        v (cond (and (map? ov) (map? dv))
                                (ordered-merge ov dv)
                                :else dv)]]
              [k v])))
    (nil? original) data
    (nil? data) original
    :else data))

(defn update-frontmatter
  "Return a new frontmatter YAML string from data (the full desired recursive map).
   Keys missing from data are removed from the output. Preserves key order from
   the original frontmatter where keys overlap (recursively). New keys are
   appended in sorted order. If the original frontmatter cannot be parsed, the
   raw frontmatter is preserved and new keys from data are appended."
  [frontmatter data]
  (let [original (data-from-frontmatter frontmatter)]
    (if (nil? original)
      (let [new-yaml (when (and data (map? data) (seq data))
                       (str/trim (yaml/generate-string data
                                   :dumper-options {:flow-style :block})))]
        (str/trim (str frontmatter (when new-yaml (str "\n" new-yaml)))))
      (let [merged (if (and (map? original) (map? data))
                     (ordered-merge original data)
                     (or data original))]
        (if (empty? merged)
          ""
          (str/trim (yaml/generate-string merged
                                    :dumper-options {:flow-style :block})))))))

;;; ---------------------------------------------------------------------------
;;; Set: document + value -> new document
;;; ---------------------------------------------------------------------------

(defn set-source
  "Return a new document with the given source (the string is the document).
   nil is normalized to \"\"."
  [_doc new-source]
  (str (or new-source "")))

(defn set-frontmatter
  "Return a new document with frontmatter set to new-frontmatter.
   Pass nil or blank string to remove frontmatter. Body is derived from the
   current document and combined with new-frontmatter to form the new source."
  [doc new-frontmatter]
  (let [body (get-body doc)
        fm   (when (and new-frontmatter (not (str/blank? new-frontmatter)))
               (str/trim new-frontmatter))]
    (source-from-parts fm body)))

(defn set-body
  "Return a new document with body set to new-body. Frontmatter is derived
   from the current document and combined with new-body to form the new source."
  [doc new-body]
  (source-from-parts (get-frontmatter doc) (str new-body)))

;;; ---------------------------------------------------------------------------
;;; File I/O
;;; ---------------------------------------------------------------------------
;;;
;;; A doc is a map with :path and :source. Path is the file path (absolute or
;;; relative). No repo concept—load a doc from any path.

(defn read-doc
  "Read a markdown file at path. Returns a doc map {:path path :source contents}
   or nil if the file does not exist. Path may be absolute or relative to cwd."
  [path]
  (let [file (io/file path)]
    (when (.exists file)
      {:path   (.getCanonicalPath file)
       :source (slurp file)})))

(defn write-doc
  "Write source to path. Creates parent directories if needed. Returns
   {:path path :source source}. Path may be absolute or relative to cwd."
  [path source]
  (let [file (io/file path)]
    (when-let [parent (.getParentFile file)]
      (.mkdirs parent))
    (spit file (str source))
    {:path (.getCanonicalPath file) :source (str source)}))

(defn- walk-paths
  "Return a lazy seq of canonical path strings for files under root matching
   include globs and not matching exclude globs. Does not read file contents."
  [root-str globs exclude-globs]
  (let [root-path (Paths/get root-str (into-array String []))
        fs (.getFileSystem root-path)
        include-matchers (mapv #(.getPathMatcher fs (str "glob:" %)) globs)
        exclude-matchers (mapv #(.getPathMatcher fs (str "glob:" %)) exclude-globs)
        path-stream (Files/walk root-path (into-array FileVisitOption []))
        path-seq (iterator-seq (.iterator path-stream))
        regular? (fn [p] (Files/isRegularFile p (into-array LinkOption [])))
        matches-include? (fn [rel] (and (seq include-matchers)
                                        (some #(.matches % rel) include-matchers)))
        matches-exclude? (fn [rel] (some #(.matches % rel) exclude-matchers))]
    (->> path-seq
         (filter (fn [p]
                   (let [rel (.relativize root-path p)]
                     (and (regular? p)
                          (matches-include? rel)
                          (not (matches-exclude? rel))))))
         (map (fn [p] (.getCanonicalPath (.toFile p)))))))

(defn find-paths
  "Return a lazy seq of canonical path strings for markdown files under root.
   root: directory path to search (string).
   opts: optional map with
     :globs         - seq of glob patterns (default [\"**/*.md\" \"*.md\"]).
     :exclude-globs - seq of glob patterns to exclude (default [])."
  ([root]
   (find-paths root {}))
  ([root opts]
   (let [root-str (str root)
         globs (or (:globs opts) ["**/*.md" "*.md"])
         exclude-globs (or (:exclude-globs opts) [])]
     (walk-paths root-str globs exclude-globs))))

(defn load-docs
  "Return a lazy seq of doc maps {:path _ :source _} for files under root that
   match the include globs and do not match any exclude glob.
   root: directory path to search (string).
   opts: optional map with
     :globs         - seq of glob patterns (default [\"**/*.md\" \"*.md\"]).
     :exclude-globs - seq of glob patterns to exclude (default []).
   Paths in returned docs are absolute (canonical). File contents read on demand."
  ([root]
   (load-docs root {}))
  ([root opts]
   (map read-doc (find-paths root opts))))

;;; ---------------------------------------------------------------------------
;;; Inter-document markdown links
;;; ---------------------------------------------------------------------------
;;;
;;; A link map has "text" (inside []) and "href" (inside ()). Optional
;;; "urlencoded" true disables angle-bracket wrapping of the href.

(defn serialize-link
  "Serialize a link map to markdown link source. Link map has \"text\" and \"href\".
   Uses angle brackets around href by default: [text](<href>). Pass
   \"urlencoded\" true to disable: [text](href)."
  [link]
  (let [text (or (get link "text") (get link :text) "")
        href (or (get link "href") (get link :href) "")
        use-angle? (not (get link "urlencoded" (get link :urlencoded false)))]
    (if use-angle?
      (str "[" text "](<" href ">)")
      (str "[" text "](" href ")"))))

(defn parse-link
  "Parse markdown link source into a link map with \"text\" and \"href\".
   Handles [text](href) and [text](<href>) forms. Strips optional title.
   Returns nil if the source does not match a link."
  [source]
  (when source
    (let [s (str source)]
      (or (when-let [[_ text href] (re-matches #"\[([^\]]*)\]\(\s*<([^>]*)>\s*\)" s)]
            {"text" text "href" href})
          (when-let [[_ text href] (re-matches #"\[([^\]]*)\]\(\s*([^)\s]+)(?:\s+[\"'][^\"']*[\"'])?\s*\)" s)]
            {"text" text "href" href "urlencoded" true})))))

;;; ---------------------------------------------------------------------------
;;; Extract all links from body
;;; ---------------------------------------------------------------------------

(def ^:private link-pattern
  #"\[([^\]]*)\]\(\s*(?:<([^>]*)>|([^)\s]+)(?:\s+[\"'][^\"']*[\"'])?)\s*\)")

(defn get-links
  "Return a list of link maps for all markdown links in body. Each map has
   \"text\", \"href\", \"urlencoded\" (true when no angle brackets, absent
   otherwise), and \"span\" (1-based start/end line and column)."
  [body]
  (let [body (str body)
        lines (vec (str/split body #"\r?\n" -1))]
    (loop [line-idx 0 results []]
      (if (>= line-idx (count lines))
        results
        (let [line (nth lines line-idx)
              matcher (re-matcher link-pattern line)
              line-results (loop [acc []]
                             (if (.find matcher)
                               (let [text (.group matcher 1)
                                     angle-href (.group matcher 2)
                                     plain-href (.group matcher 3)
                                     href (or angle-href plain-href)
                                     start-col (inc (.start matcher))
                                     end-col (.end matcher)
                                     span {"start-line"   (inc line-idx)
                                           "start-column" start-col
                                           "end-line"     (inc line-idx)
                                           "end-column"   end-col}
                                     link (cond-> {"text" text "href" href "span" span}
                                            plain-href (assoc "urlencoded" true))]
                                 (recur (conj acc link)))
                               acc))]
          (recur (inc line-idx) (into results line-results)))))))

;;; ---------------------------------------------------------------------------
;;; Title
;;; ---------------------------------------------------------------------------

(defn- heading-text
  "Extract the plain text from a heading source string. Strips ATX # prefix
   and optional closing #s. For setext headings, returns the first line."
  [heading-source]
  (when heading-source
    (if-let [[_ text] (re-matches #"^#{1,6}\s+(.*?)(?:\s+#+\s*)?$" heading-source)]
      (str/trim text)
      (str/trim (first (str/split-lines heading-source))))))

(defn get-title
  "Return a title map with \"text\" and \"type\" for the document. Tries in order:
   1. \"title\" property in frontmatter -> type \"frontmatter\"
   2. First heading of any level in body -> type \"heading\"
   3. Filename without extension from path -> type \"filename\"
   path is the document's file path (relative or absolute). Returns nil if
   no title can be determined."
  [doc path]
  (let [fm-data (data-from-frontmatter (get-frontmatter doc))
        fm-title (get fm-data :title (get fm-data "title"))]
    (cond
      (and fm-title (not (str/blank? (str fm-title))))
      {"text" (str fm-title) "type" "frontmatter"}

      :else
      (let [body (get-body doc)
            lines (vec (str/split body #"\r?\n" -1))
            headings (find-headings lines)]
        (if (seq headings)
          (let [first-heading (first (sort-by :line-start headings))]
            {"text" (heading-text (:source first-heading)) "type" "heading"})
          (when (and path (not (str/blank? path)))
            (let [filename (last (str/split path #"[/\\]"))
                  name-no-ext (if-let [dot-idx (str/last-index-of filename ".")]
                                (subs filename 0 dot-idx)
                                filename)]
              {"text" name-no-ext "type" "filename"})))))))

;;; ---------------------------------------------------------------------------
;;; Build link between documents
;;; ---------------------------------------------------------------------------

(defn- relative-path
  "Compute the relative path from source-path to target-path. Both are file paths."
  [source-path target-path]
  (let [src-parts (butlast (str/split source-path #"/"))
        tgt-parts (str/split target-path #"/")
        common (count (take-while identity (map #(= %1 %2) src-parts tgt-parts)))
        ups (- (count src-parts) common)
        down (drop common tgt-parts)]
    (str/join "/" (concat (repeat ups "..") down))))

(defn build-link
  "Build a link map from a source doc to a target doc. Each doc is a map with
   \"path\" and \"source\". The link text is the target's title (via get-title),
   the href is the relative path from source to target. By default urlencoded
   is not set, so serialize-link will use angle brackets."
  [source-doc target-doc]
  (let [src-path (or (get source-doc "path") (get source-doc :path))
        tgt-path (or (get target-doc "path") (get target-doc :path))
        tgt-source (or (get target-doc "source") (get target-doc :source) "")
        title (get-title tgt-source tgt-path)
        text (or (get title "text") tgt-path)
        href (relative-path src-path tgt-path)]
    {"text" text "href" href}))

;;; ---------------------------------------------------------------------------
;;; Fenced code blocks
;;; ---------------------------------------------------------------------------

(defn get-codeblocks
  "Return a list of maps for each fenced code block in the given body string.
   Each map has \"pragma\" (the info string after the opening ```, or \"\"
   if none), \"text\" (the content between the fences), and \"span\" (map with
   \"start-line\", \"start-column\", \"end-line\", \"end-column\", all 1-based,
   covering the entire block including fences)."
  [body]
  (let [lines (vec (str/split (str body) #"\r?\n" -1))
        n (count lines)]
    (loop [i 0 blocks []]
      (if (>= i n)
        blocks
        (let [line (nth lines i)]
          (if-let [[_ fence pragma] (re-matches #"^(`{3,})(.*)" line)]
            (let [fence-len (count fence)
                  close-pat (re-pattern (str "^`{" fence-len ",}\\s*$"))
                  inner (loop [j (inc i) acc []]
                          (if (>= j n)
                            {:end n :lines acc}
                            (if (re-matches close-pat (nth lines j))
                              {:end (inc j) :lines acc}
                              (recur (inc j) (conj acc (nth lines j))))))
                  last-idx (dec (:end inner))
                  span {"start-line"   (inc i)
                        "start-column" 1
                        "end-line"     (inc last-idx)
                        "end-column"   (count (nth lines (min last-idx (dec n))))}]
              (recur (:end inner)
                     (conj blocks {"pragma" (str/trim pragma)
                                   "text"   (str/join "\n" (:lines inner))
                                   "span"   span})))
            (recur (inc i) blocks)))))))

;;; ---------------------------------------------------------------------------
;;; Span replacement
;;; ---------------------------------------------------------------------------

(defn update-span
  "Replace the region of body described by span with new-text. Span keys are
   \"start-line\", \"start-column\", \"end-line\", \"end-column\" (all 1-based).
   Returns the updated body string."
  [span new-text body]
  (let [sl (dec (get span "start-line"))
        sc (dec (get span "start-column"))
        el (dec (get span "end-line"))
        ec (get span "end-column")
        lines (vec (str/split body #"\r?\n" -1))
        before (str (str/join "\n" (subvec lines 0 sl))
                    (when (pos? sl) "\n")
                    (subs (nth lines sl) 0 sc))
        after (let [end-line (nth lines el)]
                (str (subs end-line (min ec (count end-line)))
                     (when (< el (dec (count lines))) "\n")
                     (str/join "\n" (subvec lines (inc el)))))]
    (str before new-text after)))

(defn update-section
  "Replace a section in the body with new-text. section is a section map as
   returned by get-sections (must include :span). Returns the updated body."
  [section new-text body]
  (update-span (:span section) new-text body))

(defn update-codeblock
  "Replace a code block in the body with new-text. codeblock is a map as
   returned by get-codeblocks (must include \"span\"). Returns the updated body."
  [codeblock new-text body]
  (update-span (get codeblock "span") new-text body))

(defn update-link
  "Replace a link in the body. link is a link map as returned by get-links
   (must include \"span\"). The link is serialized via serialize-link and the
   span region is replaced. Returns the updated body."
  [link body]
  (update-span (get link "span") (serialize-link link) body))
