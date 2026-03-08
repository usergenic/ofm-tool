(ns knapper.core
  "Utility functions for manipulating Obsidian-flavored Markdown files."
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [clj-yaml.core :as yaml]))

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

(defn get-sections
  "Return a list of section maps for the document body. Each section has
   :heading (string or nil) and :body (string). Heading is nil for content
   before the first heading. Body is the source below the heading until the
   next heading of the same level. Body may contain deeper headings (e.g. H1
   section body can contain H2, H3). Sections are partitioned by the topmost
   heading level present (e.g. if only H2s exist, split by H2)."
  [doc]
  (let [body (get-body doc)
        lines (vec (str/split body #"\r?\n" -1))
        headings (find-headings lines)
        n (count lines)]
    (if (empty? headings)
      ;; No headings: one section with nil heading and full body
      [{:heading nil :body body}]
      (let [min-level (apply min (map :level headings))
            top-headings (sort-by :line-start (filter #(= (:level %) min-level) headings))]
        (loop [sections []
               [h & rest] top-headings
               prev-end 0]
          (if (nil? h)
            sections
            (let [;; Intro section: content before this heading (only if first and non-empty)
                  intro (when (and (= prev-end 0) (< 0 (:line-start h)))
                          {:heading nil :body (lines->body lines 0 (:line-start h))})
                  body-start (inc (:line-end h))
                  next-h (first rest)
                  body-end (if next-h (:line-start next-h) n)
                  section {:heading (:source h)
                           :body (lines->body lines body-start body-end)}
                  new-sections (cond-> sections
                                 intro (conj intro)
                                 true (conj section))]
              (recur new-sections rest (inc (:line-end h))))))))))

;;; ---------------------------------------------------------------------------

(defn data-from-frontmatter
  "Parse frontmatter string as YAML and return the result as a recursive
   map (or other structure for top-level arrays). Returns {} for nil or
   blank frontmatter. Throws on invalid YAML."
  [frontmatter]
  (if (or (nil? frontmatter) (str/blank? frontmatter))
    {}
    (yaml/parse-string frontmatter)))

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
   appended in sorted order. Throws on invalid YAML."
  [frontmatter data]
  (let [original (data-from-frontmatter frontmatter)
        merged   (if (and (map? original) (map? data))
                   (ordered-merge original data)
                   (or data original))]
    (if (empty? merged)
      ""
      (str/trim (yaml/generate-string merged
                                :dumper-options {:flow-style :block})))))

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
;;; Repository and file I/O
;;; ---------------------------------------------------------------------------
;;;
;;; A repository is a map with at least :root (the folder root path).
;;; A doc from the filesystem is a map with :path (relative to root) and :source.

(defn read-doc
  "Read a markdown file from the repository. Returns a doc map with :path
   (relative to repo root) and :source (file contents). Returns nil if the
   file does not exist."
  [repo path]
  (let [root (:root repo)
        file (io/file root path)]
    (when (.exists file)
      {:path   path
       :source (slurp file)})))

(defn write-doc
  "Write source text to a markdown file in the repository. Creates parent
   directories if needed. Returns the doc map {:path path :source source}."
  [repo path source]
  (let [root (:root repo)
        file (io/file root path)]
    (when-let [parent (.getParentFile file)]
      (.mkdirs parent))
    (spit file (str source))
    {:path path :source (str source)}))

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
  "Compute the relative path from source-path to target-path. Both paths are
   relative to the same root (the repository)."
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
