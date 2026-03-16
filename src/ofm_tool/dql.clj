(ns ofm-tool.dql
  "Dataview-like DQL over OFM documents.

   This module supports LIST, TABLE, and TASK query types.
   All queries operate over an iterable of document maps of the form
   {:path string :source string}. Results are Clojure data structures,
   not markdown or HTML."
  (:require [clojure.string :as str]
            [ofm-tool.core :as core])
  (:import [java.time LocalDate LocalDateTime ZoneId Instant]
           [java.time.format DateTimeFormatter DateTimeParseException]))

;;; ---------------------------------------------------------------------------
;;; Helpers: document model
;;; ---------------------------------------------------------------------------

(defn- path-basename
  "Return the last path segment (filename, with extension)."
  [path]
  (when path
    (let [s (str path)
          idx (str/last-index-of s "/")]
      (if idx (subs s (inc idx)) s))))

(defn- path-dirname
  "Return the directory portion of path (no trailing slash), or \"\" if none."
  [path]
  (when path
    (let [s (str path)
          idx (str/last-index-of s "/")]
      (if idx (subs s 0 idx) ""))))

(defn- file-map
  "Build the \"file\" object for DQL (path, name, folder).
   Optional :file-metadata on doc (e.g. :ctime, :mtime) is merged in."
  [{:keys [path file-metadata]}]
  (cond-> {"path"   (str path)
           "name"   (path-basename path)
           "folder" (path-dirname path)}
    (map? file-metadata)
    (merge (update-keys file-metadata str))))

(defn- doc->data
  "Return a merged data map for a doc map {:path _ :source _}.
   Keys:
   - \"path\"  : document path
   - \"title\" : document title text
   - \"file\"  : object with path, name, folder (and optional ctime/mtime from :file-metadata)
   - all keys from core/get-data over the source (string keys)."
  [doc]
  (let [{:keys [path source]} doc
        title-map (core/get-title source path)
        title-text (when title-map (get title-map "text"))
        data (core/get-data source)]
    (cond-> (assoc data "path" path)
      title-text (assoc "title" title-text)
      true (assoc "file" (file-map doc)))))

(defn- get-field
  "Lookup a field value in a doc data map. Supports nested paths via dots,
   e.g. \"file.path\", \"file.name\", \"file.mtime\"."
  [data field]
  (if (str/includes? (str field) ".")
    (get-in data (vec (str/split (str field) #"\.")))
    (get data field)))

(defn- doc->tasks
  "Return a seq of task maps for a doc map {:path _ :source _}.
   Each task map includes:
   - \"file\"  : file object (path, name, folder, mtime/ctime when available)
   - \"body\"  : task description text
   - \"checked\", \"check-mark\", \"span\", \"inline-fields\" from core/get-tasks."
  [doc]
  (let [body (core/get-body (:source doc))]
    (map (fn [t]
           (assoc t "file" (file-map doc)))
         (core/get-tasks body))))

;;; ---------------------------------------------------------------------------
;;; Parse
;;; ---------------------------------------------------------------------------

(defn- trim-upper
  [s]
  (-> (str s) str/trim str/upper-case))

(defn- parse-fields
  "Parse comma-separated field list into vector of trimmed field names.
   Field names are returned as strings exactly as written (minus whitespace)."
  [s]
  (->> (str/split (str s) #",")
       (map str/trim)
       (remove str/blank?)
       vec))

(defn- parse-sort
  "Parse a simple SORT clause string (everything after the word SORT).

   Supported forms (minimal subset):
   - field
   - field ASC
   - field DESC

   Returns a map {:field \"field\" :direction :asc|:desc} or nil."
  [s]
  (let [s (str/trim (str s))]
    (when (seq s)
      (when-let [[_ field dir]
                 (re-matches #"(?i)\s*([A-Za-z0-9_.-]+)(?:\s+(ASC|DESC))?\s*" s)]
        {:field     field
         :direction (if (and dir (= "DESC" (str/upper-case dir)))
                      :desc
                      :asc)}))))

;;; ---------------------------------------------------------------------------
;;; Value expressions: date(), dur(), arithmetic
;;; ---------------------------------------------------------------------------

(defn- millis-start-of-day
  "Return epoch millis for the start of the given LocalDate in the system
   default time zone."
  [^LocalDate ld]
  (-> ld (.atStartOfDay (ZoneId/systemDefault)) .toInstant .toEpochMilli))

(defn- eval-date-fn
  "Evaluate a date(...) call. Supported arguments:
   - today       → start of today (epoch millis)
   - now         → current instant (epoch millis)
   - YYYY-MM-DD  → start of that date (epoch millis)
   Returns a Long or nil."
  [arg]
  (let [a (str/trim (str arg))]
    (case (str/lower-case a)
      "today" (millis-start-of-day (LocalDate/now))
      "now"   (System/currentTimeMillis)
      (try (millis-start-of-day (LocalDate/parse a))
           (catch DateTimeParseException _ nil)))))

(def ^:private dur-unit-millis
  {"s" 1000, "sec" 1000, "secs" 1000, "second" 1000, "seconds" 1000
   "m" 60000, "min" 60000, "mins" 60000, "minute" 60000, "minutes" 60000
   "h" 3600000, "hr" 3600000, "hrs" 3600000, "hour" 3600000, "hours" 3600000
   "d" 86400000, "day" 86400000, "days" 86400000
   "w" 604800000, "week" 604800000, "weeks" 604800000
   "month" 2592000000, "months" 2592000000
   "y" 31536000000, "year" 31536000000, "years" 31536000000})

(defn- eval-dur-fn
  "Evaluate a dur(...) call. Supported arguments:
   - N unit, e.g. \"7 days\", \"1 month\", \"2 weeks\"
   Returns a Long (millis) or nil."
  [arg]
  (let [a (str/trim (str arg))]
    (when-let [[_ n-str unit] (re-matches #"(\d+(?:\.\d+)?)\s*([a-zA-Z]+)" a)]
      (when-let [factor (get dur-unit-millis (str/lower-case unit))]
        (long (* (Double/parseDouble n-str) factor))))))

(defn- eval-value-expr
  "Evaluate a value expression string that may contain date()/dur() function
   calls and + / - arithmetic. Returns a number when the expression contains
   function calls, otherwise returns the original string (for plain literal
   comparison).

   Examples:
     \"date(today)\"                → epoch millis of today
     \"date(today) - dur(7 days)\"  → 7 days ago
     \"date(2025-01-15)\"           → epoch millis for 2025-01-15
     \"42\"                         → \"42\" (plain string, caller decides)
     \"hello\"                      → \"hello\" (plain string)"
  [s]
  (let [s (str/trim (str s))]
    (if (or (re-find #"(?i)\bdate\s*\(" s)
            (re-find #"(?i)\bdur\s*\(" s))
      ;; Tokenize: extract function calls and +/- operators
      (let [tokens (re-seq #"(?i)date\s*\([^)]*\)|dur\s*\([^)]*\)|[+\-]" s)
            eval-token (fn [tok]
                         (let [tok (str/trim tok)]
                           (cond
                             (re-matches #"(?i)date\s*\(([^)]*)\)" tok)
                             (let [[_ arg] (re-matches #"(?i)date\s*\(([^)]*)\)" tok)]
                               (eval-date-fn arg))
                             (re-matches #"(?i)dur\s*\(([^)]*)\)" tok)
                             (let [[_ arg] (re-matches #"(?i)dur\s*\(([^)]*)\)" tok)]
                               (eval-dur-fn arg))
                             :else tok)))]
        (loop [[tok & rest] tokens acc nil pending-op :+]
          (if (nil? tok)
            acc
            (let [tok (str/trim tok)]
              (cond
                (= tok "+") (recur rest acc :+)
                (= tok "-") (recur rest acc :-)
                :else
                (let [v (eval-token tok)]
                  (if (and (number? v) (number? acc))
                    (recur rest (case pending-op :+ (+ acc v) :- (- acc v) (+ acc v)) :+)
                    (if (number? v)
                      (recur rest v :+)
                      (recur rest acc pending-op)))))))))
      ;; No function calls — return the string as-is
      s)))

(defn- parse-predicate
  "Parse a single predicate expression (no AND/OR).

   Supported forms:
   - field = value / field = \"value\"
   - field >= value, field <= value, field > value, field < value
   - field != value
   - completed           (shorthand for completed = true)
   - !completed          (shorthand for completed = false)

   Values may contain function calls like date(today), dur(7 days), or
   arithmetic expressions like date(today) - dur(1 month). These are
   evaluated at parse time into numeric (epoch millis) values.

   Returns a map {:field _ :op _ :value _} or nil."
  [s]
  (let [s (str/trim (str s))]
    (when (seq s)
      (cond
        (re-matches #"(?i)completed" s)
        {:field "completed" :op := :value true}

        (re-matches #"(?i)!completed" s)
        {:field "completed" :op := :value false}

        :else
        (when-let [[_ field op-str raw-val]
                   (re-matches #"(?i)\s*([A-Za-z0-9_.-]+)\s*(>=|<=|!=|>|<|=)\s*((?:(?:date|dur)\s*\([^)]*\)[\s+\-]*)+|.+)\s*" s)]
          (let [v (str/trim raw-val)
                unquoted (-> v
                             (str/replace #"^['\"]" "")
                             (str/replace #"['\"]$" ""))
                evaluated (eval-value-expr unquoted)
                op (case op-str
                     "="  :=
                     "!=" :!=
                     ">=" :>=
                     "<=" :<=
                     ">"  :>
                     "<"  :<)]
            {:field field
             :op    op
             :value evaluated}))))))

(defn- split-bool
  "Split a WHERE string on a boolean keyword (AND / OR) that appears at the
   top level (not inside quoted values). Returns a vector of trimmed segments,
   or nil when the keyword does not appear."
  [s kw]
  (let [upper-kw (str/upper-case kw)
        len (count s)]
    (loop [i 0 in-q nil start 0 acc []]
      (if (>= i len)
        (let [acc (conj acc (str/trim (subs s start)))]
          (when (> (count acc) 1) acc))
        (let [c (nth s i)]
          (cond
            (and (or (= c \") (= c \')) (nil? in-q))
            (recur (inc i) c start acc)

            (and (some? in-q) (= c in-q))
            (recur (inc i) nil start acc)

            (some? in-q)
            (recur (inc i) in-q start acc)

            :else
            (let [check-pos (max 0 (dec i))
                  window (subs (str/upper-case s) check-pos)]
              (if (and (pos? i)
                       (str/starts-with? window (str " " upper-kw " ")))
                (let [kw-len (+ 2 (count upper-kw))
                      end-idx (+ check-pos kw-len)]
                  (recur end-idx in-q end-idx
                         (conj acc (str/trim (subs s start check-pos)))))
                (recur (inc i) in-q start acc)))))))))

(defn- parse-where
  "Parse a WHERE clause string supporting AND / OR boolean composition.
   OR has lower precedence than AND (like SQL).

   Returns:
   - nil when s is blank
   - {:field _ :op _ :value _} for a single predicate
   - {:bool :and :clauses [...]} for AND composition
   - {:bool :or  :clauses [...]} for OR composition"
  [s]
  (let [s (str/trim (str s))]
    (when (seq s)
      ;; Try splitting on OR first (lower precedence)
      (if-let [or-parts (split-bool s "OR")]
        {:bool :or :clauses (mapv parse-where or-parts)}
        ;; Then try AND
        (if-let [and-parts (split-bool s "AND")]
          {:bool :and :clauses (mapv parse-where and-parts)}
          ;; Single predicate
          (parse-predicate s))))))

(defn- split-from-at-top-level
  "Split FROM clause string on keyword (e.g. \" or \" or \" and \") only when
   not inside \"...\", [[...]], or (...). Returns vector of trimmed segments,
   or nil if keyword does not appear at top level."
  [s kw]
  (let [s    (str s)
        len  (count s)
        kw-len (count kw)
        upper (str/upper-case s)
        kw-u (str/upper-case kw)]
    (loop [i 0 in-double-q false in-bracket false paren-depth 0 start 0 acc []]
      (cond
        (>= i len)
        (let [acc (conj acc (str/trim (subs s start)))]
          (when (> (count acc) 1) acc))

        (and (not in-double-q) (not in-bracket) (zero? paren-depth)
             (<= (+ i kw-len) len)
             (= kw-u (subs upper i (+ i kw-len))))
        (recur (+ i kw-len) false false 0 (+ i kw-len)
               (conj acc (str/trim (subs s start i))))

        (= (nth s i) \")
        (recur (inc i) (not in-double-q) in-bracket paren-depth start acc)

        (and (not in-double-q) (not in-bracket) (= (nth s i) \())
        (recur (inc i) false false (inc paren-depth) start acc)

        (and (not in-double-q) (not in-bracket) (pos? paren-depth) (= (nth s i) \)))
        (recur (inc i) false false (dec paren-depth) start acc)

        (and (not in-double-q) (<= (inc i) len)
             (= "[[" (subs s i (min (+ i 2) len))))
        (recur (+ i 2) false true paren-depth start acc)

        (and in-bracket (not in-double-q) (<= (inc i) len)
             (= "]]" (subs s i (min (+ i 2) len))))
        (recur (+ i 2) false false paren-depth start acc)

        :else
        (recur (inc i) in-double-q in-bracket paren-depth start acc)))))

(defn- parse-single-from
  "Parse a single FROM selector (no and/or). Returns selector map or nil.
   Handles negation via ! prefix, e.g. !#tag or !\"folder\"."
  [s]
  (let [s (str/trim (str s))]
    (when-not (str/blank? s)
      (if (str/starts-with? s "!")
        (when-let [inner (parse-single-from (subs s 1))]
          {:kind :not :clause inner})
        (cond
          (str/starts-with? s "#")
          (let [end (or (str/index-of s " ") (count s))]
            {:kind :tag :value (str/trim (subs s 1 end))})

        (str/starts-with? s "\"")
        (let [end (str/index-of s "\"" 1)]
          (when (and end (pos? end))
            (let [inner (subs s 1 end)
                  no-trailing (str/replace inner #"/$" "")
                  looks-like-file? (or (str/ends-with? (str/lower-case no-trailing) ".md")
                                       (str/ends-with? (str/lower-case no-trailing) ".markdown"))]
              (if looks-like-file?
                {:kind :path-exact :value no-trailing}
                {:kind :path-prefix :value no-trailing}))))

        (str/starts-with? s "[[")
        (let [end (str/index-of s "]]")]
          (when end
            {:kind :link-incoming :value (subs s 0 (+ end 2))}))

        (re-matches #"(?i)\s*outgoing\s*\(\s*\[\[[^\]]+\]\]\s*\)\s*" s)
        (when-let [[_ inner] (re-matches #"(?i)\s*outgoing\s*\(\s*(\[\[[^\]]+\]\])\s*\)\s*" s)]
          {:kind :link-outgoing :value (str/trim inner)})

        :else
        (let [[first-tok & _] (str/split s #"\s+")
              unquoted (-> first-tok
                           (str/replace #"^['\"]" "")
                           (str/replace #"['\"]$" ""))]
          (when-not (str/blank? unquoted)
            (let [no-trailing (str/replace unquoted #"/$" "")]
              {:kind :path-prefix :value no-trailing}))))))))

(defn- strip-outer-parens
  "If s is wrapped in balanced parentheses, strip them. Returns s unchanged
   if parens are not balanced or do not wrap the entire expression."
  [s]
  (let [s (str/trim (str s))]
    (if (and (str/starts-with? s "(") (str/ends-with? s ")"))
      (let [inner (subs s 1 (dec (count s)))]
        (loop [i 0 depth 0]
          (if (>= i (count inner))
            (if (zero? depth) (str/trim inner) s)
            (let [c (nth inner i)]
              (cond
                (= c \() (recur (inc i) (inc depth))
                (= c \)) (if (zero? depth) s (recur (inc i) (dec depth)))
                :else (recur (inc i) depth))))))
      s)))

(defn- parse-from
  "Parse FROM clause string (everything after the word FROM).
   Supports Dataview sources: #tag, \"folder\", \"path/file.md\", [[note]],
   outgoing([[note]]), negation with !, parenthesized grouping, and
   combination with AND / OR.
   Returns nil when no usable selector is found."
  [s]
  (let [s (str/trim (str s))]
    (when-not (str/blank? s)
      (let [unwrapped (strip-outer-parens s)]
        (if-let [or-parts (split-from-at-top-level unwrapped " or ")]
          {:bool :or :clauses (mapv parse-from or-parts)}
          (if-let [and-parts (split-from-at-top-level unwrapped " and ")]
            {:bool :and :clauses (mapv parse-from and-parts)}
            (if (not= unwrapped s)
              (parse-from unwrapped)
              (parse-single-from s))))))))

(defn- split-head-and-from
  "Split the tail of a query into the part before FROM and the FROM selector.
   Returns [before from-clause-or-nil]."
  [s]
  (let [s     (str s)
        upper (str/upper-case s)
        ;; Support either \"FROM \" at start or \" FROM \" in the middle
        idx   (cond
                (.startsWith upper "FROM ") 0
                :else (.indexOf upper " FROM "))]
    (if (or (neg? idx) (nil? idx))
      [s nil]
      (let [before (subs s 0 idx)
            ;; Skip the FROM keyword and following space (length 5)
            after  (subs s (+ idx (if (zero? idx) 5 6)))]
        [(str/trim before) (str/trim after)]))))

(defn parse-query
  "Parse a simple DQL string into an AST map.

   Supported forms (minimal subset of Dataview DQL):
   - \"LIST\"                    ; list of docs (file object per row)
   - \"LIST expr\"              ; expr is ignored for now, treated as LIST
   - \"TABLE a, b, c\"          ; table of selected fields
   - \"TASK\"                   ; all tasks

   Returned map has at least :type, one of :list, :table, :task.
   For TABLE, also includes :fields (vector of field name strings).
   All query types may include :from, describing a source selector."
  [query]
  (let [q (str/trim (str query))]
    (if (str/blank? q)
      {:type :list}                                   ; default to a simple list
      (let [[head tail] (str/split q #"\s+" 2)
            head* (trim-upper head)
            tail-str (when tail (str/trim tail))
            ;; Peel off WHERE and SORT (if present) from the tail.
            ;; We expect ORDER: [FROM ...] [WHERE ...] [SORT ...].
            upper-tail (str/upper-case (or tail-str ""))
            ;; Support WHERE/SORT appearing either at the beginning of the
            ;; tail (e.g. \"WHERE ...\") or after a space (\" ... WHERE ...\").
            raw-idx-where (.indexOf upper-tail " WHERE ")
            idx-where (if (neg? raw-idx-where)
                        (when (.startsWith upper-tail "WHERE ")
                          0)
                        raw-idx-where)
            raw-idx-sort  (.indexOf upper-tail " SORT ")
            idx-sort (if (neg? raw-idx-sort)
                       (when (.startsWith upper-tail "SORT ")
                         0)
                       raw-idx-sort)
            len-tail  (count upper-tail)
            ;; FROM part ends before WHERE or SORT, whichever comes first (if any)
            end-for-from (cond
                           (and (nil? idx-where) (nil? idx-sort)) len-tail
                           (and (nil? idx-where) (number? idx-sort)) idx-sort
                           (and (nil? idx-sort) (number? idx-where)) idx-where
                           :else (min idx-where idx-sort))
            from-segment (when tail-str
                           (subs tail-str 0 end-for-from))
            ;; WHERE clause is between WHERE and SORT (or end)
            where-clause (when (number? idx-where)
                           (let [offset (if (zero? idx-where) 6 7) ; \"WHERE \" vs \" WHERE \"
                                 start  (+ idx-where offset)
                                 end    (if (and (number? idx-sort)
                                                 (> idx-sort idx-where))
                                          idx-sort
                                          len-tail)]
                             (str/trim (subs tail-str start end))))
            ;; SORT clause is everything after SORT
            sort-clause  (when (number? idx-sort)
                           (let [offset (if (zero? idx-sort) 5 6) ; \"SORT \" vs \" SORT \"
                                 start  (+ idx-sort offset)]
                             (str/trim (subs tail-str start len-tail))))
            [before-from from-clause] (split-head-and-from (or from-segment ""))]
        (case head*
          "LIST"  {:type  :list
                   :raw   (when (not (str/blank? before-from)) before-from)
                   :from  (parse-from from-clause)
                   :where (parse-where where-clause)
                   :sort  (parse-sort sort-clause)}
          "TABLE" {:type   :table
                   :fields (parse-fields before-from)
                   :from   (parse-from from-clause)
                   :where  (parse-where where-clause)
                   :sort   (parse-sort sort-clause)}
          "TASK"  {:type  :task
                   :from  (parse-from from-clause)
                   :where (parse-where where-clause)
                   :sort  (parse-sort sort-clause)}
          ;; Fallback: treat as LIST for now
          {:type  :list
           :raw   q
           :from  nil
           :where nil
           :sort  nil})))))

;;; ---------------------------------------------------------------------------
;;; Evaluate
;;; ---------------------------------------------------------------------------

(defmulti eval-query
  "Evaluate a parsed DQL query (AST from parse-query) over docs.

   docs: iterable of {:path string :source string}.

   Returns:
   - LIST  -> seq of {\"file\" map} (path, name, folder, mtime/ctime)
   - TABLE -> seq of maps, one per doc, with keys for requested fields or default {\"file\"}
   - TASK  -> seq of task maps {\"file\" ... \"body\" ... \"checked\" ... ...}."
  (fn [ast _docs] (:type ast)))

(defn- apply-one-from
  "Apply a single :from selector (no :bool) to docs. paths = (map :path docs)."
  [docs paths {:keys [kind value clause]}]
  (case kind
    :tag
    (filter (fn [{:keys [source]}]
              (let [tags (core/get-tags source)]
                (some #(= value %) tags)))
            docs)

    :path-prefix
    (let [v (str value)]
      (filter (fn [{:keys [path]}]
                (let [p (str path)]
                  (or (= p v)
                      (str/starts-with? p (str v "/"))
                      (str/starts-with? p (str v ".")))))
              docs))

    :path-exact
    (let [v (str value)
          normalized (if (or (str/ends-with? v ".md") (str/ends-with? v ".markdown"))
                       v (str v ".md"))]
      (filter (fn [{:keys [path]}]
                (let [p (str path)]
                  (or (= p v) (= p normalized))))
              docs))

    :link-incoming
    (let [target (core/resolve-wikilink paths "" value)]
      (if target
        (filter (fn [doc]
                  (let [body (core/get-body (:source doc))
                        wikilinks (core/get-wikilinks-from-body body)]
                    (some #(= (core/resolve-wikilink paths (:path doc) %) target)
                          wikilinks)))
                docs)
        []))

    :link-outgoing
    (let [paths-seq (seq paths)
          source-path (core/resolve-wikilink paths-seq "" value)]
      (if (and source-path (seq paths-seq))
        (let [source-doc (first (filter #(= (:path %) source-path) docs))]
          (if source-doc
            (let [body (core/get-body (:source source-doc))
                  wikilinks (core/get-wikilinks-from-body body)
                  targets (keep #(core/resolve-wikilink paths-seq source-path %) wikilinks)
                  target-set (set targets)]
              (filter #(target-set (:path %)) docs))
            []))
        []))

    :not
    (let [matched (set (map :path (apply-one-from docs paths clause)))]
      (filter #(not (matched (:path %))) docs))

    docs))

(defn- apply-from
  "Apply a :from selector in ast to the docs seq (which may be lazy).
   When :from is nil, returns docs unchanged. Supports compound :bool :and/:or."
  [docs {:keys [from]}]
  (if (nil? from)
    docs
    (let [paths (mapv :path docs)
          docs (vec docs)]
      (letfn [(run [clause]
                (if (:bool clause)
                  (let [{:keys [bool clauses]} clause]
                    (case bool
                      :and (reduce (fn [acc c]
                                    (let [c-set (set (map :path (run c)))]
                                      (filter #(c-set (:path %)) acc)))
                                  (run (first clauses))
                                  (rest clauses))
                      :or  (let [result-sets (map run clauses)]
                             (distinct (mapcat identity result-sets)))))
                  (apply-one-from docs paths clause)))]
        (run from)))))

(defn- try-parse-number
  "Attempt to parse s as a number (Long or Double). Returns the number on
   success, nil on failure."
  [s]
  (when (string? s)
    (try (Long/parseLong s)
         (catch Exception _
           (try (Double/parseDouble s)
                (catch Exception _ nil))))))

(defn- coerce-comparable
  "Coerce actual and expected values so they can be compared with <, >, etc.
   When both sides are already numbers, return them as-is. Otherwise try to
   parse strings as numbers. Returns [a b] as numbers or nil when coercion
   fails."
  [actual expected]
  (let [a (if (number? actual) actual (try-parse-number (str actual)))
        b (if (number? expected) expected (try-parse-number (str expected)))]
    (when (and a b) [a b])))

(defn- eval-predicate
  "Evaluate a single predicate {:field _ :op _ :value _} against a data map."
  [{:keys [field op value]} data]
  (let [actual (get-field data field)]
    (case op
      :=  (= (some-> actual str) (str value))
      :!= (not= (some-> actual str) (str value))
      :>  (when-let [[a b] (coerce-comparable actual value)] (> a b))
      :<  (when-let [[a b] (coerce-comparable actual value)] (< a b))
      :>= (when-let [[a b] (coerce-comparable actual value)] (>= a b))
      :<= (when-let [[a b] (coerce-comparable actual value)] (<= a b))
      true)))

(defn- match-where-clause
  "Evaluate a WHERE clause (possibly compound with :bool :and/:or) against a
   data map. Returns truthy/falsy."
  [clause data]
  (cond
    (:bool clause)
    (let [{:keys [bool clauses]} clause]
      (case bool
        :and (every? #(match-where-clause % data) clauses)
        :or  (some   #(match-where-clause % data) clauses)))
    (:field clause) (eval-predicate clause data)
    :else true))

(defn- match-where-doc?
  "Return true if doc satisfies the WHERE clause (doc-level).
   Supports =, !=, >=, <=, >, <, AND, OR. Field may be a dotted path."
  [where doc]
  (let [data (doc->data doc)]
    (match-where-clause where data)))

(defn- apply-where
  "Apply a :where clause in ast to the docs seq (which may be lazy).
   When :where is nil, returns docs unchanged."
  [docs {:keys [where]}]
  (if (nil? where)
    docs
    (filter #(match-where-doc? where %) docs)))

(defn- eval-task-predicate
  "Evaluate a single predicate against a task row map. The pseudo-field
   \"completed\" maps to the task's \"checked\" boolean."
  [{:keys [field op value]} task]
  (if (= "completed" field)
    (let [want (boolean (if (string? value)
                          (Boolean/parseBoolean (str/lower-case value))
                          value))
          actual (boolean (get task "checked"))]
      (case op
        := (= actual want)
        :!= (not= actual want)
        true))
    true))

(defn- match-task-clause
  "Evaluate a WHERE clause (possibly compound) against a task row map."
  [clause task]
  (cond
    (:bool clause)
    (let [{:keys [bool clauses]} clause]
      (case bool
        :and (every? #(match-task-clause % task) clauses)
        :or  (some   #(match-task-clause % task) clauses)))
    (:field clause) (eval-task-predicate clause task)
    :else true))

(defn- apply-task-where
  "Apply a :where clause in ast to a seq of task rows (maps). Supports
   the pseudo-field \"completed\" and AND/OR composition."
  [{:keys [where]} rows]
  (if (nil? where)
    rows
    (filter #(match-task-clause where %) rows)))

(defn- resolve-field
  "Resolve a possibly-dotted field name against a map. Uses get-in for dotted
   paths, plain get otherwise."
  [m field]
  (if (str/includes? (str field) ".")
    (get-in m (vec (str/split (str field) #"\.")))
    (get m field)))

(defn- apply-sort-rows
  "Apply :sort clause in ast to a seq of result rows (maps).
   When :sort is nil, returns rows unchanged."
  [{:keys [sort]} rows]
  (if-let [{:keys [field direction]} sort]
    (let [dir    (or direction :asc)
          key-fn (fn [row]
                   (some-> (resolve-field row field) str str/lower-case))
          cmp    (if (= dir :desc)
                   (fn [a b] (compare b a))
                   compare)]
      (sort-by key-fn cmp rows))
    rows))

;;; LIST ----------------------------------------------------------------------

(defmethod eval-query :list
  [ast docs]
  (let [docs (-> docs
                 (apply-from ast)
                 (apply-where ast))
        rows (map (fn [doc]
                    {"file" (file-map doc)})
                  docs)]
    (apply-sort-rows ast rows)))

;;; TABLE ---------------------------------------------------------------------

(defmethod eval-query :table
  [{:keys [fields] :as ast} docs]
  (let [explicit-fields (seq fields)
        docs   (-> docs
                   (apply-from ast)
                   (apply-where ast))
        rows   (if explicit-fields
                 (map (fn [doc]
                        (let [data (doc->data doc)]
                          (into {}
                                (for [f explicit-fields]
                                  [f (get-field data f)]))))
                      docs)
                 (map (fn [doc]
                        (let [data (doc->data doc)]
                          {"file" (get-field data "file")}))
                      docs))]
    (apply-sort-rows ast rows)))

;;; TASK ----------------------------------------------------------------------

(defmethod eval-query :task
  [ast docs]
  (let [docs (apply-from docs ast)
        rows (mapcat doc->tasks docs)
        rows (apply-task-where ast rows)]
    (apply-sort-rows ast rows)))

;;; ---------------------------------------------------------------------------
;;; Public entry point
;;; ---------------------------------------------------------------------------

(defn query
  "Run a DQL query string over docs and return result data structures.

   query-str: DQL string (LIST/TABLE/TASK subset).
   docs     : iterable of {:path string :source string} maps.

   See eval-query for result shapes."
  [query-str docs]
  (eval-query (parse-query query-str) docs))

