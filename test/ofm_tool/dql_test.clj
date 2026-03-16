(ns ofm-tool.dql-test
  (:require [clojure.test :refer [deftest is testing]]
            [ofm-tool.core :as core]
            [ofm-tool.dql :as dql])
  (:import [java.time LocalDate ZoneId]))

;;; ---------------------------------------------------------------------------
;;; Fixtures
;;; ---------------------------------------------------------------------------

(def doc-a
  {:path "notes/a.md"
   :source "---\ntitle: Doc A\nauthor: Alice\n---\n\n# Heading A\n\n- [ ] Task one\n\nBody."})

(def doc-b
  {:path "notes/b.md"
   :source "---\nauthor: Bob\n---\n\n# Doc B\n\n- [x] Done task\n\nBody."})

(def doc-inline
  {:path "notes/inline.md"
   :source "# Inline Title\n\nstatus:: draft\n\n- [ ] Buy milk due:: tomorrow"})

(def all-docs [doc-a doc-b doc-inline])

;;; ---------------------------------------------------------------------------
;;; parse-query
;;; ---------------------------------------------------------------------------

(deftest parse-query-basic
  (testing "parse-query recognizes LIST, TABLE, TASK"
    (let [ast (dql/parse-query "LIST something")]
      (is (= :list (:type ast)))
      (is (= nil (:from ast)))
      (is (= nil (:where ast)))
      (is (= nil (:sort ast))))
    (is (= :table (:type (dql/parse-query "TABLE title, path"))))
    (is (= ["title" "path"] (:fields (dql/parse-query "TABLE title, path"))))
    (is (= :task (:type (dql/parse-query "TASK"))))))

;;; ---------------------------------------------------------------------------
;;; LIST
;;; ---------------------------------------------------------------------------

(deftest list-query-returns-file-map
  (testing "LIST query returns maps with only the file object"
    (let [result (vec (dql/query "LIST" all-docs))
          first-doc (first result)
          third-doc (nth result 2)]
      (is (= 3 (count result)))
      (is (map? (get first-doc "file")))
      (is (= "notes/a.md" (get-in first-doc ["file" "path"])))
      (is (= "a.md" (get-in first-doc ["file" "name"])))
      (is (nil? (get first-doc "title")))
      (is (nil? (get first-doc "path")))
      (is (= "notes/inline.md" (get-in third-doc ["file" "path"]))))))

(deftest list-query-with-from-tag
  (testing "LIST FROM #tag filters docs by tag using core/get-tags"
    ;; doc-inline has no frontmatter tags but we'll add one via frontmatter for testing
    (let [doc-tagged {:path "notes/tagged.md"
                      :source "---\ntags: [project/x]\n---\n\n# Tagged\nBody."}
          docs [doc-a doc-b doc-inline doc-tagged]
          result (vec (dql/query "LIST FROM #project/x" docs))]
      (is (= 1 (count result)))
      (is (= "notes/tagged.md" (get-in (first result) ["file" "path"]))))))

(deftest list-query-with-from-path-prefix
  (testing "LIST FROM \"notes/inline\" filters by path prefix"
    (let [result (vec (dql/query "LIST FROM \"notes/inline\"" all-docs))]
      (is (= 1 (count result)))
      (is (= "notes/inline.md" (get-in (first result) ["file" "path"]))))))

(deftest list-query-with-where
  (testing "LIST WHERE title = \"Doc A\" filters by title"
    (let [result (vec (dql/query "LIST WHERE title = \"Doc A\"" all-docs))]
      (is (= 1 (count result)))
      (is (= "notes/a.md" (get-in (first result) ["file" "path"])))))
  (testing "LIST FROM #project/x WHERE title = \"Tagged\" combines FROM and WHERE"
    (let [doc-tagged {:path "notes/tagged.md"
                      :source "---\ntags: [project/x]\n---\n\n# Tagged\nBody."}
          docs [doc-a doc-b doc-inline doc-tagged]
          result (vec (dql/query "LIST FROM #project/x WHERE title = \"Tagged\"" docs))]
      (is (= 1 (count result)))
      (is (= "notes/tagged.md" (get-in (first result) ["file" "path"]))))))

;;; ---------------------------------------------------------------------------
;;; SORT
;;; ---------------------------------------------------------------------------

(deftest list-query-with-sort
  (testing "LIST SORT file.path sorts results by path ascending"
    (let [docs   [doc-inline doc-b doc-a]
          result (vec (dql/query "LIST SORT file.path" docs))]
      (is (= ["notes/a.md" "notes/b.md" "notes/inline.md"]
             (map #(get-in % ["file" "path"]) result)))))

  (testing "TABLE ... SORT author DESC sorts rows by author descending"
    (let [docs [doc-b doc-a]
          rows (vec (dql/query "TABLE title, author SORT author DESC" docs))]
      (is (= ["Bob" "Alice"]
             (map #(get % "author") rows))))))

;;; ---------------------------------------------------------------------------
;;; TABLE
;;; ---------------------------------------------------------------------------

(deftest table-query-selected-fields
  (testing "TABLE query returns maps of selected fields"
    (let [rows (vec (dql/query "TABLE title, author" [doc-a doc-b]))
          r1 (first rows)
          r2 (second rows)]
      (is (= 2 (count rows)))
      (is (= "Doc A" (get r1 "title")))
      (is (= "Alice" (get r1 "author")))
      (is (= "Doc B" (get r2 "title")))
      (is (= "Bob" (get r2 "author")))))

  (testing "TABLE default fields when none supplied emits only file map"
    (let [rows (vec (dql/query "TABLE" [doc-a]))
          r (first rows)]
      (is (map? (get r "file")))
      (is (= "notes/a.md" (get-in r ["file" "path"])))
      (is (= "a.md" (get-in r ["file" "name"])))
      (is (nil? (get r "title")))
      (is (nil? (get r "path")))))

  (testing "TABLE includes inline fields from body via get-data"
    (let [rows (vec (dql/query "TABLE title, status" [doc-inline]))
          r (first rows)]
      (is (= "Inline Title" (get r "title")))
      (is (= "draft" (get r "status")))))

  (testing "TABLE over multiple docs preserves order"
    (let [rows (vec (dql/query "TABLE file.path" all-docs))]
      (is (= ["notes/a.md" "notes/b.md" "notes/inline.md"]
             (map #(get % "file.path") rows))))))

;;; ---------------------------------------------------------------------------
;;; file object and dotted property paths
;;; ---------------------------------------------------------------------------

(deftest table-file-and-dotted-paths
  (testing "TABLE can select file.path, file.name, file.folder"
    (let [rows (vec (dql/query "TABLE file.path, file.name, file.folder" [doc-a doc-inline]))
          r1 (first rows)
          r2 (second rows)]
      (is (= 2 (count rows)))
      (is (= "notes/a.md" (get r1 "file.path")))
      (is (= "a.md" (get r1 "file.name")))
      (is (= "notes" (get r1 "file.folder")))
      (is (= "notes/inline.md" (get r2 "file.path")))
      (is (= "inline.md" (get r2 "file.name")))
      (is (= "notes" (get r2 "file.folder")))))
  (testing "TABLE with root-level path still works (file.path vs path)"
    (let [rows (vec (dql/query "TABLE path, file.name" [doc-a]))
          r (first rows)]
      (is (= "notes/a.md" (get r "path")))
      (is (= "a.md" (get r "file.name"))))))

(deftest where-dotted-path-folder
  (testing "WHERE file.folder = \"notes\" filters by nested field"
    (let [doc-root {:path "index.md" :source "# Root\nBody."}
          docs [doc-a doc-root doc-inline]
          result (vec (dql/query "LIST WHERE file.folder = \"notes\"" docs))]
      (is (= 2 (count result)))
      (is (= #{"notes/a.md" "notes/inline.md"}
             (set (map #(get-in % ["file" "path"]) result)))))))

(deftest where-dotted-path-name
  (testing "WHERE file.name = \"a.md\" selects single doc"
    (let [result (vec (dql/query "LIST WHERE file.name = \"a.md\"" all-docs))]
      (is (= 1 (count result)))
      (is (= "notes/a.md" (get-in (first result) ["file" "path"]))))))

(deftest sort-dotted-path
  (testing "LIST SORT file.name orders by filename"
    (let [docs [doc-inline doc-b doc-a]
          result (vec (dql/query "LIST SORT file.name" docs))]
      (is (= ["notes/a.md" "notes/b.md" "notes/inline.md"]
             (map #(get-in % ["file" "path"]) result))))))

;;; ---------------------------------------------------------------------------
;;; Comparison operators in WHERE
;;; ---------------------------------------------------------------------------

(def doc-with-rating-high
  {:path "notes/high.md"
   :source "---\nrating: 9\n---\n\n# High"})

(def doc-with-rating-mid
  {:path "notes/mid.md"
   :source "---\nrating: 5\n---\n\n# Mid"})

(def doc-with-rating-low
  {:path "notes/low.md"
   :source "---\nrating: 2\n---\n\n# Low"})

(def rated-docs [doc-with-rating-high doc-with-rating-mid doc-with-rating-low])

(deftest where-greater-than
  (testing "WHERE rating > 4 selects docs with rating above 4"
    (let [result (vec (dql/query "LIST WHERE rating > 4" rated-docs))]
      (is (= 2 (count result)))
      (is (= #{"notes/high.md" "notes/mid.md"}
             (set (map #(get-in % ["file" "path"]) result)))))))

(deftest where-greater-than-or-equal
  (testing "WHERE rating >= 5 selects docs with rating 5 or above"
    (let [result (vec (dql/query "LIST WHERE rating >= 5" rated-docs))]
      (is (= 2 (count result)))
      (is (= #{"notes/high.md" "notes/mid.md"}
             (set (map #(get-in % ["file" "path"]) result)))))))

(deftest where-less-than
  (testing "WHERE rating < 5 selects docs with rating below 5"
    (let [result (vec (dql/query "LIST WHERE rating < 5" rated-docs))]
      (is (= 1 (count result)))
      (is (= "notes/low.md" (get-in (first result) ["file" "path"]))))))

(deftest where-less-than-or-equal
  (testing "WHERE rating <= 5 selects docs with rating 5 or below"
    (let [result (vec (dql/query "LIST WHERE rating <= 5" rated-docs))]
      (is (= 2 (count result)))
      (is (= #{"notes/mid.md" "notes/low.md"}
             (set (map #(get-in % ["file" "path"]) result)))))))

(deftest where-not-equal
  (testing "WHERE rating != 5 excludes docs with rating 5"
    (let [result (vec (dql/query "LIST WHERE rating != 5" rated-docs))]
      (is (= 2 (count result)))
      (is (= #{"notes/high.md" "notes/low.md"}
             (set (map #(get-in % ["file" "path"]) result)))))))

(deftest where-comparison-with-file-metadata
  (testing "WHERE file.mtime >= 0 matches docs that have file-metadata attached"
    (let [docs [{:path "a.md" :source "# A" :file-metadata {"mtime" 1000 "ctime" 500}}
                {:path "b.md" :source "# B" :file-metadata {"mtime" 2000 "ctime" 1500}}]
          result (vec (dql/query "LIST WHERE file.mtime >= 1500" docs))]
      (is (= 1 (count result)))
      (is (= "b.md" (get-in (first result) ["file" "path"])))))
  (testing "WHERE file.ctime < 1000 filters by ctime"
    (let [docs [{:path "a.md" :source "# A" :file-metadata {"mtime" 1000 "ctime" 500}}
                {:path "b.md" :source "# B" :file-metadata {"mtime" 2000 "ctime" 1500}}]
          result (vec (dql/query "LIST WHERE file.ctime < 1000" docs))]
      (is (= 1 (count result)))
      (is (= "a.md" (get-in (first result) ["file" "path"]))))))

(deftest table-file-mtime-ctime
  (testing "TABLE can select file.mtime and file.ctime when file-metadata is present"
    (let [docs [{:path "a.md" :source "# A" :file-metadata {"mtime" 1000 "ctime" 500}}]
          rows (vec (dql/query "TABLE file.mtime, file.ctime" docs))
          r (first rows)]
      (is (= 1000 (get r "file.mtime")))
      (is (= 500 (get r "file.ctime"))))))

;;; ---------------------------------------------------------------------------
;;; AND / OR boolean composition in WHERE
;;; ---------------------------------------------------------------------------

(deftest where-and-composition
  (testing "WHERE with AND requires both conditions to match"
    (let [result (vec (dql/query "LIST WHERE rating >= 5 AND rating <= 9" rated-docs))]
      (is (= 2 (count result)))
      (is (= #{"notes/high.md" "notes/mid.md"}
             (set (map #(get-in % ["file" "path"]) result))))))
  (testing "WHERE AND with different fields narrows results"
    (let [result (vec (dql/query "LIST WHERE author = \"Alice\" AND title = \"Doc A\"" [doc-a doc-b]))]
      (is (= 1 (count result)))
      (is (= "notes/a.md" (get-in (first result) ["file" "path"]))))))

(deftest where-or-composition
  (testing "WHERE with OR matches if either condition is true"
    (let [result (vec (dql/query "LIST WHERE rating = 9 OR rating = 2" rated-docs))]
      (is (= 2 (count result)))
      (is (= #{"notes/high.md" "notes/low.md"}
             (set (map #(get-in % ["file" "path"]) result))))))
  (testing "WHERE OR across different fields"
    (let [result (vec (dql/query "LIST WHERE author = \"Alice\" OR author = \"Bob\"" [doc-a doc-b doc-inline]))]
      (is (= 2 (count result)))
      (is (= #{"notes/a.md" "notes/b.md"}
             (set (map #(get-in % ["file" "path"]) result)))))))

(deftest where-and-or-precedence
  (testing "AND binds tighter than OR: a OR b AND c = a OR (b AND c)"
    ;; rated-docs: high=9, mid=5, low=2
    ;; rating = 2 OR rating >= 5 AND rating < 9
    ;; = rating = 2 OR (rating >= 5 AND rating < 9)
    ;; = low OR mid = {low, mid}
    (let [result (vec (dql/query "LIST WHERE rating = 2 OR rating >= 5 AND rating < 9" rated-docs))]
      (is (= 2 (count result)))
      (is (= #{"notes/low.md" "notes/mid.md"}
             (set (map #(get-in % ["file" "path"]) result)))))))

(deftest where-and-no-matches
  (testing "WHERE AND with contradictory conditions returns nothing"
    (let [result (vec (dql/query "LIST WHERE rating > 5 AND rating < 5" rated-docs))]
      (is (= 0 (count result))))))

(deftest where-or-all-match
  (testing "WHERE OR where one clause matches everything"
    (let [result (vec (dql/query "LIST WHERE rating >= 0 OR rating < 0" rated-docs))]
      (is (= 3 (count result))))))

;;; ---------------------------------------------------------------------------
;;; TASK
;;; ---------------------------------------------------------------------------

(deftest task-query-returns-tasks-with-path
  (testing "TASK query returns all tasks across docs with task data and path"
    (let [tasks (vec (dql/query "TASK" all-docs))]
      ;; doc-a: 1 task, doc-b: 1 task, doc-inline: 1 task => 3 total
      (is (= 3 (count tasks)))
      (let [t1 (first tasks)
            t2 (second tasks)
            t3 (nth tasks 2)]
        (is (= "notes/a.md" (get-in t1 ["file" "path"])))
        (is (= "Task one" (get t1 "body")))
        (is (= false (get t1 "checked")))

        (is (= "notes/b.md" (get-in t2 ["file" "path"])))
        (is (= "Done task" (get t2 "body")))
        (is (= true (get t2 "checked")))

        (is (= "notes/inline.md" (get-in t3 ["file" "path"])))
        (is (= "Buy milk due:: tomorrow" (get t3 "body")))
        (is (= false (get t3 "checked")))
        ;; inline-fields for the task come from the task body
        (let [fields (get t3 "inline-fields")
              f (first fields)]
          (is (= "Buy milk due" (get f "name")))
          (is (= "tomorrow" (get f "value"))))))))

(deftest task-query-where-completed
  (testing "TASK WHERE completed filters to completed tasks"
    (let [tasks (vec (dql/query "TASK WHERE completed" all-docs))]
      ;; Only the task in doc-b is completed.
      (is (= 1 (count tasks)))
      (is (= "notes/b.md" (get-in (first tasks) ["file" "path"])))
      (is (= true (get (first tasks) "checked")))))
  (testing "TASK WHERE !completed filters to incomplete tasks"
    (let [tasks (vec (dql/query "TASK WHERE !completed" all-docs))]
      ;; doc-a and doc-inline have incomplete tasks => 2 total.
      (is (= 2 (count tasks)))
      (is (= #{"notes/a.md" "notes/inline.md"}
             (set (map #(get-in % ["file" "path"]) tasks))))
      (is (every? (comp false? #(get % "checked")) tasks)))))

;;; ---------------------------------------------------------------------------
;;; date() / dur() function calls and date arithmetic
;;; ---------------------------------------------------------------------------

(defn- start-of-today-millis []
  (-> (LocalDate/now) (.atStartOfDay (ZoneId/systemDefault)) .toInstant .toEpochMilli))

(deftest where-date-today-with-file-mtime
  (testing "WHERE file.mtime >= date(today) filters to docs modified today or later"
    (let [today-ms (start-of-today-millis)
          docs [{:path "old.md" :source "# Old"
                 :file-metadata {"mtime" (- today-ms 86400001) "ctime" 0}}
                {:path "new.md" :source "# New"
                 :file-metadata {"mtime" (+ today-ms 1000) "ctime" 0}}]
          result (vec (dql/query "LIST WHERE file.mtime >= date(today)" docs))]
      (is (= 1 (count result)))
      (is (= "new.md" (get-in (first result) ["file" "path"]))))))

(deftest where-date-literal
  (testing "WHERE file.mtime >= date(2025-06-01) filters by a specific date"
    (let [target-ms (-> (LocalDate/parse "2025-06-01")
                        (.atStartOfDay (ZoneId/systemDefault))
                        .toInstant .toEpochMilli)
          docs [{:path "before.md" :source "# Before"
                 :file-metadata {"mtime" (- target-ms 1) "ctime" 0}}
                {:path "after.md" :source "# After"
                 :file-metadata {"mtime" (+ target-ms 1000) "ctime" 0}}]
          result (vec (dql/query "LIST WHERE file.mtime >= date(2025-06-01)" docs))]
      (is (= 1 (count result)))
      (is (= "after.md" (get-in (first result) ["file" "path"]))))))

(deftest where-date-minus-dur
  (testing "WHERE file.mtime >= date(today) - dur(7 days) filters to last 7 days"
    (let [today-ms (start-of-today-millis)
          week-ms  (* 7 86400000)
          docs [{:path "ancient.md" :source "# Ancient"
                 :file-metadata {"mtime" (- today-ms (* 2 week-ms)) "ctime" 0}}
                {:path "recent.md" :source "# Recent"
                 :file-metadata {"mtime" (- today-ms (* 3 86400000)) "ctime" 0}}
                {:path "today.md" :source "# Today"
                 :file-metadata {"mtime" today-ms "ctime" 0}}]
          result (vec (dql/query "LIST WHERE file.mtime >= date(today) - dur(7 days)" docs))]
      (is (= 2 (count result)))
      (is (= #{"recent.md" "today.md"}
             (set (map #(get-in % ["file" "path"]) result)))))))

(deftest where-date-plus-dur
  (testing "WHERE file.mtime <= date(today) + dur(1 day) includes up to tomorrow"
    (let [today-ms (start-of-today-millis)
          day-ms   86400000
          docs [{:path "past.md" :source "# Past"
                 :file-metadata {"mtime" (- today-ms day-ms) "ctime" 0}}
                {:path "tomorrow.md" :source "# Tomorrow"
                 :file-metadata {"mtime" (+ today-ms (- day-ms 100)) "ctime" 0}}
                {:path "far-future.md" :source "# Far"
                 :file-metadata {"mtime" (+ today-ms (* 5 day-ms)) "ctime" 0}}]
          result (vec (dql/query "LIST WHERE file.mtime <= date(today) + dur(1 day)" docs))]
      (is (= 2 (count result)))
      (is (= #{"past.md" "tomorrow.md"}
             (set (map #(get-in % ["file" "path"]) result)))))))

(deftest where-dur-various-units
  (testing "dur() supports weeks, months, hours, minutes"
    (let [today-ms (start-of-today-millis)
          docs [{:path "a.md" :source "# A"
                 :file-metadata {"mtime" (- today-ms (* 2 604800000)) "ctime" 0}}
                {:path "b.md" :source "# B"
                 :file-metadata {"mtime" (- today-ms 3600000) "ctime" 0}}]]
      (testing "dur(1 week)"
        (let [result (vec (dql/query "LIST WHERE file.mtime >= date(today) - dur(1 week)" docs))]
          (is (= 1 (count result)))
          (is (= "b.md" (get-in (first result) ["file" "path"])))))
      (testing "dur(1 month) includes both"
        (let [result (vec (dql/query "LIST WHERE file.mtime >= date(today) - dur(1 month)" docs))]
          (is (= 2 (count result))))))))

(deftest where-date-combined-with-and-or
  (testing "date() expressions work with AND/OR boolean composition"
    (let [today-ms (start-of-today-millis)
          day-ms   86400000
          docs [{:path "notes/old.md" :source "---\nauthor: Alice\n---\n# Old"
                 :file-metadata {"mtime" (- today-ms (* 30 day-ms)) "ctime" 0}}
                {:path "notes/new.md" :source "---\nauthor: Bob\n---\n# New"
                 :file-metadata {"mtime" today-ms "ctime" 0}}
                {:path "notes/recent.md" :source "---\nauthor: Alice\n---\n# Recent"
                 :file-metadata {"mtime" (- today-ms (* 2 day-ms)) "ctime" 0}}]
          result (vec (dql/query
                       "LIST WHERE author = \"Alice\" AND file.mtime >= date(today) - dur(7 days)"
                       docs))]
      (is (= 1 (count result)))
      (is (= "notes/recent.md" (get-in (first result) ["file" "path"]))))))

;;; ---------------------------------------------------------------------------
;;; FROM source types: comprehensive coverage
;;; ---------------------------------------------------------------------------

(def from-doc-alpha
  {:path "projects/alpha.md"
   :source "---\ntags: [status/active, team/core]\n---\n# Alpha\n\nSee also [[Beta]] and [[Gamma]]."})

(def from-doc-beta
  {:path "projects/beta.md"
   :source "---\ntags: [status/active, team/infra]\n---\n# Beta\n\nRelated: [[Alpha]]."})

(def from-doc-gamma
  {:path "archive/gamma.md"
   :source "---\ntags: [status/archived]\n---\n# Gamma\n\nLinks to [[Alpha]]."})

(def from-doc-delta
  {:path "projects/delta.md"
   :source "# Delta\n\nNo tags, no links."})

(def from-docs [from-doc-alpha from-doc-beta from-doc-gamma from-doc-delta])

(deftest from-tag-source
  (testing "FROM #tag filters to docs with that tag"
    (let [result (vec (dql/query "LIST FROM #status/active" from-docs))]
      (is (= 2 (count result)))
      (is (= #{"projects/alpha.md" "projects/beta.md"}
             (set (map #(get-in % ["file" "path"]) result))))))
  (testing "FROM #tag with no matches returns empty"
    (let [result (vec (dql/query "LIST FROM #nonexistent" from-docs))]
      (is (empty? result)))))

(deftest from-folder-source
  (testing "FROM \"folder\" matches files in folder and subfolders"
    (let [result (vec (dql/query "LIST FROM \"projects\"" from-docs))]
      (is (= 3 (count result)))
      (is (= #{"projects/alpha.md" "projects/beta.md" "projects/delta.md"}
             (set (map #(get-in % ["file" "path"]) result))))))
  (testing "FROM \"folder\" does not match files outside that folder"
    (let [result (vec (dql/query "LIST FROM \"archive\"" from-docs))]
      (is (= 1 (count result)))
      (is (= "archive/gamma.md" (get-in (first result) ["file" "path"]))))))

(deftest from-specific-file-source
  (testing "FROM \"path/file.md\" matches exact file"
    (let [result (vec (dql/query "LIST FROM \"projects/alpha.md\"" from-docs))]
      (is (= 1 (count result)))
      (is (= "projects/alpha.md" (get-in (first result) ["file" "path"])))))
  (testing "FROM specific file without extension also works"
    (let [result (vec (dql/query "LIST FROM \"projects/alpha\"" from-docs))]
      (is (= 1 (count result)))
      (is (= "projects/alpha.md" (get-in (first result) ["file" "path"]))))))

(deftest from-link-incoming
  (testing "FROM [[note]] returns pages that link TO that note"
    (let [result (vec (dql/query "LIST FROM [[Alpha]]" from-docs))]
      (is (= 2 (count result)))
      (is (= #{"projects/beta.md" "archive/gamma.md"}
             (set (map #(get-in % ["file" "path"]) result))))))
  (testing "FROM [[note]] with no inbound links returns empty"
    (let [result (vec (dql/query "LIST FROM [[Delta]]" from-docs))]
      (is (empty? result)))))

(deftest from-link-outgoing
  (testing "FROM outgoing([[note]]) returns pages linked FROM that note"
    (let [result (vec (dql/query "LIST FROM outgoing([[Alpha]])" from-docs))]
      (is (= 2 (count result)))
      (is (= #{"projects/beta.md" "archive/gamma.md"}
             (set (map #(get-in % ["file" "path"]) result))))))
  (testing "FROM outgoing with a note that has no links returns empty"
    (let [result (vec (dql/query "LIST FROM outgoing([[Delta]])" from-docs))]
      (is (empty? result)))))

(deftest from-negation
  (testing "FROM !#tag excludes docs with that tag"
    (let [result (vec (dql/query "LIST FROM !#status/active" from-docs))]
      (is (= 2 (count result)))
      (is (= #{"archive/gamma.md" "projects/delta.md"}
             (set (map #(get-in % ["file" "path"]) result))))))
  (testing "FROM !\"folder\" excludes docs in that folder"
    (let [result (vec (dql/query "LIST FROM !\"projects\"" from-docs))]
      (is (= 1 (count result)))
      (is (= "archive/gamma.md" (get-in (first result) ["file" "path"]))))))

(deftest from-and-combination
  (testing "FROM #tag and \"folder\" intersects both filters"
    (let [result (vec (dql/query "LIST FROM #status/active and \"projects\"" from-docs))]
      (is (= 2 (count result)))
      (is (= #{"projects/alpha.md" "projects/beta.md"}
             (set (map #(get-in % ["file" "path"]) result))))))
  (testing "FROM #tag and !#other narrows to tag minus excluded tag"
    (let [result (vec (dql/query "LIST FROM #status/active and !#team/infra" from-docs))]
      (is (= 1 (count result)))
      (is (= "projects/alpha.md" (get-in (first result) ["file" "path"]))))))

(deftest from-or-combination
  (testing "FROM #tag or \"folder\" unions both filters"
    (let [result (vec (dql/query "LIST FROM #status/archived or \"projects\"" from-docs))]
      (is (= 4 (count result)))
      (is (= #{"projects/alpha.md" "projects/beta.md" "archive/gamma.md" "projects/delta.md"}
             (set (map #(get-in % ["file" "path"]) result))))))
  (testing "FROM [[A]] or [[B]] unions link results"
    (let [result (vec (dql/query "LIST FROM [[Alpha]] or [[Beta]]" from-docs))]
      (is (>= (count result) 2))
      (is (contains? (set (map #(get-in % ["file" "path"]) result)) "projects/beta.md")))))

(deftest from-parenthesized-grouping
  (testing "Parenthesized grouping: (#tag1 or #tag2) and \"folder\""
    (let [result (vec (dql/query "LIST FROM (#status/active or #status/archived) and \"projects\"" from-docs))]
      (is (= 2 (count result)))
      (is (= #{"projects/alpha.md" "projects/beta.md"}
             (set (map #(get-in % ["file" "path"]) result))))))
  (testing "Without parens, or has lower precedence: #tag or #tag2 and folder"
    (let [result (vec (dql/query "LIST FROM #status/active or #status/archived and \"projects\"" from-docs))]
      ;; #status/active => alpha, beta (full set)
      ;; #status/archived and "projects" => nothing (gamma is in archive/, not projects/)
      ;; union => alpha, beta
      (is (= 2 (count result)))
      (is (= #{"projects/alpha.md" "projects/beta.md"}
             (set (map #(get-in % ["file" "path"]) result)))))))

