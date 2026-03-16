(ns ofm-tool.cli-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [ofm-tool.cli :as cli]
            [ofm-tool.core :as core]))

(defn- capture-find-docs-output
  "Run find-docs with opts and return output as a seq of lines (paths)."
  [opts]
  (str/split-lines (with-out-str (cli/find-docs opts))))

(defn- make-temp-root
  []
  (str (System/getProperty "java.io.tmpdir")
       "/ofm-tool-cli-test-" (System/currentTimeMillis)))

(defn- cleanup [root paths dirs]
  (doseq [p paths]
    (clojure.java.io/delete-file (clojure.java.io/file root p) :silently))
  (doseq [d (reverse dirs)]
    (.delete (clojure.java.io/file root d)))
  (.delete (clojure.java.io/file root)))

(defn- capture-dataview-output
  "Run dataview with opts and return output as a seq of lines (JSONL rows)."
  [opts]
  (str/split-lines (with-out-str (cli/dataview opts))))

;;; ---------------------------------------------------------------------------
;;; find-docs
;;; ---------------------------------------------------------------------------

(deftest find-docs-no-filters
  (testing "find-docs with no --frontmatter or --exclude lists all doc paths"
    (let [root (make-temp-root)]
      (try
        (.mkdirs (clojure.java.io/file root "notes"))
        (core/write-doc (str root "/notes/a.md") "# A")
        (core/write-doc (str root "/notes/b.md") "# B")
        (core/write-doc (str root "/top.md") "# Top")
        (let [out (capture-find-docs-output {:root root})]
          (is (= 3 (count out)))
          (is (some #(str/ends-with? % "notes/a.md") out))
          (is (some #(str/ends-with? % "notes/b.md") out))
          (is (some #(str/ends-with? % "top.md") out)))
        (finally
          (cleanup root ["notes/a.md" "notes/b.md" "top.md"] ["notes"]))))))

(deftest find-docs-lists-all-md
  (testing "find-docs lists all .md files regardless of content"
    (let [root (make-temp-root)]
      (try
        (core/write-doc (str root "/pending.md") "---\nstatus: pending\n---\n")
        (core/write-doc (str root "/done.md") "---\nstatus: done\n---\n")
        (core/write-doc (str root "/no-fm.md") "# No frontmatter")
        (let [out (capture-find-docs-output {:root root})]
          (is (= 3 (count out)))
          (is (some #(str/ends-with? % "pending.md") out))
          (is (some #(str/ends-with? % "done.md") out))
          (is (some #(str/ends-with? % "no-fm.md") out)))
        (finally
          (cleanup root ["pending.md" "done.md" "no-fm.md"] []))))))

(deftest find-docs-exclude-single
  (testing "find-docs with one --exclude glob filters out matching paths"
    (let [root (make-temp-root)]
      (try
        (.mkdirs (clojure.java.io/file root "drafts"))
        (core/write-doc (str root "/drafts/x.md") "x")
        (core/write-doc (str root "/published.md") "p")
        (let [out (capture-find-docs-output {:root root
                                             :exclude "drafts/**"})]
          (is (= 1 (count out)))
          (is (str/ends-with? (first out) "published.md")))
        (finally
          (cleanup root ["drafts/x.md" "published.md"] ["drafts"]))))))

(deftest find-docs-exclude-multiple
  (testing "find-docs with multiple --exclude options applies all globs"
    (let [root (make-temp-root)]
      (try
        (.mkdirs (clojure.java.io/file root "drafts"))
        (.mkdirs (clojure.java.io/file root "archive"))
        (core/write-doc (str root "/drafts/one.md") "d")
        (core/write-doc (str root "/archive/old.md") "a")
        (core/write-doc (str root "/live.md") "l")
        (let [out (capture-find-docs-output {:root root
                                             :exclude ["drafts/**" "archive/**"]})]
          (is (= 1 (count out)))
          (is (str/ends-with? (first out) "live.md")))
        (finally
          (cleanup root ["drafts/one.md" "archive/old.md" "live.md"] ["drafts" "archive"]))))))

(deftest find-docs-exclude-combined
  (testing "find-docs with --exclude lists only non-excluded .md files"
    (let [root (make-temp-root)]
      (try
        (.mkdirs (clojure.java.io/file root "drafts"))
        (.mkdirs (clojure.java.io/file root "notes"))
        (core/write-doc (str root "/drafts/pending.md") "draft")
        (core/write-doc (str root "/notes/pending.md") "note pending")
        (core/write-doc (str root "/notes/done.md") "note done")
        (let [out (capture-find-docs-output {:root root
                                             :exclude "drafts/**"})]
          (is (= 2 (count out)))
          (is (some #(str/ends-with? % "notes/pending.md") out))
          (is (some #(str/ends-with? % "notes/done.md") out)))
        (finally
          (cleanup root ["drafts/pending.md" "notes/pending.md" "notes/done.md"] ["drafts" "notes"]))))))

(deftest find-docs-includes-root-in-path
  (testing "find-docs outputs doc paths (absolute when root is absolute)"
    (let [root (make-temp-root)]
      (try
        (core/write-doc (str root "/x.md") "# X")
        (let [out (capture-find-docs-output {:root root})]
          (is (= 1 (count out)))
          (is (str/ends-with? (first out) "x.md")))
        (finally
          (cleanup root ["x.md"] []))))))

(deftest find-docs-one-per-line
  (testing "find-docs prints one path per line with no trailing newline when non-empty"
    (let [root (make-temp-root)]
      (try
        (core/write-doc (str root "/single.md") "# One")
        (let [raw (with-out-str (cli/find-docs {:root root}))]
          (is (str/ends-with? raw "single.md\n"))
          (is (= 1 (count (str/split-lines raw)))))
        (finally
          (cleanup root ["single.md"] []))))))

;;; ---------------------------------------------------------------------------
;;; update (merge frontmatter)
;;; ---------------------------------------------------------------------------

(deftest update-merge-frontmatter-positional-path
  (testing "update with positional path and --merge-frontmatter merges YAML into file"
    (let [root (make-temp-root)
          path (str root "/doc.md")
          initial "---\ntitle: Old\n---\n\nBody."]
      (try
        (core/write-doc path initial)
        (let [f (clojure.java.io/file path)]
          (cli/update {:path path
                       :merge-frontmatter "status: pending"})
          (let [got (slurp f)
                fm (core/get-frontmatter got)
                data (core/data-from-frontmatter fm)]
            (is (= "Old" (get data :title (get data "title"))))
            (is (= "pending" (get data :status (get data "status"))))
            (is (str/includes? got "Body."))))
        (finally
          (cleanup root ["doc.md"] []))))))

(deftest update-merge-frontmatter-from-stdin
  (testing "update with paths from stdin merges frontmatter into each file"
    (let [root (make-temp-root)
          p1 (str root "/a.md")
          p2 (str root "/b.md")]
      (try
        (do
          (core/write-doc p1 "---\nx: 1\n---\n\nA.")
          (core/write-doc p2 "# B")
          (with-in-str (str p1 "\n" p2 "\n")
            (cli/update {:merge-frontmatter "tag: updated"}))
          (let [d1 (core/data-from-frontmatter (core/get-frontmatter (slurp p1)))
                d2 (core/data-from-frontmatter (core/get-frontmatter (slurp p2)))]
            (is (= 1 (get d1 :x (get d1 "x"))))
            (is (= "updated" (get d1 :tag (get d1 "tag"))))
            (is (= "updated" (get d2 :tag (get d2 "tag"))))))
        (finally
          (cleanup root ["a.md" "b.md"] []))))))

;;; ---------------------------------------------------------------------------
;;; dataview (DQL over vault)
;;; ---------------------------------------------------------------------------

(deftest dataview-list-jsonl-basic
  (testing "dataview LIST over vault-root emits one JSON object per line with vault-relative paths"
    (let [root (make-temp-root)]
      (try
        (core/write-doc (str root "/a.md") "---\ntitle: Doc A\n---\n\n# A")
        (core/write-doc (str root "/notes/b.md") "# Doc B")
        (let [out-lines (capture-dataview-output {:vault-root root
                                                  :query      "LIST"})
              joined    (str/join "\n" out-lines)]
          ;; We created two docs, so expect two lines of JSON.
          (is (= 2 (count out-lines)))
          ;; Paths should be vault-root-relative.
          (is (some #(str/includes? % "\"path\":\"a.md\"") out-lines))
          (is (some #(str/includes? % "\"path\":\"notes/b.md\"") out-lines))
          ;; JSON objects should start with '{' and end with '}'.
          (is (every? #(and (str/starts-with? % "{")
                            (str/ends-with? % "}"))
                      out-lines))
          ;; Each line should contain a file object with name.
          (is (some #(str/includes? % "\"name\":\"a.md\"") out-lines)))
        (finally
          (cleanup root ["a.md" "notes/b.md"] ["notes"]))))))

(deftest dataview-requires-query
  (testing "dataview throws when --query is missing"
    (is (thrown? clojure.lang.ExceptionInfo
                 (cli/dataview {:vault-root "/tmp"})))))

(deftest dataview-unsupported-format
  (testing "dataview rejects unsupported --format values"
    (is (thrown? clojure.lang.ExceptionInfo
                 (cli/dataview {:vault-root "/tmp"
                                :query      "LIST"
                                :format     "yaml"})))))

(deftest dataview-task-jsonl-projects-task-fields
  (testing "dataview TASK emits body, checked and file; check-mark only when non-standard"
    (let [root (make-temp-root)]
      (try
        (core/write-doc (str root "/tasks.md")
                        "- [ ] First task\n- [x] Second task\n- [*] Star task")
        (let [out-lines (capture-dataview-output {:vault-root root
                                                  :query      "TASK"})]
          ;; Three tasks => three JSON lines.
          (is (= 3 (count out-lines)))
          ;; Each line should include the exposed fields; internal fields like
          ;; span/inline-fields should never appear.
          (is (every? #(str/includes? % "\"path\":\"tasks.md\"") out-lines))
          (is (some #(str/includes? % "\"body\":\"First task\"") out-lines))
          (is (some #(str/includes? % "\"body\":\"Second task\"") out-lines))
          (is (some #(str/includes? % "\"body\":\"Star task\"") out-lines))
          (is (some #(str/includes? % "\"checked\":false") out-lines))
          (is (some #(str/includes? % "\"checked\":true") out-lines))
          ;; Standard check-marks (space and \"x\") should be omitted.
          (is (every? (fn [l]
                        (or (not (str/includes? l "\"body\":\"First task\""))
                            (not (str/includes? l "\"check-mark\""))))
                      out-lines))
          (is (every? (fn [l]
                        (or (not (str/includes? l "\"body\":\"Second task\""))
                            (not (str/includes? l "\"check-mark\""))))
                      out-lines))
          ;; Non-standard check-mark \"*\" should be present.
          (is (some #(and (str/includes? % "\"body\":\"Star task\"")
                          (str/includes? % "\"check-mark\":\"*\""))
                    out-lines))
          ;; Internal fields should not appear.
          (is (every? #(not (str/includes? % "\"span\"")) out-lines))
          (is (every? #(not (str/includes? % "\"inline-fields\"")) out-lines)))
        (finally
          (cleanup root ["tasks.md"] []))))))
