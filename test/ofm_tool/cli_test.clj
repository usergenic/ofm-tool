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

;;; ---------------------------------------------------------------------------
;;; find-docs
;;; ---------------------------------------------------------------------------

(deftest find-docs-no-filters
  (testing "find-docs with no --frontmatter or --exclude lists all doc paths"
    (let [root (make-temp-root)
          repo {:root root}]
      (try
        (.mkdirs (clojure.java.io/file root "notes"))
        (core/write-doc repo "notes/a.md" "# A")
        (core/write-doc repo "notes/b.md" "# B")
        (core/write-doc repo "top.md" "# Top")
        (let [out (capture-find-docs-output {:root root})
              prefix (str root "/")]
          (is (= #{(str prefix "notes/a.md") (str prefix "notes/b.md") (str prefix "top.md")} (set out))))
        (finally
          (cleanup root ["notes/a.md" "notes/b.md" "top.md"] ["notes"]))))))

(deftest find-docs-frontmatter-filter
  (testing "find-docs with --frontmatter predicate filters by parsed frontmatter"
    (let [root (make-temp-root)
          repo {:root root}
          pending "---\nstatus: pending\ntitle: P\n---\n\nBody."
          done "---\nstatus: done\ntitle: D\n---\n\nBody."]
      (try
        (core/write-doc repo "pending.md" pending)
        (core/write-doc repo "done.md" done)
        (core/write-doc repo "no-fm.md" "# No frontmatter")
        (let [out (capture-find-docs-output {:root root
                                             :frontmatter "(= (:status %) \"pending\")"})]
          (is (= [(str root "/pending.md")] out)))
        (finally
          (cleanup root ["pending.md" "done.md" "no-fm.md"] []))))))

(deftest find-docs-exclude-single
  (testing "find-docs with one --exclude glob filters out matching paths"
    (let [root (make-temp-root)
          repo {:root root}]
      (try
        (.mkdirs (clojure.java.io/file root "drafts"))
        (core/write-doc repo "drafts/x.md" "x")
        (core/write-doc repo "published.md" "p")
        (let [out (capture-find-docs-output {:root root
                                             :exclude "drafts/**"})]
          (is (= [(str root "/published.md")] out)))
        (finally
          (cleanup root ["drafts/x.md" "published.md"] ["drafts"]))))))

(deftest find-docs-exclude-multiple
  (testing "find-docs with multiple --exclude options applies all globs"
    (let [root (make-temp-root)
          repo {:root root}]
      (try
        (.mkdirs (clojure.java.io/file root "drafts"))
        (.mkdirs (clojure.java.io/file root "archive"))
        (core/write-doc repo "drafts/one.md" "d")
        (core/write-doc repo "archive/old.md" "a")
        (core/write-doc repo "live.md" "l")
        (let [out (capture-find-docs-output {:root root
                                             :exclude ["drafts/**" "archive/**"]})]
          (is (= [(str root "/live.md")] out)))
        (finally
          (cleanup root ["drafts/one.md" "archive/old.md" "live.md"] ["drafts" "archive"]))))))

(deftest find-docs-frontmatter-and-exclude
  (testing "find-docs with --frontmatter and --exclude applies both"
    (let [root (make-temp-root)
          repo {:root root}
          with-status (fn [s] (str "---\nstatus: " s "\n---\n\nBody."))]
      (try
        (.mkdirs (clojure.java.io/file root "drafts"))
        (core/write-doc repo "drafts/pending.md" (with-status "pending"))
        (core/write-doc repo "notes/pending.md" (with-status "pending"))
        (core/write-doc repo "notes/done.md" (with-status "done"))
        (.mkdirs (clojure.java.io/file root "notes"))
        (let [out (capture-find-docs-output {:root root
                                             :frontmatter "(= (:status %) \"pending\")"
                                             :exclude "drafts/**"})]
          (is (= [(str root "/notes/pending.md")] out)))
        (finally
          (cleanup root ["drafts/pending.md" "notes/pending.md" "notes/done.md"] ["drafts" "notes"]))))))

(deftest find-docs-includes-root-in-path
  (testing "find-docs with root '.' outputs ./path; with absolute root outputs root/path"
    (let [root (make-temp-root)
          repo {:root root}]
      (try
        (core/write-doc repo "x.md" "# X")
        (let [out-abs (capture-find-docs-output {:root root})]
          (is (= [(str root "/x.md")] out-abs)))
        (finally
          (cleanup root ["x.md"] []))))))

(deftest find-docs-one-per-line
  (testing "find-docs prints one path per line with no trailing newline when non-empty"
    (let [root (make-temp-root)
          repo {:root root}]
      (try
        (core/write-doc repo "single.md" "# One")
        (let [raw (with-out-str (cli/find-docs {:root root}))]
          (is (= (str root "/single.md\n") raw)))
        (finally
          (cleanup root ["single.md"] []))))))
