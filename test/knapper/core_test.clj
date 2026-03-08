(ns knapper.core-test
  (:require [clojure.test :refer [deftest is testing]]
            [knapper.core :as core]))

;;; ---------------------------------------------------------------------------
;;; get-frontmatter / get-body (derived from source)
;;; ---------------------------------------------------------------------------

(deftest doc-without-frontmatter
  (testing "source with no leading --- has nil frontmatter and body = source"
    (let [doc "Hello\n\nWorld."]
      (is (nil? (core/get-frontmatter doc)))
      (is (= "Hello\n\nWorld." (core/get-body doc)))
      (is (= "Hello\n\nWorld." doc)))))

(deftest doc-empty-source
  (testing "empty source yields empty body and nil frontmatter"
    (let [doc ""]
      (is (nil? (core/get-frontmatter doc)))
      (is (= "" (core/get-body doc))))))

(deftest doc-with-frontmatter
  (testing "source with --- ... --- yields frontmatter and body"
    (let [doc "---\ntitle: My Note\ntags: [a, b]\n---\n\n# Hello\n\nParagraph."]
      (is (= "title: My Note\ntags: [a, b]" (core/get-frontmatter doc)))
      (is (= "\n# Hello\n\nParagraph." (core/get-body doc))))))

(deftest doc-unclosed-frontmatter
  (testing "source with --- but no closing --- is treated as no frontmatter"
    (let [doc "---\nunclosed\n"]
      (is (nil? (core/get-frontmatter doc)))
      (is (= doc (core/get-body doc))))))

;;; ---------------------------------------------------------------------------
;;; get-*
;;; ---------------------------------------------------------------------------

(deftest get-frontmatter-and-body
  (testing "get-frontmatter and get-body return derived values"
    (let [doc "---\nkey: val\n---\nBody here."]
      (is (= "key: val" (core/get-frontmatter doc)))
      (is (= "Body here." (core/get-body doc))))))

;;; ---------------------------------------------------------------------------
;;; get-sections
;;; ---------------------------------------------------------------------------

(deftest get-sections-no-headings
  (testing "body with no headings yields one section with nil heading"
    (let [doc "Some intro text.\n\nMore content."
          sections (core/get-sections doc)]
      (is (= 1 (count sections)))
      (is (nil? (:heading (first sections))))
      (is (= "Some intro text.\n\nMore content." (:body (first sections)))))))

(deftest get-sections-atx-headings
  (testing "ATX headings partition sections by H1"
    (let [doc "# First\n\nBody one.\n\n## Nested H2\n\nNested body.\n\n# Second\n\nBody two."
          sections (core/get-sections doc)]
      (is (= 2 (count sections)))
      (is (= "# First" (:heading (first sections))))
      (is (= "# Second" (:heading (second sections))))
      (is (.contains (:body (first sections)) "## Nested H2"))
      (is (.contains (:body (first sections)) "Nested body.")))))

(deftest get-sections-intro-before-first-heading
  (testing "text before first heading is first section with nil heading"
    (let [doc "Intro paragraph.\n\n# Title\n\nBody."
          sections (core/get-sections doc)]
      (is (= 2 (count sections)))
      (is (nil? (:heading (first sections))))
      (is (.startsWith (:body (first sections)) "Intro paragraph."))
      (is (= "# Title" (:heading (second sections))))
      (is (.contains (:body (second sections)) "Body.")))))

(deftest get-sections-setext-heading
  (testing "setext headings are recognized"
    (let [doc "Setext Title\n===========\n\nBody here."
          sections (core/get-sections doc)]
      (is (= 1 (count sections)))
      (is (.contains (:heading (first sections)) "Setext Title"))
      (is (.contains (:heading (first sections)) "==========="))
      (is (.contains (:body (first sections)) "Body here.")))))

(deftest get-sections-h2-only
  (testing "when only H2s exist, partition by H2"
    (let [doc "## A\n\nBody A.\n\n## B\n\nBody B."
          sections (core/get-sections doc)]
      (is (= 2 (count sections)))
      (is (.contains (:heading (first sections)) "## A"))
      (is (.contains (:body (first sections)) "Body A."))
      (is (.contains (:heading (second sections)) "## B"))
      (is (.contains (:body (second sections)) "Body B.")))))

(deftest get-sections-with-frontmatter
  (testing "sections are derived from body (excluding frontmatter)"
    (let [doc "---\ntitle: X\n---\n\n# Section\n\nBody."
          sections (core/get-sections doc)]
      (is (>= (count sections) 1))
      (is (some #(= "# Section" (:heading %)) sections))
      (is (some #(.contains (:body %) "Body.") sections)))))

;;; ---------------------------------------------------------------------------
;;; data-from-frontmatter
;;; ---------------------------------------------------------------------------

(deftest data-from-frontmatter-empty
  (testing "nil or blank frontmatter returns empty map"
    (is (= {} (core/data-from-frontmatter nil)))
    (is (= {} (core/data-from-frontmatter "")))
    (is (= {} (core/data-from-frontmatter "   ")))))

(deftest data-from-frontmatter-parses-yaml
  (testing "valid YAML frontmatter returns recursive map"
    (let [data (core/data-from-frontmatter "title: My Note\ntags:\n  - a\n  - b\nnested:\n  key: val")]
      (is (= "My Note" (get data :title)))
      (is (= ["a" "b"] (get data :tags)))
      (is (= "val" (get-in data [:nested :key]))))))

;;; ---------------------------------------------------------------------------
;;; update-frontmatter
;;; ---------------------------------------------------------------------------

(deftest update-frontmatter-preserves-order
  (testing "original key order is preserved when updating values"
    (let [fm "zebra: first\nalpha: second\nmiddle: third"
          data {:zebra "first" :alpha "updated" :middle "third"}
          result (core/update-frontmatter fm data)
          parsed (core/data-from-frontmatter result)]
      (is (= ["zebra" "alpha" "middle"] (map name (keys parsed))))
      (is (= "updated" (get parsed :alpha))))))

(deftest update-frontmatter-new-keys-sorted
  (testing "new keys are appended in sorted order"
    (let [fm "title: X"
          data {:title "X" :zeta "new-z" :alpha "new-a"}
          result (core/update-frontmatter fm data)
          parsed (core/data-from-frontmatter result)]
      (is (= ["title" "alpha" "zeta"] (map name (keys parsed)))))))

(deftest update-frontmatter-recursive
  (testing "nested maps are merged recursively with order preserved"
    (let [fm "top: 1\nnested:\n  a: 1\n  c: 3"
          data {:top 1 :nested {:a 10 :b 2 :c 3}}
          result (core/update-frontmatter fm data)
          parsed (core/data-from-frontmatter result)]
      (is (= 10 (get-in parsed [:nested :a])))
      (is (= 2 (get-in parsed [:nested :b])))
      (is (= 3 (get-in parsed [:nested :c])))
      (is (= ["a" "c" "b"] (map name (keys (get parsed :nested))))))))

(deftest update-frontmatter-empty-frontmatter
  (testing "empty frontmatter yields data as YAML"
    (let [data {:title "New" :tags ["a" "b"]}
          result (core/update-frontmatter "" data)
          parsed (core/data-from-frontmatter result)]
      (is (= "New" (get parsed :title)))
      (is (= ["a" "b"] (get parsed :tags))))))

(deftest update-frontmatter-removes-missing-keys
  (testing "keys in original but not in data are removed"
    (let [fm "title: Original\ndeprecated: remove-me"
          result (core/update-frontmatter fm {:title "Original"})
          parsed (core/data-from-frontmatter result)]
      (is (= "Original" (get parsed :title)))
      (is (nil? (get parsed :deprecated)))
      (is (= 1 (count (keys parsed)))))))

(deftest update-frontmatter-empty-data
  (testing "empty data yields empty frontmatter"
    (let [fm "title: Original"
          result (core/update-frontmatter fm {})]
      (is (= "" result)))))

;;; ---------------------------------------------------------------------------
;;; set-*
;;; ---------------------------------------------------------------------------

(deftest set-source-replaces-doc
  (testing "set-source replaces document with new source"
    (let [doc "Old body."
          doc2 (core/set-source doc "---\nnew: fm\n---\nNew body.")]
      (is (= "new: fm" (core/get-frontmatter doc2)))
      (is (= "New body." (core/get-body doc2)))
      (is (= "---\nnew: fm\n---\nNew body." doc2)))))

(deftest set-frontmatter-updates-source
  (testing "set-frontmatter recomputes source"
    (let [doc "Just body."
          doc2 (core/set-frontmatter doc "title: Added")]
      (is (= "title: Added" (core/get-frontmatter doc2)))
      (is (= "Just body." (core/get-body doc2)))
      (is (= "---\ntitle: Added\n---\nJust body." doc2)))))

(deftest set-frontmatter-nil-removes
  (testing "set-frontmatter with nil or blank removes frontmatter"
    (let [doc "---\nx: 1\n---\nBody"]
      (is (= "Body" (core/get-body (core/set-frontmatter doc nil))))
      (is (= "Body" (core/get-body (core/set-frontmatter doc ""))))
      (is (nil? (core/get-frontmatter (core/set-frontmatter doc nil))))
      (is (= "Body" (core/set-frontmatter doc nil))))))

(deftest set-body-updates-source
  (testing "set-body recomputes source"
    (let [doc "---\ntitle: X\n---\nOld body."
          doc2 (core/set-body doc "New body.")]
      (is (= "title: X" (core/get-frontmatter doc2)))
      (is (= "New body." (core/get-body doc2)))
      (is (= "---\ntitle: X\n---\nNew body." doc2)))))

;;; ---------------------------------------------------------------------------
;;; Repository and file I/O
;;; ---------------------------------------------------------------------------

(deftest read-doc-and-write-doc
  (testing "write-doc and read-doc round-trip"
    (let [tmp-dir (System/getProperty "java.io.tmpdir")
          repo {:root (str tmp-dir "/knapper-test-" (System/currentTimeMillis))}
          path "notes/hello.md"
          source "# Hello\n\nWorld."]
      (try
        (let [written (core/write-doc repo path source)
              read-back (core/read-doc repo path)]
          (is (= path (:path written)))
          (is (= source (:source written)))
          (is (= path (:path read-back)))
          (is (= source (:source read-back))))
        (finally
          (clojure.java.io/delete-file (clojure.java.io/file (:root repo) path) :silently)
          (.delete (clojure.java.io/file (:root repo) "notes")))))))

(deftest read-doc-missing-file
  (testing "read-doc returns nil for non-existent file"
    (let [repo {:root (System/getProperty "java.io.tmpdir")}]
      (is (nil? (core/read-doc repo "does-not-exist-12345.md"))))))

;;; ---------------------------------------------------------------------------
;;; Inter-document markdown links
;;; ---------------------------------------------------------------------------

(deftest serialize-link-default
  (testing "serialize-link uses angle brackets by default for href"
    (is (= "[hey](<../something like/this.md>)" (core/serialize-link {"text" "hey" "href" "../something like/this.md"})))))

(deftest serialize-link-urlencoded
  (testing "serialize-link without angle brackets when urlencoded is true"
    (is (= "[hey](../something%20like/this.md)" (core/serialize-link {"text" "hey" "href" "../something%20like/this.md" "urlencoded" true})))))

(deftest parse-link-angle-brackets
  (testing "parse-link extracts text and href from angle-bracket form (no urlencoded)"
    (let [link (core/parse-link "[hey](<../something like/this.md>)")]
      (is (= "hey" (get link "text")))
      (is (= "../something like/this.md" (get link "href")))
      (is (nil? (get link "urlencoded"))))))

(deftest parse-link-plain
  (testing "parse-link extracts text and href from plain form, includes urlencoded true"
    (let [link (core/parse-link "[link text](./path/to/file.md)")]
      (is (= "link text" (get link "text")))
      (is (= "./path/to/file.md" (get link "href")))
      (is (= true (get link "urlencoded"))))))

(deftest parse-link-with-title
  (testing "parse-link strips optional title"
    (let [link (core/parse-link "[x](url \"title here\")")]
      (is (= "x" (get link "text")))
      (is (= "url" (get link "href"))))))

(deftest serialize-link-parse-link-roundtrip
  (testing "serialize-link and parse-link round-trip (angle-bracket form)"
    (let [original {"text" "hey" "href" "../something like/this.md"}
          built (core/serialize-link original)
          parsed (core/parse-link built)]
      (is (= (get original "text") (get parsed "text")))
      (is (= (get original "href") (get parsed "href"))))))

(deftest serialize-link-parse-link-roundtrip-urlencoded
  (testing "serialize-link and parse-link round-trip (urlencoded form)"
    (let [original {"text" "link" "href" "./file.md" "urlencoded" true}
          built (core/serialize-link original)
          parsed (core/parse-link built)]
      (is (= "[link](./file.md)" built))
      (is (= "link" (get parsed "text")))
      (is (= "./file.md" (get parsed "href")))
      (is (= true (get parsed "urlencoded"))))))

;;; ---------------------------------------------------------------------------
;;; get-title
;;; ---------------------------------------------------------------------------

(deftest get-title-from-frontmatter
  (testing "title from frontmatter property"
    (let [doc "---\ntitle: My Title\n---\n# Heading\n\nBody."
          result (core/get-title doc "notes/file.md")]
      (is (= "My Title" (get result "text")))
      (is (= "frontmatter" (get result "type"))))))

(deftest get-title-from-heading
  (testing "title from first heading when no frontmatter title"
    (let [doc "---\ntags: [a]\n---\n## Second Level\n\nBody."
          result (core/get-title doc "notes/file.md")]
      (is (= "Second Level" (get result "text")))
      (is (= "heading" (get result "type"))))))

(deftest get-title-from-filename
  (testing "title from filename when no frontmatter title or headings"
    (let [doc "Just some text.\n\nNo headings here."
          result (core/get-title doc "notes/my-note.md")]
      (is (= "my-note" (get result "text")))
      (is (= "filename" (get result "type"))))))

(deftest get-title-heading-over-filename
  (testing "heading is preferred over filename"
    (let [doc "# The Real Title\n\nBody."
          result (core/get-title doc "fallback.md")]
      (is (= "The Real Title" (get result "text")))
      (is (= "heading" (get result "type"))))))

(deftest get-title-nil-path-no-heading
  (testing "returns nil when no title, no heading, and no path"
    (let [doc "Just text."
          result (core/get-title doc nil)]
      (is (nil? result)))))

;;; ---------------------------------------------------------------------------
;;; build-link
;;; ---------------------------------------------------------------------------

(deftest build-link-same-directory
  (testing "link between docs in the same directory"
    (let [src {:path "notes/a.md" :source "# A"}
          tgt {:path "notes/b.md" :source "---\ntitle: B Title\n---\nBody."}
          link (core/build-link src tgt)]
      (is (= "B Title" (get link "text")))
      (is (= "b.md" (get link "href")))
      (is (nil? (get link "urlencoded"))))))

(deftest build-link-different-directory
  (testing "link from one directory to another"
    (let [src {:path "notes/sub/a.md" :source "# A"}
          tgt {:path "other/b.md" :source "# Target Heading\n\nBody."}
          link (core/build-link src tgt)]
      (is (= "Target Heading" (get link "text")))
      (is (= "../../other/b.md" (get link "href"))))))

(deftest build-link-title-from-filename
  (testing "link text falls back to filename when no title or heading"
    (let [src {:path "a.md" :source ""}
          tgt {:path "folder/my-note.md" :source "Just text."}
          link (core/build-link src tgt)]
      (is (= "my-note" (get link "text")))
      (is (= "folder/my-note.md" (get link "href"))))))

(deftest build-link-serialize-roundtrip
  (testing "build-link produces a link map that serialize-link renders with angle brackets"
    (let [src {:path "notes/a.md" :source ""}
          tgt {:path "notes/b.md" :source "# Hello"}
          link (core/build-link src tgt)
          md (core/serialize-link link)]
      (is (= "[Hello](<b.md>)" md)))))
