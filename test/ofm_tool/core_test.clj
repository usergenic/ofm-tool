(ns ofm-tool.core-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [ofm-tool.core :as core]))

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

(deftest get-sections-have-spans
  (testing "sections include span with line positions"
    (let [doc "# First\n\nBody one.\n\n# Second\n\nBody two."
          sections (core/get-sections doc)]
      (is (= 2 (count sections)))
      (let [s1 (:span (first sections))
            s2 (:span (second sections))]
        (is (= 1 (get s1 "start-line")))
        (is (= 1 (get s1 "start-column")))
        (is (= 5 (get s2 "start-line")))))))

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
;;; get-tags / get-tags-from-body
;;; ---------------------------------------------------------------------------

(deftest get-tags-from-body-basic
  (testing "inline tags in body yield tag maps with spans"
    (let [body "See #foo and #bar/baz here."
          tags (core/get-tags-from-body body)
          t1 (first tags)
          t2 (second tags)]
      (is (= 2 (count tags)))
      (is (= "foo" (get t1 "tag")))
      (is (= "bar/baz" (get t2 "tag")))
      (is (= 1 (get (get t1 "span") "start-line")))
      (is (<= 1 (get (get t1 "span") "start-column"))))))

(deftest get-tags-from-body-multiple-lines
  (testing "tags across multiple lines include correct line numbers"
    (let [body "First line #one\nSecond #two\nThird line"
          tags (core/get-tags-from-body body)]
      (is (= 2 (count tags)))
      (is (= "one" (get (first tags) "tag")))
      (is (= "two" (get (second tags) "tag")))
      (is (= 1 (get (get (first tags) "span") "start-line")))
      (is (= 2 (get (get (second tags) "span") "start-line"))))))

(deftest get-tags-from-body-none
  (testing "no tags when body has no #tokens"
    (is (= [] (core/get-tags-from-body "Just plain text with # but not a tag.")))))

(deftest get-tags-frontmatter-only
  (testing "get-tags uses tags key from frontmatter when present"
    (let [doc "---\ntags: [a, b, c]\n---\n\nBody with no tags."
          tags (core/get-tags doc)]
      (is (= ["a" "b" "c"] tags))))
  (testing "non-seq tags value is treated as single tag"
    (let [doc "---\ntags: single\n---\n\nBody."
          tags (core/get-tags doc)]
      (is (= ["single"] tags)))))

(deftest get-tags-body-only
  (testing "get-tags returns inline tags when no frontmatter tags"
    (let [doc "# Heading\n\nSee #foo and #bar."
          tags (core/get-tags doc)]
      (is (= ["foo" "bar"] tags)))))

(deftest get-tags-frontmatter-and-body
  (testing "get-tags concatenates frontmatter tags and body tags"
    (let [doc "---\ntags: [a, b]\n---\n\nBody with #c and #d."
          tags (core/get-tags doc)]
      (is (= ["a" "b" "c" "d"] tags)))))

;;; ---------------------------------------------------------------------------
;;; resolve-wikilink
;;; ---------------------------------------------------------------------------

(deftest resolve-wikilink-basename
  (testing "resolves wikilink by note name to unique basename match"
    (let [paths ["notes/a.md" "notes/b.md" "other/c.md"]
          src   "notes/x.md"]
      (is (= "notes/b.md" (core/resolve-wikilink paths src "[[b]]")))
      (is (= "notes/a.md" (core/resolve-wikilink paths src "[[a|Alias]]")))))

  (testing "when multiple matches, prefers same directory as source"
    (let [paths ["notes/a.md" "other/a.md"]
          src   "notes/x.md"]
      (is (= "notes/a.md" (core/resolve-wikilink paths src "[[a]]")))))

  (testing "returns nil when no match"
    (let [paths ["notes/a.md"]
          src   "notes/x.md"]
      (is (nil? (core/resolve-wikilink paths src "[[missing]]"))))))

(deftest resolve-wikilink-path-like
  (testing "path-like wikilink is treated as relative path from source directory"
    (let [paths ["notes/projects/a.md" "notes/x.md"]
          src   "notes/index.md"]
      (is (= "notes/projects/a.md"
             (core/resolve-wikilink paths src "[[projects/a]]")))
      ;; with explicit extension
      (is (= "notes/projects/a.md"
             (core/resolve-wikilink paths src "[[projects/a.md]]"))))))

;;; ---------------------------------------------------------------------------
;;; get-data
;;; ---------------------------------------------------------------------------

(deftest get-data-frontmatter-only
  (testing "source with only frontmatter returns frontmatter data with string keys"
    (let [source "---\ntitle: My Note\nauthor: Alice\n---\n\n# Body"
          data (core/get-data source)]
      (is (= "My Note" (get data "title")))
      (is (= "Alice" (get data "author"))))))

(deftest get-data-inline-fields-only
  (testing "source with only inline fields returns field data"
    (let [source "title:: Doc Title\nauthor:: Bob"
          data (core/get-data source)]
      (is (= "Doc Title" (get data "title")))
      (is (= "Bob" (get data "author"))))))

(deftest get-data-merge-same-key-list
  (testing "same key in frontmatter and inline field becomes list (frontmatter first)"
    (let [source "---\ntitle: From YAML\n---\n\n# Doc\ntitle:: From inline"
          data (core/get-data source)]
      (is (= ["From YAML" "From inline"] (get data "title"))))
  (testing "same key in multiple inline fields becomes list"
    (let [source "tag:: a\ntag:: b\ntag:: c"
          data (core/get-data source)]
      (is (= ["a" "b" "c"] (get data "tag")))))))

(deftest get-data-merge-mixed
  (testing "single-value keys stay single; duplicate keys become lists"
    (let [source "---\ntitle: One\nauthor: Alice\n---\n\ntitle:: Two\nbody text"
          data (core/get-data source)]
      (is (= ["One" "Two"] (get data "title")))
      (is (= "Alice" (get data "author"))))))

(deftest get-data-empty
  (testing "source with no frontmatter and no inline fields returns empty map"
    (is (= {} (core/get-data "# Just a heading\n\nParagraph.")))))

;;; ---------------------------------------------------------------------------
;;; select (JMESPath)
;;; ---------------------------------------------------------------------------

(deftest select-identity-and-field
  (testing "select returns lazy seq of query results per document"
    (let [docs [{"path" "a.md" "data" {"title" "Doc A"} "body" "Body A" "frontmatter" nil "tasks" []}
                 {"path" "b.md" "data" {"title" "Doc B"} "body" "Body B" "frontmatter" nil "tasks" []}]]
      (is (= ["a.md" "b.md"] (vec (core/select "path" docs))))
      (is (= ["Doc A" "Doc B"] (vec (core/select "data.title" docs)))))))

(deftest select-accepts-keyword-keys
  (testing "select normalizes keyword keys on document maps"
    (let [docs [{:path "x.md" :data {:title "X"} :body "" :frontmatter nil :tasks []}]]
      (is (= ["x.md"] (vec (core/select "path" docs))))
      (is (= ["X"] (vec (core/select "data.title" docs)))))))

(deftest select-bracket-index
  (testing "select supports bracket index notation"
    (let [docs [{"path" "t.md" "data" {} "body" "" "frontmatter" nil
                 "tasks" [{"body" "First"} {"body" "Second"}]}]]
      (is (= "First" (first (core/select "tasks[0].body" docs))))
      (is (= "Second" (first (core/select "tasks[1].body" docs)))))))

(deftest select-wildcard
  (testing "select supports [*] wildcard projection"
    (let [docs [{"path" "t.md" "data" {} "body" "" "frontmatter" nil
                 "tasks" [{"body" "A"} {"body" "B"}]}]]
      (is (= [["A" "B"]] (vec (core/select "tasks[*].body" docs)))))))

(deftest select-lazy
  (testing "select returns lazy seq"
    (let [docs (map (fn [i] {"path" (str i ".md") "data" {} "body" "" "frontmatter" nil "tasks" []})
                    (range 3))]
      (is (seq? (core/select "path" docs)))
      (is (= "0.md" (first (core/select "path" docs)))))))

(deftest select-combine-path-and-title
  (testing "combine two select results to get a seq of maps with path and data.title"
    (let [docs [{"path" "a.md" "data" {"title" "Doc A"} "body" "" "frontmatter" nil "tasks" []}
                 {"path" "b.md" "data" {"title" "Doc B"} "body" "" "frontmatter" nil "tasks" []}]]
      (is (= [{"path" "a.md" "title" "Doc A"}
              {"path" "b.md" "title" "Doc B"}]
             (map (fn [path title] {"path" path "title" title})
                  (core/select "path" docs)
                  (core/select "data.title" docs)))))))

(deftest select-multiselect-hash
  (testing "single query can build a map with multi-select hash {key: expr, ...}"
    (let [docs [{"path" "a.md" "data" {"title" "Doc A"} "body" "" "frontmatter" nil "tasks" []}
                 {"path" "b.md" "data" {"title" "Doc B"} "body" "" "frontmatter" nil "tasks" []}]]
      (is (= [{"path" "a.md" "title" "Doc A"}
              {"path" "b.md" "title" "Doc B"}]
             (vec (core/select "{path: path, title: data.title}" docs)))))))

(deftest select-multiselect-hash-nested
  (testing "multi-select hash can nest: {path: path, name: {first: data.firstname, last: data.lastname}}"
    (let [docs [{"path" "a.md" "data" {"firstname" "Alice" "lastname" "Ames"} "body" "" "frontmatter" nil "tasks" []}
                 {"path" "b.md" "data" {"firstname" "Bob" "lastname" "Brown"} "body" "" "frontmatter" nil "tasks" []}]]
      (is (= [{"path" "a.md" "name" {"first" "Alice" "last" "Ames"}}
              {"path" "b.md" "name" {"first" "Bob" "last" "Brown"}}]
             (vec (core/select "{path: path, name: {first: data.firstname, last: data.lastname}}" docs)))))))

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
;;; File I/O
;;; ---------------------------------------------------------------------------

(deftest read-doc-and-write-doc
  (testing "write-doc and read-doc round-trip"
    (let [tmp-dir (System/getProperty "java.io.tmpdir")
          root (str tmp-dir "/ofm-tool-test-" (System/currentTimeMillis))
          path (str root "/notes/hello.md")
          source "# Hello\n\nWorld."]
      (try
        (let [written (core/write-doc path source)
              read-back (core/read-doc path)]
          (is (str/ends-with? (:path written) "notes/hello.md"))
          (is (= source (:source written)))
          (is (str/ends-with? (:path read-back) "notes/hello.md"))
          (is (= source (:source read-back))))
        (finally
          (clojure.java.io/delete-file (clojure.java.io/file path) :silently)
          (.delete (clojure.java.io/file (str root "/notes"))))))))

(deftest read-doc-missing-file
  (testing "read-doc returns nil for non-existent file"
    (is (nil? (core/read-doc (str (System/getProperty "java.io.tmpdir") "/does-not-exist-12345.md"))))))

(deftest load-docs-default
  (testing "load-docs returns lazy seq of doc maps for **/*.md by default"
    (let [tmp-dir (System/getProperty "java.io.tmpdir")
          root (str tmp-dir "/ofm-tool-load-docs-" (System/currentTimeMillis))]
      (try
        (.mkdirs (clojure.java.io/file root "a"))
        (.mkdirs (clojure.java.io/file root "a" "b"))
        (core/write-doc (str root "/a/one.md") "# One")
        (core/write-doc (str root "/a/b/two.md") "# Two")
        (core/write-doc (str root "/root.md") "# Root")
        (spit (clojure.java.io/file root "ignore.txt") "not md")
        (let [docs (core/load-docs root)
              paths (mapv :path docs)
              sources (mapv :source docs)]
          (is (= 3 (count paths)))
          (is (some #(str/ends-with? % "a/one.md") paths))
          (is (some #(str/ends-with? % "a/b/two.md") paths))
          (is (some #(str/ends-with? % "root.md") paths))
          (is (some #(= % "# One") sources))
          (is (some #(= % "# Two") sources))
          (is (some #(= % "# Root") sources)))
        (finally
          (doseq [p ["a/b/two.md" "a/one.md" "root.md" "ignore.txt"]]
            (clojure.java.io/delete-file (clojure.java.io/file root p) :silently))
          (.delete (clojure.java.io/file root "a" "b"))
          (.delete (clojure.java.io/file root "a"))
          (.delete (clojure.java.io/file root)))))))

(deftest load-docs-with-exclude
  (testing "load-docs excludes paths matching exclude-globs"
    (let [tmp-dir (System/getProperty "java.io.tmpdir")
          root (str tmp-dir "/ofm-tool-load-docs-exclude-" (System/currentTimeMillis))]
      (try
        (.mkdirs (clojure.java.io/file root "drafts"))
        (core/write-doc (str root "/drafts/skip.md") "draft")
        (core/write-doc (str root "/drafts/keep.md") "keep")
        (core/write-doc (str root "/published.md") "pub")
        (let [docs (core/load-docs root {:exclude-globs ["drafts/**"]})
              paths (mapv :path docs)]
          (is (= 1 (count paths)))
          (is (str/ends-with? (first paths) "published.md")))
        (finally
          (doseq [p ["drafts/skip.md" "drafts/keep.md" "published.md"]]
            (clojure.java.io/delete-file (clojure.java.io/file root p) :silently))
          (.delete (clojure.java.io/file root "drafts"))
          (.delete (clojure.java.io/file root)))))))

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

;;; ---------------------------------------------------------------------------
;;; get-codeblocks
;;; ---------------------------------------------------------------------------

(deftest get-codeblocks-basic
  (testing "extracts a single code block with pragma and span"
    (let [doc "Some text.\n\n```clojure\n(println \"hi\")\n```\n\nMore text."
          blocks (core/get-codeblocks doc)
          span (get (first blocks) "span")]
      (is (= 1 (count blocks)))
      (is (= "clojure" (get (first blocks) "pragma")))
      (is (= "(println \"hi\")" (get (first blocks) "text")))
      (is (= 3 (get span "start-line")))
      (is (= 1 (get span "start-column")))
      (is (= 5 (get span "end-line")))
      (is (= 3 (get span "end-column"))))))

(deftest get-codeblocks-no-pragma
  (testing "code block with no pragma returns empty string"
    (let [doc "```\nplain code\n```"
          blocks (core/get-codeblocks doc)
          span (get (first blocks) "span")]
      (is (= 1 (count blocks)))
      (is (= "" (get (first blocks) "pragma")))
      (is (= "plain code" (get (first blocks) "text")))
      (is (= 1 (get span "start-line")))
      (is (= 3 (get span "end-line"))))))

(deftest get-codeblocks-multiple
  (testing "extracts multiple code blocks with correct spans"
    (let [doc "```js\nlet x = 1;\n```\n\nText between.\n\n```python\nprint('hi')\n```"
          blocks (core/get-codeblocks doc)]
      (is (= 2 (count blocks)))
      (is (= "js" (get (first blocks) "pragma")))
      (is (= "python" (get (second blocks) "pragma")))
      (is (= 1 (get (get (first blocks) "span") "start-line")))
      (is (= 3 (get (get (first blocks) "span") "end-line")))
      (is (= 7 (get (get (second blocks) "span") "start-line")))
      (is (= 9 (get (get (second blocks) "span") "end-line"))))))

(deftest get-codeblocks-multiline
  (testing "code block with multiple lines"
    (let [doc "```\nline 1\nline 2\nline 3\n```"
          blocks (core/get-codeblocks doc)]
      (is (= "line 1\nline 2\nline 3" (get (first blocks) "text"))))))

(deftest get-codeblocks-none
  (testing "returns empty list when no code blocks"
    (let [doc "Just plain text.\n\nNo code here."]
      (is (= [] (core/get-codeblocks doc))))))

;;; ---------------------------------------------------------------------------
;;; get-inline-fields
;;; ---------------------------------------------------------------------------

(deftest get-inline-fields-plain
  (testing "extracts plain inline field with name, value and span"
    (let [body "first name:: Bob"
          props (core/get-inline-fields body)
          p (first props)
          span (get p "span")]
      (is (= 1 (count props)))
      (is (= "first name" (get p "name")))
      (is (= "Bob" (get p "value")))
      (is (= 1 (get span "start-line")))
      (is (= 1 (get span "start-column")))
      (is (= 1 (get span "end-line")))
      (is (= 16 (get span "end-column"))))))

(deftest get-inline-fields-plain-leading-space
  (testing "plain field with leading whitespace"
    (let [body "   key:: value"
          props (core/get-inline-fields body)
          p (first props)]
      (is (= 1 (count props)))
      (is (= "key" (get p "name")))
      (is (= "value" (get p "value"))))))

(deftest get-inline-fields-bracketed
  (testing "extracts bracketed inline field"
    (let [body "Some call him \"[first name:: Bob]\""
          props (core/get-inline-fields body)
          p (first props)
          span (get p "span")]
      (is (= 1 (count props)))
      (is (= "first name" (get p "name")))
      (is (= "Bob" (get p "value")))
      (is (= 1 (get span "start-line")))
      (is (= 16 (get span "start-column")))
      (is (= 33 (get span "end-column"))))))

(deftest get-inline-fields-both-forms
  (testing "extracts both plain and bracketed on different lines"
    (let [body "title:: My Note\n\nParagraph with [author:: Alice] here."
          props (core/get-inline-fields body)]
      (is (= 2 (count props)))
      (is (= "title" (get (first props) "name")))
      (is (= "My Note" (get (first props) "value")))
      (is (= "author" (get (second props) "name")))
      (is (= "Alice" (get (second props) "value")))
      (is (= 1 (get (get (first props) "span") "start-line")))
      (is (= 3 (get (get (second props) "span") "start-line"))))))

(deftest get-inline-fields-none
  (testing "returns empty list when no inline fields"
    (is (= [] (core/get-inline-fields "Just text with no colons here.")))))

(deftest get-inline-fields-bracketed-not-plain
  (testing "line with only [name:: value] is bracketed only, not plain"
    (let [body "[first name:: Bob]"
          props (core/get-inline-fields body)]
      (is (= 1 (count props)))
      (is (= "first name" (get (first props) "name")))
      (is (= "Bob" (get (first props) "value"))))))

(deftest get-inline-fields-skips-task-lines
  (testing "inline fields on task lines are not included in body's get-inline-fields"
    (let [body "title:: Doc Title\n- [ ] Buy milk due:: tomorrow\nauthor:: Alice"
          fields (core/get-inline-fields body)]
      (is (= 2 (count fields)))
      (is (= "title" (get (first fields) "name")))
      (is (= "Doc Title" (get (first fields) "value")))
      (is (= "author" (get (second fields) "name")))
      (is (= "Alice" (get (second fields) "value")))
      (is (nil? (some #(= "Buy milk due" (get % "name")) fields))))))

;;; ---------------------------------------------------------------------------
;;; get-tasks
;;; ---------------------------------------------------------------------------

(deftest get-tasks-unchecked
  (testing "extracts unchecked task with body, checked, check-mark and span"
    (let [body "- [ ] Pickup milk from the store"
          tasks (core/get-tasks body)
          t (first tasks)
          span (get t "span")]
      (is (= 1 (count tasks)))
      (is (= "Pickup milk from the store" (get t "body")))
      (is (= false (get t "checked")))
      (is (= " " (get t "check-mark")))
      (is (= 1 (get span "start-line")))
      (is (= 1 (get span "start-column")))
      (is (= 1 (get span "end-line")))
      (is (= 32 (get span "end-column"))))))

(deftest get-tasks-checked-x
  (testing "extracts checked task with [x]"
    (let [body "- [x] Done with groceries"
          tasks (core/get-tasks body)
          t (first tasks)]
      (is (= 1 (count tasks)))
      (is (= "Done with groceries" (get t "body")))
      (is (= true (get t "checked")))
      (is (= "x" (get t "check-mark"))))))

(deftest get-tasks-checked-star
  (testing "extracts checked task with [*]"
    (let [body "* [*] Completed"
          tasks (core/get-tasks body)
          t (first tasks)]
      (is (= 1 (count tasks)))
      (is (= "Completed" (get t "body")))
      (is (= true (get t "checked")))
      (is (= "*" (get t "check-mark"))))))

(deftest get-tasks-multiple
  (testing "extracts multiple tasks across lines"
    (let [body "- [ ] First\n- [x] Second\n* [ ] Third"
          tasks (core/get-tasks body)]
      (is (= 3 (count tasks)))
      (is (= "First" (get (first tasks) "body")))
      (is (= "Second" (get (second tasks) "body")))
      (is (= "Third" (get (nth tasks 2) "body")))
      (is (= false (get (first tasks) "checked")))
      (is (= true (get (second tasks) "checked")))
      (is (= 1 (get (get (first tasks) "span") "start-line")))
      (is (= 2 (get (get (second tasks) "span") "start-line")))
      (is (= 3 (get (get (nth tasks 2) "span") "start-line"))))))

(deftest get-tasks-none
  (testing "returns empty list when no tasks"
    (let [body "Just a normal bullet\n- no checkbox here"]
      (is (= [] (core/get-tasks body))))))

(deftest get-tasks-plus-bullet
  (testing "plus bullet is accepted"
    (let [body "+ [ ] Task with plus"
          tasks (core/get-tasks body)
          t (first tasks)]
      (is (= 1 (count tasks)))
      (is (= "Task with plus" (get t "body"))))))

(deftest get-tasks-ignores-markdown-links
  (testing "list items that are markdown links are not treated as tasks"
    (let [body "- [Link](docs/file.md)\n- [ ] Real task"
          tasks (core/get-tasks body)]
      (is (= 1 (count tasks)))
      (is (= "Real task" (get (first tasks) "body"))))))

(deftest get-tasks-inline-fields
  (testing "each task map includes inline-fields from task body"
    (let [body "- [ ] Buy milk due:: tomorrow"
          tasks (core/get-tasks body)
          t (first tasks)
          fields (get t "inline-fields")]
      (is (= 1 (count tasks)))
      (is (vector? fields))
      (is (= 1 (count fields)))
      (is (= "Buy milk due" (get (first fields) "name")))
      (is (= "tomorrow" (get (first fields) "value")))))
  (testing "task with no inline fields has empty inline-fields list"
    (let [body "- [x] Simple task"
          tasks (core/get-tasks body)
          t (first tasks)]
      (is (= [] (get t "inline-fields"))))))

;;; ---------------------------------------------------------------------------
;;; update-span
;;; ---------------------------------------------------------------------------

(deftest update-span-replace-codeblock
  (testing "replace a code block region using its span"
    (let [body "Line one.\n\n```js\nold code\n```\n\nLine last."
          blocks (core/get-codeblocks body)
          span (get (first blocks) "span")
          result (core/update-span span "```js\nnew code\n```" body)]
      (is (= "Line one.\n\n```js\nnew code\n```\n\nLine last." result)))))

(deftest update-span-replace-section
  (testing "replace a section region using its span"
    (let [doc "# A\n\nBody A.\n\n# B\n\nBody B."
          sections (core/get-sections doc)
          span (:span (second sections))
          result (core/update-span span "# B\n\nNew body B." doc)]
      (is (.contains result "Body A."))
      (is (.contains result "New body B."))
      (is (not (.contains result "Body B."))))))

(deftest update-span-whole-body
  (testing "replace the entire body"
    (let [body "Hello world."
          span {"start-line" 1 "start-column" 1 "end-line" 1 "end-column" 12}
          result (core/update-span span "Goodbye." body)]
      (is (= "Goodbye." result)))))

;;; ---------------------------------------------------------------------------
;;; update-section / update-codeblock
;;; ---------------------------------------------------------------------------

(deftest update-section-replaces-section
  (testing "update-section replaces a section by its span"
    (let [doc "# A\n\nBody A.\n\n# B\n\nBody B."
          sections (core/get-sections doc)
          result (core/update-section (first sections) "# A\n\nNew A." doc)]
      (is (.contains result "New A."))
      (is (.contains result "Body B."))
      (is (not (.contains result "Body A."))))))

(deftest update-codeblock-replaces-block
  (testing "update-codeblock replaces a code block by its span"
    (let [body "Before.\n\n```py\nold\n```\n\nAfter."
          blocks (core/get-codeblocks body)
          result (core/update-codeblock (first blocks) "```py\nnew\n```" body)]
      (is (= "Before.\n\n```py\nnew\n```\n\nAfter." result)))))

;;; ---------------------------------------------------------------------------
;;; get-links
;;; ---------------------------------------------------------------------------

(deftest get-links-angle-bracket
  (testing "extracts angle-bracket links with span"
    (let [body "See [foo](<bar/baz.md>) for details."
          links (core/get-links body)]
      (is (= 1 (count links)))
      (is (= "foo" (get (first links) "text")))
      (is (= "bar/baz.md" (get (first links) "href")))
      (is (nil? (get (first links) "urlencoded")))
      (is (= 1 (get (get (first links) "span") "start-line")))
      (is (= 5 (get (get (first links) "span") "start-column"))))))

(deftest get-links-plain
  (testing "extracts plain links with urlencoded true"
    (let [body "[click](http://example.com)"
          links (core/get-links body)]
      (is (= 1 (count links)))
      (is (= "click" (get (first links) "text")))
      (is (= "http://example.com" (get (first links) "href")))
      (is (= true (get (first links) "urlencoded"))))))

(deftest get-links-multiple-per-line
  (testing "finds multiple links on the same line"
    (let [body "[a](x.md) and [b](<y.md>)"
          links (core/get-links body)]
      (is (= 2 (count links)))
      (is (= "a" (get (first links) "text")))
      (is (= "b" (get (second links) "text"))))))

(deftest get-links-multiple-lines
  (testing "finds links across multiple lines"
    (let [body "Line 1 [a](x.md)\nLine 2 [b](y.md)"
          links (core/get-links body)]
      (is (= 2 (count links)))
      (is (= 1 (get (get (first links) "span") "start-line")))
      (is (= 2 (get (get (second links) "span") "start-line"))))))

(deftest get-links-none
  (testing "returns empty list when no links"
    (is (= [] (core/get-links "No links here.")))))

;;; ---------------------------------------------------------------------------
;;; update-link
;;; ---------------------------------------------------------------------------

(deftest update-link-changes-href
  (testing "update-link replaces a link in the body"
    (let [body "See [foo](<old.md>) for info."
          links (core/get-links body)
          updated-link (assoc (first links) "href" "new.md")
          result (core/update-link updated-link body)]
      (is (= "See [foo](<new.md>) for info." result)))))

(deftest update-link-changes-text
  (testing "update-link can change link text"
    (let [body "[old text](file.md)"
          links (core/get-links body)
          updated-link (assoc (first links) "text" "new text")
          result (core/update-link updated-link body)]
      (is (= "[new text](file.md)" result)))))

(deftest update-link-preserves-surrounding
  (testing "update-link preserves text around the link"
    (let [body "Before [a](<x.md>) middle [b](<y.md>) after."
          links (core/get-links body)
          updated (assoc (second links) "href" "z.md")
          result (core/update-link updated body)]
      (is (= "Before [a](<x.md>) middle [b](<z.md>) after." result)))))
