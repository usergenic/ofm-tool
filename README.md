# Obsidian Flavored Markdown Tool (ofm-tool)

## About

Utility classes and functions for manipulating Obsidian-flavored Markdown (OFM) files.

Written in Clojure.

## Setup

Requires [Babashka](https://babashka.org/) (bb). No JVM or Clojure install needed. The first time you run `bb test`, bb will download the cognitect test-runner dependency.

## Usage

Run tests with [clojure.test](https://clojure.org/api/clojure.test):

```bash
bb test
```

Run a single test by var:

```bash
bb test --vars ofm-tool.core-test/hello-test
```

## Commands

```bash
bb find . --frontmatter '(= (:status %) "pending")'
```

## License

I don't know yet.
