;; Copyright (C) 2026 Tom Waddington
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; test-diff.scm - unified-diff parser and partial-hunk patch builder
;;;
;;; Run in file mode from the repo root: steel tests/test-diff.scm
;;; Requires the steel-test package in ~/.steel/cogs.

(require "steel-test/test.scm")
(require "../src/model.scm")
(require "../src/diff.scm")

(define DIFF
  (string-append
    "diff --git a/foo b/foo\n"
    "index 000..fb1 100644\n"
    "--- a/foo\n"
    "+++ b/foo\n"
    "@@ -1,3 +1,4 @@ heading\n"
    " ctx\n"
    "-gone\n"
    "+added\n"
    "+more\n"
    " tail\n"))
(define HS (parse-unified-diff DIFF))

(deftest unified-diff
  (is (= 1 (length HS)))
  (is (= (cons 1 3) (hunk-old-range (car HS))))
  (is (= (cons 1 4) (hunk-new-range (car HS))))
  (is (= 5 (length (hunk-lines (car HS)))))
  (is (= 'context (diff-line-kind (car (hunk-lines (car HS))))))
  (testing "deletion line strips its marker"
    (is (= "gone" (diff-line-text (list-ref (hunk-lines (car HS)) 1))))))

(define HDR-DEFAULT (parse-hunk-header "@@ -5 +6,2 @@"))

(deftest hunk-header
  (testing "absent count defaults to 1"
    (is (= (cons 5 1) (hash-ref HDR-DEFAULT 'old-range))))
  (is (= (cons 6 2) (hash-ref HDR-DEFAULT 'new-range))))

(define RENAME-DIFF
  (string-append
    "diff --git a/old.png b/new.png\n"
    "similarity index 100%\n"
    "rename from old.png\n"
    "rename to new.png\n"
    "Binary files a/old.png and b/new.png differ\n"))
(define RF (parse-diff-flags RENAME-DIFF))

(deftest diff-flags
  (is (= #t (hash-ref RF 'rename?)))
  (is (= "old.png" (hash-ref RF 'orig-path)))
  (is (= #t (hash-ref RF 'binary?))))

;;; Multi-file streams ;;;

(define MULTI
  (string-append
    "diff --git a/one.txt b/one.txt\n"
    "index aaa..bbb 100644\n"
    "--- a/one.txt\n"
    "+++ b/one.txt\n"
    "@@ -1,2 +1,2 @@\n"
    "-old\n"
    "+new\n"
    " keep\n"
    "diff --git a/two.txt b/two.txt\n"
    "new file mode 100644\n"
    "index 000..ccc\n"
    "--- /dev/null\n"
    "+++ b/two.txt\n"
    "@@ -0,0 +1,1 @@\n"
    "+fresh\n"
    "diff --git a/three.txt b/three.txt\n"
    "deleted file mode 100644\n"
    "index ddd..000\n"
    "--- a/three.txt\n"
    "+++ /dev/null\n"
    "@@ -1,1 +0,0 @@\n"
    "-was here\n"))
(define MF (parse-diff-files MULTI))

(deftest multi-file-diff
  (is (= 3 (length MF)) "one entry per file")
  (testing "paths come from the +++ marker, without its b/ prefix"
    (is (= "one.txt" (hash-ref (list-ref MF 0) 'path)))
    (is (= "two.txt" (hash-ref (list-ref MF 1) 'path))))
  (testing "a deletion falls back to the --- marker"
    (is (= "three.txt" (hash-ref (list-ref MF 2) 'path))))
  (testing "status codes"
    (is (= 'modified (hash-ref (list-ref MF 0) 'status-code)))
    (is (= 'added (hash-ref (list-ref MF 1) 'status-code)))
    (is (= 'deleted (hash-ref (list-ref MF 2) 'status-code))))
  (testing "hunks stay with their file"
    (is (= 1 (length (hash-ref (list-ref MF 0) 'hunks))))
    (is (= 3 (length (hunk-lines (car (hash-ref (list-ref MF 0) 'hunks))))))
    (is (= 1 (length (hunk-lines (car (hash-ref (list-ref MF 2) 'hunks))))))))

;; A "-- x" line deleted from a file renders as "--- x" in the body. The path
;; scan must stop at the first @@ or it reads that as the pre-image marker.
(define MARKER-TRAP
  (string-append
    "diff --git a/list.md b/list.md\n"
    "--- a/list.md\n"
    "+++ b/list.md\n"
    "@@ -1,2 +1,2 @@\n"
    "--- a/decoy.md\n"
    "+++ b/decoy.md\n"))

(deftest body-lines-are-not-headers
  (is (= "list.md" (hash-ref (car (parse-diff-files MARKER-TRAP)) 'path))))

(define RENAME-ONLY
  (string-append
    "diff --git a/old.png b/new.png\n"
    "similarity index 100%\n"
    "rename from old.png\n"
    "rename to new.png\n"))
(define COPY-ONLY
  (string-append
    "diff --git a/src.txt b/dup.txt\n"
    "similarity index 100%\n"
    "copy from src.txt\n"
    "copy to dup.txt\n"))
(define BINARY
  (string-append
    "diff --git a/logo.png b/logo.png\n"
    "index aaa..bbb 100644\n"
    "Binary files a/logo.png and b/logo.png differ\n"))
(define QUOTED
  (string-append
    "diff --git \"a/od\\303\\251 to joy.txt\" \"b/od\\303\\251 to joy.txt\"\n"
    "--- \"a/spaced\\tname.txt\"\n"
    "+++ \"b/spaced\\tname.txt\"\n"
    "@@ -1 +1 @@\n"
    "-a\n"
    "+b\n"))

(deftest multi-file-metadata
  (testing "a pure rename has no markers, so the path is the rename target"
    (let ([e (car (parse-diff-files RENAME-ONLY))])
      (is (= "new.png" (hash-ref e 'path)))
      (is (= "old.png" (hash-ref e 'orig-path)))
      (is (= 'renamed (hash-ref e 'status-code)))
      (is (= '() (hash-ref e 'hunks)))))
  (testing "a copy is distinguished from a rename"
    (let ([e (car (parse-diff-files COPY-ONLY))])
      (is (= "dup.txt" (hash-ref e 'path)))
      (is (= 'copied (hash-ref e 'status-code)))))
  (testing "a binary file keeps its flag and has no hunks"
    (let ([e (car (parse-diff-files BINARY))])
      (is (= "logo.png" (hash-ref e 'path)))
      (is (= #t (hash-ref (hash-ref e 'flags) 'binary?)))
      (is (= '() (hash-ref e 'hunks)))))
  (testing "a quoted path is unquoted and unescaped"
    (is (= "spaced\tname.txt" (hash-ref (car (parse-diff-files QUOTED)) 'path)))))

(deftest multi-file-edges
  (testing "empty input"
    (is (= '() (parse-diff-files ""))))
  (testing "a stream with no diff --git header is one file"
    (let ([es (parse-diff-files "--- a/x\n+++ b/x\n@@ -1 +1 @@\n-a\n+b\n")])
      (is (= 1 (length es)))
      (is (= "x" (hash-ref (car es) 'path)))))
  (testing "the single-file parser still ignores file attribution"
    (is (= 3 (length (parse-unified-diff MULTI))) "one hunk per file, unattributed")))

;; DIFF's hunk body is: 0:ctx 1:-gone 2:+added 3:+more 4:tail. Selecting the
;; deletion and the first addition (body indices 1 and 2) exercises both the
;; forward rule (drop unselected +, unselected - to context) and the reverse
;; rule (drop unselected -, unselected + to context).
(define (sel? hi bi) (and (= hi 0) (or (= bi 1) (= bi 2))))
(define PB-HEADERS (diff-header-lines DIFF))

(deftest partial-hunk-patch
  (is (= 4 (length PB-HEADERS)))
  (testing "forward patch"
    (is (= (string-append
            "diff --git a/foo b/foo\n"
            "index 000..fb1 100644\n"
            "--- a/foo\n"
            "+++ b/foo\n"
            "@@ -1,3 +1,3 @@\n"
            " ctx\n"
            "-gone\n"
            "+added\n"
            " tail\n")
         (build-apply-patch PB-HEADERS HS sel? 'forward))))
  (testing "reverse patch turns the unselected + into context"
    (is (= (string-append
            "diff --git a/foo b/foo\n"
            "index 000..fb1 100644\n"
            "--- a/foo\n"
            "+++ b/foo\n"
            "@@ -1,4 +1,4 @@\n"
            " ctx\n"
            "-gone\n"
            "+added\n"
            " more\n"
            " tail\n")
         (build-apply-patch PB-HEADERS HS sel? 'reverse))))
  (testing "default mode is forward"
    (is (= (build-apply-patch PB-HEADERS HS sel? 'forward)
         (build-apply-patch PB-HEADERS HS sel?))))
  (testing "no selection yields #f"
    (is (= #f (build-apply-patch PB-HEADERS HS (lambda (hi bi) #f))))))

(run-tests!)
