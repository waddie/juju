;; Copyright (C) 2026 Tom Waddington
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; test-operand.scm - selection to operands (resolve-revs, resolve-operands)
;;;
;;; Run in file mode from the repo root: steel tests/test-operand.scm
;;; Requires the steel-test package in ~/.steel/cogs.

(require "steel-test/test.scm")
(require "../src/model.scm")
(require "../src/view-rows.scm")
(require "../src/operand.scm")

(define RV-STATUS
  (make-status (list (cons "Head" "main"))
    (list
      (make-section "recent" "Recent commits" 'recent
        (list (make-commit-record "abc123" "abc" "me" "now" "first" '())
          (make-commit-record "def456" "def" "me" "now" "second" '()))
        #f))))
;; rows: 0 header, 1 blank, 2 section, 3 commit, 4 commit, 5 blank.
(define RV-ROWS (build-rows RV-STATUS (make-fold-state) (hash)))
(define RV1 (resolve-revs RV-ROWS '(3)))

(deftest commit-rev-resolution
  (testing "single commit row"
    (is (= 1 (length RV1)))
    (is (= "abc123" (hash-ref (car RV1) 'rev)))
    (is (= 'recent (hash-ref (car RV1) 'kind))))
  (testing "a section row resolves to all its commits"
    (is (= 2 (length (resolve-revs RV-ROWS '(2))))))
  (testing "section plus one of its commits dedupes"
    (is (= 2 (length (resolve-revs RV-ROWS '(2 3))))))
  (testing "a non-commit row resolves to nothing"
    (is (= '() (resolve-revs RV-ROWS '(0))))))

;;; File operands, unified and side-by-side ;;;

(define OP-STATUS
  (make-status (list (cons "Head" "main"))
    (list
      (make-section "unstaged" "Unstaged changes" 'unstaged
        (list (make-file-item "a.txt" 'modified))
        #f))))
(define OP-FOLD (make-fold-state))
(set-fold-file-expanded! OP-FOLD 'unstaged "a.txt" #t)
;; " keep / -gone / +here": body indices 0, 1, 2.
(define OP-HUNK
  (make-hunk "@@ -1,2 +1,2 @@" (cons 1 2) (cons 1 2)
    (list (make-diff-line 'context "keep")
      (make-diff-line 'del "gone")
      (make-diff-line 'add "here"))))
(define OP-CACHE (hash (diff-cache-key 'unstaged "a.txt") (list OP-HUNK)))

;; rows: 0 header, 1 blank, 2 section, 3 file, 4 @@, then the diff body.
(define UNIFIED-ROWS (build-rows OP-STATUS OP-FOLD OP-CACHE))
(define SPLIT-ROWS (build-rows OP-STATUS OP-FOLD OP-CACHE 'split))

;; The lines map of the single spec a selection resolves to.
(define (lines-of specs) (hash-ref (car specs) 'lines))

(deftest unified-line-operands
  (testing "one diff line is one selected patch line"
    ;; row 6 is the deletion (5 is the "keep" context line).
    (is (= 'lines (hash-ref (car (resolve-operands UNIFIED-ROWS '(6))) 'scope)))
    (is (= (hash 0 (hash 1 #t)) (lines-of (resolve-operands UNIFIED-ROWS '(6))))))
  (testing "a context line contributes nothing"
    (is (= '() (resolve-operands UNIFIED-ROWS '(5))))))

(deftest split-line-operands
  ;; row 5 is the context row, row 6 pairs the deletion with the addition.
  (testing "a change row selects both of its patch lines"
    (is (= 'lines (hash-ref (car (resolve-operands SPLIT-ROWS '(6))) 'scope)))
    (is (= (hash 0 (hash 1 #t 2 #t)) (lines-of (resolve-operands SPLIT-ROWS '(6))))))
  (testing "a context row contributes nothing"
    (is (= '() (resolve-operands SPLIT-ROWS '(5)))))
  (testing "the file row still wins over a line selection under it"
    (let ([specs (resolve-operands SPLIT-ROWS '(3 6))])
      (is (= 1 (length specs)))
      (is (= 'file (hash-ref (car specs) 'scope)))))
  (testing "the spec is attributed like any other"
    (let ([spec (car (resolve-operands SPLIT-ROWS '(6)))])
      (is (= "a.txt" (hash-ref spec 'path)))
      (is (= 'unstaged (hash-ref spec 'section-kind)))
      (is (= 'modified (hash-ref spec 'status-code))))))

(run-tests!)
