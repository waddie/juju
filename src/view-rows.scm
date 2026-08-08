;; Copyright (C) 2026 Tom Waddington
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; view-rows.scm - flatten a status into displayable rows
;;;
;;; The status view renders a flat list of rows that map 1:1 to screen lines.
;;; Each row carries its display text, a style tag, and the model object it
;;; stands for, so an action (or the cursor) can read exactly which section,
;;; file, or diff line it sits on regardless of folding. This is the spine of
;;; the selection-first model. Pure: no component or process dependencies, so it
;;; is unit-testable on its own.
;;;
;;; `build-rows` takes a display mode. In 'unified (the default, and what the
;;; status view uses) a diff line is one row of text. In 'split it is a span row
;;; instead: line-number and text columns for each side, which the drawing
;;; helpers style separately (see the row contract in ui-utils.hx/draw.scm).
;;; Everything outside the diff body is identical in both modes.

(require "model.scm")
(require "diff-split.scm")
(require "ui-utils.hx/strings.scm")

(provide build-rows
  diff-cache-key
  row-type
  row-tag
  row-text
  row-object
  row-section-kind
  row-selectable?
  row-line
  row-path
  row-status-code
  row-hunk-index
  row-body-line-index
  row-line-refs
  make-row
  ;; navigation and search (pure, over the flat row list)
  section-row-indices
  next-section-index
  prev-section-index
  parent-section-index
  nearest-selectable-index
  search-matches
  ;; projections shared by the overlay views
  blame-rows
  log-rows)

;; A row is a hash. Helpers keep call sites readable.
(define (make-row type tag text object section-kind selectable?)
  (hash 'type type 'tag tag 'text text
    'object
    object
    'section-kind
    section-kind
    'selectable?
    selectable?))

(define (row-type r) (hash-ref r 'type))
(define (row-tag r) (hash-ref r 'tag))
(define (row-text r) (hash-ref r 'text))
(define (row-object r) (hash-ref r 'object))
(define (row-section-kind r) (hash-ref r 'section-kind))
(define (row-selectable? r) (hash-ref r 'selectable?))

;; New-file line number a diff row maps to, or #f for rows without one. Set on
;; diff body rows so visiting a diff line can jump to that line in the file.
(define (row-line r) (if (hash-contains? r 'line) (hash-ref r 'line) #f))

;; The path / status-code of the file a row belongs to. Set on file rows and on
;; diff body rows so operand resolution can group a selection by file without
;; walking the row list. #f on rows that do not stand for a file.
(define (row-path r) (if (hash-contains? r 'path) (hash-ref r 'path) #f))
(define (row-status-code r) (if (hash-contains? r 'status-code) (hash-ref r 'status-code) #f))

;; On a diff body row: the 0-based index of its hunk within the file's hunk list,
;; and the 0-based index of the line within that hunk's `hunk-lines`. Together
;; they key the `include?` predicate that builds a partial-staging patch. #f on
;; non-diff rows. hunk-index can legitimately be 0 (truthy in Scheme).
(define (row-hunk-index r) (if (hash-contains? r 'hunk-index) (hash-ref r 'hunk-index) #f))
(define (row-body-line-index r)
  (if (hash-contains? r 'body-line-index) (hash-ref r 'body-line-index) #f))

;; A split diff row stands for up to two change lines at once (the deletion and
;; the addition of one change), so it carries a list of (hunk-index .
;; body-line-index) pairs instead of the single pair above. '() on rows with no
;; stageable line; #f on rows that are not split diff rows at all.
(define (row-line-refs r) (if (hash-contains? r 'line-refs) (hash-ref r 'line-refs) #f))

;;@doc
;; Cache key for a file's fetched diff: section kind + path.
(define (diff-cache-key section-kind path)
  (string-append (symbol->string section-kind) ":" path))

;;@doc
;; Build the row list for `st`, consulting `fold` for collapse/expand state and
;; `diff-cache` (a hash of diff-cache-key -> list of hunk) for already-fetched
;; diffs. Header labels come first, then each section and its items. The
;; optional trailing argument is the diff display mode, 'unified (default) or
;; 'split.
(define (build-rows st fold diff-cache . opt)
  (let ([mode (if (pair? opt) (car opt) 'unified)])
    (append
      (header-rows (status-header st))
      (list (blank-row))
      (apply append
        (map (lambda (sec) (section-rows sec fold diff-cache mode))
          (status-sections st))))))

(define (header-rows header)
  (map (lambda (pair)
        (make-row 'header 'header-label
          (string-append (pad-right (string-append (car pair) ":") 14) (cdr pair))
          #f
          #f
          #f))
    header))

(define (blank-row) (make-row 'blank 'info "" #f #f #f))

(define (section-rows sec fold diff-cache mode)
  (let* ([kind (section-kind sec)]
         [collapsed? (section-collapsed? sec)]
         [items (section-items sec)]
         [caret (if collapsed? "▸" "▾")]
         [head (make-row 'section 'section
                (string-append caret " " (section-title sec)
                  " ("
                  (number->string (length items))
                  ")")
                sec
                kind
                #t)])
    (if collapsed?
      (list head)
      (append (list head)
        (apply append (map (lambda (it) (item-rows it kind fold diff-cache mode)) items))
        (list (blank-row))))))

(define (item-rows item kind fold diff-cache mode)
  (if (file-item? item)
    (file-rows item kind fold diff-cache mode)
    (commit-rows item kind)))

(define (file-rows fi kind fold diff-cache mode)
  (let* ([path (file-item-path fi)]
         [expanded? (fold-file-expanded? fold kind path)]
         [caret (if expanded? "  ▾ " "  ▸ ")]
         [label (string-append caret
                 (status-code-label (file-item-status-code fi))
                 " "
                 path
                 (rename-suffix fi))]
         [head (hash-insert
                (hash-insert (make-row 'file 'file label fi kind #t) 'path path)
                'status-code
                (file-item-status-code fi))])
    (if (not expanded?)
      (list head)
      (let ([hunks (let ([k (diff-cache-key kind path)])
                    (if (hash-contains? diff-cache k) (hash-ref diff-cache k) #f))])
        (cons head (diff-rows hunks fi kind mode))))))

(define (rename-suffix fi)
  (let ([e (file-item-extra fi)])
    (if (and (hash-contains? e 'orig-path) (hash-ref e 'orig-path))
      (string-append "  ← " (hash-ref e 'orig-path))
      "")))

(define (status-code-label code)
  (cond
    [(eq? code 'modified) "modified"]
    [(eq? code 'added) "added   "]
    [(eq? code 'deleted) "deleted "]
    [(eq? code 'renamed) "renamed "]
    [(eq? code 'copied) "copied  "]
    [(eq? code 'untracked) "new     "]
    [(eq? code 'conflicted) "conflict"]
    [(eq? code 'type-changed) "typechg "]
    [else "changed "]))

;; Diff rows under an expanded file. #f hunks = not yet fetched; '() = no diff.
;; Each hunk is numbered by its position so a selected diff row can be tied back
;; to the exact hunk and line the partial-staging patch builder needs.
(define (diff-rows hunks fi kind mode)
  (cond
    [(not hunks) (list (make-row 'info 'info "      (loading diff…)" #f #f #f))]
    [(null? hunks) (list (make-row 'info 'info "      (no diff)" #f #f #f))]
    [else
      (let loop ([hs hunks] [hi 0] [acc '()])
        (if (null? hs)
          (apply append (reverse acc))
          (loop (cdr hs) (+ hi 1)
            (cons (if (eq? mode 'split)
                   (split-hunk-view-rows (car hs) fi kind hi)
                   (hunk-rows (car hs) fi kind hi))
              acc))))]))

;; Thread the new-file line number down each hunk body so a diff row knows which
;; line it lands on. It starts at the hunk's new-range start and advances on
;; context and added lines (which exist in the new file), but not deleted ones.
;; `body-line-index` (j) is the 0-based position in `hunk-lines`, matching the
;; index `build-apply-patch`'s include? predicate expects.
(define (hunk-rows h fi kind hunk-index)
  (cons
    (make-row 'diff 'diff-header (string-append "    " (hunk-header h)) fi kind #f)
    (let loop ([lines (hunk-lines h)] [line (car (hunk-new-range h))] [j 0] [acc '()])
      (if (null? lines)
        (reverse acc)
        (let* ([dl (car lines)]
               [k (diff-line-kind dl)]
               [row (diff-line-row dl fi kind line hunk-index j)]
               [next (if (or (eq? k 'add) (eq? k 'context)) (+ line 1) line)])
          (loop (cdr lines) next (+ j 1) (cons row acc)))))))

(define (diff-line-row dl fi kind line hunk-index body-line-index)
  (let* ([k (diff-line-kind dl)]
         [prefix (cond [(eq? k 'add) "    +"] [(eq? k 'del) "    -"]
                  [(eq? k 'meta) "    "]
                  [else "     "])]
         [tag (cond [(eq? k 'add) 'diff-add] [(eq? k 'del) 'diff-del]
               [(eq? k 'meta) 'diff-meta]
               [else 'diff-context])])
    (hash-insert
      (hash-insert
        (hash-insert
          (hash-insert
            (hash-insert
              (make-row 'diff tag (string-append prefix (diff-line-text dl)) dl kind #t)
              'line
              line)
            'hunk-index
            hunk-index)
          'body-line-index
          body-line-index)
        'path
        (file-item-path fi))
      'status-code
      (file-item-status-code fi))))

;;; Split (side-by-side) diff rows ;;;
;;;
;;; The same hunk as above, drawn in two columns. Each row is a span row: the
;;; drawing helper resolves the column widths and styles each column
;;; separately, which is what lets one line be red on the left and green on the
;;; right. Alongside the spans a row keeps 'text (the concatenation, so search
;;; still reads rows as text) and 'line-refs (the change lines it stands for, so
;;; a selection still resolves to patch lines).

;; Width of a line-number column, its digits right-aligned with one space of
;; separation on each side.
(define LINE-NO-WIDTH 6)

(define (split-hunk-view-rows h fi kind hunk-index)
  (cons
    (make-row 'diff 'diff-header (string-append "  " (hunk-header h)) fi kind #f)
    (let loop ([srs (split-hunk-rows h)] [acc '()])
      (if (null? srs)
        (reverse acc)
        (loop (cdr srs) (cons (split-view-row (car srs) fi kind hunk-index) acc))))))

(define (split-view-row sr fi kind hunk-index)
  (let* ([left (split-row-left sr)]
         [right (split-row-right sr)]
         [k (split-row-kind sr)]
         [base (make-row 'diff (split-row-tag k) (split-row-text left right) sr kind #t)])
    (add-row-keys base
      (split-spans k left right)
      (split-row-line left right)
      (split-line-refs hunk-index left right)
      (file-item-path fi)
      (file-item-status-code fi))))

;; Built here rather than inline: a multi-line hash in a let binding
;; miscompiles (see CLAUDE.md).
(define (add-row-keys row spans line refs path status-code)
  (hash-insert
    (hash-insert
      (hash-insert
        (hash-insert (hash-insert row 'spans spans) 'line line)
        'line-refs
        refs)
      'path
      path)
    'status-code
    status-code))

;; A whole-row tag for the plain-text consumers (search, and anything reading
;; row-tag); the per-column tags in the spans are what actually get drawn.
(define (split-row-tag k)
  (cond
    [(eq? k 'context) 'diff-context]
    [(eq? k 'meta) 'diff-meta]
    [(eq? k 'del) 'diff-del]
    [else 'diff-add]))

;; A 'meta row ("\ No newline at end of file") belongs to neither file, so it
;; runs the full width rather than sitting in a column.
(define (split-spans k left right)
  (if (eq? k 'meta)
    (list (span (side-text left) 'diff-meta))
    (list (number-span left)
      (span (side-text left) (side-tag k 'left))
      (gutter-span)
      (number-span right)
      (span (side-text right) (side-tag k 'right)))))

(define (span text tag) (hash 'text text 'tag tag 'flex 1))

(define (number-span side)
  (hash 'text (line-no-text side) 'tag 'diff-context 'width LINE-NO-WIDTH))

(define (gutter-span) (hash 'text "│" 'tag 'diff-meta 'width 1))

(define (line-no-text side)
  (if (and side (split-side-line side))
    (string-append " " (pad-left (number->string (split-side-line side)) (- LINE-NO-WIDTH 2)) " ")
    ""))

(define (side-text side) (if side (split-side-text side) ""))

;; Deletions colour the left column, additions the right; an absent side is
;; blank, so its tag only has to not stand out.
(define (side-tag k which)
  (cond
    [(eq? k 'context) 'diff-context]
    [(eq? which 'left) (if (or (eq? k 'change) (eq? k 'del)) 'diff-del 'diff-context)]
    [else (if (or (eq? k 'change) (eq? k 'add)) 'diff-add 'diff-context)]))

(define (split-row-text left right)
  (string-append (side-text left) " " (side-text right)))

;; The new-file line a row maps to, for visiting the file at that line. A
;; deletion has no new-file line, so its old number is the nearest answer.
(define (split-row-line left right)
  (cond
    [(and right (split-side-line right)) (split-side-line right)]
    [(and left (split-side-line left)) (split-side-line left)]
    [else #f]))

(define (split-line-refs hunk-index left right)
  (append (side-ref hunk-index left) (side-ref hunk-index right)))

(define (side-ref hunk-index side)
  (if (and side (split-side-index side))
    (list (cons hunk-index (split-side-index side)))
    '()))

(define (commit-rows c kind)
  (list (make-row 'commit 'commit
         (string-append "  " (pad-right (commit-record-short-id c) 12) " "
           (commit-record-subject c)
           (refs-suffix (commit-record-refs c)))
         c
         kind
         #t)))

(define (refs-suffix refs)
  (if (null? refs)
    ""
    (string-append "  (" (string-join refs ", ") ")")))

;;; Navigation and search ;;;
;;;
;;; Pure reads over the flat row list, the spine of the status view's
;;; section-jump and in-buffer search. Indices are positions in the row list, so
;;; the caller can drop the result straight into the cursor.

;;@doc
;; The indices of the section-header rows in `rows`.
(define (section-row-indices rows)
  (let loop ([rs rows] [i 0] [acc '()])
    (cond
      [(null? rs) (reverse acc)]
      [(eq? (row-type (car rs)) 'section) (loop (cdr rs) (+ i 1) (cons i acc))]
      [else (loop (cdr rs) (+ i 1) acc)])))

;;@doc
;; The nearest section-header index after `from`, or `from` when none (no wrap).
(define (next-section-index rows from)
  (let loop ([is (section-row-indices rows)])
    (cond
      [(null? is) from]
      [(> (car is) from) (car is)]
      [else (loop (cdr is))])))

;;@doc
;; The nearest section-header index before `from`, or `from` when none (no wrap).
(define (prev-section-index rows from)
  (let loop ([is (reverse (section-row-indices rows))])
    (cond
      [(null? is) from]
      [(< (car is) from) (car is)]
      [else (loop (cdr is))])))

;;@doc
;; The enclosing section-header index at or before `from` (so a file/diff row
;; jumps up to its section). `from` itself when it precedes the first section.
(define (parent-section-index rows from)
  (let ([n (length rows)])
    (let loop ([i (min from (- n 1))])
      (cond
        [(< i 0) from]
        [(eq? (row-type (list-ref rows i)) 'section) i]
        [else (loop (- i 1))]))))

;;@doc
;; Index of the nearest selectable row scanning from `from` (inclusive, clamped
;; into range) in direction `dir` (+1/-1), falling back to the opposite
;; direction, or #f when no row is selectable. Backs the status view's page
;; movement, which must land on a selectable row even when the jump overshoots
;; the list.
(define (nearest-selectable-index rows from dir)
  (let ([n (length rows)])
    (if (= n 0)
      #f
      (let ([start (max 0 (min from (- n 1)))])
        (let ([hit (scan-selectable rows start dir n)])
          (if hit hit (scan-selectable rows start (- 0 dir) n)))))))

(define (scan-selectable rows i dir n)
  (cond
    [(or (< i 0) (>= i n)) #f]
    [(row-selectable? (list-ref rows i)) i]
    [else (scan-selectable rows (+ i dir) dir n)]))

;;@doc
;; The indices of rows whose text contains `query`, case-insensitive. '() for a
;; blank query.
(define (search-matches rows query)
  (if (or (not query) (string=? (string-trim query) ""))
    '()
    (let ([q (string-downcase query)])
      (let loop ([rs rows] [i 0] [acc '()])
        (cond
          [(null? rs) (reverse acc)]
          [(string-contains? (string-downcase (row-text (car rs))) q)
            (loop (cdr rs) (+ i 1) (cons i acc))]
          [else (loop (cdr rs) (+ i 1) acc)])))))

;;; Blame rows ;;;

;;@doc
;; Project blame-line records into rows for the blame view: "<short-id> <text>",
;; the first row of each commit run tagged 'commit so the run boundary carries
;; the colour (the row grid styles whole rows), the rest 'file.
(define (blame-rows lines)
  (let loop ([ls lines] [prev #f] [acc '()])
    (if (null? ls)
      (reverse acc)
      (let* ([bl (car ls)]
             [commit (blame-line-commit bl)]
             [tag (if (equal? commit prev) 'file 'commit)])
        (loop (cdr ls) commit (cons (blame-row bl tag) acc))))))

(define (blame-row bl tag)
  (hash 'text
    (string-append (pad-right (blame-line-short-id bl) 9) (blame-line-text bl))
    'tag
    tag))

;;; Log rows ;;;

;;@doc
;; Project commit-records into rows for the log view: one selectable 'commit row
;; per record, "<short-id> <date> <subject> (refs)", carrying the record as the
;; object so the view can act on the change under the cursor.
(define (log-rows commits)
  (map (lambda (c) (make-row 'commit 'commit (log-line c) c 'log #t)) commits))

(define (log-line c)
  (string-append
    (pad-right (commit-record-short-id c) 12)
    " "
    (pad-right (commit-record-date c) 16)
    " "
    (commit-record-subject c)
    (refs-suffix (commit-record-refs c))))
