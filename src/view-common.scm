;; Copyright (C) 2026 Tom Waddington
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; view-common.scm - the state and behaviour the file views share
;;;
;;; The status view and the diff view show the same thing at different focal
;;; lengths: a status value flattened into rows, folded per file, with a cursor,
;;; a marked set and the selection-first stage/unstage/discard grammar over it.
;;; That machinery lives here so there is one implementation of it; each view
;;; module supplies only its own key table, title and row projection.
;;;
;;; Both views share the `view-state` struct rather than passing accessor
;;; closures, so the helpers below read as ordinary code. Two fields say which
;;; view is looking:
;;;
;;;   source  where the content came from: 'status (the whole working copy plus
;;;           its history sections), 'worktree (file sections only), or a commit
;;;           id string (a historical diff, which nothing can stage).
;;;   mode    'unified or 'split, the diff display mode `build-rows` takes.
;;;
;;; `refresh-fn` is how a view re-reads its own content: mutations call it
;;; through `reload-and-report!` rather than assuming the status-view fetch.
;;; `on-change` runs after that, so a view floating above another can tell it to
;;; re-read too.
;;; State is mutable and lives in a box for the component's lifetime; handlers
;;; mutate it in place and render reads the same box.

(require-builtin helix/components)
(require (prefix-in helix. "helix/commands.scm"))

(require "backend-interface.scm")
(require "model.scm")
(require "view-rows.scm")
(require "operand.scm")
(require "string-utils.scm")
(require "ui-utils.hx/strings.scm")

(provide view-state
  view-state?
  view-state-backend
  view-state-source
  view-state-mode
  view-state-status
  view-state-fold
  view-state-diff-cache
  view-state-cursor
  view-state-top
  view-state-message
  view-state-message-tag
  view-state-selection
  view-state-search-query
  view-state-search-matches
  view-state-search-pos
  view-state-refresh-fn
  view-state-on-change
  set-view-state-backend!
  set-view-state-source!
  set-view-state-mode!
  set-view-state-status!
  set-view-state-fold!
  set-view-state-diff-cache!
  set-view-state-cursor!
  set-view-state-top!
  set-view-state-message!
  set-view-state-message-tag!
  set-view-state-selection!
  set-view-state-search-query!
  set-view-state-search-matches!
  set-view-state-search-pos!
  set-view-state-refresh-fn!
  set-view-state-on-change!
  ;; construction and data flow
  make-view-state
  reload-status!
  ensure-diff!
  current-rows
  current-row
  sync-status-folds!
  read-only-source?
  ;; folding and visiting
  toggle-fold-at-cursor!
  visit-file-at-cursor!
  expand-new-files!
  ;; cursor
  clamp-cursor!
  move-cursor!
  page-cursor!
  cursor-to-edge!
  cursor-to-section!
  ;; search
  clear-search!
  start-search!
  search-step!
  ;; selection
  toggle-mark!
  action-indices
  ;; messages and mutations
  set-msg!
  clear-message!
  reload-and-report!
  do-selection-op!
  do-discard!
  do-bulk!
  do-commit!
  do-extend!)

;; message/message-tag drive the bottom status line. cursor/top index the row
;; list; selection is a list of marked row indices (the multi-select operand).
;; When selection is empty an action falls back to the row under the cursor.
;; search-query/search-matches/search-pos hold the in-buffer search: the last
;; query, the matching row indices, and the position within that match list
;; (-1 when no search is active). Cleared on reload.
(struct view-state
  (backend source mode status fold diff-cache cursor top message message-tag
    selection
    search-query
    search-matches
    search-pos
    refresh-fn
    on-change)
  #:mutable
  #:transparent)

;;; Construction and data flow ;;;

;;@doc
;; A fresh view-state over `st` for `backend`. `fold` is supplied so a refresh
;; keeps the user's collapse/expand choices; `source` and `mode` are as
;; described in the module header; `refresh-fn` takes the state box and re-reads
;; the content; `on-change` is a thunk run after every mutation.
(define (make-view-state backend source mode st fold refresh-fn on-change)
  (view-state backend source mode st fold (hash) 0 0 "" 'info '() "" '() -1
    refresh-fn
    on-change))

;;@doc
;; Re-fetch the backend status, drop cached diffs (content may have changed) and
;; keep folds. The refresh-fn of any view whose content is the working copy.
(define (reload-status! state-box)
  (let* ([state (unbox state-box)]
         [backend (view-state-backend state)]
         [fold (view-state-fold state)]
         [raw (backend-status backend)]
         [st (apply-fold-state fold raw)])
    (set-view-state-status! state st)
    (set-view-state-diff-cache! state (hash))
    (set-view-state-selection! state '())
    (clear-search! state)
    (clamp-cursor! state)
    (set-view-state-message! state "Refreshed")
    (set-view-state-message-tag! state 'info)))

;;@doc
;; Ensure the diff for an expanded file is in the cache, fetching if absent.
(define (ensure-diff! state section-kind path)
  (let* ([cache (view-state-diff-cache state)]
         [key (diff-cache-key section-kind path)])
    (unless (hash-contains? cache key)
      (let ([hunks (backend-diff (view-state-backend state)
                    (hash 'type 'file 'section section-kind 'path path))])
        (set-view-state-diff-cache! state (hash-insert cache key hunks))))))

;;@doc
;; The flat row list for the current status, fold state and display mode.
(define (current-rows state)
  (build-rows (view-state-status state)
    (view-state-fold state)
    (view-state-diff-cache state)
    (view-state-mode state)))

(define (current-row state)
  (let ([rows (current-rows state)]
        [c (view-state-cursor state)])
    (if (and (>= c 0) (< c (length rows))) (list-ref rows c) #f)))

;;@doc
;; Re-apply fold state to the stored status so collapsed flags match the map.
(define (sync-status-folds! state)
  (set-view-state-status! state
    (apply-fold-state (view-state-fold state) (view-state-status state)))
  (clamp-cursor! state))

;;@doc
;; #t when the content is a historical diff, which no index operation can act
;; on. A commit source carries its revision as a string; the working-copy
;; sources are symbols.
(define (read-only-source? state) (string? (view-state-source state)))

;;; Folding and visiting ;;;

;;@doc
;; Tab / Enter on a foldable row. Sections toggle collapse; files toggle their
;; inline diff, fetching it on first expand; a diff row collapses the file it
;; belongs to. Returns #t if it handled a fold.
(define (toggle-fold-at-cursor! state)
  (let ([row (current-row state)])
    (cond
      [(not row) #f]
      [(eq? (row-type row) 'section)
        (toggle-fold-section! (view-state-fold state) (row-section-kind row))
        (sync-status-folds! state)
        #t]
      [(or (eq? (row-type row) 'file) (eq? (row-type row) 'diff))
        (let ([fi (if (eq? (row-type row) 'file) (row-object row) #f)]
              [kind (row-section-kind row)])
          (if fi
            (let ([path (file-item-path fi)])
              (let ([fold (view-state-fold state)])
                (when (not (fold-file-expanded? fold kind path))
                  (ensure-diff! state kind path))
                (toggle-fold-file! fold kind path)
                (sync-status-folds! state))
              #t)
            (begin (collapse-file-of-diff! state kind) #t)))]
      [else #f])))

;; Collapse the file whose diff the cursor sits in, then move the cursor to it.
(define (collapse-file-of-diff! state kind)
  ;; Walk backwards from the cursor to the owning file row.
  (let* ([rows (current-rows state)]
         [c (view-state-cursor state)])
    (let loop ([i c])
      (cond
        [(< i 0) #f]
        [(eq? (row-type (list-ref rows i)) 'file)
          (let* ([fi (row-object (list-ref rows i))]
                 [path (file-item-path fi)])
            (set-fold-file-expanded! (view-state-fold state) kind path #f)
            (sync-status-folds! state)
            (set-view-state-cursor! state i))]
        [else (loop (- i 1))]))))

;;@doc
;; Open the file under the cursor (a file row, or the file owning a diff row) at
;; the line the cursor is on, running `close!` first to dismiss the overlay.
;; Returns #t when it visited something, #f when the row names no file.
(define (visit-file-at-cursor! state close!)
  (let ([row (current-row state)]
        [root (backend-root (view-state-backend state))])
    (cond
      [(not row) #f]
      [(eq? (row-type row) 'file)
        (close!)
        (helix.open (path-join root (file-item-path (row-object row))))
        #t]
      [(eq? (row-type row) 'diff)
        (let ([file-path (file-of-diff state)]
              [line (row-line row)])
          (if (not file-path)
            #f
            (begin
              (close!)
              (helix.open (path-join root file-path))
              (when line (helix.goto-line line))
              #t)))]
      [else #f])))

(define (file-of-diff state)
  (let* ([rows (current-rows state)]
         [c (view-state-cursor state)])
    (let loop ([i c])
      (cond
        [(< i 0) #f]
        [(eq? (row-type (list-ref rows i)) 'file)
          (file-item-path (row-object (list-ref rows i)))]
        [else (loop (- i 1))]))))

;;@doc
;; Mark every path in `paths` expanded under `kind`, but only where `fold` holds
;; no flag for it yet. A view that opens with everything unfolded calls this on
;; each refresh, so new files appear open without reopening what the user shut.
(define (expand-new-files! fold kind paths)
  (if (null? paths)
    #t
    (begin
      (when (not (fold-file-known? fold kind (car paths)))
        (set-fold-file-expanded! fold kind (car paths) #t))
      (expand-new-files! fold kind (cdr paths)))))

;;; Cursor movement ;;;

(define (clamp-cursor! state)
  (let* ([rows (current-rows state)]
         [n (length rows)]
         [c (view-state-cursor state)])
    (set-view-state-cursor! state (max 0 (min c (max 0 (- n 1)))))))

;;@doc
;; Move the cursor by `delta`, skipping non-selectable rows (blanks, headers).
(define (move-cursor! state delta)
  (let* ([rows (current-rows state)]
         [n (length rows)])
    (when (> n 0)
      (let loop ([c (view-state-cursor state)] [steps n])
        (let ([next (+ c delta)])
          (cond
            ;; Ran out of rows to scan, or stepping off either end: stay put.
            [(<= steps 0) c]
            [(or (< next 0) (>= next n)) c]
            [(row-selectable? (list-ref rows next))
              (set-view-state-cursor! state next)
              next]
            [else (loop next (- steps 1))]))))))

;;@doc
;; Page the cursor by `delta` rows, snapping to the nearest selectable row in
;; the direction of travel (falling back the other way), so an overshoot lands
;; on the last selectable row instead of stranding the cursor.
(define (page-cursor! state delta)
  (let* ([rows (current-rows state)]
         [n (length rows)])
    (when (> n 0)
      (let* ([target (max 0 (min (+ (view-state-cursor state) delta) (- n 1)))]
             [idx (nearest-selectable-index rows target (if (< delta 0) -1 1))])
        (when idx (set-view-state-cursor! state idx))))))

(define (cursor-to-edge! state which)
  (let* ([rows (current-rows state)]
         [n (length rows)])
    (when (> n 0)
      (if (eq? which 'top)
        (begin (set-view-state-cursor! state 0) (move-cursor! state 1)
          (when (and (> n 0) (row-selectable? (list-ref rows 0)))
            (set-view-state-cursor! state 0)))
        (begin (set-view-state-cursor! state (- n 1)) (move-cursor! state -1)
          (when (row-selectable? (list-ref rows (- n 1)))
            (set-view-state-cursor! state (- n 1))))))))

;;; Section navigation ;;;
;;;
;;; Jump the cursor between section headers (siblings) or up to the enclosing
;;; section (parent), the Helix-native answer to Magit's M-n/M-p/^ grammar.

(define (cursor-to-section! state which)
  (let* ([rows (current-rows state)]
         [from (view-state-cursor state)]
         [target (cond
                  [(eq? which 'next) (next-section-index rows from)]
                  [(eq? which 'prev) (prev-section-index rows from)]
                  [else (parent-section-index rows from)])])
    (set-view-state-cursor! state target)))

;;; In-buffer search ;;;
;;;
;;; `/` prompts for a query; matching row indices are stored and the cursor jumps
;;; to the first match at or after it. n/N cycle the matches (wrapping). Search
;;; state is cleared on reload so stale indices never drive the cursor.

(define (clear-search! state)
  (set-view-state-search-query! state "")
  (set-view-state-search-matches! state '())
  (set-view-state-search-pos! state -1))

(define (start-search! state-box)
  (push-component!
    (prompt "Search: "
      (lambda (input) (apply-search! (unbox state-box) (or input ""))))))

(define (apply-search! state query)
  (let* ([rows (current-rows state)]
         [matches (search-matches rows query)])
    (set-view-state-search-query! state query)
    (set-view-state-search-matches! state matches)
    (cond
      [(null? matches)
        (set-view-state-search-pos! state -1)
        (set-msg! state (string-append "No match: " query) 'error)]
      [else
        (let ([p (first-match-pos matches (view-state-cursor state))])
          (set-view-state-search-pos! state p)
          (set-view-state-cursor! state (list-ref matches p))
          (set-msg! state (search-status p (length matches)) 'info))])))

;; The position within `matches` of the first index at or after `cursor`,
;; wrapping to 0 when every match precedes it.
(define (first-match-pos matches cursor)
  (let loop ([ms matches] [p 0])
    (cond
      [(null? ms) 0]
      [(>= (car ms) cursor) p]
      [else (loop (cdr ms) (+ p 1))])))

(define (search-step! state dir)
  (let ([matches (view-state-search-matches state)])
    (if (null? matches)
      (set-msg! state "No active search (press /)" 'info)
      (let* ([n (length matches)]
             [p (modulo (+ (view-state-search-pos state) dir n) n)])
        (set-view-state-search-pos! state p)
        (set-view-state-cursor! state (list-ref matches p))
        (set-msg! state (search-status p n) 'info)))))

(define (search-status p n)
  (string-append "Match " (number->string (+ p 1)) "/" (number->string n)))

;;; Selection ;;;
;;;
;;; A list of marked row indices. `v` toggles the current row in or out. Actions
;;; operate on the marked rows, or - when nothing is marked - on the row under
;;; the cursor, so the common single-target case needs no marking.

(define (toggle-mark! state)
  (let* ([rows (current-rows state)]
         [c (view-state-cursor state)])
    (when (and (>= c 0) (< c (length rows)) (row-selectable? (list-ref rows c)))
      (let ([sel (view-state-selection state)])
        (set-view-state-selection! state
          (if (member c sel)
            (filter (lambda (i) (not (= i c))) sel)
            (cons c sel)))))))

;;@doc
;; The row indices an action applies to: the marked set, else the cursor.
(define (action-indices state)
  (let ([sel (view-state-selection state)])
    (if (null? sel) (list (view-state-cursor state)) sel)))

;;; Mutations ;;;
;;;
;;; Every action runs synchronously through the active backend, then refreshes.
;;; Capability gating: an action whose feature the backend does not support
;;; reports so and does nothing (the same keys are simply inert under jj for the
;;; index-only operations).

(define (set-msg! state text tag)
  (set-view-state-message! state text)
  (set-view-state-message-tag! state tag))

(define (clear-message! state)
  (set-view-state-message! state "")
  (set-view-state-message-tag! state 'info))

(define (result-tag r) (if (result-ok? r) 'info 'error))

;;@doc
;; The standard mutation epilogue: refresh the view through its own refresh-fn,
;; then report `r` (a backend result hash) on the status line. The refresh
;; mutates the view-state in place, so the message is set afterwards on the same
;; (re-read) state.
(define (reload-and-report! state-box r)
  ((view-state-refresh-fn (unbox state-box)) state-box)
  ((view-state-on-change (unbox state-box)))
  (set-msg! (unbox state-box) (result-message r) (result-tag r)))

;; A historical diff has nothing to stage into; say so rather than acting.
(define (report-read-only! state)
  (set-msg! state "juju: read-only (commit diff)" 'error))

;;@doc
;; Run a stage/unstage/discard op over the resolved operand, then refresh.
(define (do-selection-op! state-box op cap)
  (let* ([state (unbox state-box)]
         [backend (view-state-backend state)])
    (cond
      [(read-only-source? state) (report-read-only! state)]
      [(not (backend-supports? backend cap))
        (set-msg! state (unsupported-message backend cap) 'error)]
      [else
        (let* ([specs (resolve-operands (current-rows state) (action-indices state))])
          (if (null? specs)
            (set-msg! state "juju: nothing to act on here" 'error)
            (let ([r (backend-mutate backend op (list specs))])
              (reload-and-report! state-box r))))])))

;;@doc
;; Discard the selected files. Destructive, so confirm first.
(define (do-discard! state-box)
  (let* ([state (unbox state-box)]
         [backend (view-state-backend state)])
    (cond
      [(read-only-source? state) (report-read-only! state)]
      [(not (backend-supports? backend 'discard))
        (set-msg! state (unsupported-message backend 'discard) 'error)]
      [else
        (let ([specs (resolve-operands (current-rows state) (action-indices state))])
          (if (null? specs)
            (set-msg! state "juju: nothing to discard here" 'error)
            (push-component!
              (prompt
                (string-append "Discard " (number->string (length specs))
                  " item(s)? "
                  (discard-confirm-note backend)
                  " [y/N]: ")
                (lambda (input)
                  (when (confirmed? input)
                    (let ([r (backend-discard backend specs)])
                      (reload-and-report! state-box r))))))))])))

;;@doc
;; stage-all / unstage-all / undo / redo: no operand, whole worktree.
(define (do-bulk! state-box op cap)
  (let* ([state (unbox state-box)]
         [backend (view-state-backend state)])
    (cond
      [(read-only-source? state) (report-read-only! state)]
      [(not (backend-supports? backend cap))
        (set-msg! state (unsupported-message backend cap) 'error)]
      [else
        (let ([r (backend-mutate backend op '())])
          (reload-and-report! state-box r))])))

;;@doc
;; Commit / amend: read a message, then run. Amend with an empty message keeps
;; the existing one. The message is gathered with a single-line prompt.
(define (do-commit! state-box amend?)
  (let* ([state (unbox state-box)]
         [backend (view-state-backend state)]
         [cap (if amend? 'amend 'commit)])
    (cond
      [(read-only-source? state) (report-read-only! state)]
      [(not (backend-supports? backend cap))
        (set-msg! state (unsupported-message backend cap) 'error)]
      [else
        (push-component!
          (prompt (if amend? "Amend message (empty keeps existing): " "Commit message: ")
            (lambda (input)
              (let ([r (if amend?
                        (backend-amend backend (or input "") (hash))
                        (backend-commit backend (or input "") (hash)))])
                (reload-and-report! state-box r)))))])))

;;@doc
;; Extend: fold staged/working changes into the latest commit, message unchanged.
(define (do-extend! state-box)
  (let* ([state (unbox state-box)]
         [backend (view-state-backend state)])
    (cond
      [(read-only-source? state) (report-read-only! state)]
      [(not (backend-supports? backend 'amend))
        (set-msg! state (unsupported-message backend 'amend) 'error)]
      [else
        (let ([r (backend-extend backend (hash))])
          (reload-and-report! state-box r))])))
