;; Copyright (C) 2026 Tom Waddington
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; status-view.scm - the read-only status component
;;;
;;; A helix/components component, built like the nrepl.hx lookup-picker:
;;; new-component! with a state box, a render closure, and an event handler. The
;;; view owns its own keys and never touches an editor buffer, so the read-only
;;; sections cannot be edited and fold state persists across refreshes. Diffs
;;; are fetched lazily when a file is expanded and cached in the view state.
;;;
;;; The state struct, cursor, search, marking and the stage/unstage/discard
;;; grammar are shared with the diff view and live in view-common.scm. What is
;;; here is what only the status view does: the history and branch actions over
;;; commit rows, visiting a file, and its key table.

(require-builtin helix/components)
(require (prefix-in helix. "helix/commands.scm"))
(require "helix/misc.scm")

(require "backend-interface.scm")
(require "backend-detect.scm")
(require "config.scm")
(require "model.scm")
(require "view-common.scm")
(require "view-rows.scm")
(require "operand.scm")
(require "diff-view.scm")
(require "text-view.scm")
(require "rebase-todo.scm")
(require "rebase-view.scm")
(require "render.scm") ; juju-tag->style
(require "ui-utils.hx/keys.scm")
(require "string-utils.scm")
(require "ui-utils.hx/strings.scm")
(require "ui-utils.hx/overlay-view.scm")

(provide open-status-view
  refresh-open-view!)

(define COMPONENT-NAME "juju-status")

;; The state-box of the currently-open status view, or #f when none is open. A
;; typed command (commands.scm) has no handle to the live component, so it reads
;; this to refresh the view after a mutation. Set on open, cleared on close.
(define *open-view* (box #f))

;;; Construction and data flow ;;;

;; Build a fresh view-state for `backend`, fetching its status. Fold state is
;; supplied so a refresh keeps the user's collapse/expand choices.
(define (make-status-state backend fold)
  (let* ([raw (backend-status backend)]
         [st (apply-fold-state fold raw)])
    (make-view-state backend 'status 'unified st fold reload-status! (lambda () #t))))

;;; Actions ;;;

;; Close the overlay from within a handler (visiting a file): clear the
;; open-view handle and pop the component, matching the shell's on-close.
(define (close-view)
  (set-box! *open-view* #f)
  (pop-last-component-by-name! COMPONENT-NAME))

;; Enter: visit a file (closing the view first), show a commit's diff, or fall
;; back to fold toggling on sections.
(define (visit-at-cursor! state-box)
  (let* ([state (unbox state-box)]
         [row (current-row state)])
    (cond
      [(not row) void]
      [(eq? (row-type row) 'commit) (show-commit-at! state-box row)]
      [(or (eq? (row-type row) 'file) (eq? (row-type row) 'diff))
        (visit-file-at-cursor! state close-view)]
      [else (toggle-fold-at-cursor! state)])))

;;; Mutations ;;;
;;;
;;; The shared stage/unstage/discard/commit actions live in view-common.scm.
;;; What follows is what only the status view offers: the network operations and
;;; the history and branch actions over commit rows.

;; fetch / pull / push. Synchronous: the view briefly blocks, then shows the
;; outcome. opts is empty, so the backend uses its configured default remote.
(define (do-network! state-box op cap)
  (let* ([state (unbox state-box)]
         [backend (view-state-backend state)])
    (if (not (backend-supports? backend cap))
      (set-msg! state (unsupported-message backend cap) 'error)
      (let ([r (backend-mutate backend op (list (hash)))])
        (reload-and-report! state-box r)))))

;;; Commit / ref actions (selection-first over commit rows) ;;;
;;;
;;; History and branch actions read the selected commit rows (recent, unpushed/
;;; unpulled, bookmarks, stashes) via resolve-revs, the commit-row counterpart to
;;; resolve-operands. The same selection drives a file action or a commit action
;;; depending on the key pressed.

;; The commit/ref operand specs the action applies to (marked rows, else cursor).
;; Operation-log rows are display-only: an op id is not a revision (a hex op id
;; could even resolve as a commit-id prefix), so they never become operands.
(define (action-revs state)
  (filter (lambda (s) (not (eq? (hash-ref s 'kind) 'operations)))
    (resolve-revs (current-rows state) (action-indices state))))

(define (first-rev revs) (hash-ref (car revs) 'rev))

(define (stash-spec? spec) (eq? (hash-ref spec 'kind) 'stashes))

;; Showable kinds map to a real commit (so backend-show works); operations and
;; stashes do not.
(define (showable-commit-kind? kind)
  (and (member kind '(recent unpushed unpulled bookmarks)) #t))

;; Apply `op-fn` (backend, rev-string -> result) across `revs`, combining counts
;; and errors into one result so multi-commit revert/cherry-pick report once.
(define (run-over-revs backend revs op-fn)
  (let loop ([rs revs] [ok 0] [errs '()] [last #f])
    (if (null? rs)
      (if (null? errs)
        (ok-result (string-append "Applied to " (count-label ok)) last)
        (err-result (string-join (reverse errs) "; ") last))
      (let ([r (op-fn backend (hash-ref (car rs) 'rev))])
        (if (result-ok? r)
          (loop (cdr rs) (+ ok 1) errs (result-raw r))
          (loop (cdr rs) ok (cons (result-message r) errs) (result-raw r)))))))

;; Resolve the backend, check `cap`, require a commit selection, run `combine`
;; (backend, revs -> result), then refresh. `noun` completes "select a commit to
;; <noun>" when nothing commit-like is selected.
(define (do-rev-op! state-box cap noun combine)
  (let* ([state (unbox state-box)]
         [backend (view-state-backend state)])
    (cond
      [(not (backend-supports? backend cap))
        (set-msg! state (unsupported-message backend cap) 'error)]
      [else
        (let ([revs (action-revs state)])
          (if (null? revs)
            (set-msg! state (string-append "juju: select a commit to " noun) 'error)
            (let ([r (combine backend revs)])
              (reload-and-report! state-box r))))])))

(define (do-revert! state-box)
  (do-rev-op! state-box 'revert "revert"
    (lambda (b revs) (run-over-revs b revs (lambda (bb rev) (backend-revert bb rev (hash)))))))

(define (do-cherry-pick! state-box)
  (do-rev-op! state-box 'cherry-pick "cherry-pick"
    (lambda (b revs) (run-over-revs b revs (lambda (bb rev) (backend-cherry-pick bb rev (hash)))))))

(define (do-rebase-onto! state-box)
  (do-rev-op! state-box 'rebase "rebase onto"
    (lambda (b revs) (backend-rebase b (hash 'onto (first-rev revs))))))

;; i opens the interactive rebase editor over the commits from the selected one
;; up to the tip. The editor floats above the status view; on confirm we apply
;; the plan and reload the status view underneath.
(define (do-rebase-interactive! state-box)
  (let* ([state (unbox state-box)]
         [backend (view-state-backend state)])
    (cond
      [(not (backend-supports? backend 'rebase-interactive))
        (set-msg! state (unsupported-message backend 'rebase-interactive) 'error)]
      [else
        (let ([revs (action-revs state)])
          (if (null? revs)
            (set-msg! state "juju: select a commit to rebase from" 'error)
            (open-rebase-from state-box backend (first-rev revs))))])))

(define (open-rebase-from state-box backend rev)
  (let* ([range (backend-query backend 'rebase-range (list (hash 'from rev)))]
         [commits (hash-ref range 'commits)]
         [base (hash-ref range 'base)])
    (if (null? commits)
      (set-msg! (unbox state-box) "juju: no commits to rebase from here" 'error)
      (open-rebase-view (make-todo commits)
        (lambda (entries)
          (reload-and-report! state-box
            (backend-rebase-interactive backend (hash 'entries entries 'base base))))))))

(define (do-switch! state-box)
  (do-rev-op! state-box 'switch "switch to"
    (lambda (b revs) (backend-switch b (first-rev revs)))))

;; e is operand-typed like x: on a selected commit row under a backend with the
;; edit capability (jj) it makes that change the working copy; anywhere else it
;; extends as before. Git has no edit capability, so its behaviour is unchanged.
(define (do-edit-or-extend! state-box)
  (let* ([state (unbox state-box)]
         [backend (view-state-backend state)])
    (if (and (backend-supports? backend 'edit) (not (null? (action-revs state))))
      (do-rev-op! state-box 'edit "edit"
        (lambda (b revs) (backend-edit b (first-rev revs))))
      (do-extend! state-box))))

;; B sets a bookmark/branch to the selected commit. The ref name can't come from
;; the row, so prompt for it, then set-or-move it onto the first selected rev.
(define (do-set-bookmark! state-box)
  (let* ([state (unbox state-box)]
         [backend (view-state-backend state)])
    (cond
      [(not (backend-supports? backend 'branch))
        (set-msg! state (unsupported-message backend 'branch) 'error)]
      [else
        (let ([revs (action-revs state)])
          (if (null? revs)
            (set-msg! state "juju: select a commit to set a bookmark on" 'error)
            (push-component!
              (prompt "Set which branch/bookmark here: "
                (lambda (input)
                  (when (not (blank? input))
                    (let ([r (backend-branch-set backend input (first-rev revs))])
                      (reload-and-report! state-box r))))))))])))

;; x is operand-typed: discard the selected files, else drop a selected stash,
;; else abandon a selected commit. The destructive cases confirm first.
(define (do-x! state-box)
  (let* ([state (unbox state-box)]
         [specs (resolve-operands (current-rows state) (action-indices state))]
         [revs (action-revs state)])
    (cond
      [(not (null? specs)) (do-discard! state-box)]
      [(null? revs) (set-msg! state "juju: nothing to act on here" 'error)]
      [(stash-spec? (car revs)) (do-stash-drop! state-box revs)]
      [else (do-abandon! state-box revs)])))

(define (do-stash-drop! state-box revs)
  (let* ([state (unbox state-box)]
         [backend (view-state-backend state)])
    (if (not (backend-supports? backend 'stash))
      (set-msg! state (unsupported-message backend 'stash) 'error)
      (push-component!
        (prompt (string-append "Drop " (count-label (length revs)) "? [y/N]: ")
          (lambda (input)
            (when (confirmed? input)
              (let ([r (run-over-revs backend revs (lambda (b rev) (backend-stash-drop b rev)))])
                (reload-and-report! state-box r)))))))))

(define (do-abandon! state-box revs)
  (let* ([state (unbox state-box)]
         [backend (view-state-backend state)])
    (if (not (backend-supports? backend 'abandon))
      (set-msg! state (unsupported-message backend 'abandon) 'error)
      (push-component!
        (prompt (string-append "Abandon " (count-label (length revs)) "? (jj undo reverses it) [y/N]: ")
          (lambda (input)
            (when (confirmed? input)
              (let ([r (run-over-revs backend revs (lambda (b rev) (backend-abandon b rev (hash))))])
                (reload-and-report! state-box r)))))))))

;; p pops a stash: requires a stash row selected (popping the wrong stash by
;; accident is worse than a "select a stash" nudge).
(define (do-stash-pop! state-box)
  (let* ([state (unbox state-box)]
         [backend (view-state-backend state)]
         [revs (filter stash-spec? (action-revs state))])
    (cond
      [(not (backend-supports? backend 'stash))
        (set-msg! state (unsupported-message backend 'stash) 'error)]
      [(null? revs) (set-msg! state "juju: select a stash to pop" 'error)]
      [else
        (let ([r (backend-stash-pop backend (first-rev revs))])
          (reload-and-report! state-box r))])))

;; Enter on a commit row: open its diff in the diff view. Operations/stashes are
;; not commits, so they have nothing to show.
(define (show-commit-at! state-box row)
  (let* ([state (unbox state-box)]
         [backend (view-state-backend state)]
         [kind (row-section-kind row)]
         [c (row-object row)])
    (if (showable-commit-kind? kind)
      (open-commit-diff backend c)
      (set-msg! state "juju: nothing to show for this row" 'info))))

;;; Rendering ;;;

(define (view-title state)
  (let ([backend (view-state-backend state)])
    (string-append " juju (" (symbol->string (backend-name backend)) ")  "
      (backend-root backend)
      (colocated-marker backend)
      " ")))

(define (view-status state)
  (cons (status-line-text state) (view-state-message-tag state)))

;; A persistent title marker for a colocated repo on the git backend: git changes
;; desync jj's recorded working copy until its next command re-imports them. Empty
;; otherwise, or when the warning is disabled (config `juju-warn-colocated`).
;; Reading `backend-name` here is intentional and not a feature gate: the desync
;; is a git-specific display warning, not a capability the backend can advertise.
(define (colocated-marker backend)
  (if (and (juju-warn-colocated)
       (eq? (backend-name backend) 'git)
       (colocated? (backend-root backend)))
    "  [colocated: git->jj sync on next jj]"
    ""))

(define (status-line-text state)
  (let ([msg (view-state-message state)]
        [n (length (view-state-selection state))])
    (cond
      [(not (string=? msg "")) msg]
      [(> n 0)
        (string-append (number->string n) " marked  "
          "s stage  u unstage  x discard/drop/abandon  c commit  v unmark  q quit")]
      [else
        "s stage  u unstage  x del  c commit  d diff  V revert  b switch  / search  ? keys"])))

;; A one-screen key reference, shown on `?`.
(define (help-lines)
  (list
    "juju status - keys"
    ""
    "Movement:  j/k up/down   C-u/C-d page   Home/End ends"
    "Sections:  } next   { previous   ^ enclosing section"
    "Search:    / search   n next match   N previous match"
    "Folding:   Tab toggle fold   Enter visit file / toggle"
    "Select:    v mark/unmark row (acts on marks, else cursor)"
    "Diff:      d diff view over the whole working copy"
    ""
    "Stage:     s stage   u unstage   S stage all   U unstage all"
    "           x discard files / drop stash / abandon commit"
    "Commit:    c commit   a amend   e extend (on a commit row: edit, jj)"
    "Remote:    f fetch   F pull   P push"
    ""
    "On a commit (recent/bookmarks/...):"
    "           Enter show its diff   V revert   y cherry-pick   r rebase onto"
    "           i rebase interactively from here   e edit change (jj)"
    "           b switch   B set bookmark here   p stash pop"
    "           z undo   Z redo"
    ""
    "Other:     g refresh   q / Esc close"))

;;; Event handling ;;;

;; The action keys. The shared shell handles movement (via the selectable-aware
;; move!/page!/edge! hooks below) and Esc/q close; this runs first for
;; everything else and returns #f to fall through to the shell defaults. The
;; view state is mutable and lives in the box for the component's lifetime; each
;; branch mutates it in place. Helix re-renders any layer that consumed an event
;; and render reads the same, mutated box.
(define (view-keys state-box event)
  (let ([state (unbox state-box)])
    (cond
      ;; Section navigation: }/{ next/prev sibling, ^ enclosing section.
      [(char-is? event #\}) (cursor-to-section! state 'next) event-result/consume]
      [(char-is? event #\{) (cursor-to-section! state 'prev) event-result/consume]
      [(char-is? event #\^) (cursor-to-section! state 'parent) event-result/consume]

      ;; In-buffer search: / prompt, n/N cycle matches.
      [(char-is? event #\/) (start-search! state-box) event-result/consume]
      [(char-is? event #\n) (search-step! state 1) event-result/consume]
      [(char-is? event #\N) (search-step! state -1) event-result/consume]

      [(key-event-tab? event)
        (clear-message! state)
        (toggle-fold-at-cursor! state)
        event-result/consume]
      [(key-event-enter? event)
        (clear-message! state)
        (visit-at-cursor! state-box)
        event-result/consume]
      [(char-is? event #\g)
        (reload-status! state-box)
        event-result/consume]

      ;; Selection.
      [(char-is? event #\v) (toggle-mark! state) event-result/consume]

      ;; Stage / unstage (selection-first). x is operand-typed: discard files /
      ;; drop a stash / abandon a commit (see do-x!).
      [(char-is? event #\s) (do-selection-op! state-box 'stage 'stage) event-result/consume]
      [(char-is? event #\u) (do-selection-op! state-box 'unstage 'unstage) event-result/consume]
      [(char-is? event #\x) (do-x! state-box) event-result/consume]
      [(char-is? event #\S) (do-bulk! state-box 'stage-all 'stage-all) event-result/consume]
      [(char-is? event #\U) (do-bulk! state-box 'unstage-all 'unstage-all) event-result/consume]

      ;; Commit family.
      [(char-is? event #\c) (do-commit! state-box #f) event-result/consume]
      [(char-is? event #\a) (do-commit! state-box #t) event-result/consume]
      [(char-is? event #\e) (do-edit-or-extend! state-box) event-result/consume]

      ;; Remote.
      [(char-is? event #\f) (do-network! state-box 'fetch 'fetch) event-result/consume]
      [(char-is? event #\F) (do-network! state-box 'pull 'pull) event-result/consume]
      [(char-is? event #\P) (do-network! state-box 'push 'push) event-result/consume]

      ;; History / branch actions on the selected commit(s).
      [(char-is? event #\V) (do-revert! state-box) event-result/consume]
      [(char-is? event #\y) (do-cherry-pick! state-box) event-result/consume]
      [(char-is? event #\r) (do-rebase-onto! state-box) event-result/consume]
      [(char-is? event #\i) (do-rebase-interactive! state-box) event-result/consume]
      [(char-is? event #\b) (do-switch! state-box) event-result/consume]
      [(char-is? event #\B) (do-set-bookmark! state-box) event-result/consume]
      [(char-is? event #\p) (do-stash-pop! state-box) event-result/consume]
      [(char-is? event #\z) (do-bulk! state-box 'undo 'undo) event-result/consume]
      [(char-is? event #\Z) (do-bulk! state-box 'redo 'redo) event-result/consume]

      ;; Help.
      ;; Diff view over the whole working copy.
      [(char-is? event #\d)
        (open-worktree-diff (view-state-backend state) refresh-open-view!)
        event-result/consume]

      ;; Help.
      [(char-is? event #\?) (show-text-view "juju keys" (help-lines)) event-result/consume]

      [else #f])))

;;; Lifecycle ;;;

(define status-view-spec
  (make-overlay-view
    #:name
    COMPONENT-NAME
    #:title
    view-title
    #:rows
    current-rows
    #:cursor
    view-state-cursor
    #:set-cursor!
    set-view-state-cursor!
    #:top
    view-state-top
    #:set-top!
    set-view-state-top!
    #:status
    view-status
    #:marked
    view-state-selection
    #:on-key
    view-keys
    #:move!
    move-cursor!
    #:page!
    page-cursor!
    #:edge!
    cursor-to-edge!
    #:page-size
    8
    #:on-close
    (lambda (state-box) (set-box! *open-view* #f))
    #:tag->style
    juju-tag->style
    #:overlay-scale
    (lambda () (juju-overlay-scale))))

;;@doc
;; Open the status view for the backend active in `start-dir`. Echoes a message
;; and does nothing when `start-dir` is not inside a git/jj repository.
(define (open-status-view start-dir)
  (let ([backend (active-backend start-dir)])
    (if (not backend)
      (set-status! "juju: not inside a git or jj repository")
      ;; Record the box (for out-of-band refresh) via the on-open callback so
      ;; the command ends in push-component!, not set-box! (which Helix echoes).
      (open-overlay-view! status-view-spec
        (make-status-state backend (make-fold-state))
        (lambda (state-box) (set-box! *open-view* state-box))))))

;;@doc
;; Refresh the currently-open status view, if any, after an external mutation
;; (a typed command). A no-op when no view is open.
(define (refresh-open-view!)
  (let ([sb (unbox *open-view*)])
    (when sb (reload-status! sb))))
