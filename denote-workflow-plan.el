;;; denote-workflow-plan.el --- Mutate denote plan notes during execution -*- lexical-binding: t; -*-

;;; Commentary:
;; Helper for the denote-plan skill.  denote-plan ships
;; denote-workflow-common.el for *creating* a plan note correctly in one call;
;; this file is the equivalent for the routine mutations denote-plan
;; makes to a plan note while executing it: flipping a task's TODO state
;; (and keeping the "* Execution Plan" table in sync), appending an
;; in-flight design-decision or resolved-question note under a heading,
;; and updating the top-of-file #+execution_status:/#+started:/#+finished:
;; directives.
;;
;; Before this file existed, each of these mutations was hand-rolled as a
;; one-off /tmp/*.el script per call site, and the Execution Plan table's
;; Status column was kept in sync via ad hoc regex substitution against
;; the table text -- independent of the heading TODO state. That regex
;; broke twice in one session: once greedy enough to flip unrelated rows,
;; once too narrow to match rows whose dependency-column link text/spacing
;; varied. `denote-workflow-plan-set-status' fixes this class of bug by
;; construction: it sets the heading TODO state, then re-derives the
;; table's Status cell from THAT heading via its own :CUSTOM_ID:, so the
;; heading is always the single source of truth and no regex has to
;; reason about link text at all.

;;; Code:

(require 'org)
(require 'org-element)
(require 'org-table)
(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)

(require 'denote-workflow-common)

;;; ─── Execution Plan table sync ──────────────────────────────────────────────

(defun denote-workflow-plan--table-bounds ()
  "Return (BEG . END) of the \"* Execution Plan\" table in the current buffer.
Point is left undefined; search always starts from `point-min'."
  (save-excursion
    (goto-char (point-min))
    (let (table-bounds)
      (denote-workflow-common-map-entries
       (lambda ()
         (when (and (not table-bounds)
                    (equal (org-get-heading t t t t) "Execution Plan"))
           (save-restriction
             (org-narrow-to-subtree)
             (let ((tbl (org-element-map (org-element-parse-buffer) 'table
                          #'identity nil t)))
               (when tbl
                 (setq table-bounds (cons (org-element-property :begin tbl)
                                          (org-element-property :end tbl))))))))
       nil 'file)
      (or table-bounds
          (error "No table found under \"* Execution Plan\"")))))

(defun denote-workflow-plan--status-column (table-beg)
  "Return the 1-based index of the Status column at TABLE-BEG, or nil."
  (save-excursion
    (goto-char table-beg)
    (let* ((header (car (seq-remove (lambda (row) (eq row 'hline))
                                    (org-table-to-lisp))))
           (idx (cl-position "Status" header :test #'string-equal)))
      (and idx (1+ idx)))))

;;;###autoload
(defun denote-workflow-plan-set-status (file ids status)
  "Set STATUS on every task heading in FILE whose :CUSTOM_ID: (or :ID:) is in IDS.
IDS is a single id string or a list of them.  STATUS is an org TODO
keyword (\"INPROGRESS\", \"DONE\", \"BLOCKED\", \"CANCELED\", ...).

The heading is the source of truth: the Execution Plan table's Status
cells are re-derived from the headings' ids, never regex-edited.
Trackers have no table, which is skipped silently.  Returns the absolute
file path."
  (denote-workflow-plan-update
   file :transitions (mapcar (lambda (id) (cons id status))
                             (if (listp ids) ids (list ids)))))

;;; ─── In-flight notes ─────────────────────────────────────────────────────────

(defun denote-workflow-plan--append-note-here (heading-target text)
  "Insert TEXT as a paragraph under the heading matching HEADING-TARGET.
HEADING-TARGET may be a string heading title or a regexp.
Operates on the current buffer without saving."
  (save-excursion
    (let (found)
      (denote-workflow-common-map-entries
       (lambda ()
         (when (and (not found)
                    (let ((title (org-get-heading t t t t))
                          (line (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
                      (or (equal title heading-target)
                          (and (stringp heading-target)
                               (or (string-match-p heading-target title)
                                   (string-match-p heading-target line))))))
           (setq found (point))))
       nil 'file)
      (unless found
        (error "Heading matching %S not found" heading-target))
      (goto-char found)
      (org-back-to-heading t)
      (org-end-of-meta-data t)
      (unless (bolp) (insert "\n"))
      (unless (and (>= (point) (+ (point-min) 2))
                   (string= (buffer-substring-no-properties (- (point) 2) (point)) "\n\n"))
        (insert "\n"))
      (insert text)
      (unless (bolp) (insert "\n")))))

;;;###autoload
(defun denote-workflow-plan-append-note (file heading-regexp text)
  "Append TEXT as a paragraph under the heading in FILE matching HEADING-REGEXP.
HEADING-REGEXP is searched from `point-min' against the heading line
itself (e.g. \"^\\\\*\\\\* Two distinct activity gates\").  The note is
inserted after any PROPERTIES/LOGBOOK drawers immediately under the
heading, never between them, so it always renders as ordinary body
prose.  Use this to record an in-flight design decision, a
mid-implementation benchmark result, or a scope amendment discovered
during a task.  Prefer `denote-workflow-plan-update' when several
mutations belong together: it visits and saves once.

Returns the absolute file path."
  (denote-workflow-plan-update file :notes (list (cons heading-regexp text))))

;;; ─── Top-of-file execution status ───────────────────────────────────────────

(defun denote-workflow-plan--execution-stamp-key (status)
  "Return the timestamp keyword to populate for execution STATUS, or nil."
  (pcase status
    ("in-progress" "started")
    ("complete" "finished")))

(defun denote-workflow-plan--set-execution-status-here (status)
  "Set execution status to STATUS in the current buffer, stamping timestamps.
Updates `#+execution_status:' when present, or falls back to a file-level
`:PROPERTIES:' drawer `:EXECUTION_STATUS:' property.  Stamps `started'
the first time STATUS is \"in-progress\" and `finished' the first time
it is \"complete\"; an already stamped field is left alone, so repeated
calls are idempotent.  Other workflow states such as \"proposed\",
\"in-review\", \"approved\", \"blocked\", and \"abandoned\" update status
without modifying timestamps.  Does not save."
  (unless (denote-workflow-common--set-execution-field "execution_status" status)
    (error "No #+execution_status: directive or :EXECUTION_STATUS: property found"))
  (when-let* ((key (denote-workflow-plan--execution-stamp-key status))
              ((null (denote-workflow-common--execution-field-value key))))
    (denote-workflow-common--set-execution-field
     key (format-time-string "[%Y-%m-%d %a %H:%M]"))))

;;;###autoload
(defun denote-workflow-plan-set-execution-status (file status)
  "Set #+execution_status: in FILE to STATUS.
STATUS is a workflow state such as \"proposed\", \"in-review\",
\"approved\", \"in-progress\", \"complete\", \"blocked\", or
\"abandoned\".  Stamps #+started: and #+finished: once; see
`denote-workflow-plan--set-execution-status-here'.

Returns the absolute file path."
  (denote-workflow-plan-update file :execution-status status))

;;; ─── Batched update: one visit, one parse, one save ─────────────────────────

(defun denote-workflow-plan--fix-drawers-maybe ()
  "Normalize inline property drawers, but only when one is present."
  (let ((found nil))
    (denote-workflow-common-map-entries
     (lambda ()
       (when (and (not found)
                  (member "END" (org-get-tags nil t))
                  (string-match-p "[ \t]+:PROPERTIES:" (org-get-heading t t t t)))
         (setq found t)))
     nil 'file)
    (when found
      (denote-workflow-common--normalize-property-drawers))))

(defun denote-workflow-plan--heading-id ()
  "Return non-empty trimmed `:CUSTOM_ID:' or `:ID:' for heading at point."
  (let ((cid (org-entry-get (point) "CUSTOM_ID"))
        (id (org-entry-get (point) "ID")))
    (cond
     ((and cid (not (string-empty-p (setq cid (string-trim cid))))) cid)
     ((and id (not (string-empty-p (setq id (string-trim id))))) id))))

(defun denote-workflow-plan--id-table ()
  "Return a hash of :CUSTOM_ID:/:ID: value -> marker at its heading.
One scan of the buffer, so any number of lookups costs a single parse."
  (let ((tbl (make-hash-table :test #'equal)))
    (org-with-wide-buffer
     (denote-workflow-common-map-entries
      (lambda ()
        (when-let* ((id (denote-workflow-plan--heading-id)))
          (unless (map-elt tbl id)
            (setf (map-elt tbl id) (point-marker)))))))
    tbl))

(declare-function org-add-log-note "org" (&optional purpose))

(defun denote-workflow-plan--flush-log ()
  "Store any state-change log Org queued for the next command.
A tool call has no next command, so a queued note would otherwise land
in the buffer after it was saved."
  (when (memq 'org-add-log-note (default-value 'post-command-hook))
    (setq org-log-note-how 'time)
    (save-window-excursion
      (save-current-buffer
        (org-add-log-note)))))

(defun denote-workflow-plan--apply-transitions (transitions)
  "Apply TRANSITIONS, a list of (ID . STATUS), to task headings.
Every id is resolved before any heading changes, so a typo cannot leave
the note half updated.  Re-derive the Execution Plan table's Status
cells from the headings afterwards.  Return the number applied."
  (org-with-wide-buffer
   (let ((tbl (denote-workflow-plan--id-table)))
     (dolist (tr transitions)
       (unless (map-elt tbl (car tr))
         (error "ID %S not found" (car tr))))
     (let ((mark-active nil))
       (dolist (tr transitions)
         (goto-char (map-elt tbl (car tr)))
         (org-todo (cdr tr))
         (denote-workflow-plan--flush-log)))
     (ignore-errors (org-update-statistics-cookies t))
     (denote-workflow-plan--sync-table transitions)
     (length transitions))))

(defun denote-workflow-plan--sync-table (transitions)
  "Write each (ID . STATUS) of TRANSITIONS into the Execution Plan table.
Rows are matched by the Task column's link target only, so a Dependencies
link back to a changed task never overwrites that row.  Uses native
`org-table' primitives and aligns once; skips when no table exists."
  (org-with-wide-buffer
   (when-let* ((bounds (ignore-errors (denote-workflow-plan--table-bounds)))
               (col (denote-workflow-plan--status-column (car bounds))))
     (let ((want (make-hash-table :test #'equal))
           (changed nil))
       (dolist (tr transitions)
         (setf (map-elt want (car tr)) (cdr tr)))
       (save-excursion
         (goto-char (car bounds))
         (let ((data-rows (seq-remove (lambda (row) (eq row 'hline))
                                      (org-table-to-lisp)))
               (dline 1))
           ;; Skip the header row (dline 1); task rows start at dline 2.
           (dolist (row (cdr data-rows))
             (setq dline (1+ dline))
             (let ((task (nth 0 row)))
               (when (and task (string-match "#\\([^]]+\\)\\]" task))
                 (when-let* ((st (map-elt want (match-string 1 task))))
                   (org-table-put dline col st)
                   (setq changed t)))))
           (when changed
             (goto-char (car bounds))
             (let ((buffer-invisibility-spec nil)
                   (org-link-descriptive nil))
               (org-table-align)))))))))

(defun denote-workflow-plan--find-top-heading (title)
  "Return position of the first level-1 heading matching TITLE, or nil."
  (let (pos)
    (denote-workflow-common-map-entries
     (lambda ()
       (when (and (not pos)
                  (= (org-current-level) 1)
                  (equal (org-get-heading t t t t) title))
         (setq pos (point))))
     nil 'file)
    pos))

(defun denote-workflow-plan--add-decision-here (title text &optional status under)
  "Record a decision TITLE with body TEXT in the current buffer.
Without UNDER, append an entry below `* Decisions' (created before
`* Open Questions' when absent) with a :STATUS: property, default
ACCEPTED.  With UNDER, a heading regexp, add it as a dated paragraph
under that heading instead.  Does not save."
  (let ((timestamp (format-time-string "[%Y-%m-%d %a %H:%M]")))
    (if under
        (denote-workflow-plan--append-note-here
         under (format "*Decision %s: %s* %s" timestamp title text))
      (save-excursion
        (let ((decisions-pos (denote-workflow-plan--find-top-heading "Decisions")))
          (unless decisions-pos
            (if-let* ((oq-pos (denote-workflow-plan--find-top-heading "Open Questions")))
                (goto-char oq-pos)
              (goto-char (point-max)))
            (unless (bolp) (insert "\n"))
            (insert "\n* Decisions\n")
            (setq decisions-pos (save-excursion (forward-line -1) (point))))
          (goto-char decisions-pos)
          (org-end-of-subtree t t)
          (unless (bolp) (insert "\n"))
          (insert (format "** %s %s\n" timestamp title))
          (forward-line -1)
          (org-back-to-heading t)
          (org-entry-put (point) "STATUS" (or status "ACCEPTED"))
          (org-end-of-meta-data t)
          (unless (bolp) (insert "\n"))
          (insert text)
          (unless (string-suffix-p "\n" text) (insert "\n")))))))

;;;###autoload
(defun denote-workflow-plan-add-decision (file title text &optional status under)
  "Record a decision in FILE; see `denote-workflow-plan--add-decision-here'.
Works on plans and trackers alike.  Returns the absolute file path."
  (denote-workflow-plan-update
   file :decisions (list (list title text status under))))

(defun denote-workflow-plan--count-tasks ()
  "Return (TOTAL . OPEN) counts of task headings in the current buffer.
Question headings (QUESTION, ANSWERED, IGNORED or tagged :question:) are
not tasks."
  (let ((total 0) (open 0))
    (org-with-wide-buffer
     (denote-workflow-common-map-entries
      (lambda ()
        (when-let* ((kw (org-get-todo-state)))
          (unless (or (member kw '("QUESTION" "ANSWERED" "IGNORED"))
                      (member "question" (org-get-tags nil t)))
            (cl-incf total)
            (unless (member kw org-done-keywords)
              (cl-incf open)))))))
    (cons total open)))

(defun denote-workflow-plan--plan-p (file)
  "Return non-nil when FILE carries the denote keyword `plan'."
  (member "plan" (denote-retrieve-filename-keywords-as-list file)))

(cl-defun denote-workflow-plan-update
    (file &key before transitions execution-status decisions answers notes
          mark-executed)
  "Apply any combination of mutations to FILE with one visit and one save.
This is the primitive behind the `write_plan_update' MCP tool.  Order:
BEFORE, TRANSITIONS, NOTES, DECISIONS, ANSWERS, EXECUTION-STATUS.
The mutations are all or nothing: an error leaves the note unchanged.

BEFORE: function of no arguments editing the note first.

TRANSITIONS: list of (ID . STATUS), see
`denote-workflow-plan--apply-transitions'.
NOTES: list of (HEADING-REGEXP . TEXT).
DECISIONS: list of (TITLE TEXT [STATUS [UNDER]]).
ANSWERS: list of (QUESTION-TITLE ANSWER-TEXT [NEW-STATE]).
EXECUTION-STATUS: a string for #+execution_status:.
MARK-EXECUTED: non-nil asks for the `x' filetag when TRANSITIONS leave a
plan (not a tracker, whose items accumulate over time) with every task
done.

Return a plist (:file :applied :total :open :all-done :marked)."
  (let (applied counts marked path)
    (with-current-buffer (find-file-noselect file)
      (org-with-wide-buffer
       (atomic-change-group
         (cl-letf (((symbol-function 'save-buffer) #'ignore))
           (when before (funcall before))
           (denote-workflow-plan--fix-drawers-maybe)
           (when transitions
             (setq applied (denote-workflow-plan--apply-transitions transitions)))
           (dolist (n notes)
             (denote-workflow-plan--append-note-here (car n) (cdr n)))
           (dolist (d decisions)
             (apply #'denote-workflow-plan--add-decision-here d))
           (dolist (a answers)
             (apply #'denote-workflow-common--answer-here a))
           (when execution-status
             (denote-workflow-plan--set-execution-status-here execution-status))
           (when (and buffer-file-name (denote-workflow-plan--plan-p buffer-file-name))
             (denote-workflow-plan--sync-priorities))
           (setq counts (denote-workflow-plan--count-tasks)))))
      (when (buffer-modified-p)
        (let ((save-silently t)) (save-buffer)))
      (setq path (buffer-file-name)))
    (let ((all-done (and (> (car counts) 0) (zerop (cdr counts)))))
      (when (and mark-executed transitions all-done
                 (denote-workflow-plan--plan-p path))
        (setq marked t
              path (or (plist-get (denote-workflow--mark-executed path) :path) path)))
      (list :file path :applied (or applied 0)
            :total (car counts) :open (cdr counts)
            :all-done all-done :marked marked))))

;;; ─── Task graph, rounds and ready tasks ─────────────────────────────────────

(defun denote-workflow-plan--parse-depends (value)
  "Split the `:DEPENDS:' property VALUE into a list of task ids."
  (split-string (or value "") "[ \t\n,]+" t))

(defun denote-workflow-plan--table-deps ()
  "Return an ordered alist of (ID . DEPENDENCY-IDS) from the legacy table.
Return nil when the buffer has no Execution Plan table."
  (when-let* ((bounds (ignore-errors (denote-workflow-plan--table-bounds))))
    (let (rows)
      (save-excursion
        (goto-char (car bounds))
        (let ((data-rows (seq-remove (lambda (row) (eq row 'hline))
                                     (org-table-to-lisp))))
          (dolist (row (cdr data-rows))
            (let ((task (nth 0 row))
                  (dep (or (nth 1 row) "")))
              (when (and task (string-match "#\\([^]]+\\)\\]" task))
                (let ((id (match-string 1 task))
                      (ds nil)
                      (start 0))
                  (while (string-match "#\\([^]]+\\)\\]" dep start)
                    (push (match-string 1 dep) ds)
                    (setq start (match-end 0)))
                  (push (cons id (nreverse ds)) rows)))))))
      (nreverse rows))))

(defun denote-workflow-plan--graph ()
  "Return the task graph of the current buffer as a plist.
`:DEPENDS:' properties on the headings under \"* Tasks\" are the
source of truth.  When no task declares one, a legacy Execution Plan
table supplies order and dependencies.  Keys: :source (`properties' or
`table'), :order (ids), :deps, :status and :title (hash tables by id)."
  (let ((status (make-hash-table :test #'equal))
        (title (make-hash-table :test #'equal))
        (deps (make-hash-table :test #'equal))
        (tasks nil)
        (declared nil))
    (org-with-wide-buffer
     (denote-workflow-common-map-entries
      (lambda ()
        (when-let* ((id (denote-workflow-plan--heading-id)))
          (setf (map-elt status id) (or (org-get-todo-state) ""))
          (setf (map-elt title id) (org-get-heading t t t t))
          (when (and (org-get-todo-state)
                     (equal (car (org-get-outline-path)) "Tasks")
                     (not (member "question" (org-get-tags nil t)))
                     (not (member "EPIC" (org-get-tags nil t))))
            (let ((ds (org-entry-get (point) "DEPENDS")))
              (when ds (setq declared t))
              (push (cons id (denote-workflow-plan--parse-depends ds)) tasks)))))))
    (let* ((table (and (not declared)
                       (org-with-wide-buffer (denote-workflow-plan--table-deps))))
           (rows (or table (nreverse tasks))))
      (pcase-dolist (`(,id . ,ds) rows)
        (setf (map-elt deps id) ds))
      (list :source (if table 'table 'properties)
            :order (mapcar #'car rows)
            :deps deps :status status :title title))))

(defun denote-workflow-plan--round-table (graph)
  "Return a hash of id -> round number for GRAPH.
A task's round is one more than its latest known dependency's; the
seeded value keeps a dependency cycle from recursing forever."
  (let ((order (plist-get graph :order))
        (deps (plist-get graph :deps))
        (round (make-hash-table :test #'equal)))
    (cl-labels ((round-of (id)
                  (or (map-elt round id)
                      (progn
                        (setf (map-elt round id) 1)
                        (setf (map-elt round id)
                              (1+ (apply #'max 0
                                         (mapcar #'round-of
                                                 (seq-filter (lambda (d) (member d order))
                                                             (map-elt deps id))))))))))
      (mapc #'round-of order))
    round))

(defun denote-workflow-plan--round-groups (order round)
  "Group the ids in ORDER by their ROUND number, ascending."
  (mapcar (lambda (cell) (list :round (car cell) :ids (cdr cell)))
          (sort (seq-group-by (lambda (id) (map-elt round id)) order)
                (lambda (a b) (< (car a) (car b))))))

(defun denote-workflow-plan--priority-band (round last)
  "Return the priority character for ROUND of a plan whose final round is LAST."
  (cond ((= round 1) ?A)
        ((= round last) ?C)
        (t ?B)))

(defun denote-workflow-plan--priority-drift ()
  "Return (ID MARKER CURRENT EXPECTED) for tasks outside their round band.
CURRENT and EXPECTED are priority characters.  Only plans that declare
`:DEPENDS:' are banded; `:PRIORITY_PINNED:' tasks are left alone."
  (let ((graph (denote-workflow-plan--graph)))
    (when (cl-some (lambda (id) (map-elt (plist-get graph :deps) id))
                   (plist-get graph :order))
      (let* ((order (plist-get graph :order))
             (round (denote-workflow-plan--round-table graph))
             (last (apply #'max 1 (map-values round)))
             (ids (denote-workflow-plan--id-table)))
        (seq-keep
         (lambda (id)
           (when-let* ((marker (and (plist-get graph :source)
                                    (eq (plist-get graph :source) 'properties)
                                    (map-elt ids id))))
             (org-with-point-at marker
               (unless (org-entry-get (point) "PRIORITY_PINNED")
                 (let ((current (nth 3 (org-heading-components)))
                       (expected (denote-workflow-plan--priority-band (map-elt round id) last)))
                   (unless (eql current expected)
                     (list id marker current expected)))))))
         order)))))

(defun denote-workflow-plan--sync-priorities ()
  "Set unpinned task priority cookies to their round band; return the count."
  (let ((drift (denote-workflow-plan--priority-drift)))
    (pcase-dolist (`(,_ ,marker ,_ ,expected) drift)
      (org-with-point-at marker
        (org-priority expected)))
    (length drift)))

;;;###autoload
(defun denote-workflow-plan-next-tasks (file)
  "Return the task state of the plan in FILE as a plist.
Statuses come from the task headings; see `denote-workflow-plan--graph' for
where dependencies come from.  A task is ready when its status is TODO
and every dependency is done.  Result keys: :ready (list of
\(:id :title :status)), :rounds (list of (:round N :ids (..))) and
:counts (alist of status to number)."
  (with-current-buffer (find-file-noselect file)
    (let* ((graph (denote-workflow-plan--graph))
           (order (plist-get graph :order))
           (status (plist-get graph :status))
           (done-p (lambda (id) (member (map-elt status id) org-done-keywords)))
           (ready nil)
           (counts nil))
      (unless order
        (error "No tasks found under \"* Tasks\" or in an Execution Plan table"))
      (dolist (id order)
        (let ((st (or (map-elt status id) "")))
          (cl-incf (alist-get st counts 0 nil #'equal))
          (when (and (equal st "TODO")
                     (cl-every done-p (map-elt (plist-get graph :deps) id)))
            (push (list :id id :title (or (map-elt (plist-get graph :title) id) "")
                        :status st)
                  ready))))
      (list :ready (nreverse ready)
            :rounds (denote-workflow-plan--round-groups
                     order (denote-workflow-plan--round-table graph))
            :counts counts))))

;;; ─── On-demand rendering ────────────────────────────────────────────────────

(defun denote-workflow-plan--render-buffer (format include-done)
  "Render the current buffer's task graph as FORMAT.
FORMAT is \"table\", \"ascii\" or \"mermaid\".  Done tasks are omitted
unless INCLUDE-DONE is non-nil."
  (let* ((graph (denote-workflow-plan--graph))
         (status (plist-get graph :status))
         (title (plist-get graph :title))
         (deps (plist-get graph :deps))
         (round (denote-workflow-plan--round-table graph))
         (ids (if include-done
                  (plist-get graph :order)
                (seq-remove (lambda (id) (member (map-elt status id) org-done-keywords))
                            (plist-get graph :order))))
         (shown (lambda (id) (seq-filter (lambda (d) (member d ids)) (map-elt deps id)))))
    (pcase format
      ("table"
       (concat "| Round | Task | Status | Depends on |\n|-\n"
               (mapconcat
                (lambda (id)
                  (format "| %d | [[#%s][%s]] | %s | %s |\n"
                          (map-elt round id) id (map-elt title id) (map-elt status id)
                          (string-join (funcall shown id) " ")))
                (seq-sort-by (lambda (id) (map-elt round id)) #'< ids))))
      ("ascii"
       (mapconcat
        (lambda (group)
          (concat (format "Round %d\n" (plist-get group :round))
                  (mapconcat
                   (lambda (id)
                     (format "  %s [%s]%s\n" id (map-elt status id)
                             (if-let* ((ds (funcall shown id)))
                                 (concat " <- " (string-join ds ", "))
                               "")))
                   (plist-get group :ids))))
        (denote-workflow-plan--round-groups ids round)))
      ("mermaid"
       (concat "flowchart TD\n"
               (mapconcat (lambda (id)
                            (format "  %s[\"%s\"]\n" id
                                    (string-replace "\"" "'" (map-elt title id))))
                          ids)
               (mapconcat (lambda (id)
                            (mapconcat (lambda (d) (format "  %s --> %s\n" d id))
                                       (funcall shown id)))
                          ids)))
      (_ (user-error "Unknown render format %S (table, ascii or mermaid)" format)))))

;;;###autoload
(defun denote-workflow-plan-render (file &optional format include-done)
  "Return the task graph of plan FILE rendered as FORMAT (default \"table\").
See `denote-workflow-plan--render-buffer' for INCLUDE-DONE."
  (with-current-buffer (find-file-noselect file)
    (denote-workflow-plan--render-buffer (or format "table") include-done)))

;;;###autoload
(defun org-dblock-write:denote-plan-dag (params)
  "Write the `denote-plan-dag' dynamic block described by PARAMS.
PARAMS accepts :format (table, ascii or mermaid) and :include-done."
  (let* ((format (format "%s" (or (plist-get params :format) "table")))
         (body (denote-workflow-plan--render-buffer format (plist-get params :include-done))))
    (if (equal format "table")
        (progn (insert (string-trim-right body))
               (forward-line 0)
               (org-table-align))
      (insert "#+begin_src " (if (equal format "mermaid") "mermaid" "text") "\n"
              body "#+end_src"))))

;;; ─── Closing and finalization ───────────────────────────────────────────────

(declare-function denote-workflow--mark-executed "denote-workflow" (file))
(declare-function orgx-mcp-close-task "orgx-mcp" (plan-file))

(defun denote-workflow-plan--question-metadata ()
  "Return metadata plist for the Org question heading at point.
Reads `:title', `:id', `:optional', `:default', `:tagged-question', and
`:line' without moving point."
  (let* ((tags (org-get-tags nil t))
         (opt-prop (org-entry-get (point) "OPTIONAL"))
         (opt-val (and opt-prop (string-trim opt-prop)))
         (default-prop (org-entry-get (point) "DEFAULT"))
         (default-val (and default-prop (string-trim default-prop))))
    (list :title (replace-regexp-in-string
                  "\\`QUESTION[ \t]+" ""
                  (org-get-heading t t t t))
          :id (or (org-entry-get (point) "CUSTOM_ID")
                  (org-entry-get (point) "ID"))
          :optional (or (and (member "optional" tags) t)
                        (and opt-val
                             (not (string-empty-p opt-val))
                             (not (member (downcase opt-val) '("nil" "no" "false")))))
          :default (when (and default-val (not (string-empty-p default-val)))
                     default-val)
          :tagged-question (and (member "question" tags) t)
          :line (line-number-at-pos (point) t))))

(defun denote-workflow-plan--log-question-resolution (note)
  "Transition the heading at point to \"ANSWERED\" and log NOTE in :LOGBOOK:."
  (save-excursion
    (let ((mark-active nil)
          (org-inhibit-logging t))
      (org-todo "ANSWERED"))
    (denote-workflow-common--insert-logbook-entry
     (format "- State \"ANSWERED\" from \"QUESTION\" %s \\\\\n  %s\n"
             (format-time-string "[%Y-%m-%d %a %H:%M]")
             note))))

;;;###autoload
(defun denote-workflow-plan-unresolved-questions (file)
  "Return unresolved QUESTION heading plists in FILE.
Scans FILE with `org-map-entries' for headings whose `org-get-todo-state'
is \"QUESTION\" (ignoring \"ANSWERED\", \"IGNORED\", and task states).
All `QUESTION' headings are collected, including those with the
`:question:' tag; each plist records `:tagged-question' when `:question:'
is present in the heading's local tags.

Each plist contains `:title', `:id', `:optional', `:default',
`:tagged-question', and `:line'."
  (with-current-buffer (find-file-noselect file)
    (save-excursion
      (save-restriction
        (widen)
        (let ((questions nil))
          (denote-workflow-common-map-entries
           (lambda ()
             (when (or (equal (org-get-todo-state) "QUESTION")
                       (looking-at-p "^\\*+ +QUESTION\\(?:[ \t]\\|$\\)"))
               (push (denote-workflow-plan--question-metadata) questions)))
           nil 'file)
          (nreverse questions))))))

;;;###autoload
(defun denote-workflow-plan-question-summary (file)
  "Return a summary plist of unresolved questions in FILE.
Keys: `:total', `:required', `:optional', `:with-default', and `:questions'.
A question is counted as required when neither `:optional' nor `:default'
is set."
  (let* ((questions (denote-workflow-plan-unresolved-questions file))
         (optional-count (length (seq-filter (lambda (q) (plist-get q :optional))
                                             questions)))
         (default-count (length (seq-filter (lambda (q) (plist-get q :default))
                                            questions)))
         (required-count (length (seq-filter
                                  (lambda (q)
                                    (and (not (plist-get q :optional))
                                         (not (plist-get q :default))))
                                  questions))))
    (list :total (length questions)
          :required required-count
          :optional optional-count
          :with-default default-count
          :questions questions)))

;;;###autoload
(defun denote-workflow-plan-accept-default-questions (file &optional include-optional)
  "Resolve unresolved QUESTION headings in FILE that specify a default.
Transitions every heading in the \"QUESTION\" state with a non-empty
`:DEFAULT:' property to \"ANSWERED\" and records \"Accepted default:
<default>\" in its `:LOGBOOK:' drawer.  When INCLUDE-OPTIONAL is
non-nil, also accept optional questions without a default, logging
\"Optional question deferred/accepted\".  Required questions stay open.

Saves FILE if modified and returns `(:accepted N :remaining M :file PATH)'."
  (with-current-buffer (find-file-noselect file)
    (save-excursion
      (save-restriction
        (widen)
        (let ((accepted 0)
              (remaining 0))
          (denote-workflow-common-map-entries
           (lambda ()
             (when (equal (org-get-todo-state) "QUESTION")
               (let* ((meta (denote-workflow-plan--question-metadata))
                      (default-val (plist-get meta :default)))
                 (cond
                  (default-val
                   (denote-workflow-plan--log-question-resolution
                    (format "Accepted default: %s" default-val))
                   (setq accepted (1+ accepted)))
                  ((and include-optional (plist-get meta :optional))
                   (denote-workflow-plan--log-question-resolution
                    "Optional question deferred/accepted")
                   (setq accepted (1+ accepted)))
                  (t
                   (setq remaining (1+ remaining)))))))
           nil 'file)
          (when (buffer-modified-p)
            (let ((save-silently t))
              (save-buffer)))
          (list :accepted accepted
                :remaining remaining
                :file (buffer-file-name)))))))

;;;###autoload
(defun denote-workflow-plan-sweep-open-questions (file)
  "Move any remaining open QUESTION or IGNORED headings in FILE to ANSWERED."
  (with-current-buffer (find-file-noselect file)
    (denote-workflow-common-map-entries
     (lambda ()
       (when (member (org-get-todo-state) '("QUESTION" "IGNORED"))
         (denote-workflow-plan--log-question-resolution
          "Resolved upon plan completion.")))
     nil 'file)
    (save-buffer)))

;;;###autoload
(defun denote-workflow-plan-close-plan (file)
  "Mark the plan note at FILE complete, executed, and close its agentic.org task.
Resolves any remaining open questions to ANSWERED, sets
`#+execution_status: complete', closes the corresponding TODO
heading in `agentic.org' via `orgx-mcp-close-task', and marks
the note executed via `denote-workflow--mark-executed' (which appends
`:x:' to the filetags and renames the file).

NOTE: In the denote-plan workflow, agents must ALWAYS ask the user
for explicit confirmation before calling this function or executing
these closeout steps. Marking a plan complete renames the note file,
updates document status, and primarily modifies `agentic.org' by
marking the standing TODO as DONE on the user's active agenda.

Returns the absolute path of the renamed plan file."
  (denote-workflow-plan-sweep-open-questions file)
  (denote-workflow-plan-set-execution-status file "complete")
  (when (fboundp 'orgx-mcp-close-task)
    (orgx-mcp-close-task file))
  (or (plist-get (denote-workflow--mark-executed file) :path) file))

;;; ─── Resolving which plan to resume ──────────────────────────────────────────

;;;###autoload
(defun denote-workflow-plan-resolve-note (identifier tags last-created kind)
  "Resolve the KIND note (e.g. \"plan\") to act on from IDENTIFIER.
IDENTIFIER may be:
- nil: prefer LAST-CREATED (the file this session created most recently)
  when it still exists; otherwise the most recently modified note
  tagged with TAGS, via `denote-mcp--find-notes'.
- a denote sequence signature (e.g. \"7a11c\"):
  `denote-workflow-common--find-by-sequence'.
- an absolute file path: returned as-is if it exists.
- a slug fragment: `denote-mcp--find-file'.
Signals an error if nothing resolves, rather than guessing.  Shared by
plans and trackers."
  (cond
   ((and (stringp identifier) (file-exists-p identifier))
    identifier)
   ((and identifier (denote-workflow-common--find-by-sequence identifier)))
   ((and identifier (denote-mcp--find-file identifier)))
   ((and (not identifier) last-created (file-exists-p last-created))
    last-created)
   ((not identifier)
    (or (when-let* ((note (car (denote-mcp--find-notes :tags tags :sort 'recent))))
          (denote-mcp--note-path note))
        (error "No %s note found in the denote directory" kind)))
   (t (error "Could not resolve a %s note for %S" kind identifier))))

;;;###autoload
(defun denote-workflow-plan-resolve-target (&optional identifier)
  "Resolve the plan note to resume from IDENTIFIER.
See `denote-workflow-plan-resolve-note'."
  (denote-workflow-plan-resolve-note
   identifier '("agent" "plan")
   (and (boundp 'denote-workflow-common--last-created-file) denote-workflow-common--last-created-file)
   "agent+plan"))

(provide 'denote-workflow-plan)
;;; denote-workflow-plan.el ends here
