;;; denote-workflow-validate.el --- Composite gate for plan notes -*- lexical-binding: t; -*-

;; Author: Sam Kleinman <sam@tychoish.com>
;; Maintainer: Sam Kleinman <sam@tychoish.com>
;; Keywords: tools, denote, notes

;;; Commentary:
;; The structural rules for Denote plan notes, composed with
;; `orgx-lint-file', the task graph and single-note sequence integrity.

;;; Code:

(require 'org)
(require 'seq)
(require 'map)
(require 'subr-x)
(require 'denote-mcp)
(require 'denote-workflow-common)
(require 'denote-workflow-plan)

(declare-function orgx-lint-file "orgx-maintenance" (file &optional limit))
(declare-function orgx-fill-file "orgx-fill" (file &optional column dry-run))

(defconst denote-workflow-validate--sections
  '("Overview" "Prior Art" "Goals" "Design" "Implementation Details" "Tasks"
    "References" "Assumptions" "Open Questions" "Feedback")
  "Top-level sections every plan carries, in order.")

(defconst denote-workflow-validate--question-states '("QUESTION" "ANSWERED" "IGNORED")
  "TODO keywords that mark a heading as a question.")

(defun denote-workflow-validate--finding (severity rule message &optional position)
  "Return a finding of SEVERITY for RULE with MESSAGE at POSITION."
  (list :severity severity :rule rule :message message
        :line (if position (line-number-at-pos position t) 1)))

(defun denote-workflow-validate--headings ()
  "Return a plist per heading of the current buffer, in document order."
  (denote-workflow-common-map-entries
   (lambda ()
     (list :pos (point)
           :level (org-current-level)
           :title (org-get-heading t t t t)
           :todo (org-get-todo-state)
           :tags (org-get-tags nil t)
           :path (org-get-outline-path)
           :id (org-entry-get (point) "CUSTOM_ID")))
   nil 'file))

(defun denote-workflow-validate--frontmatter ()
  "Return findings for blank-line problems around the frontmatter."
  (save-excursion
    (let (findings)
      (when-let* ((status-entry (denote-mcp--org-keyword-entry "execution_status")))
        (goto-char (plist-get status-entry :begin))
        (when (and (not (bobp))
                   (progn (forward-line -1) (looking-at-p "^[ \t]*$")))
          (push (denote-workflow-validate--finding
                 "error" "frontmatter-blank-line"
                 "Blank line before #+execution_status:" (point))
                findings)))
      (let (first-heading)
        (denote-workflow-common-map-entries
         (lambda ()
           (unless first-heading (setq first-heading (point))))
         nil 'file)
        (when first-heading
          (goto-char first-heading)
          (when (and (not (bobp))
                     (progn (forward-line -1) (not (looking-at-p "^[ \t]*$"))))
            (push (denote-workflow-validate--finding
                   "error" "first-heading-spacing"
                   "No blank line before the first heading" (point))
                  findings))))
      findings)))

(defun denote-workflow-validate--sections-check (headings)
  "Return findings for missing or misordered sections among HEADINGS."
  (let* ((top (seq-filter (lambda (h) (= (plist-get h :level) 1)) headings))
         (titles (mapcar (lambda (h) (plist-get h :title)) top))
         (present (seq-filter (lambda (s) (member s titles))
                              denote-workflow-validate--sections))
         (actual (seq-filter (lambda (s) (member s denote-workflow-validate--sections))
                             titles))
         (findings (mapcar
                    (lambda (s)
                      (denote-workflow-validate--finding
                       "error" "missing-section" (format "Missing section * %s" s)))
                    (seq-difference denote-workflow-validate--sections titles))))
    (unless (equal actual present)
      (push (denote-workflow-validate--finding
             "error" "section-order"
             (format "Sections must be ordered: %s" (string-join present ", ")))
            findings))
    (when (and (member "Open Questions" titles) (member "Feedback" titles)
               (not (equal (cadr (member "Open Questions" titles)) "Feedback")))
      (push (denote-workflow-validate--finding
             "error" "section-order" "* Open Questions must precede * Feedback")
            findings))
    findings))

(defun denote-workflow-validate--heading-check (h)
  "Return findings local to the heading plist H."
  (let ((pos (plist-get h :pos))
        (title (plist-get h :title))
        (findings nil))
    (when (and (member (plist-get h :todo) denote-workflow-validate--question-states)
               (not (member "question" (plist-get h :tags))))
      (push (denote-workflow-validate--finding
             "error" "question-tag"
             (format "Question lacks the :question: tag: %s" title) pos)
            findings))
    (when (or (string-match-p ":EPIC:" title)
              (and (member "EPIC" (plist-get h :tags)) (not (plist-get h :todo))))
      (push (denote-workflow-validate--finding
             "error" "epic-placement"
             (format ":EPIC: must be a trailing tag on a TODO heading: %s" title) pos)
            findings))
    (when (and (equal title "Response")
               (save-excursion
                 (goto-char pos)
                 (org-end-of-meta-data t)
                 (or (eobp) (org-at-heading-p))))
      (push (denote-workflow-validate--finding
             "error" "empty-response" "Empty Response heading" pos)
            findings))
    findings))

(defun denote-workflow-validate--duplicates (headings)
  "Return findings for sibling HEADINGS that repeat a title."
  (let ((seen (make-hash-table :test #'equal))
        findings)
    (dolist (h headings findings)
      (let ((key (append (plist-get h :path) (list (plist-get h :title)))))
        (if (map-elt seen key)
            (push (denote-workflow-validate--finding
                   "error" "duplicate-heading"
                   (format "Duplicate heading: %s" (plist-get h :title))
                   (plist-get h :pos))
                  findings)
          (setf (map-elt seen key) t))))))

(defun denote-workflow-validate--cycle-members (graph)
  "Return the ids of GRAPH that sit on or behind a dependency cycle."
  (let* ((order (plist-get graph :order))
         (deps (plist-get graph :deps))
         (pending order)
         (progress t))
    (while (and pending progress)
      (let ((free (seq-remove (lambda (id)
                                (seq-some (lambda (d) (member d pending))
                                          (map-elt deps id)))
                              pending)))
        (setq progress free
              pending (seq-difference pending free))))
    pending))

(defun denote-workflow-validate--graph-check ()
  "Return findings for dependencies and priorities in the current buffer."
  (let* ((graph (denote-workflow-plan--graph))
         (order (plist-get graph :order))
         findings)
    (dolist (id order)
      (dolist (dep (map-elt (plist-get graph :deps) id))
        (unless (member dep order)
          (push (denote-workflow-validate--finding
                 "error" "unknown-dependency"
                 (format "%s depends on unknown task %s" id dep))
                findings))))
    (when-let* ((cyclic (denote-workflow-validate--cycle-members graph)))
      (push (denote-workflow-validate--finding
             "error" "dependency-cycle"
             (format "Dependency cycle involving: %s" (string-join cyclic ", ")))
            findings))
    (pcase-dolist (`(,id ,marker ,_ ,expected) (denote-workflow-plan--priority-drift))
      (push (denote-workflow-validate--finding
             "info" "priority-round"
             (format "%s belongs to round band [#%c]" id expected)
             (marker-position marker))
            findings))
    findings))

(defun denote-workflow-validate--legacy-check ()
  "Return warnings about hand-maintained ordering data."
  (save-excursion
    (let ((declared (progn (goto-char (point-min))
                           (re-search-forward "^[ \t]*:DEPENDS:" nil t)))
          findings)
      (when (ignore-errors
              (denote-workflow-plan--status-column (car (denote-workflow-plan--table-bounds))))
        (push (denote-workflow-validate--finding
               "warning" "status-column" "Execution Plan table carries a Status column")
              findings))
      (when declared
        (goto-char (point-min))
        (when (re-search-forward "^\\(?:\\* Execution Plan\\|Rounds:\\)[ \t]*$" nil t)
          (push (denote-workflow-validate--finding
                 "warning" "manual-ordering"
                 "Hand-written Execution Plan or Rounds: duplicates :DEPENDS:"
                 (match-beginning 0))
                findings)))
      findings)))

(defun denote-workflow-validate--buffer ()
  "Return the plan-structure findings for the current buffer."
  (org-with-wide-buffer
   (let ((headings (denote-workflow-validate--headings)))
     (append (denote-workflow-validate--frontmatter)
             (denote-workflow-validate--sections-check headings)
             (mapcan #'denote-workflow-validate--heading-check headings)
             (denote-workflow-validate--duplicates headings)
             (denote-workflow-validate--graph-check)
             (denote-workflow-validate--legacy-check)))))

(defun denote-workflow-validate--lint (file)
  "Return `orgx-lint-file' findings for FILE in the validator's shape."
  (require 'orgx-maintenance)
  (mapcar
   (lambda (finding)
     (let ((rule (plist-get finding :rule)))
       (list :severity (if (equal rule "manual-heading-enumeration")
                           "error"
                         (plist-get finding :severity))
             :rule rule
             :message (plist-get finding :evidence)
             :line (plist-get finding :line))))
   (plist-get (orgx-lint-file file 500) :findings)))

(defun denote-workflow-validate--sequence (file)
  "Return findings for FILE's sequence parent."
  (mapcar (lambda (message)
            (denote-workflow-validate--finding "error" "sequence" message))
          (append (plist-get (denote-mcp--verify-note file nil) :missing_parents) nil)))

;;;###autoload
(defun denote-workflow-validate-plan (file)
  "Run every plan gate on FILE and return a structured result plist."
  (let* ((findings (append (denote-workflow-validate--lint file)
                           (with-current-buffer (find-file-noselect file)
                             (denote-workflow-validate--buffer))
                           (denote-workflow-validate--sequence file)))
         (of (lambda (severity)
               (vconcat (seq-filter (lambda (f) (equal (plist-get f :severity) severity))
                                    findings))))
         (errors (funcall of "error"))
         (next (denote-workflow-plan-next-tasks file))
         (questions (denote-workflow-plan-question-summary file)))
    (list :status (if (seq-empty-p errors) "ok" "failed")
          :file file
          :errors errors
          :warnings (funcall of "warning")
          :info (funcall of "info")
          :ready (vconcat (mapcar (lambda (r) (plist-get r :id)) (plist-get next :ready)))
          :rounds (vconcat (mapcar (lambda (r) (vconcat (plist-get r :ids)))
                                   (plist-get next :rounds)))
          :questions (list :total (plist-get questions :total)
                           :required (plist-get questions :required))
          :next_fix_hints (vconcat (seq-uniq (mapcar (lambda (f) (plist-get f :rule))
                                                     errors))))))

;;;###autoload
(defun denote-workflow-validate-fix-plan (file)
  "Apply the safe mechanical fixes to the plan in FILE and save it.
The caller must ensure the visiting buffer has no unsaved edits."
  (with-current-buffer (find-file-noselect file)
    (org-with-wide-buffer
     (denote-workflow-common--normalize-frontmatter)
     (denote-workflow-plan--fix-drawers-maybe)
     (denote-workflow-plan--sync-priorities))
    (when (buffer-modified-p)
      (let ((save-silently t)) (save-buffer))))
  (require 'orgx-fill)
  (orgx-fill-file file))

(provide 'denote-workflow-validate)
;;; denote-workflow-validate.el ends here
