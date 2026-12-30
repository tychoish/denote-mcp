;;; denote-workflow-common.el --- Plan note helpers: frontmatter, drawers, questions -*- lexical-binding: t; -*-

;;; Commentary:
;; Helpers shared by the typed-note tools in `denote-workflow-notes': the plan
;; frontmatter template, property-drawer repair, sequence placement and
;; open-question answering.  Note creation itself lives in `denote-workflow-notes'.

;;; Code:

(require 'org)
(require 'org-element)
(require 'denote)
(require 'denote-mcp)

(defgroup denote-workflow nil
  "Plan, report, and tracker workflows built on Denote."
  :group 'denote-mcp
  :prefix "denote-workflow-")

(defcustom denote-workflow-project-tags
  '("casap" "asq" "sardis" "denote" "odem" "emacs" "singing" "politics"
    "fiction" "knitting" "essay")
  "Project tags that must agree between a parent note and its new child."
  :type '(repeat string)
  :group 'denote-workflow)

(defvar org-agenda-skip-function)
(defvar org-agenda-skip-function-global)

(defun denote-workflow-common-map-entries (func &optional match scope &rest skip)
  "Call `org-map-entries' with FUNC, MATCH, SCOPE, and SKIP ignoring agenda skips.
Structural scans of plan and tracker notes must inspect every heading,
including child tasks under `:EPIC:' headings, even when the session
binds `org-agenda-skip-function-global' or `org-agenda-skip-function'."
  (let ((org-agenda-skip-function nil)
        (org-agenda-skip-function-global nil))
    (apply #'org-map-entries func match scope skip)))

;; Plan skeleton: top-of-file frontmatter directives carrying execution status,
;; creation timestamp, and start/finish date stamps (#+execution_status:,
;; #+created_at:, #+started:, #+finished:).
;; Body sections live in the design skill template file, not in Elisp.
(defun denote-workflow-common--plan-template ()
  "Generate initial frontmatter directives for a plan note."
  (format "#+execution_status: proposed\n#+created_at: %s\n#+started:\n#+finished:\n\n"
          (format-time-string "[%Y-%m-%d %a %H:%M]")))

;;;###autoload
(defun denote-workflow-register-templates ()
  "Register `plan' and `tracker' entries in `denote-templates'.
Called explicitly rather than at load time so loading
`denote-workflow' never mutates global Denote state."
  (interactive)
  (setf (alist-get 'plan denote-templates)
        #'denote-workflow-common--plan-template)
  (setf (alist-get 'tracker denote-templates)
        #'denote-workflow-common--plan-template)
  denote-templates)

(defun denote-workflow-common--normalize-frontmatter ()
  "Tidy the plan frontmatter in the current buffer.
Ensure a `#+signature:' line follows `#+identifier:' (empty when the
note has no sequence), drop blank lines before `#+execution_status:'
and keep one blank line between the frontmatter and the first heading."
  (save-excursion
    (when (denote-mcp--org-keyword-entry "identifier")
      (unless (denote-mcp--org-keyword-entry "signature")
        (denote-mcp--org-set-keyword "signature" "" "identifier"))
      (when-let* ((status-entry (denote-mcp--org-keyword-entry "execution_status")))
        (goto-char (plist-get status-entry :begin))
        (while (and (not (bobp))
                    (save-excursion (forward-line -1) (looking-at-p "^[ \t]*$")))
          (forward-line -1)
          (delete-line))))
      (when-let* ((first-heading
                   (let (pos)
                     (denote-workflow-common-map-entries
                      (lambda ()
                        (unless pos (setq pos (point))))
                      nil 'file)
                     pos)))
        (goto-char first-heading)
        (when (and (not (bobp))
                   (save-excursion (forward-line -1)
                                   (not (looking-at-p "^[ \t]*$"))))
          (insert "\n")))))

(defun denote-workflow-common--leading-properties-drawer ()
  "Return the file-level `:PROPERTIES:' drawer element, or nil.
Matches both `property-drawer' (at top of buffer) and generic `drawer'
named PROPERTIES (which Org parses after leading `#+keyword:' lines)."
  (when (derived-mode-p 'org-mode)
    (save-excursion
      (save-restriction
        (widen)
        (let* ((ast (org-element-parse-buffer 'element))
               (top (car (org-element-contents ast))))
          (when (eq (org-element-type top) 'section)
            (seq-find
             (lambda (el)
               (or (eq (org-element-type el) 'property-drawer)
                   (and (eq (org-element-type el) 'drawer)
                        (string-equal-ignore-case
                         (or (org-element-property :drawer-name el) "")
                         "PROPERTIES"))))
             (org-element-contents top))))))))

(defun denote-workflow-common--drawer-property-entry (drawer key)
  "Return plist for property KEY inside DRAWER, or nil.
Matches KEY case-insensitively.  Keys: `:begin', `:end', `:key', `:value'."
  (when-let* ((cbegin (org-element-property :contents-begin drawer))
              (cend (org-element-property :contents-end drawer)))
    (let ((want (upcase key))
          (found nil))
      (save-excursion
        (save-restriction
          (widen)
          (goto-char cbegin)
          (while (and (not found) (< (point) cend))
            (when (looking-at "^:\\([A-Za-z0-9_-]+\\):[ \t]*\\(.*\\)$")
              (when (string= (upcase (match-string-no-properties 1)) want)
                (setq found
                      (list :begin (line-beginning-position)
                            :end (line-end-position)
                            :key (match-string-no-properties 1)
                            :value (string-trim (match-string-no-properties 2))))))
            (forward-line 1))))
      found)))

(defun denote-workflow-common--execution-field-value (key)
  "Return trimmed non-empty value for execution field KEY, or nil.
Checks leading `#+KEY:' first, then a file-level `:PROPERTIES:' drawer."
  (or (denote-mcp--org-keyword-value key)
      (when-let* ((drawer (denote-workflow-common--leading-properties-drawer))
                  (entry (denote-workflow-common--drawer-property-entry drawer key))
                  (val (plist-get entry :value))
                  ((not (string-empty-p val))))
        val)))

(defun denote-workflow-common--set-execution-field (key value)
  "Update existing execution field KEY to VALUE, returning non-nil on change.
Prefers leading `#+KEY:' keywords; falls back to an existing property
in a file-level `:PROPERTIES:' drawer.  Returns nil if absent in both."
  (cond
   ((denote-mcp--org-keyword-entry key)
    (denote-mcp--org-set-keyword key value)
    t)
   (t
    (when-let* ((drawer (denote-workflow-common--leading-properties-drawer))
                (entry (denote-workflow-common--drawer-property-entry drawer key))
                (raw-key (plist-get entry :key)))
      (save-excursion
        (goto-char (plist-get entry :begin))
        (delete-region (plist-get entry :begin) (plist-get entry :end))
        (insert (if (or (null value) (string-empty-p value))
                    (format ":%s:" raw-key)
                  (format ":%s: %s" raw-key value))))
      (ignore-errors (org-element-cache-reset))
      t))))

(defun denote-workflow-common--parse-inline-properties (props-raw)
  "Parse inline `:KEY: VALUE ...' string PROPS-RAW into an alist."
  (let ((props nil)
        (cur-k nil)
        (cur-v nil))
    (dolist (tok (split-string props-raw "[ \t]+" t))
      (if (and (string-prefix-p ":" tok) (string-suffix-p ":" tok)
               (> (length tok) 2))
          (progn
            (when cur-k
              (push (cons cur-k (string-join (nreverse cur-v) " ")) props))
            (setq cur-k (substring tok 1 -1)
                  cur-v nil))
        (push tok cur-v)))
    (when cur-k
      (push (cons cur-k (string-join (nreverse cur-v) " ")) props))
    (nreverse props)))

(defun denote-workflow-common--normalize-property-drawers ()
  "Fix malformed inline Org property drawers on headings.
Converts lines like:
  ** TODO [#A] Title :PROPERTIES: :CUSTOM_ID: slug :END:
into proper multiline Org property drawers via `org-edit-headline',
`org-set-tags', and `org-entry-put'."
  (save-excursion
    (denote-workflow-common-map-entries
     (lambda ()
       (let* ((raw-title (org-get-heading t t t t))
              (tags (org-get-tags nil t))
              (inline-p (and (member "END" tags)
                             (string-match
                              "\\`\\(.*?\\)[ \t]+:PROPERTIES:[ \t]*\\(.*\\)\\'"
                              raw-title))))
         (when inline-p
           (let ((clean-title (match-string 1 raw-title))
                 (props (denote-workflow-common--parse-inline-properties
                         (match-string 2 raw-title))))
             (org-set-tags (remove "END" tags))
             (org-edit-headline clean-title)
             (dolist (pair props)
               (org-entry-put (point) (car pair) (cdr pair)))))))
     nil 'file)))

(defvar denote-workflow-common--last-created-file nil
  "Absolute path of the most recently created plan/report note in this
Emacs session. Set by `denote-workflow-notes-create'. Read by
`denote-workflow-plan-resolve-target' (denote-plan skill) so an
argument-less denote-plan invocation can resume the plan it (or a
prior step in the same session) just created, instead of re-deriving
the file path from scratch via `ls'/`grep'.")

(defvar denote-workflow-common-directory
  (cond
   ((and (boundp 'denote-directory) (listp denote-directory))
    (file-name-as-directory (expand-file-name (car denote-directory))))
   ((and (boundp 'denote-directory) (stringp denote-directory))
    (file-name-as-directory (expand-file-name denote-directory)))
   ((fboundp 'denote-directory)
    (file-name-as-directory (expand-file-name (denote-directory))))
   (t (expand-file-name "~/denote/")))
  "Directory for agent-created plan and report notes.")

(defun denote-workflow-common--find-by-sequence (seq)
  "Return the path of the note whose signature is exactly SEQ, or nil."
  (when-let* ((note (car (denote-mcp--find-notes :sequence seq))))
    (denote-mcp--note-path note)))

(defun denote-workflow-common--next-child (parent)
  "Return the next free child signature under PARENT."
  (denote-mcp--with-scheme
    (denote-sequence-get-new 'child parent (denote-mcp--sequences))))

(defun denote-workflow-common--validate-tags-congruent (ref-file new-tags)
  "Signal an error when REF-FILE and NEW-TAGS carry disjoint project tags."
  (let* ((ref (cl-intersection (denote-retrieve-filename-keywords-as-list ref-file)
                               denote-workflow-project-tags :test #'string=))
         (new (cl-intersection new-tags denote-workflow-project-tags :test #'string=)))
    (when (and ref new (not (cl-intersection ref new :test #'string=)))
      (error "Tag incongruence: reference note has project tags %S but new note has %S"
             ref new))))

(defun denote-workflow-common--place-in-sequence (file-path sequence-or-parent tags)
  "Place FILE-PATH in SEQUENCE-OR-PARENT and return its new path.
Nil SEQUENCE-OR-PARENT leaves the file alone.
A parent signature like \"7f\" gets the next child, after checking that the
parent carries TAGS; an unused exact signature is assigned as given."
  (if (not (and sequence-or-parent file-path))
      file-path
    (if-let* ((target-file (denote-workflow-common--find-by-sequence sequence-or-parent)))
        (progn
          (denote-workflow-common--validate-tags-congruent target-file tags)
          (denote-mcp--set-sequence
           file-path (denote-workflow-common--next-child sequence-or-parent)))
      (denote-mcp--set-sequence file-path sequence-or-parent))))

;;; Open Questions

;; Answers are logged in the heading's :LOGBOOK: drawer (created when absent)
;; so they never land in body prose.

(defun denote-workflow-common--insert-logbook-entry (entry)
  "Insert ENTRY at the top of the current heading's `:LOGBOOK:' drawer.
Creates the drawer via `org-log-beginning' when absent."
  (let ((org-log-into-drawer "LOGBOOK"))
    (save-restriction
      (org-narrow-to-subtree)
      (goto-char (org-log-beginning t))
      (insert entry))))

(defun denote-workflow-common--answer-here (question-title answer-text &optional new-state)
  "Answer QUESTION-TITLE in the current buffer with ANSWER-TEXT.
Switch the heading to NEW-STATE (default \"ANSWERED\") and log the
transition and answer in its :LOGBOOK: drawer.  Does not save."
  (let ((state (or new-state "ANSWERED"))
        found)
    (save-excursion
      (denote-workflow-common-map-entries
       (lambda ()
         (when (and (not found)
                    (equal (org-get-heading t t t t) question-title))
           (setq found (point))))
       nil 'file)
      (unless found
        (error "Question heading %S not found" question-title))
      (goto-char found)
      (org-back-to-heading t)
      (let ((org-inhibit-logging t))
        (org-todo state))
      (denote-workflow-common--insert-logbook-entry
       (format "- State \"%-12s\" from \"QUESTION\"   %s \\\\\n  %s\n"
               state (format-time-string "[%Y-%m-%d %a %H:%M]")
               answer-text)))
    state))

;;;###autoload
(defun denote-workflow-common-answer-questions (file-or-slug answers)
  "Apply ANSWERS to the questions in FILE-OR-SLUG with one visit and one save.
ANSWERS is a list of (QUESTION-TITLE ANSWER-TEXT [NEW-STATE]).
Returns the absolute file path."
  (let ((file (if (file-exists-p file-or-slug)
                  file-or-slug
                (denote-mcp--find-file file-or-slug))))
    (unless file
      (error "Could not find file for %S" file-or-slug))
    (with-current-buffer (find-file-noselect file)
      (dolist (a answers)
        (apply #'denote-workflow-common--answer-here a))
      (when (buffer-modified-p)
        (let ((save-silently t)) (save-buffer)))
      (buffer-file-name))))

;;;###autoload
(defun denote-workflow-common-answer-question (file-or-slug question-title answer-text &optional new-state)
  "Mark QUESTION-TITLE in FILE-OR-SLUG as answered with ANSWER-TEXT.
Logs the state transition and answer note into the heading's :LOGBOOK: drawer.
NEW-STATE defaults to \"ANSWERED\"."
  (denote-workflow-common-answer-questions
   file-or-slug (list (list question-title answer-text new-state))))

(provide 'denote-workflow-common)
;;; denote-workflow-common.el ends here
