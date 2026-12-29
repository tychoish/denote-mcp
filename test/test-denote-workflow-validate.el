;;; test-denote-workflow-validate.el --- Tests for the plan gate -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Code:

(require 'ert)
(require 'denote-workflow-validate)
(require 'orgx-maintenance)

(defconst test-denote-validate--keywords
  '((sequence "TODO" "INPROGRESS" "QUESTION" "|" "DONE" "ANSWERED" "IGNORED")))

(defmacro test-denote-validate--with-file (text &rest body)
  "Run BODY with `file' bound to a plan note containing TEXT."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "validate" t))
          (denote-directory dir)
          (org-todo-keywords test-denote-validate--keywords)
          (file (expand-file-name "20260101T000000--plan__agent_plan.org" dir)))
     (write-region ,text nil file nil 'silent)
     (unwind-protect (progn ,@body)
       (when-let* ((buffer (get-file-buffer file)))
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer))
       (delete-directory dir t))))

(defun test-denote-validate--rules (file)
  "Return the error rules reported for FILE."
  (mapcar (lambda (f) (plist-get f :rule))
          (plist-get (denote-workflow-validate-plan file) :errors)))

(ert-deftest test-denote-workflow-validate/reports-structural-errors ()
  (test-denote-validate--with-file
      "#+title: Bad
#+identifier: 20260101T000000

#+execution_status: proposed
* Tasks

** TODO 1. Numbered
:PROPERTIES:
:CUSTOM_ID: a
:DEPENDS: missing b
:END:

** TODO Other
:PROPERTIES:
:CUSTOM_ID: b
:DEPENDS: a
:END:

* Feedback

* Open Questions

** QUESTION Untagged

*** Response

* Goals

** Twice

** Twice
"
    (let ((rules (test-denote-validate--rules file)))
      (dolist (rule '("frontmatter-blank-line" "first-heading-spacing"
                      "missing-section" "section-order" "question-tag"
                      "empty-response" "duplicate-heading" "unknown-dependency"
                      "dependency-cycle" "manual-heading-enumeration"))
        (should (member rule rules))))))

(ert-deftest test-denote-workflow-validate/fix-is-safe-and-idempotent ()
  (test-denote-validate--with-file
      "#+title: Fix
#+identifier: 20260101T000000
#+signature:

#+execution_status: proposed
* Tasks

** TODO [#C] First :PROPERTIES: :CUSTOM_ID: a :END:

A long paragraph that goes well past the fill column so that filling has something real to wrap here.

#+begin_src text
a source line that is also deliberately much longer than the fill column and must not be wrapped at all
#+end_src

** TODO [#C] Second
:PROPERTIES:
:CUSTOM_ID: b
:DEPENDS: a
:END:
"
    (denote-workflow-validate-fix-plan file)
    (let ((fixed (with-temp-buffer (insert-file-contents file) (buffer-string))))
      (dolist (rule '("frontmatter-blank-line" "first-heading-spacing"))
        (should-not (member rule (test-denote-validate--rules file))))
      (should (string-match-p "TODO \\[#A\\] First\n:PROPERTIES:" fixed))
      (should (string-match-p "much longer than the fill column and must not be wrapped at all" fixed))
      (should (seq-every-p (lambda (line)
                             (or (< (length line) 80) (string-prefix-p "a source" line)))
                           (split-string fixed "\n")))
      (denote-workflow-validate-fix-plan file)
      (should (equal fixed (with-temp-buffer (insert-file-contents file) (buffer-string)))))))

(ert-deftest test-denote-workflow-validate/example-plan-passes ()
  (let ((example (expand-file-name
                  "~/garen/robots/skills/design/examples/denote-plan.org")))
    (skip-unless (file-exists-p example))
    (test-denote-validate--with-file
        (with-temp-buffer (insert-file-contents example) (buffer-string))
      (should-not (test-denote-validate--rules file)))))

(ert-deftest test-denote-workflow-validate/ignores-global-agenda-skip-function ()
  (let ((org-agenda-skip-function-global
         (lambda ()
           (when (member "EPIC" (org-get-tags nil t))
             (save-excursion (org-end-of-subtree t t))))))
    (test-denote-validate--with-file
        "#+title: Epic Plan
#+identifier: 20260101T000000
#+signature:
#+execution_status: proposed
#+created_at: [2026-01-01 Thu 00:00]
#+started:
#+finished:

* Overview
Overview.

* Prior Art
Prior art.

* Goals
Goals.

* Design
Design.

* Implementation Details
Details.

* Tasks

** TODO [/] Group :EPIC:
:PROPERTIES:
:CUSTOM_ID: epic-one
:END:

*** TODO [#A] First task
:PROPERTIES:
:CUSTOM_ID: task-one
:END:

*** TODO [#C] Second task
:PROPERTIES:
:CUSTOM_ID: task-two
:DEPENDS: task-one
:END:

* References
Refs.

* Assumptions
Assumptions.

* Open Questions

** QUESTION Pick one? :question:
:PROPERTIES:
:CUSTOM_ID: q-one
:END:

* Feedback
"
      (let ((result (denote-workflow-validate-plan file)))
        (should (equal (plist-get result :status) "ok"))
        (should (equal (plist-get result :ready) ["task-one"]))
        (should (equal (plist-get result :rounds) [["task-one"] ["task-two"]]))))))

(provide 'test-denote-workflow-validate)
;;; test-denote-workflow-validate.el ends here
