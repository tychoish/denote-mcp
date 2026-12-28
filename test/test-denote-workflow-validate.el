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
          (plist-get (denote-mcp-validate-plan file) :errors)))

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

(ert-deftest test-denote-workflow-validate/example-plan-passes ()
  (let ((example (expand-file-name
                  "~/garen/robots/skills/design/examples/denote-plan.org")))
    (skip-unless (file-exists-p example))
    (test-denote-validate--with-file
        (with-temp-buffer (insert-file-contents example) (buffer-string))
      (should-not (test-denote-validate--rules file)))))

(provide 'test-denote-workflow-validate)
;;; test-denote-workflow-validate.el ends here
