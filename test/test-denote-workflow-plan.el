;;; test-denote-workflow-plan.el --- Tests for batched plan updates -*- lexical-binding: t; -*-

;;; Commentary:
;; Covers `denote-workflow-plan-update', `denote-workflow-plan-next-tasks' and
;; the `denote_update_note' / `denote_next_tasks' / `denote_close_note' MCP
;; tools.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'denote-workflow)

(defconst test-aip--plan
  "#+title: Sample
#+filetags: :agent:plan:
#+TODO: TODO INPROGRESS BLOCKED | DONE CANCELED
#+TODO: QUESTION | ANSWERED
#+execution_status: proposed
#+started:
#+finished:

* Tasks
** TODO First
:PROPERTIES:
:CUSTOM_ID: first
:END:
** TODO Second
:PROPERTIES:
:CUSTOM_ID: second
:END:
** TODO Third
:PROPERTIES:
:CUSTOM_ID: third
:END:

* Execution Plan
| Task              | Dependencies    | Status |
|-------------------+-----------------+--------|
| [[#first][First]]   | —               | TODO   |
| [[#second][Second]] | [[#first][First]]  | TODO   |
| [[#third][Third]]   | [[#second][Second]] | TODO   |

* Assumptions
Body.

* Open Questions
** QUESTION Which backend? :question:
")

(defconst test-aip--tracker
  "#+title: Tracker
#+filetags: :agent:tracker:
#+TODO: TODO INPROGRESS BLOCKED | DONE CANCELLED
#+execution_status: proposed
#+started:
#+finished:

* Tasks
** Cat
*** TODO One
:PROPERTIES:
:ID: one
:END:
")

(defmacro test-aip--with-note (var kind &rest body)
  "Bind VAR to a temp note of KIND (`plan' or `tracker') while running BODY."
  (declare (indent 2))
  `(let* ((dir (make-temp-file "aip-test" t))
          (,var (expand-file-name
                 (format "20261121T120000--sample__agent_%s.org" ,kind) dir))
          (denote-directory dir))
     (unwind-protect
         (progn
           (with-temp-file ,var
             (insert (if (equal ,kind "plan") test-aip--plan test-aip--tracker)))
           ,@body)
       (when-let* ((b (get-file-buffer ,var))) (with-current-buffer b (set-buffer-modified-p nil)) (kill-buffer b))
       (delete-directory dir t))))

(defun test-aip--text (file)
  "Return the contents of FILE as a string."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(ert-deftest denote-workflow-plan-update-batches-and-syncs-table ()
  "One call flips several headings, re-derives the table and saves once."
  (test-aip--with-note f "plan"
    (let ((r (denote-workflow-plan-update
              f :transitions '(("first" . "DONE") ("second" . "INPROGRESS")))))
      (should (= (plist-get r :applied) 2))
      (should (= (plist-get r :total) 3))
      (should (= (plist-get r :open) 2))
      (should-not (plist-get r :all-done))
      (should-not (buffer-modified-p (get-file-buffer f)))
      (let ((text (test-aip--text f)))
        (should (string-match-p "^\\*\\* DONE First" text))
        (should (string-match-p "^\\*\\* INPROGRESS Second" text))
        (should (string-match-p "\\[\\[#first\\]\\[First\\]\\] +| — +| DONE" text))
        (should (string-match-p "\\[\\[#second\\]\\[Second\\]\\] +| \\[\\[#first\\]\\[First\\]\\] +| INPROGRESS" text))
        ;; Third depends on second, which changed: its own status is untouched.
        (should (string-match-p "\\[\\[#third\\]\\[Third\\]\\] +| \\[\\[#second\\]\\[Second\\]\\] +| TODO" text))))))

(ert-deftest denote-workflow-plan-update-ignores-active-region ()
  "A selected region must not cause unrelated tasks to transition."
  (test-aip--with-note file "plan"
    (with-current-buffer (find-file-noselect file)
      (transient-mark-mode 1)
      (goto-char (point-min))
      (push-mark (point-max) t t)
      (activate-mark)
      (denote-workflow-plan-update file :transitions '(("first" . "DONE")))
      (should (string-match-p "^\\*\\* DONE First" (buffer-string)))
      (should (string-match-p "^\\*\\* TODO Second" (buffer-string)))
      (should (string-match-p "^\\*\\* TODO Third" (buffer-string))))))

(ert-deftest denote-workflow-plan-update-unknown-id-changes-nothing ()
  "A bad id aborts before any heading is touched."
  (test-aip--with-note f "plan"
    (should-error (denote-workflow-plan-update
                   f :transitions '(("first" . "DONE") ("nope" . "DONE"))))
    (should (string-match-p "^\\*\\* TODO First" (with-current-buffer (get-file-buffer f) (buffer-string))))))

(ert-deftest denote-workflow-plan-update-marks-finished-plan-executed ()
  "All tasks done on a plan requests the x tag; a tracker never does."
  (test-aip--with-note f "plan"
    (let (marked)
      (cl-letf (((symbol-function 'denote-workflow--mark-executed)
                 (lambda (file) (setq marked file) nil)))
        (let ((r (denote-workflow-plan-update
                  f :transitions '(("first" . "DONE") ("second" . "DONE") ("third" . "CANCELED"))
                  :mark-executed t)))
          (should (plist-get r :all-done))
          (should (plist-get r :marked))
          (should (equal marked f))))))
  (test-aip--with-note f "tracker"
    (let (marked)
      (cl-letf (((symbol-function 'denote-workflow--mark-executed)
                 (lambda (file) (setq marked file) nil)))
        (let ((r (denote-workflow-plan-update
                  f :transitions '(("one" . "DONE")) :mark-executed t)))
          (should (plist-get r :all-done))
          (should-not (plist-get r :marked))
          (should-not marked))))))

(ert-deftest denote-workflow-plan-update-questions-are-not-tasks ()
  "An open QUESTION never blocks the all-done count."
  (test-aip--with-note f "plan"
    (let ((r (denote-workflow-plan-update
              f :transitions '(("first" . "DONE") ("second" . "DONE") ("third" . "DONE")))))
      (should (plist-get r :all-done))
      (should (= (plist-get r :total) 3)))))

(ert-deftest denote-workflow-plan-update-decisions-notes-answers-status ()
  "Decisions, notes, answers and execution status land in a single save."
  (test-aip--with-note f "plan"
    (denote-workflow-plan-update
     f
     :decisions '(("Use sqlite" "Because." nil nil)
                  ("Inline" "Short." nil "^\\* Assumptions"))
     :notes '(("^\\* Assumptions" . "Added later."))
     :answers '(("Which backend?" "sqlite"))
     :execution-status "in-progress")
    (let ((text (test-aip--text f))
          (ts-re "\\[[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\} [A-Za-z]+ [0-9]\\{2\\}:[0-9]\\{2\\}\\]"))
      (should (string-match-p "^\\* Decisions" text))
      (should (string-match-p (concat "^\\*\\* " ts-re " Use sqlite") text))
      (should (string-match-p ":STATUS:[ \t]+ACCEPTED" text))
      (should (string-match-p (concat "\\*Decision " ts-re ": Inline\\* Short\\.") text))
      (should (string-match-p "Added later\\." text))
      (should (string-match-p "^\\*\\* ANSWERED Which backend\\?" text))
      (should (string-match-p "^#\\+execution_status: in-progress" text))
      (should (string-match-p (concat "^#\\+started: " ts-re "$") text)))
    (denote-workflow-plan-update f :execution-status "complete")
    (let ((text (test-aip--text f))
          (ts-re "\\[[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\} [A-Za-z]+ [0-9]\\{2\\}:[0-9]\\{2\\}\\]"))
      (should (string-match-p "^#\\+execution_status: complete" text))
      (should (string-match-p (concat "^#\\+finished: " ts-re "$") text)))))

(ert-deftest denote-workflow-plan-next-tasks-rounds-and-ready ()
  "Ready tasks have every dependency done; rounds follow the dependency chain."
  (test-aip--with-note f "plan"
    (let ((r (denote-workflow-plan-next-tasks f)))
      (should (equal (mapcar (lambda (x) (plist-get x :id)) (plist-get r :ready)) '("first")))
      (should (equal (mapcar (lambda (x) (plist-get x :round)) (plist-get r :rounds)) '(1 2 3))))
    (denote-workflow-plan-update f :transitions '(("first" . "DONE")))
    (let ((r (denote-workflow-plan-next-tasks f)))
      (should (equal (mapcar (lambda (x) (plist-get x :id)) (plist-get r :ready)) '("second")))
      (should (= (alist-get "DONE" (plist-get r :counts) 0 nil #'equal) 1)))))

(ert-deftest denote-workflow-notes-update-tool-and-close-guard ()
  "The denote_update_note tool batches work; denote_close_note needs confirmation."
  (test-aip--with-note f "plan"
    (let* ((tools (mcpkit-service-tools (mcpkit-get-service 'denote-workflow)))
           (call (lambda (name args)
                   (let (err val)
                     (funcall (mcpkit-tool-handler (map-elt tools name)) args
                              (lambda (e v) (setq err e val v)))
                     (list err val)))))
      (let ((res (funcall call "denote_update_note"
                          `(:note ,f :transitions [(:id "first" :status "DONE")
                                                   (:id "second" :status "INPROGRESS")]))))
        (should-not (car res))
        (should (equal (plist-get (cadr res) :applied) 2))
        (should (equal (plist-get (cadr res) :open) 2))
        (should (eq (plist-get (cadr res) :all_done) :json-false)))
      (let ((res (funcall call "denote_next_tasks" `(:note ,f))))
        (should-not (car res))
        (should (equal (plist-get (cadr res) :ready) [])))
      (should (car (funcall call "denote_close_note" `(:note ,f))))
      (should (car (funcall call "denote_close_note" `(:note ,f :confirmed :json-false))))
      ;; Completing all tasks via denote_update_note without mark_executed does not tag :x:.
      (let ((res (funcall call "denote_update_note"
                          `(:note ,f :transitions [(:id "second" :status "DONE")
                                                   (:id "third" :status "DONE")]))))
        (should-not (car res))
        (should (eq (plist-get (cadr res) :all_done) t))
        (should (eq (plist-get (cadr res) :marked_executed) :json-false))))))

(ert-deftest denote-workflow-plan-update-refreshes-statistics-cookies ()
  "Transitioning child tasks updates parent [/] statistics cookies."
  (test-aip--with-note f "tracker"
    (with-temp-file f
      (insert "#+title: Tracker\n#+filetags: :agent:tracker:\n"
              "#+TODO: TODO INPROGRESS BLOCKED | DONE CANCELLED\n"
              "* Tasks\n** Cat\n*** TODO [/] Parent\n:PROPERTIES:\n:ID: parent\n:END:\n"
              "**** TODO Child A\n:PROPERTIES:\n:ID: child-a\n:END:\n"
              "**** TODO Child B\n:PROPERTIES:\n:ID: child-b\n:END:\n"))
    (denote-workflow-plan-update f :transitions '(("child-a" . "DONE")))
    (should (string-match-p "^\\*\\*\\* TODO \\[1/2\\] Parent" (test-aip--text f)))))

(ert-deftest denote-workflow-plan-unresolved-questions-parses-properties ()
  "Unresolved QUESTION headings are collected with optional/default metadata."
  (test-aip--with-note f "plan"
    (with-temp-file f
      (insert "#+title: Questions\n"
              "#+filetags: :agent:plan:\n"
              "#+TODO: TODO INPROGRESS BLOCKED | DONE CANCELED\n"
              "#+TODO: QUESTION | ANSWERED\n"
              "#+execution_status: in-review\n\n"
              "* Open Questions\n"
              "** ANSWERED Already decided :question:\n"
              ":PROPERTIES:\n:CUSTOM_ID: q-done\n:END:\n"
              "** QUESTION Required core choice :question:\n"
              ":PROPERTIES:\n:CUSTOM_ID: q-req\n:OPTIONAL: nil\n:END:\n"
              "** QUESTION Storage backend :question:\n"
              ":PROPERTIES:\n:ID: q-def\n:DEFAULT:  sqlite  \n:END:\n"
              "** QUESTION Telemetry format :question:optional:\n"
              ":PROPERTIES:\n:CUSTOM_ID: q-opt-tag\n:END:\n"
              "** QUESTION Extra validation :question:\n"
              ":PROPERTIES:\n:CUSTOM_ID: q-opt-prop\n:OPTIONAL: t\n:DEFAULT: strict\n:END:\n"))
    (let ((qs (denote-workflow-plan-unresolved-questions f)))
      (should (= (length qs) 4))
      (let ((q1 (nth 0 qs))
            (q2 (nth 1 qs))
            (q3 (nth 2 qs))
            (q4 (nth 3 qs)))
        (should (equal (plist-get q1 :title) "Required core choice"))
        (should (equal (plist-get q1 :id) "q-req"))
        (should-not (plist-get q1 :optional))
        (should-not (plist-get q1 :default))
        (should (plist-get q1 :tagged-question))
        (should (integerp (plist-get q1 :line)))
        (should (equal (plist-get q2 :id) "q-def"))
        (should-not (plist-get q2 :optional))
        (should (equal (plist-get q2 :default) "sqlite"))
        (should (equal (plist-get q3 :id) "q-opt-tag"))
        (should (plist-get q3 :optional))
        (should-not (plist-get q3 :default))
        (should (equal (plist-get q4 :id) "q-opt-prop"))
        (should (plist-get q4 :optional))
        (should (equal (plist-get q4 :default) "strict"))))))

(ert-deftest denote-workflow-plan-question-summary-counts ()
  "Summary distinguishes required questions from optional and defaulted ones."
  (test-aip--with-note f "plan"
    (with-temp-file f
      (insert "#+title: Summary\n"
              "#+filetags: :agent:plan:\n"
              "#+TODO: QUESTION | ANSWERED\n\n"
              "* Open Questions\n"
              "** QUESTION Required one :question:\n"
              "** QUESTION Defaulted only :question:\n"
              ":PROPERTIES:\n:DEFAULT: yes\n:END:\n"
              "** QUESTION Optional tag only :question:optional:\n"
              "** QUESTION Optional with default :question:\n"
              ":PROPERTIES:\n:OPTIONAL: t\n:DEFAULT: auto\n:END:\n"
              "** ANSWERED Closed question :question:\n"))
    (let ((summary (denote-workflow-plan-question-summary f)))
      (should (= (plist-get summary :total) 4))
      (should (= (plist-get summary :required) 1))
      (should (= (plist-get summary :optional) 2))
      (should (= (plist-get summary :with-default) 2))
      (should (= (length (plist-get summary :questions)) 4)))))

(ert-deftest denote-workflow-plan-accept-default-questions-resolves-and-logs ()
  "Defaulted questions become ANSWERED with LOGBOOK notes; required stay open."
  (test-aip--with-note f "plan"
    (with-temp-file f
      (insert "#+title: Accept\n"
              "#+filetags: :agent:plan:\n"
              "#+TODO: QUESTION | ANSWERED\n\n"
              "* Open Questions\n"
              "** QUESTION Required one :question:\n"
              "** QUESTION Defaulted one :question:\n"
              ":PROPERTIES:\n:DEFAULT: sqlite\n:END:\n"
              "** QUESTION Optional without default :question:optional:\n"))
    (let ((res (denote-workflow-plan-accept-default-questions f)))
      (should (= (plist-get res :accepted) 1))
      (should (= (plist-get res :remaining) 2))
      (should (equal (plist-get res :file) f))
      (should-not (buffer-modified-p (get-file-buffer f)))
      (let ((text (test-aip--text f)))
        (should (string-match-p "^\\*\\* QUESTION Required one" text))
        (should (string-match-p "^\\*\\* ANSWERED Defaulted one" text))
        (should (string-match-p "Accepted default: sqlite" text))
        (should (string-match-p "^\\*\\* QUESTION Optional without default" text))))
    (let ((res (denote-workflow-plan-accept-default-questions f t)))
      (should (= (plist-get res :accepted) 1))
      (should (= (plist-get res :remaining) 1))
      (let ((text (test-aip--text f)))
        (should (string-match-p "^\\*\\* ANSWERED Optional without default" text))
        (should (string-match-p "Optional question deferred/accepted" text))
        (should (string-match-p "^\\*\\* QUESTION Required one" text))))))

(ert-deftest denote-workflow-plan-set-execution-status-review-and-approved ()
  "Execution status supports in-review and approved without altering timestamps."
  (test-aip--with-note f "plan"
    (denote-workflow-plan-set-execution-status f "in-review")
    (let ((text (test-aip--text f)))
      (should (string-match-p "^#\\+execution_status: in-review$" text))
      (should (string-match-p "^#\\+started:\\s-*$" text))
      (should (string-match-p "^#\\+finished:\\s-*$" text)))
    (denote-workflow-plan-set-execution-status f "approved")
    (let ((text (test-aip--text f)))
      (should (string-match-p "^#\\+execution_status: approved$" text))
      (should (string-match-p "^#\\+started:\\s-*$" text))
      (should (string-match-p "^#\\+finished:\\s-*$" text)))))

(ert-deftest denote-workflow-plan-no-signoff-mcp-tool-exposed ()
  "Interactive review sign-off is not exposed as an MCP tool."
  (let ((workflow-tools (mcpkit-service-tools (mcpkit-get-service 'denote-workflow)))
        (base-tools (mcpkit-service-tools denote-mcp-service)))
    (seq-do
     (lambda (name)
       (should-not (string-match-p "sign\\|approv" name)))
     (append (map-keys workflow-tools) (map-keys base-tools)))))

(defconst test-denote-plan--depends-note
  "#+title: Depends
#+execution_status: proposed

* Tasks

** TODO [#B] First
:PROPERTIES:
:CUSTOM_ID: a
:END:

** TODO Second
:PROPERTIES:
:CUSTOM_ID: b
:DEPENDS: a
:END:

** TODO Third
:PROPERTIES:
:CUSTOM_ID: c
:DEPENDS: b, a
:END:
")

(defmacro test-denote-plan--with-note (text &rest body)
  "Run BODY with `file' bound to a plan note containing TEXT."
  (declare (indent 1))
  `(let ((file (make-temp-file "plan" nil "__agent_plan.org" ,text)))
     (unwind-protect (progn ,@body)
       (when-let* ((buffer (get-file-buffer file)))
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer))
       (delete-file file))))

(ert-deftest test-denote-workflow-plan/depends-rounds-and-ready ()
  (test-denote-plan--with-note test-denote-plan--depends-note
    (let ((r (denote-workflow-plan-next-tasks file)))
      (should (equal (mapcar (lambda (x) (plist-get x :id)) (plist-get r :ready)) '("a")))
      (should (equal (mapcar (lambda (x) (plist-get x :ids)) (plist-get r :rounds))
                     '(("a") ("b") ("c")))))))

(ert-deftest test-denote-workflow-plan/depends-cycle-terminates ()
  (test-denote-plan--with-note
      (string-replace ":CUSTOM_ID: a\n" ":CUSTOM_ID: a\n:DEPENDS: c\n"
                      test-denote-plan--depends-note)
    (should-not (plist-get (denote-workflow-plan-next-tasks file) :ready))))

(ert-deftest test-denote-workflow-plan/update-syncs-priorities-without-table ()
  (test-denote-plan--with-note test-denote-plan--depends-note
    (denote-workflow-plan-update file :transitions '(("a" . "DONE")))
    (with-temp-buffer
      (insert-file-contents file)
      (let ((text (buffer-string)))
        (should (string-match-p "DONE \\[#A\\] First" text))
        (should (string-match-p "\\[#B\\] Second" text))
        (should (string-match-p "\\[#C\\] Third" text))))))

(ert-deftest test-denote-workflow-plan/table-without-status-column ()
  (test-denote-plan--with-note
      "#+title: Legacy\n#+execution_status: proposed\n\n* Tasks\n\n** TODO One\n:PROPERTIES:\n:CUSTOM_ID: one\n:END:\n\n* Execution Plan\n\n| Task | Dependencies |\n|------+--------------|\n| [[#one][One]] | |\n"
    (should (= (plist-get (denote-workflow-plan-update file :transitions '(("one" . "DONE")))
                          :applied)
               1))
    (should (equal (mapcar (lambda (x) (plist-get x :ids))
                           (plist-get (denote-workflow-plan-next-tasks file) :rounds))
                   '(("one"))))))

(ert-deftest test-denote-workflow-plan/render-formats-and-dblock ()
  (test-denote-plan--with-note test-denote-plan--depends-note
    (should (string-match-p "| 2 +| \\[\\[#b\\]\\|| 2 | \\[\\[#b\\]" (denote-workflow-plan-render file)))
    (should (string-match-p "Round 2\n  b \\[TODO\\] <- a" (denote-workflow-plan-render file "ascii")))
    (should (string-match-p "a --> b" (denote-workflow-plan-render file "mermaid")))
    (should-error (denote-workflow-plan-render file "svg"))
    (with-current-buffer (find-file-noselect file)
      (goto-char (point-max))
      (insert "\n#+begin: denote-plan-dag :format mermaid\n#+end:\n")
      (org-update-all-dblocks)
      (should (string-match-p "#\\+begin_src mermaid" (buffer-string))))))

(ert-deftest test-denote-workflow-plan/failed-update-changes-nothing ()
  (test-denote-plan--with-note test-denote-plan--depends-note
    (should-error (denote-workflow-plan-update
                   file :transitions '(("a" . "DONE"))
                   :notes '(("no such heading" . "text"))))
    (with-current-buffer (find-file-noselect file)
      (should-not (buffer-modified-p))
      (should (equal (buffer-string) test-denote-plan--depends-note)))))

(ert-deftest test-denote-workflow-plan/transition-log-is-saved ()
  (let ((org-todo-keywords '((sequence "TODO" "|" "DONE(d!)")))
        (org-log-into-drawer t))
    (test-denote-plan--with-note test-denote-plan--depends-note
      (denote-workflow-plan-update file :transitions '(("a" . "DONE")))
      (should-not (memq 'org-add-log-note (default-value 'post-command-hook)))
      (with-current-buffer (find-file-noselect file)
        (should-not (buffer-modified-p))
        (should (string-match-p "State \"DONE\"" (buffer-string)))))))

(ert-deftest test-denote-workflow-plan/org-keywords-ignore-src-blocks ()
  (let ((content (concat "#+title: Header Test\n"
                         "#+identifier: 20260101T000000\n"
                         "#+signature: 7a\n"
                         "#+execution_status: proposed\n"
                         "#+started:\n"
                         "\n"
                         "* Example\n"
                         "#+begin_src org\n"
                         "#+signature: fake\n"
                         "#+execution_status: fake\n"
                         "#+end_src\n")))
    (test-denote-plan--with-note content
      (with-current-buffer (find-file-noselect file)
        (should (equal (denote-mcp--org-keyword-value "signature") "7a"))
        (should (equal (denote-mcp--org-keyword-value "execution_status") "proposed"))
        (denote-workflow-plan--set-execution-status-here "in-progress")
        (should (equal (denote-mcp--org-keyword-value "execution_status") "in-progress"))
        (should (string-match-p "#\\+signature: fake" (buffer-string)))
        (should (string-match-p "#\\+execution_status: fake" (buffer-string)))))))

(ert-deftest test-denote-workflow-plan/execution-status-drawer-fallback ()
  "Execution status helpers handle legacy file-level :PROPERTIES: drawers."
  (let ((content (concat "#+title: Legacy Drawer\n"
                         "#+identifier: 20260102T000000\n"
                         "#+signature: 7b\n"
                         "\n"
                         ":PROPERTIES:\n"
                         ":EXECUTION_STATUS: proposed\n"
                         ":STARTED:\n"
                         ":FINISHED:\n"
                         ":END:\n"
                         "\n"
                         "* Tasks\n"
                         "** DONE One\n"
                         ":PROPERTIES:\n"
                         ":CUSTOM_ID: one\n"
                         ":END:\n"))
        (ts-re "\\[[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\} [A-Za-z]+ [0-9]\\{2\\}:[0-9]\\{2\\}\\]"))
    (test-denote-plan--with-note content
      (with-current-buffer (find-file-noselect file)
        (should (equal (denote-workflow-common--execution-field-value "execution_status")
                       "proposed"))
        (denote-workflow-plan--set-execution-status-here "in-progress")
        (should (equal (denote-workflow-common--execution-field-value "execution_status")
                       "in-progress"))
        (should (string-match-p (concat "^:STARTED: " ts-re "$") (buffer-string)))
        (should-not (string-match-p "^#\\+execution_status:" (buffer-string)))
        (denote-workflow-plan--set-execution-status-here "complete")
        (should (equal (denote-workflow-common--execution-field-value "execution_status")
                       "complete"))
        (should (string-match-p (concat "^:FINISHED: " ts-re "$") (buffer-string)))))
    (test-denote-plan--with-note content
      (let ((status (denote-workflow-notes-plan-close-status file)))
        (should (equal (plist-get status :execution-status) "proposed"))
        (should (plist-get status :ready))))
    (test-denote-plan--with-note content
      (let* ((res (denote-workflow--mark-executed file))
             (new-file (plist-get res :path)))
        (unwind-protect
            (let ((text (test-aip--text new-file)))
              (should (string-match-p "^:EXECUTION_STATUS: complete$" text))
              (should-not (string-match-p "^#\\+execution_status:" text)))
          (when-let* ((buf (and new-file (get-file-buffer new-file))))
            (with-current-buffer buf (set-buffer-modified-p nil))
            (kill-buffer buf)))))
    (test-denote-plan--with-note "#+title: Plain Note\n\n* Body\n"
      (with-current-buffer (find-file-noselect file)
        (should-error (denote-workflow-plan--set-execution-status-here "complete")
                      :type 'error)))))

(ert-deftest test-denote-workflow-plan/tracker-move-preserves-kill-ring ()
  (let ((content (concat "#+title: Tracker\n"
                         "* Tasks\n"
                         "** Alpha\n"
                         "*** TODO [#B] Move me\n"
                         ":PROPERTIES:\n"
                         ":ID: move-me\n"
                         ":END:\n"
                         "Task body.\n"
                         "** Beta\n"))
        (kill-ring (list "keep-me")))
    (test-denote-plan--with-note content
      (denote-workflow-tracker-move file "move-me" "Beta")
      (should (equal kill-ring '("keep-me")))
      (with-current-buffer (find-file-noselect file)
        (let ((pos (org-find-property "ID" "move-me")))
          (should pos)
          (goto-char pos)
          (should (= (org-current-level) 3))
          (should (equal (org-get-outline-path) '("Tasks" "Beta")))
          (should (string-match-p "Task body\\." (buffer-string))))))))

(ert-deftest test-denote-workflow-plan/unresolved-questions-without-todo-keyword ()
  (let ((org-todo-keywords '((sequence "TODO" "|" "DONE"))))
    (test-denote-plan--with-note
        "#+title: Sample\n\n* Open Questions\n** QUESTION Which way? :question:\n** QUESTIONfoo Not a question\n"
      (let ((qs (denote-workflow-plan-unresolved-questions file)))
        (should (= (length qs) 1))
        (should (equal (plist-get (car qs) :title) "Which way?"))))))

(ert-deftest test-denote-workflow-plan/custom-id-only-next-tasks-and-update ()
  "Plans with :CUSTOM_ID: and :DEPENDS: work with no Execution Plan table."
  (let ((content (concat "#+title: Modern Plan\n"
                         "#+filetags: :agent:plan:\n"
                         "#+TODO: TODO INPROGRESS BLOCKED | DONE CANCELED\n"
                         "#+TODO: QUESTION | ANSWERED\n"
                         "#+execution_status: proposed\n\n"
                         "* Tasks\n"
                         "** TODO Silo module\n"
                         ":PROPERTIES:\n"
                         ":CUSTOM_ID: dw-silo-module\n"
                         ":END:\n"
                         "** TODO Router wiring\n"
                         ":PROPERTIES:\n"
                         ":CUSTOM_ID: dw-router\n"
                         ":DEPENDS: dw-silo-module\n"
                         ":END:\n"
                         "** TODO Final smoke test\n"
                         ":PROPERTIES:\n"
                         ":CUSTOM_ID: dw-smoke\n"
                         ":DEPENDS: dw-router\n"
                         ":END:\n\n"
                         "* Open Questions\n"
                         "** QUESTION Keep cache? :question:\n")))
    (test-denote-plan--with-note content
      (let ((r (denote-workflow-plan-next-tasks file)))
        (should (equal (mapcar (lambda (x) (plist-get x :id))
                               (plist-get r :ready))
                       '("dw-silo-module")))
        (should (equal (plist-get r :rounds)
                       '((:round 1 :ids ("dw-silo-module"))
                         (:round 2 :ids ("dw-router"))
                         (:round 3 :ids ("dw-smoke")))))
        (should (= (alist-get "TODO" (plist-get r :counts) 0 nil #'equal) 3)))
      (let ((u (denote-workflow-plan-update
                file :transitions '(("dw-silo-module" . "INPROGRESS")))))
        (should (= (plist-get u :applied) 1))
        (should (= (plist-get u :total) 3))
        (should (= (plist-get u :open) 3))
        (should-not (plist-get u :all-done)))
      (let ((r (denote-workflow-plan-next-tasks file)))
        (should-not (plist-get r :ready))
        (should (= (alist-get "INPROGRESS" (plist-get r :counts) 0 nil #'equal) 1))
        (should (= (alist-get "TODO" (plist-get r :counts) 0 nil #'equal) 2)))
      (let ((u (denote-workflow-plan-update
                file :transitions '(("dw-silo-module" . "DONE")))))
        (should (= (plist-get u :applied) 1))
        (should (= (plist-get u :total) 3))
        (should (= (plist-get u :open) 2))
        (should-not (plist-get u :all-done)))
      (let ((r (denote-workflow-plan-next-tasks file)))
        (should (equal (mapcar (lambda (x) (plist-get x :id))
                               (plist-get r :ready))
                       '("dw-router")))
        (should (= (alist-get "DONE" (plist-get r :counts) 0 nil #'equal) 1))
        (should (= (alist-get "TODO" (plist-get r :counts) 0 nil #'equal) 2)))
      (let ((u (denote-workflow-plan-update
                file :transitions '(("dw-router" . "DONE")
                                    ("dw-smoke" . "DONE")))))
        (should (= (plist-get u :applied) 2))
        (should (= (plist-get u :total) 3))
        (should (= (plist-get u :open) 0))
        (should (plist-get u :all-done))))))

(ert-deftest test-denote-workflow-plan/custom-id-without-depends-or-table ()
  "Tasks with :CUSTOM_ID: but neither :DEPENDS: nor a table are all ready."
  (let ((content (concat "#+title: Flat Plan\n"
                         "#+filetags: :agent:plan:\n"
                         "#+TODO: TODO INPROGRESS BLOCKED | DONE CANCELED\n"
                         "#+execution_status: proposed\n\n"
                         "* Tasks\n"
                         "** TODO Alpha\n"
                         ":PROPERTIES:\n"
                         ":CUSTOM_ID: alpha\n"
                         ":END:\n"
                         "** TODO Beta\n"
                         ":PROPERTIES:\n"
                         ":CUSTOM_ID: beta\n"
                         ":END:\n")))
    (test-denote-plan--with-note content
      (let ((r (denote-workflow-plan-next-tasks file)))
        (should (equal (mapcar (lambda (x) (plist-get x :id))
                               (plist-get r :ready))
                       '("alpha" "beta")))
        (should (equal (plist-get r :rounds)
                       '((:round 1 :ids ("alpha" "beta")))))
        (should (= (alist-get "TODO" (plist-get r :counts) 0 nil #'equal) 2)))
      (let ((u (denote-workflow-plan-update
                file :transitions '(("alpha" . "INPROGRESS")))))
        (should (= (plist-get u :applied) 1))
        (should (= (plist-get u :total) 2))
        (should (= (plist-get u :open) 2))))))

(ert-deftest test-denote-workflow-plan/update-handles-narrowed-buffer ()
  "Transitioning and counting operate on the full buffer even when narrowed."
  (let ((content (concat "#+title: Narrowed\n"
                         "#+filetags: :agent:plan:\n"
                         "#+TODO: TODO INPROGRESS BLOCKED | DONE CANCELED\n"
                         "#+execution_status: proposed\n\n"
                         "* Tasks\n"
                         "** TODO First\n"
                         ":PROPERTIES:\n"
                         ":CUSTOM_ID: dw-silo-module\n"
                         ":END:\n"
                         "** TODO Second\n"
                         ":PROPERTIES:\n"
                         ":CUSTOM_ID: dw-next\n"
                         ":DEPENDS: dw-silo-module\n"
                         ":END:\n")))
    (test-denote-plan--with-note content
      (with-current-buffer (find-file-noselect file)
        (goto-char (point-min))
        (search-forward "Second")
        (org-narrow-to-subtree)
        (let ((u (denote-workflow-plan-update
                  file :transitions '(("dw-silo-module" . "INPROGRESS")))))
          (should (= (plist-get u :applied) 1))
          (should (= (plist-get u :total) 2))
          (should (= (plist-get u :open) 2)))
        (should (buffer-narrowed-p))
        (widen)
        (let ((text (buffer-string)))
          (should (string-match-p "^\\*\\* INPROGRESS .*First" text))
          (should (string-match-p "^\\*\\* TODO .*Second" text)))))))

(ert-deftest test-denote-workflow-plan/empty-custom-id-falls-back-to-id ()
  "An empty :CUSTOM_ID: does not shadow a non-empty :ID:."
  (let ((content (concat "#+title: Fallback ID\n"
                         "#+filetags: :agent:plan:\n"
                         "#+TODO: TODO INPROGRESS | DONE\n"
                         "#+execution_status: proposed\n\n"
                         "* Tasks\n"
                         "** TODO Task\n"
                         ":PROPERTIES:\n"
                         ":CUSTOM_ID: \n"
                         ":ID: fallback-id\n"
                         ":END:\n")))
    (test-denote-plan--with-note content
      (let ((r (denote-workflow-plan-next-tasks file)))
        (should (equal (mapcar (lambda (x) (plist-get x :id))
                               (plist-get r :ready))
                       '("fallback-id"))))
      (let ((u (denote-workflow-plan-update
                file :transitions '(("fallback-id" . "INPROGRESS")))))
        (should (= (plist-get u :applied) 1))
        (should (= (plist-get u :total) 1))
        (should (= (plist-get u :open) 1))))))

(provide 'test-denote-workflow-plan)
;;; test-denote-workflow-plan.el ends here
