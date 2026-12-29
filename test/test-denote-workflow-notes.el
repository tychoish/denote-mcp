;;; test-denote-workflow-notes.el --- Tests for typed notes -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'mcpkit)
(require 'denote-workflow)

(defun test-denote-notes--call (name &rest args)
  "Call the denote tool NAME with ARGS and return its result."
  (funcall (mcpkit-tool-handler
            (gethash name (mcpkit-service-tools
                           (if (member name '("denote_create_note" "denote_append_body"))
                               denote-mcp-service
                             (mcpkit-get-service 'denote-workflow)))))
           args (lambda (err r) (when err (error "%s" err)) r)))

(defmacro test-denote-notes--with-dir (&rest body)
  "Run BODY with a scratch `denote-directory' and no agentic.org capture."
  (declare (indent 0))
  `(let* ((dir (make-temp-file "denote-notes-" t))
          (denote-directory dir)
          (captured nil))
     (unwind-protect
         (cl-letf (((symbol-function 'denote-workflow-notes--capture)
                    (lambda (id title) (push (cons id title) captured) t)))
           ,@body)
       (dolist (b (buffer-list))
         (when (and (buffer-file-name b) (string-prefix-p dir (buffer-file-name b)))
           (with-current-buffer b (set-buffer-modified-p nil))
           (kill-buffer b)))
       (delete-directory dir t))))

(ert-deftest test-denote-notes/tools-registered ()
  (dolist (tool '("denote_create_typed_note" "denote_update_note" "denote_next_tasks"
                  "denote_close_note" "denote_tracker_list" "denote_tracker_edit"
                  "denote_mark_executed"))
    (should (gethash tool (mcpkit-service-tools (mcpkit-get-service 'denote-workflow))))
    (should-not (gethash tool (mcpkit-service-tools denote-mcp-service)))))

(ert-deftest test-denote-notes/create-plan-tags-and-capture ()
  (test-denote-notes--with-dir
    (let* ((res (test-denote-notes--call "denote_create_typed_note" :title "My plan" :type "plan"
                                         :content "* Tasks\n"))
           (path (plist-get res :path)))
      (should (string-match-p "__agent_plan" path))
      (should (eq (plist-get res :todo_captured) t))
      (should (equal (cdar captured) "My plan"))
      (with-temp-buffer
        (insert-file-contents path)
        (should (search-forward "#+execution_status: proposed" nil t))))))

(ert-deftest test-denote-notes/create-plan-in-sequence-frontmatter-and-keywords ()
  (test-denote-notes--with-dir
    (let ((path (plist-get (test-denote-notes--call
                            "denote_create_typed_note" :title "Seq plan" :type "plan"
                            :keywords (vector "emacs" "plan") :sequence_or_parent "7"
                            :content "* Overview\n")
                           :path)))
      (should (equal (sort (denote-retrieve-filename-keywords-as-list path) #'string<)
                     '("agent" "emacs" "plan")))
      (with-temp-buffer
        (insert-file-contents path)
        (should (string-match-p "^#\\+signature: +7\n#\\+execution_status:" (buffer-string)))
        (should (string-match-p "^#\\+finished:\n\n\\* Overview" (buffer-string)))))))

(ert-deftest test-denote-notes/no-embedded-plan-skeleton ()
  (test-denote-notes--with-dir
    (let* ((schema (plist-get
                    (mcpkit-tool-input-schema
                     (gethash "denote_create_typed_note"
                              (mcpkit-service-tools
                               (mcpkit-get-service 'denote-workflow))))
                    :properties))
           (path (plist-get (test-denote-notes--call
                             "denote_create_typed_note" :title "Blank" :type "plan")
                            :path)))
      (should-not (plist-member schema :include_skeleton))
      (should-not (boundp 'denote-workflow-common--plan-skeleton))
      (with-temp-buffer
        (insert-file-contents path)
        (should (string-match-p "^#\\+execution_status: proposed" (buffer-string)))
        (should-not (string-match-p "\\* Overview" (buffer-string)))))))

(ert-deftest test-denote-notes/register-templates-explicit ()
  (let ((denote-templates nil))
    (denote-workflow-register-templates)
    (should (eq (alist-get 'plan denote-templates)
                #'denote-workflow-common--plan-template))
    (should (eq (alist-get 'tracker denote-templates)
                #'denote-workflow-common--plan-template))))

(ert-deftest test-denote-notes/replace-body-and-scoped-verify ()
  (test-denote-notes--with-dir
    (let* ((path (plist-get (test-denote-notes--call
                             "denote_create_typed_note" :title "Body" :type "plan"
                             :sequence_or_parent "7a" :content "old body\n")
                            :path)))
      (test-denote-notes--call "denote_replace_body" :note path :content "* New\n" :dry_run t)
      (with-temp-buffer
        (insert-file-contents path)
        (should (search-forward "old body" nil t)))
      (test-denote-notes--call "denote_replace_body" :note path :content "* New\n")
      (with-temp-buffer
        (insert-file-contents path)
        (should (string-match-p "^#\\+finished:\n\n\\* New\n\\'" (buffer-string)))
        (should-not (string-match-p "old body" (buffer-string))))
      (with-current-buffer (find-file-noselect path)
        (goto-char (point-max))
        (insert "unsaved"))
      (should-error (test-denote-notes--call "denote_replace_body" :note path :content "x"))
      (with-current-buffer (find-file-noselect path)
        (set-buffer-modified-p nil))
      (let ((result (denote-mcp--verify-note path nil)))
        (should (eq (plist-get result :valid) :json-false))
        (should (= (plist-get result :sequenced_count) 1))))))

(ert-deftest test-denote-notes/create-report-no-capture ()
  (test-denote-notes--with-dir
    (let ((res (test-denote-notes--call "denote_create_typed_note" :title "A report" :type "report"
                                        :content "body\n")))
      (should (string-match-p "__agent_report" (plist-get res :path)))
      (should-not (plist-member res :todo_captured))
      (should-not captured))))

(ert-deftest test-denote-notes/tracker-add-tasks-and-results ()
  (test-denote-notes--with-dir
    (let* ((path (plist-get (test-denote-notes--call "denote_create_typed_note" :title "Sweep"
                                                     :type "tracker" :content "* Tasks\n")
                            :path))
           (res (test-denote-notes--call
                 "denote_update_note" :note path
                 :add_tasks (vector (list :category "Bugs" :id_hint "leak in queue" :title "Fix leak"))))
           (id (aref (plist-get res :added_ids) 0)))
      (should (stringp id))
      (test-denote-notes--call "denote_update_note" :note path
                               :results (vector (list :id id :text "fixed in abc123")))
      (with-temp-buffer
        (insert-file-contents path)
        (should (search-forward "#+created_at: [" nil t))
        (should (search-forward "Fix leak" nil t))
        (should (search-forward "fixed in abc123" nil t))))))

(ert-deftest test-denote-notes/create-markdown-note ()
  "file_type \"markdown\" creates a markdown-yaml note for both typed and untyped notes."
  (test-denote-notes--with-dir
    (let* ((untyped (test-denote-notes--call "denote_create_note" :title "Untyped MD"
                                             :file_type "markdown" :content "hello\n"))
           (typed (test-denote-notes--call "denote_create_typed_note" :title "Typed MD"
                                           :type "report" :file_type "markdown" :content "body\n")))
      (should (string-suffix-p ".md" (plist-get untyped :path)))
      (should (string-suffix-p ".md" (plist-get typed :path))))))

(ert-deftest test-denote-notes/append-body-child-heading ()
  (test-denote-notes--with-dir
    (let ((path (plist-get (test-denote-notes--call "denote_create_typed_note" :title "P" :type "report"
                                                    :content "* Tasks\n:PROPERTIES:\n:CUSTOM_ID: tasks\n:END:\n* Feedback\n")
                           :path)))
      (test-denote-notes--call "denote_append_body" :file_or_slug path :custom_id "tasks"
                               :headline_title "New task" :todo_state "TODO" :content "Details")
      (with-temp-buffer
        (insert-file-contents path)
        (should (search-forward "** TODO New task" nil t))
        (should (search-forward "Details" nil t))))))

(ert-deftest test-denote-notes/direct-close-and-readiness ()
  (test-denote-notes--with-dir
    (let* ((org-todo-keywords
            '((sequence "TODO" "INPROGRESS" "BLOCKED" "|" "DONE" "CANCELED")
              (sequence "QUESTION" "|" "ANSWERED" "IGNORED")))
           (res (test-denote-notes--call
                 "denote_create_typed_note" :title "Close me" :type "plan"
                 :content (concat "* Tasks\n"
                                  "** DONE Task one\n"
                                  ":PROPERTIES:\n:CUSTOM_ID: t1\n:END:\n"
                                  "* Execution Plan\n"
                                  "| Task | Dependencies | Status |\n"
                                  "|------+--------------+--------|\n"
                                  "| [[#t1][Task one]] | — | DONE |\n"
                                  "* Open Questions\n"
                                  "** QUESTION Open fork? :question:\n"
                                  "* Feedback\n")))
           (path (plist-get res :path))
           (status (denote-workflow-notes-plan-close-status path)))
      (should (plist-get status :ready))
      (should (= (plist-get status :open-count) 0))
      (should (= (plist-get status :question-count) 1))
      ;; Confirmation guard
      (should-error (denote-workflow-notes-close path :confirmed nil))
      ;; Strict close fails when QUESTION remains unresolved
      (should-error (denote-workflow-notes-close path :confirmed t :resolve-questions nil))
      ;; Sweep close succeeds and marks complete + :x:
      (let ((closed (denote-workflow-notes-close path :confirmed t
                                            :resolve-questions t
                                            :close-agenda nil
                                            :mark-executed t)))
        (should (equal (plist-get closed :status) "ok"))
        (should (string-match-p "__agent_plan_x" (plist-get closed :path)))
        (should-not (plist-get (denote-workflow-notes-plan-close-status
                                (plist-get closed :path))
                               :ready))))))

(ert-deftest test-denote-notes/interactive-close-plan ()
  (test-denote-notes--with-dir
    (let* ((path (plist-get (test-denote-notes--call
                             "denote_create_typed_note" :title "Interactive close"
                             :type "plan" :content "* Tasks\n* Feedback\n")
                            :path))
           (cands (denote-workflow-notes--open-candidates)))
      (should (= (length cands) 1))
      (should (equal (cdar cands) path))
      ;; Declining the prompt leaves the note untouched.
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
        (should-error (denote-workflow-notes-close-plan path) :type 'user-error)
        (should (file-exists-p path)))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                ((symbol-function 'orgx-mcp-capture-target) (lambda (_) nil))
                ((symbol-function 'orgx-mcp--target-file) (lambda (_) path))
                ((symbol-function 'orgx-mcp-close-task) #'ignore))
        (let ((res (denote-workflow-notes-close-plan path t)))
          (should (equal (plist-get res :status) "ok"))
          (should (string-match-p "__agent_plan_x" (plist-get res :path)))
          (should-not (denote-workflow-notes--open-candidates)))))))

(provide 'test-denote-workflow-notes)
;;; test-denote-workflow-notes.el ends here
