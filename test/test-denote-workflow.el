;;; test-denote-workflow.el --- Workflow boundaries -*- lexical-binding: t; -*-

(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-denote-workflow-notes)
(require 'test-denote-workflow-plan)

(defvar features)

(ert-deftest test-denote-workflow/provider-respects-enable-flag ()
  "Only contribute workflow when its package-level flag is enabled."
  (let ((denote-workflow-enabled nil))
    (should-not (denote-workflow-provider)))
  (let ((denote-workflow-enabled t))
    (should (equal (denote-workflow-provider) '(denote-workflow))))
  (should (equal (denote-mcp-provider) '(denote))))

(ert-deftest test-denote-workflow/provider-startup-predicate ()
  "Registered workflow services respect the current enable flag."
  (skip-unless (fboundp 'mcpkit-service-enabled-predicate))
  (let ((denote-workflow-enabled nil))
    (should-not (funcall (mcpkit-service-enabled-predicate
                          (mcpkit-get-service 'denote-workflow))))))

(ert-deftest test-denote-workflow/generic-load-is-independent ()
  "Loading the generic service does not load workflow features."
  (let ((mcpkit-registry (assq-delete-all 'denote-workflow
                                           (copy-sequence mcpkit-registry)))
        (features (seq-remove
                   (lambda (feature)
                     (memq feature '(denote-workflow denote-workflow-notes
                                     denote-workflow-plan denote-workflow-tracker
                                     denote-workflow-common)))
                   features)))
    (load (locate-library "denote-mcp") nil t)
    (should-not (mcpkit-get-service 'denote-workflow))
    (should-not (featurep 'denote-workflow))
    (should-not (featurep 'denote-workflow-notes))
    (should (gethash "denote_create_note"
                     (mcpkit-service-tools (mcpkit-get-service 'denote))))))

(ert-deftest test-denote-workflow/disabled-does-not-register ()
  "Disabling workflow keeps generic tools available without loading notes."
  (let ((mcpkit-registry (assq-delete-all 'denote-workflow
                                           (copy-sequence mcpkit-registry)))
        (features (delq 'denote-workflow-notes (copy-sequence features)))
        (denote-workflow-enabled nil))
    (load (locate-library "denote-workflow") nil t)
    (should-not (mcpkit-get-service 'denote-workflow))
    (should-not (featurep 'denote-workflow-notes))
    (should (gethash "denote_find" (mcpkit-service-tools denote-mcp-service)))))

(ert-deftest test-denote-workflow/enabled-registers-tools ()
  "Loading enabled workflow registers tools on its own service."
  (let ((mcpkit-registry (assq-delete-all 'denote-workflow
                                           (copy-sequence mcpkit-registry)))
        (features (delq 'denote-workflow-notes (copy-sequence features)))
        (denote-workflow-enabled t))
    (load (locate-library "denote-workflow") nil t)
    (let ((service (mcpkit-get-service 'denote-workflow)))
      (should service)
      (should (gethash "denote_update_note" (mcpkit-service-tools service)))
      (should (gethash "denote_create_typed_note" (mcpkit-service-tools service))))))

(ert-deftest test-denote-workflow/capture-opt-out-and-failure ()
  (test-denote-notes--with-dir
   (let ((result (test-denote-notes--call
                  "denote_create_typed_note" :title "No agenda" :type "plan"
                  :capture :json-false)))
     (should (file-exists-p (plist-get result :path)))
     (should-not captured))
   (cl-letf (((symbol-function 'denote-workflow-notes--capture)
              (lambda (&rest _arguments) "capture unavailable")))
     (let ((result (test-denote-notes--call
                    "denote_create_typed_note" :title "Capture failure"
                    :type "tracker")))
       (should (file-exists-p (plist-get result :path)))
       (should (stringp (plist-get result :id)))
       (should (equal (plist-get result :todo_error)
                      "capture unavailable"))))))

(ert-deftest test-denote-workflow/tracker-tools-preserve-identity-history ()
  (test-denote-notes--with-dir
   (let* ((file (plist-get (test-denote-notes--call
                            "denote_create_typed_note" :title "Tracker"
                            :type "tracker" :capture :json-false
                            :content "* Tasks\n") :path))
          (added (test-denote-notes--call
                  "denote_update_note" :note file
                  :add_tasks (vector (list :category "Before"
                                           :id_hint "stable-task"
                                           :title "Original"
                                           :body "Evidence remains."))))
          (id (aref (plist-get added :added_ids) 0)))
     (dotimes (_iteration 2)
       (test-denote-notes--call "denote_tracker_edit" :note file :id id
                                :title "Renamed" :category "After"))
     (let* ((result (test-denote-notes--call
                     "denote_tracker_list" :note file :category "After"))
            (tasks (plist-get result :tasks)))
       (should (= (length tasks) 1))
       (should (equal (plist-get (aref tasks 0) :id) id))
       (should (equal (plist-get (aref tasks 0) :title) "Renamed")))
     (should (string-match-p "Evidence remains" (test-aip--text file)))
     (with-current-buffer (get-file-buffer file)
       (goto-char (point-max))
       (insert "Unsaved text")
       (should-error (test-denote-notes--call
                      "denote_tracker_edit" :note file :id id :title "Lost"))
       (should (buffer-modified-p))
       (should (string-match-p "Unsaved text" (buffer-string)))))))

(ert-deftest test-denote-workflow/capture-uses-plan-index ()
  "Standing plan links prefer the active-plan role over quick tasks."
  (let ((real-require (symbol-function 'require))
        (org-capture-templates
         '(("artt" "Plans" entry (file "/tmp/active-plans.org") "")
           ("att" "Quick" entry (file "/tmp/quick.org") "")))
        requested-keys
        captured)
    (cl-letf (((symbol-function 'require)
               (lambda (feature &rest arguments)
                 (if (eq feature 'orgx-mcp)
                     t
                   (apply real-require feature arguments))))
              ((symbol-function 'orgx-capture-register-templates) #'ignore)
              ((symbol-function 'orgx-mcp-capture-target)
               (lambda (keys)
                 (setq requested-keys keys)
                 (nth 3 (seq-some (lambda (k) (assoc k org-capture-templates))
                                  keys))))
              ((symbol-function 'orgx-mcp-capture-run)
               (lambda (target &rest _args) (setq captured target))))
      (should (eq t (denote-workflow-notes--capture "20261219T120000" "Plan")))
      (should (equal requested-keys '("artt" "art" "att" "at")))
      (should (equal captured '(file "/tmp/active-plans.org"))))))

(ert-deftest test-denote-workflow/close-preserves-unanswered-questions ()
  (test-aip--with-note file "plan"
		       (should-error
			(test-denote-notes--call "denote_close_note" :note file :confirmed t
						 :resolve_questions :json-false
						 :close_agenda :json-false
						 :mark_executed :json-false))
		       (should (string-match-p "QUESTION Which backend" (test-aip--text file)))
		       (should (string-match-p "execution_status: proposed" (test-aip--text file)))))

(ert-deftest test-denote-workflow/close-opt-outs-and-retry ()
  (test-aip--with-note file "tracker"
		       (let ((agenda-calls 0))
			 (cl-letf (((symbol-function 'orgx-mcp-close-task)
				    (lambda (_file) (cl-incf agenda-calls)
				      (error "Agenda unavailable")))
				   ((symbol-function 'orgx-mcp--target-file) (lambda (_target) file))
				   ((symbol-function 'orgx-mcp-capture-target) #'ignore))
			   (let* ((result (test-denote-notes--call
					   "denote_close_note" :note file :confirmed t
					   :resolve_questions :json-false))
				  (effects (plist-get result :effects)))
			     (should (equal (plist-get result :status) "partial"))
			     (should (equal (plist-get (aref effects 2) :status) "failed"))
			     (should (equal (plist-get (aref effects 3) :status) "pending"))
			     (should (= agenda-calls 1))))
			 (let* ((before (test-aip--text file))
				(result (test-denote-notes--call
					 "denote_close_note" :note file :confirmed t
					 :resolve_questions :json-false
					 :close_agenda :json-false :mark_executed :json-false)))
			   (should (equal (plist-get result :status) "ok"))
			   (should (equal (plist-get result :file) file))
			   (should (equal before (test-aip--text file)))
			   (should (string-match-p ":ID: one" (test-aip--text file)))))))

(ert-deftest test-denote-workflow/legacy-close-defaults ()
  (test-aip--with-note file "plan"
		       (let (agenda-called tagged)
			 (cl-letf (((symbol-function 'orgx-mcp-close-task)
				    (lambda (_file) (setq agenda-called t)))
				   ((symbol-function 'orgx-mcp--target-file) (lambda (_target) file))
				   ((symbol-function 'orgx-mcp-capture-target) #'ignore)
				   ((symbol-function 'denote-workflow--mark-executed)
				    (lambda (target) (setq tagged t) (list :path target))))
			   (let ((result (test-denote-notes--call
					  "denote_close_note" :note file :confirmed t)))
			     (should (equal (plist-get result :status) "ok"))
			     (should agenda-called)
			     (should tagged)
			     (should-not (string-match-p "QUESTION Which backend"
							 (test-aip--text file))))))))

(ert-deftest test-denote-workflow/readiness-excludes-active-and-blocked ()
  (test-aip--with-note file "plan"
		       (denote-workflow-plan-update file :transitions '(("first" . "BLOCKED")))
		       (should-not (plist-get (denote-workflow-plan-next-tasks file) :ready))
		       (denote-workflow-plan-update file :transitions '(("first" . "INPROGRESS")))
		       (should-not (plist-get (denote-workflow-plan-next-tasks file) :ready))
		       (denote-workflow-plan-update file :transitions '(("first" . "DONE")))
		       (should (equal (mapcar (lambda (task) (plist-get task :id))
					      (plist-get (denote-workflow-plan-next-tasks file) :ready))
				      '("second")))))

(ert-deftest test-denote-workflow/capture-load-error-retains-created-note ()
  (let ((real-require (symbol-function 'require))
        (real-capture (symbol-function 'denote-workflow-notes--capture)))
    (test-denote-notes--with-dir
     (cl-letf (((symbol-function 'require)
                (lambda (feature &rest arguments)
                  (if (eq feature 'orgx-mcp)
                      (error "Capture module cannot load")
                    (apply real-require feature arguments))))
               ((symbol-function 'denote-workflow-notes--capture) real-capture))
       (let ((result (test-denote-notes--call
                      "denote_create_typed_note" :title "Saved despite load error"
                      :type "plan")))
         (should (file-exists-p (plist-get result :path)))
         (should (stringp (plist-get result :id)))
         (should (equal (plist-get result :todo_error)
                        "Capture module cannot load")))))))

(ert-deftest test-denote-workflow/close-preserves-modified-agenda ()
  (test-aip--with-note file "tracker"
		       (let ((agenda (expand-file-name "agentic.org" (file-name-directory file)))
			     (agenda-called nil))
			 (with-temp-file agenda (insert "* TODO Existing agenda item\n"))
			 (unwind-protect
			     (cl-letf (((symbol-function 'orgx-mcp--target-file)
					(lambda (_target) agenda))
				       ((symbol-function 'orgx-mcp-capture-target) #'ignore)
				       ((symbol-function 'orgx-mcp-close-task)
					(lambda (_file) (setq agenda-called t))))
			       (with-current-buffer (find-file-noselect agenda)
				 (goto-char (point-max))
				 (insert "Unsaved agenda edit\n"))
			       (let ((result (test-denote-notes--call
					      "denote_close_note" :note file :confirmed t
					      :resolve_questions :json-false)))
				 (should (equal (plist-get result :status) "partial"))
				 (should-not agenda-called)
				 (should (buffer-modified-p (get-file-buffer agenda)))
				 (should-not (string-match-p "Unsaved agenda edit"
							     (test-aip--text agenda))))
			       (with-current-buffer (get-file-buffer agenda)
				 (set-buffer-modified-p nil))
			       (with-temp-file agenda (insert "* TODO External agenda change\n"))
			       (with-current-buffer (get-file-buffer agenda)
				 (set-visited-file-modtime '(1 0 0 0)))
			       (let ((result (test-denote-notes--call
					      "denote_close_note" :note file :confirmed t
					      :resolve_questions :json-false)))
				 (should (equal (plist-get result :status) "partial"))
				 (should-not agenda-called)
				 (should (string-match-p "External agenda change"
							 (test-aip--text agenda)))))
			   (when-let* ((buffer (get-file-buffer agenda)))
			     (with-current-buffer buffer (set-buffer-modified-p nil))
			     (kill-buffer buffer))))))

(ert-deftest test-denote-workflow/tracker-list-excludes-other-sections ()
  (test-aip--with-note file "tracker"
		       (with-current-buffer (find-file-noselect file)
			 (goto-char (point-max))
			 (insert "\n* References\n** TODO Reference with ID\n"
				 ":PROPERTIES:\n:ID: reference-id\n:END:\n")
			 (save-buffer))
		       (let ((tasks (plist-get (test-denote-notes--call
						"denote_tracker_list" :note file) :tasks)))
			 (should (= (length tasks) 1))
			 (should (equal (plist-get (aref tasks 0) :id) "one")))))

(ert-deftest test-denote-workflow/resume-preserves-feedback-and-task-history ()
  (test-aip--with-note file "plan"
		       (let ((feedback "\n* Feedback\n** Reader compatibility\n"))
			 (with-current-buffer (find-file-noselect file)
			   (goto-char (point-max))
			   (insert feedback "Keep old inputs working.\n")
			   (save-buffer))
			 (denote-workflow-plan-update file :transitions '(("first" . "DONE")))
			 (dotimes (_iteration 2)
			   (test-denote-notes--call "denote_next_tasks" :note file))
			 (let ((content (test-aip--text file)))
			   (should (string-match-p (regexp-quote feedback) content))
			   (should (string-match-p "Keep old inputs working" content))
			   (should (string-match-p ":CUSTOM_ID: first" content))
			   (should (string-match-p ":CUSTOM_ID: second" content))))))

(ert-deftest test-denote-workflow/partial-rename-returns-current-path ()
  (test-aip--with-note file "tracker"
    (let ((renamed (replace-regexp-in-string "--sample" "--renamed" file)))
      (unwind-protect
          (cl-letf (((symbol-function 'denote-workflow--mark-executed)
                     (lambda (target)
                       (rename-file target renamed)
                       (set-visited-file-name renamed t)
                       (error "Failure after rename"))))
            (let ((result (test-denote-notes--call
                           "denote_close_note" :note file :confirmed t
                           :resolve_questions :json-false
                           :close_agenda :json-false)))
              (should (equal (plist-get result :status) "partial"))
              (should (equal (plist-get result :path) renamed))
              (should (file-exists-p (plist-get result :path)))
              (should (equal (plist-get result :id) "20261121T120000"))))
        (when-let* ((buffer (get-file-buffer renamed)))
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(provide 'test-denote-workflow)
