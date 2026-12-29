;;; test-denote-mcp.el --- Tests for denote-mcp and mcpkit-emacs -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'map)

(require 'mcpkit)
(require 'denote-mcp)
(require 'denote-workflow)

(defconst test-denote-mcp--workflow-service
  (mcpkit-get-service 'denote-workflow))

(defmacro test-mcpkit--with-temp-denote (&rest body)
  "Execute BODY in a sandbox `denote-directory'."
  (declare (indent 0))
  `(let* ((temp-dir (make-temp-file "denote-test-" t))
          (denote-directory temp-dir)
          (mcpkit-registry nil)
          (mcpkit--active-services nil)
          (mcpkit--active-server nil))
     (unwind-protect
         (progn ,@body)
       (when (file-directory-p temp-dir)
         (delete-directory temp-dir t)))))

;; Helpers for the tests below.
(defun test-denote-mcp--await (tool args &optional timeout)
  "Invoke TOOL handler with ARGS, waiting up to TIMEOUT seconds for callback.
Returns (ERR . RESULT)."
  (let ((done-p nil)
        (outcome nil)
        (deadline (+ (float-time) (or timeout 15.0))))
    (funcall (mcpkit-tool-handler tool) args
             (lambda (err res)
               (setq outcome (cons err res)
                     done-p t)))
    (while (and (not done-p) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (unless done-p
      (error "Timed out waiting for tool `%s'" (mcpkit-tool-name tool)))
    outcome))

(defun test-denote-mcp--call (name &rest args)
  "Call the denote tool NAME with ARGS and return its result."
  (let* ((tool (gethash name (mcpkit-service-tools denote-mcp-service)))
         (res (test-denote-mcp--await tool args)))
    (when (car res)
      (error "%s" (car res)))
    (cdr res)))

(defun test-denote-mcp--note (title &rest args)
  "Create a note TITLE with ARGS (plist for denote_create_note), return its path."
  (plist-get (apply #'test-denote-mcp--call "denote_create_note" :title title args) :path))

(ert-deftest test-denote-mcp/top-level-definition ()
  "Test that `denote-mcp-service' is defined and has tools at load time."
  (should (mcpkit-service-p denote-mcp-service))
  (should (eq (mcpkit-service-name denote-mcp-service) 'denote))
  (should (>= (hash-table-count (mcpkit-service-tools denote-mcp-service)) 22)))

(ert-deftest test-denote-mcp/registration ()
  "Test that all denote tools are registered on the denote service."
  (let ((mcpkit-registry nil))
    (let ((svc (denote-mcp-register)))
      (should (mcpkit-service-p svc))
      (should (eq (mcpkit-service-name svc) 'denote))
      (let ((tools (mcpkit-service-tools svc)))
        (should (gethash "denote_find" tools))
        (should (gethash "denote_find_by_slug" tools))
        (should (gethash "denote_find_most_recent" tools))
        (should (gethash "denote_get_metadata" tools))
        (should (gethash "denote_read_note" tools))
        (should (gethash "denote_create_note" tools))
        (should (gethash "denote_append_body" tools))
        (should (gethash "denote_rename" tools))
        (should (gethash "denote_convert_to_org" tools))
        (should-not (gethash "denote_mark_executed" tools))
        (should (gethash "denote_sync_frontmatter" tools))
        (should (gethash "denote_seq_get_next" tools))
        (should (gethash "denote_seq_set" tools))
        (should (gethash "denote_seq_graft" tools))
        (should (gethash "denote_seq_reparent" tools))
        (should (gethash "denote_seq_tree" tools))
        (should (gethash "denote_verify" tools))
        (should (gethash "denote_link_string" tools))
        (should (gethash "denote_insert_dblock" tools))
        (should (gethash "denote_redate" tools))
        (should (gethash "denote_retag" tools))
        (should (gethash "denote_suggest_parent" tools))
        (should (gethash "denote_find_authorship" tools))))))

(ert-deftest test-denote-mcp/crud-workflow ()
  "Test creating a note, reading it, appending body, and reading metadata."
  (test-mcpkit--with-temp-denote
    (let ((svc (denote-mcp-register)))
      ;; Create note
      (let* ((create-tool (gethash "denote_create_note" (mcpkit-service-tools svc)))
             (res (funcall (mcpkit-tool-handler create-tool)
                           (list :title "Test Note Alpha"
                                 :keywords '("agent" "plan")
                                 :sequence "3a1"
                                 :content "* Introduction\nFirst section.")
                           (lambda (_status r) r))))
        (should (plist-get res :path))
        (should (equal (plist-get res :title) "Test Note Alpha"))
        (should (file-exists-p (plist-get res :path)))

        ;; Read note
        (let* ((read-tool (gethash "denote_read_note" (mcpkit-service-tools svc)))
               (read-res (funcall (mcpkit-tool-handler read-tool)
                                  (list :file_or_slug "test-note-alpha")
                                  (lambda (_status r) r))))
          (should (string-search "First section." (plist-get read-res :content))))

        ;; Append body
        (let* ((append-tool (gethash "denote_append_body" (mcpkit-service-tools svc)))
               (app-res (funcall (mcpkit-tool-handler append-tool)
                                 (list :file_or_slug "test-note-alpha"
                                       :content "* Tasks\n- [ ] Task 1")
                                 (lambda (_status r) r))))
          (should (> (plist-get app-res :bytes_appended) 0)))

        ;; Verify appended content
        (let* ((read-tool (gethash "denote_read_note" (mcpkit-service-tools svc)))
               (read-res2 (funcall (mcpkit-tool-handler read-tool)
                                   (list :file_or_slug "test-note-alpha")
                                   (lambda (_status r) r))))
          (should (string-search "Task 1" (plist-get read-res2 :content))))

        ;; Check link string
        (let* ((link-tool (gethash "denote_link_string" (mcpkit-service-tools svc)))
               (link-res (funcall (mcpkit-tool-handler link-tool)
                                  (list :target_slug "test-note-alpha")
                                  (lambda (_status r) r))))
          (should (string-prefix-p "[[denote:" (plist-get link-res :link)))
          (should (string-search "Test Note Alpha" (plist-get link-res :link))))

        ;; Mark executed
        (let* ((mark-tool (gethash "denote_mark_executed"
                                   (mcpkit-service-tools test-denote-mcp--workflow-service)))
               (mark-res (funcall (mcpkit-tool-handler mark-tool)
                                  (list :file_or_slug "test-note-alpha")
                                  (lambda (_status r) r))))
          (should (equal (plist-get mark-res :status) "marked"))
          (should (member "x" (plist-get mark-res :keywords))))))))

(ert-deftest test-denote-mcp/targeted-append-and-vector-keywords ()
  "Append at a custom ID and accept vector keywords in create and rename."
  (test-mcpkit--with-temp-denote
    (let* ((svc (denote-mcp-register))
           (tools (mcpkit-service-tools svc))
           (create (mcpkit-tool-handler (gethash "denote_create_note" tools)))
           (append-body (mcpkit-tool-handler (gethash "denote_append_body" tools)))
           (rename (mcpkit-tool-handler (gethash "denote_rename" tools)))
           (note (funcall create
                          (list :title "Targeted Test" :keywords ["agent" "plan"]
                                :content "* Tasks\n:PROPERTIES:\n:CUSTOM_ID: tasks\n:END:\nOld\n* Other\nOther body\n")
                          (lambda (_status result) result)))
           (file (plist-get note :path)))
      (funcall append-body (list :file_or_slug "targeted-test" :custom_id "tasks"
                                 :content "New task\n") (lambda (_status result) result))
      (with-temp-buffer
        (insert-file-contents file)
        (should (string-match-p "Old\nNew task\n\\* Other" (buffer-string))))
      (let ((result (funcall rename (list :file_or_slug file :new_keywords ["review"])
                             (lambda (_status value) value))))
        (should (member "review" (plist-get result :keywords)))))))

(ert-deftest test-denote-mcp/find-and-filter ()
  "Test `denote_find' and `denote_find_most_recent'."
  (test-mcpkit--with-temp-denote
    (let ((svc (denote-mcp-register)))
      (let ((create-tool (gethash "denote_create_note" (mcpkit-service-tools svc))))
        (funcall (mcpkit-tool-handler create-tool)
                 (list :title "Alpha One" :keywords '("agent" "plan") :date "2026-01-01")
                 (lambda (_status r) r))
        (funcall (mcpkit-tool-handler create-tool)
                 (list :title "Beta Two" :keywords '("agent" "review") :date "2026-01-02")
                 (lambda (_status r) r))
        (funcall (mcpkit-tool-handler create-tool)
                 (list :title "Gamma Three" :keywords '("agent" "plan") :date "2026-01-03")
                 (lambda (_status r) r)))

      ;; Test denote_find
      (let* ((find-tool (gethash "denote_find" (mcpkit-service-tools svc)))
             (find-res (cdr (test-denote-mcp--await find-tool
                                                    (list :query "Beta" :max_results 10)))))
        (should (= (length find-res) 1))
        (should (equal (plist-get (car find-res) :title) "Beta Two")))

      ;; Test denote_find_most_recent with tags
      (let* ((recent-tool (gethash "denote_find_most_recent" (mcpkit-service-tools svc)))
             (recent-res (funcall (mcpkit-tool-handler recent-tool)
                                  (list :tags '("agent" "plan"))
                                  (lambda (_status r) r))))
        (should (plist-get recent-res :found))
        (should (equal (plist-get recent-res :title) "Gamma Three"))))))

(ert-deftest test-denote-mcp/rename-and-metadata ()
  "Test `denote_rename' and `denote_get_metadata'."
  (test-mcpkit--with-temp-denote
    (let ((svc (denote-mcp-register)))
      (let* ((create-tool (gethash "denote_create_note" (mcpkit-service-tools svc)))
             (meta-tool (gethash "denote_get_metadata" (mcpkit-service-tools svc)))
             (rename-tool (gethash "denote_rename" (mcpkit-service-tools svc)))
             (c-res (funcall (mcpkit-tool-handler create-tool)
                             (list :title "Original Name" :keywords '("draft"))
                             (lambda (_status r) r)))
             (orig-path (plist-get c-res :path)))
        (should (file-exists-p orig-path))

        ;; Rename
        (let ((r-res (funcall (mcpkit-tool-handler rename-tool)
                              (list :file_or_slug "original-name"
                                    :new_title "Updated Title"
                                    :new_keywords '("final" "reviewed"))
                              (lambda (_status r) r))))
          (should (equal (plist-get r-res :title) "Updated Title"))
          (should (member "reviewed" (plist-get r-res :keywords)))
          (should (file-exists-p (plist-get r-res :new_path))))

        ;; Metadata lookup
        (let ((m-res (funcall (mcpkit-tool-handler meta-tool)
                              (list :file_or_slug "updated-title")
                              (lambda (_status r) r))))
          (should (equal (plist-get m-res :title) "Updated Title"))
          (should (member "final" (plist-get m-res :filetags))))))))

(ert-deftest test-denote-mcp/sequence-ops ()
  "Test `denote_seq_get_next', `denote_seq_set', and `denote_seq_tree'."
  (test-mcpkit--with-temp-denote
    (let ((svc (denote-mcp-register)))
      (let ((create-tool (gethash "denote_create_note" (mcpkit-service-tools svc)))
            (seq-tool (gethash "denote_seq_set" (mcpkit-service-tools svc)))
            (tree-tool (gethash "denote_seq_tree" (mcpkit-service-tools svc))))
        (funcall (mcpkit-tool-handler create-tool)
                 (list :title "Root Note" :sequence "1")
                 (lambda (_status r) r))
        (funcall (mcpkit-tool-handler create-tool)
                 (list :title "Child Note" :sequence "1a")
                 (lambda (_status r) r))
        (funcall (mcpkit-tool-handler create-tool)
                 (list :title "Free Note")
                 (lambda (_status r) r))

        ;; Assign sequence to Free Note
        (let ((set-res (funcall (mcpkit-tool-handler seq-tool)
                                (list :file_or_slug "free-note" :sequence "1b")
                                (lambda (_status r) r))))
          (should (equal (plist-get set-res :sequence) "1b"))
          (should (file-exists-p (plist-get set-res :path))))

        ;; Inspect tree
        (let ((tree-res (cdr (test-denote-mcp--await tree-tool (list :root_sequence "1")))))
          (should (= (plist-get tree-res :count) 3)))

        ;; Next sequence calculations
        (let ((next-tool (gethash "denote_seq_get_next" (mcpkit-service-tools svc))))
          ;; 1. Next child for sequence 1 (1a and 1b already exist -> 1c)
          (let ((n1 (funcall (mcpkit-tool-handler next-tool)
                             (list :target_sequence "1")
                             (lambda (_status r) r))))
            (should (equal (plist-get n1 :next_sequence) (denote-sequence-get-new 'child "1")))
            (should (equal (plist-get n1 :relation) "child")))

          ;; 2. Next sibling for sequence 1
          (let ((n2 (funcall (mcpkit-tool-handler next-tool)
                             (list :target_sequence "1" :type "sibling")
                             (lambda (_status r) r))))
            (should (equal (plist-get n2 :next_sequence) "2"))
            (should (equal (plist-get n2 :relation) "sibling")))

          ;; 3. Next parent when target_sequence is omitted
          (let ((n3 (funcall (mcpkit-tool-handler next-tool)
                             (list)
                             (lambda (_status r) r))))
            (should (equal (plist-get n3 :next_sequence) "2"))
            (should (equal (plist-get n3 :relation) "parent"))))

        ;; Reparent operations
        (let ((rep-tool (gethash "denote_seq_reparent" (mcpkit-service-tools svc))))
          ;; Create branch 2 and 2a
          (funcall (mcpkit-tool-handler create-tool)
                   (list :title "Branch Two" :sequence "2")
                   (lambda (_status r) r))
          (funcall (mcpkit-tool-handler create-tool)
                   (list :title "Branch Two Child" :sequence "2a")
                   (lambda (_status r) r))
          ;; Reparent Branch Two under Root Note (sequence 1) recursively
          (let ((rep-res (funcall (mcpkit-tool-handler rep-tool)
                                  (list :source_slug "branch-two"
                                        :new_parent_slug "root-note"
                                        :recursive t)
                                  (lambda (_status r) r))))
            (should (equal (plist-get rep-res :status) "reparented_recursive"))
            (should (file-exists-p (plist-get rep-res :source)))
            ;; Child 2a must also have been recursively reparented under root sequence 1
            (let ((tree-after (cdr (test-denote-mcp--await tree-tool (list :root_sequence "1")))))
              (should (= (plist-get tree-after :count) 5)))))))))

(ert-deftest test-denote-mcp/redate-and-links ()
  "Test `denote_redate' and repo-wide link rewriting."
  (test-mcpkit--with-temp-denote
    (let ((svc (denote-mcp-register)))
      (let* ((create-tool (gethash "denote_create_note" (mcpkit-service-tools svc)))
             (read-tool (gethash "denote_read_note" (mcpkit-service-tools svc)))
             (redate-tool (gethash "denote_redate" (mcpkit-service-tools svc)))
             ;; Note A
             (res-a (funcall (mcpkit-tool-handler create-tool)
                             (list :title "Target Note" :date "2026-01-01")
                             (lambda (_status r) r)))
             (id-a (plist-get res-a :id))
             ;; Note B linking to Note A
             (link-text (format "See [[denote:%s][Target Note]] for details." id-a)))
        (funcall (mcpkit-tool-handler create-tool)
                 (list :title "Source Note" :content link-text :date "2026-01-02")
                 (lambda (_status r) r))

        ;; Redate Note A
        (let* ((new-id "20260925T120000")
               (outcome (test-denote-mcp--await
                         redate-tool
                         (list :file_or_slug "target-note"
                               :new_identifier new-id)))
               (redate-res (progn (should-not (car outcome)) (cdr outcome))))
          (should (equal (plist-get redate-res :new_identifier) new-id))
          (should (> (plist-get redate-res :links_updated) 0))

          ;; Verify Note B now links to new-id
          (let ((read-b (funcall (mcpkit-tool-handler read-tool)
                                 (list :file_or_slug "source-note")
                                 (lambda (_status r) r))))
            (should (string-search (format "[[denote:%s]" new-id)
                                   (plist-get read-b :content)))))))))

(ert-deftest test-denote-mcp/sync-frontmatter ()
  "Test `denote_sync_frontmatter' corrects missing or divergent frontmatter."
  (test-mcpkit--with-temp-denote
    (let ((svc (denote-mcp-register)))
      (let* ((create-tool (gethash "denote_create_note" (mcpkit-service-tools svc)))
             (sync-tool (gethash "denote_sync_frontmatter" (mcpkit-service-tools svc)))
             (c-res (funcall (mcpkit-tool-handler create-tool)
                             (list :title "Sync Target" :sequence "2a1")
                             (lambda (_status r) r)))
             (path (plist-get c-res :path)))
        ;; Artificially corrupt the frontmatter in the file
        (with-temp-file path
          (insert "#+title: Sync Target\n#+identifier: 19990101T000000\n\nBody here."))
        ;; Run sync
        (let ((sync-res (funcall (mcpkit-tool-handler sync-tool)
                                 (list :file_or_slug "sync-target")
                                 (lambda (_status r) r))))
          (should (> (plist-get sync-res :changes_count) 0)))))))



(ert-deftest test-denote-mcp/jsonrpc-payload ()
  "Test JSON-RPC 2.0 dispatch over `mcpkit--handle-request-payload'."
  (test-mcpkit--with-temp-denote
    (let* ((svc (denote-mcp-register))
           (mcpkit-search-mode 'never)  ; the catalog exceeds the auto-gating threshold
           (active-services (list (cons svc 'error))))
      ;; Create a note directly first
      (let ((create-tool (gethash "denote_create_note" (mcpkit-service-tools svc))))
        (funcall (mcpkit-tool-handler create-tool)
                 (list :title "Payload Test Note" :keywords '("test"))
                 (lambda (_status r) r)))

      ;; Test initialize request
      (let* ((init-req "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}")
             init-resp)
        (mcpkit--handle-request-payload
         init-req
         active-services
         (lambda (_status resp &rest _)
           (setq init-resp resp)))
        (should (equal (plist-get init-resp :id) 1))
        (should (plist-get (plist-get init-resp :result) :capabilities)))

      ;; Test tools/list request
      (let* ((list-req "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/list\",\"params\":{}}")
             list-resp)
        (mcpkit--handle-request-payload
         list-req
         active-services
         (lambda (_status resp &rest _)
           (setq list-resp resp)))
        (should (equal (plist-get list-resp :id) 2))
        (let ((tools (plist-get (plist-get list-resp :result) :tools)))
          (should (seq-find (lambda (t-desc) (equal (plist-get t-desc :name) "denote_find")) tools))))

      ;; Test tools/call request for denote_find_by_slug
      (let* ((call-req "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"tools/call\",\"params\":{\"name\":\"denote_find_by_slug\",\"arguments\":{\"slug\":\"payload-test\"}}}")
             call-resp)
        (mcpkit--handle-request-payload
         call-req
         active-services
         (lambda (_status resp &rest _)
           (setq call-resp resp)))
        (should (equal (plist-get call-resp :id) 3))
        (let* ((res (plist-get call-resp :result))
               (content (plist-get res :content)))
          (should (vectorp content))
          (should (> (length content) 0))))

      ;; Test tools/call request for denote_create_note with JSON array keywords
      (let* ((create-req "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"tools/call\",\"params\":{\"name\":\"denote_create_note\",\"arguments\":{\"title\":\"JSONRPC Created\",\"keywords\":[\"agent\",\"test\"],\"content\":\"Hello from JSONRPC\"}}}")
             create-resp)
        (mcpkit--handle-request-payload
         create-req
         active-services
         (lambda (_status resp &rest _)
           (setq create-resp resp)))
        (should (equal (plist-get create-resp :id) 4))
        (let* ((res (plist-get create-resp :result))
               (content (plist-get res :content)))
          (should (vectorp content))
          (should (> (length content) 0)))))))

(defun test-denote-mcp--ensure-markdown-grammars ()
  "Ensure `markdown' and `markdown-inline' tree-sitter grammars via `treesit-auto'."
  (require 'treesit)
  (require 'treesit-auto)
  (let* ((source-alist (treesit-auto--build-treesit-source-alist))
         (md-entry (assq 'markdown source-alist))
         (inline-entry (when md-entry
                         (list 'markdown-inline
                               (nth 1 md-entry)
                               (nth 2 md-entry)
                               "tree-sitter-markdown-inline/src")))
         (treesit-language-source-alist
          (append (delq nil (list md-entry inline-entry))
                  source-alist)))
    (unless md-entry
      (error "treesit-auto has no recipe for `markdown'"))
    (dolist (lang '(markdown markdown-inline))
      (unless (treesit-language-available-p lang)
        (treesit-install-language-grammar lang))
      (unless (treesit-language-available-p lang)
        (error "Failed to install tree-sitter grammar: %s" lang)))))

(ert-deftest test-denote-mcp/convert-markdown-to-org ()
  "Convert metadata and body, preserving the source identifier and signature."
  (test-denote-mcp--ensure-markdown-grammars)
  (test-mcpkit--with-temp-denote
    (let* ((path (expand-file-name "20260101T120000==1a--sample__test.md" denote-directory))
           (new (concat (file-name-sans-extension path) ".org"))
           (tool (gethash "denote_convert_to_org" (mcpkit-service-tools (denote-mcp-register)))))
      (with-temp-file path
        (insert "---\ntitle: Sample\ndate: 2026-01-01\ntags: [test]\nidentifier: 20260101T120000\nsignature: 1a\n---\n\n# Heading\n\n| Name | Value |\n|---|---|\n| A | B |\n\n[Plan](denote:20260101T130000)\n"))
      (let* ((visiting (find-file-noselect path))
             (outcome (test-denote-mcp--await tool (list :file_or_slug path)))
             (result (progn
                       (when (car outcome)
                         (error "Conversion failed: %s" (car outcome)))
                       (cdr outcome))))
        (should (equal (buffer-file-name visiting) new))
        (kill-buffer visiting)
        (should (equal (plist-get result :new_path) new))
        (should (equal (plist-get result :identifier) "20260101T120000"))
        (should-not (file-exists-p path))
        (with-temp-buffer
          (insert-file-contents new)
          (should (search-forward "#+signature:  1a" nil t))
          (should (search-forward "* Heading" nil t))
          (should (search-forward "| A" nil t))
          (should (search-forward "[[denote:20260101T130000][Plan]]" nil t)))))))

(ert-deftest test-denote-mcp/convert-refuses-collision-and-unsaved-buffer ()
  "Keep source and target unchanged if a collision or unsaved edit exists."
  (test-mcpkit--with-temp-denote
    (let* ((path (expand-file-name "20260101T120000--sample.md" denote-directory))
           (new (concat (file-name-sans-extension path) ".org"))
           (tool (gethash "denote_convert_to_org" (mcpkit-service-tools (denote-mcp-register)))))
      (with-temp-file path (insert "---\ntitle: Sample\nidentifier: 20260101T120000\n---\n\n# Text\n"))
      (with-temp-file new (insert "existing"))
      (should (stringp (car (test-denote-mcp--await tool (list :file_or_slug path)))))
      (delete-file new)
      (let ((buffer (find-file-noselect path)))
        (unwind-protect
            (progn
              (with-current-buffer buffer (goto-char (point-max)) (insert "unsaved"))
              (should (stringp (car (test-denote-mcp--await tool (list :file_or_slug path)))))
              (should (file-exists-p path))
              (should-not (file-exists-p new)))
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest test-denote-mcp/convert-rejects-extra-metadata ()
  "Do not discard extra YAML metadata or accept malformed front matter."
  (test-mcpkit--with-temp-denote
    (let* ((path (expand-file-name "20260101T120000--sample.md" denote-directory))
           (tool (gethash "denote_convert_to_org" (mcpkit-service-tools (denote-mcp-register)))))
      (dolist (content '("---\ntitle: Sample\ngdocs_id: abc\n---\n\n# Heading\n"
                         "---\ntitle: Sample\n\n# Missing delimiter\n"
                         "---\ntitle: Sample\ntitle: Other\n---\n\n# Heading\n"))
        (with-temp-file path (insert content))
        (should (stringp (car (test-denote-mcp--await tool (list :file_or_slug path)))))
        (should (equal (with-temp-buffer (insert-file-contents path) (buffer-string)) content))
        (should-not (file-exists-p (concat (file-name-sans-extension path) ".org")))))))

(ert-deftest test-denote-mcp/convert-refuses-concurrent-change ()
  "Preserve source changes made during asynchronous Markdown conversion."
  (test-mcpkit--with-temp-denote
    (let* ((path (expand-file-name "20260101T120000--sample.md" denote-directory))
           (tool (gethash "denote_convert_to_org" (mcpkit-service-tools (denote-mcp-register)))))
      (with-temp-file path
        (insert "---\ntitle: Sample\nidentifier: 20260101T120000\n---\n\n# Heading\n"))
      (cl-letf (((symbol-function 'denote-mcp--run-batch-elisp-async)
                 (lambda (_code callback &optional input-data)
                   (with-temp-file (plist-get input-data :temp-target)
                     (insert "#+title: Sample\n\n* Heading\n"))
                   (with-temp-buffer
                     (insert "New data")
                     (append-to-file (point-min) (point-max) path))
                   (funcall callback nil (plist-get input-data :temp-target)))))
        (let ((err (car (test-denote-mcp--await tool (list :file_or_slug path)))))
          (should (stringp err))
          (should (string-match-p "Source changed during conversion" err))))
      (should (file-exists-p path))
      (should (with-temp-buffer
                (insert-file-contents path)
                (search-forward "New data" nil t)))
      (should-not (file-exists-p (concat (file-name-sans-extension path) ".org"))))))

(ert-deftest test-denote-mcp/convert-preserves-edits-after-dispatch ()
  "Preserve edits in existing and newly opened visiting buffers."
  (dolist (visit-before '(t nil))
    (test-mcpkit--with-temp-denote
      (let* ((path (expand-file-name "20260101T120000--sample.md" denote-directory))
             (new (concat (file-name-sans-extension path) ".org"))
             (tool (map-elt (mcpkit-service-tools (denote-mcp-register))
                            "denote_convert_to_org"))
             (content "---\ntitle: Sample\nidentifier: 20260101T120000\n---\n\n# Heading\n")
             visiting)
        (with-temp-file path (insert content))
        (unwind-protect
            (progn
              (when visit-before (setq visiting (find-file-noselect path)))
              (cl-letf (((symbol-function 'denote-mcp--run-batch-elisp-async)
                         (lambda (_code callback &optional input)
                           (let ((target (plist-get input :temp-target)))
                             (with-temp-file target (insert "* Heading\n"))
                             (unless visiting (setq visiting (find-file-noselect path)))
                             (with-current-buffer visiting
                               (goto-char (point-max))
                               (insert "unsaved"))
                             (funcall callback nil target)))))
                (should (stringp (car (test-denote-mcp--await
                                       tool (list :file_or_slug path))))))
              (should (file-exists-p path))
              (should-not (file-exists-p new))
              (with-current-buffer visiting
                (should (equal buffer-file-name path))
                (should (buffer-modified-p))
                (should (equal (buffer-string) (concat content "unsaved")))))
          (when (buffer-live-p visiting)
            (with-current-buffer visiting (set-buffer-modified-p nil))
            (kill-buffer visiting)))))))

(ert-deftest test-denote-mcp/convert-publish-failures-preserve-source ()
  "Preserve a late destination and roll back when source deletion fails."
  (dolist (failure '(collision source-delete))
    (test-mcpkit--with-temp-denote
      (let* ((path (expand-file-name "20260101T120000--sample.md" denote-directory))
             (new (concat (file-name-sans-extension path) ".org"))
             (tool (map-elt (mcpkit-service-tools (denote-mcp-register))
                            "denote_convert_to_org"))
             (content "---\ntitle: Sample\nidentifier: 20260101T120000\n---\n\n# Heading\n")
             (delete-file-original (symbol-function 'delete-file)))
        (with-temp-file path (insert content))
        (cl-letf (((symbol-function 'delete-file)
                   (lambda (file &optional trash)
                     (if (and (eq failure 'source-delete) (equal file path))
                         (error "Cannot delete source")
                       (funcall delete-file-original file trash))))
                  ((symbol-function 'denote-mcp--run-batch-elisp-async)
                   (lambda (_code callback &optional input)
                     (let ((target (plist-get input :temp-target)))
                       (with-temp-file target (insert "* Heading\n"))
                       (when (eq failure 'collision)
                         (with-temp-file new (insert "late destination")))
                       (funcall callback nil target)))))
          (should (stringp (car (test-denote-mcp--await tool (list :file_or_slug path))))))
        (should (equal (with-temp-buffer (insert-file-contents path) (buffer-string))
                       content))
        (if (eq failure 'collision)
            (should (equal (with-temp-buffer (insert-file-contents new) (buffer-string))
                           "late destination"))
          (should-not (file-exists-p new)))))))

(ert-deftest test-denote-mcp/json-dispatch-keywords ()
  "Create a note with a JSON keyword array through the MCP dispatcher."
  (test-mcpkit--with-temp-denote
    (let ((svc (denote-mcp-register))
          (payload (json-serialize
                    (list :jsonrpc "2.0" :id 2 :method "tools/call"
                          :params (list :name "denote_create_note"
                                        :arguments (list :title "JSON Array Review"
                                                         :keywords ["agent" "plan"])))))
          status response)
      (unwind-protect
          (progn
            (mcpkit--handle-request-payload
             payload (list (cons svc 'error))
             (lambda (s r &rest _) (setq status s response r)))
            (should (eq status 'success))
            (should-not (plist-get response :error))
            (let ((files (directory-files temp-dir nil "json-array-review")))
              (should (= (length files) 1))
              (should (string-match-p "__agent_plan\\.org\\'" (car files)))))
        (dolist (buffer (buffer-list))
          (with-current-buffer buffer
            (when (and buffer-file-name (string-prefix-p temp-dir buffer-file-name))
              (set-buffer-modified-p nil)
              (kill-buffer buffer))))))))

(ert-deftest test-denote-mcp/targeted-append-rejects-invalid-targets ()
  "Reject ambiguous, absent and non-Org targets without changing notes."
  (test-mcpkit--with-temp-denote
    (let* ((svc (denote-mcp-register))
           (handler (mcpkit-tool-handler
                     (gethash "denote_append_body" (mcpkit-service-tools svc))))
           (org-file (expand-file-name "20260101T000000--sample.org" temp-dir))
           (text-file (expand-file-name "20260101T000001--sample.txt" temp-dir))
           (body "* Tasks\nFirst\n* Tasks\nSecond\n"))
      (with-temp-file org-file (insert body))
      (with-temp-file text-file (insert "Plain text\n"))
      (seq-do (lambda (args)
                (should (stringp (funcall handler args (lambda (err _value) err)))))
              (list (list :file_or_slug org-file :target_heading "Tasks" :content "x")
                    (list :file_or_slug org-file :target_heading "Missing" :content "x")
                    (list :file_or_slug text-file :target_heading "Tasks" :content "x")))
      (with-temp-buffer
        (insert-file-contents org-file)
        (should (equal (buffer-string) body)))
      (with-temp-buffer
        (insert-file-contents text-file)
        (should (equal (buffer-string) "Plain text\n"))))))

(provide 'test-denote-mcp)

;;; Retag, batching and the shared find tool

(ert-deftest test-denote-mcp/retag-add-remove-set-idempotent ()
  "`denote_retag' adds, removes and sets keywords, and is idempotent."
  (test-mcpkit--with-temp-denote
    (let* ((f (test-denote-mcp--note "Alpha" :keywords ["one" "two"]))
           (r (test-denote-mcp--call "denote_retag" :file_or_slug f
                                     :add ["three"] :remove ["one"])))
      (should (eq t (plist-get r :changed)))
      (should (equal (plist-get r :keywords) '("three" "two")))
      (should (file-exists-p (plist-get r :path)))
      (let ((again (test-denote-mcp--call "denote_retag" :file_or_slug (plist-get r :path)
                                          :add ["three"])))
        (should (eq :json-false (plist-get again :changed)))
        (should (equal (plist-get again :path) (plist-get r :path))))
      (let ((set (test-denote-mcp--call "denote_retag" :file_or_slug (plist-get r :path)
                                        :set ["zed"])))
        (should (equal (plist-get set :keywords) '("zed")))))))

(ert-deftest test-denote-mcp/retag-batch-and-rename-incremental ()
  "A files[] batch retags several notes; denote_rename accepts add_keywords."
  (test-mcpkit--with-temp-denote
    (let* ((a (test-denote-mcp--note "Batch A" :keywords ["k"]))
           (b (test-denote-mcp--note "Batch B" :keywords ["k"]))
           (res (test-denote-mcp--call "denote_retag" :files (vector a b) :add ["new"])))
      (should (= 2 (length (plist-get res :results))))
      (should (seq-every-p (lambda (r) (member "new" (plist-get r :keywords)))
                           (plist-get res :results)))
      (let ((r (test-denote-mcp--call "denote_rename" :file_or_slug "batch-a"
                                      :add_keywords ["extra"] :new_title "Batch Alpha")))
        (should (member "extra" (plist-get r :keywords)))
        (should (equal "Batch Alpha" (plist-get r :title)))))))

(ert-deftest test-denote-mcp/find-by-tags-sequence-and-recency ()
  "`denote_find' filters by tags, sequence and prefix and can sort newest first."
  (test-mcpkit--with-temp-denote
    (let ((denote-sequence-scheme 'alphanumeric))
      (test-denote-mcp--note "Old" :keywords ["agent" "plan"] :date "2026-01-01" :sequence "1")
      (test-denote-mcp--note "New" :keywords ["agent" "plan"] :date "2026-02-01" :sequence "1a")
      (test-denote-mcp--note "Other" :keywords ["misc"] :date "2026-03-01")
      (let ((by-tags (test-denote-mcp--call "denote_find" :tags ["agent" "plan"] :sort "recent")))
        (should (equal (mapcar (lambda (r) (plist-get r :title)) by-tags) '("New" "Old"))))
      (should (equal (plist-get (car (test-denote-mcp--call "denote_find" :sequence "1")) :title) "Old"))
      (should (= 2 (length (test-denote-mcp--call "denote_find" :sequence_prefix "1"))))
      (should (= 1 (length (test-denote-mcp--call "denote_find" :tags ["misc"])))))))

(ert-deftest test-denote-mcp/read-note-include-metadata ()
  "`denote_read_note' can return metadata with the content."
  (test-mcpkit--with-temp-denote
    (test-denote-mcp--note "Readable" :keywords ["a"] :content "hello body")
    (let ((r (test-denote-mcp--call "denote_read_note" :file_or_slug "readable"
                                    :include_metadata t)))
      (should (string-search "hello body" (plist-get r :content)))
      (should (equal (plist-get (plist-get r :metadata) :title) "Readable")))))

(ert-deftest test-denote-mcp/mark-executed-batch ()
  "`denote_mark_executed' accepts files[]."
  (test-mcpkit--with-temp-denote
    (let* ((a (test-denote-mcp--note "Plan A" :keywords ["plan"]))
           (b (test-denote-mcp--note "Plan B" :keywords ["plan" "done"]))
           (tool (map-elt (mcpkit-service-tools test-denote-mcp--workflow-service)
                          "denote_mark_executed"))
           (res (funcall (mcpkit-tool-handler tool) (list :files (vector a b))
                         (lambda (_status result) result))))
      (should (equal '("marked" "marked")
                     (mapcar (lambda (r) (plist-get r :status)) (plist-get res :results)))))))

;;; Index cache

(ert-deftest test-denote-mcp/index-cache-follows-directory-changes ()
  "The cached note index notices notes created outside the tools."
  (test-mcpkit--with-temp-denote
    (denote-mcp-invalidate-cache)
    (should (= 0 (length (denote-mcp--notes))))
    (with-temp-file (expand-file-name "20260101T000000--ext__tag.org" temp-dir)
      (insert "#+title: Ext\n"))
    (should (= 1 (length (denote-mcp--notes))))
    (should (equal "20260101T000000" (denote-mcp--note-id (car (denote-mcp--notes)))))))

;;; Front matter sync: Markdown YAML

(ert-deftest test-denote-mcp/sync-frontmatter-markdown-yaml ()
  "Markdown notes are fixed in YAML syntax, never given #+key: lines."
  (test-mcpkit--with-temp-denote
    (let ((md (expand-file-name "20260101T000000==1a--md-note__tag.md" temp-dir))
          (ok (expand-file-name "20260102T000000==1b--md-ok__tag.md" temp-dir)))
      (with-temp-file md
        (insert "---\ntitle: \"MD\"\n#+identifier: 19990101T000000\n---\nBody\n"))
      (with-temp-file ok
        (insert "---\ntitle: \"OK\"\nidentifier: \"20260102T000000\"\nsignature: \"1b\"\n---\nBody\n"))
      (let ((res (test-denote-mcp--call "denote_sync_frontmatter")))
        (should (> (plist-get res :changes_count) 0))
        (should (seq-every-p (lambda (c) (string-prefix-p "20260101T000000" c))
                             (plist-get res :changes))))
      (with-temp-buffer
        (insert-file-contents md)
        (should (string-match-p "^identifier: \"20260101T000000\"$" (buffer-string)))
        (should (string-match-p "^signature: \"1a\"$" (buffer-string)))
        (should-not (string-match-p "#\\+identifier" (buffer-string))))
      ;; Second run: nothing to do, and the in-sync note was never touched.
      (should (= 0 (plist-get (test-denote-mcp--call "denote_sync_frontmatter") :changes_count))))))

(ert-deftest test-denote-mcp/sync-frontmatter-markdown-org-style ()
  "Markdown notes with bare #+key: front matter are synced with org syntax."
  (test-mcpkit--with-temp-denote
    (let ((md (expand-file-name "20260101T000000==1a--bare__tag.md" temp-dir)))
      (with-temp-file md (insert "#+title: Bare\n#+identifier: 19990101T000000\n\nBody\n"))
      (let ((res (test-denote-mcp--call "denote_sync_frontmatter")))
        (should (> (plist-get res :changes_count) 0)))
      (with-temp-buffer
        (insert-file-contents md)
        (should (string-match-p "^#\\+identifier: 20260101T000000$" (buffer-string)))
        (should (string-match-p "^#\\+signature: +1a$" (buffer-string))))
      (should (= 0 (plist-get (test-denote-mcp--call "denote_sync_frontmatter") :changes_count))))))

;;; Parent suggestion & sequence outline

(ert-deftest test-denote-mcp/seq-tokens-and-boundary ()
  "Token helpers split cleanly, sort naturally, and count subtrees accurately."
  (let ((denote-sequence-scheme 'alphanumeric))
    (should (equal (denote-mcp--seq-tokens "7a1") '("7" "a" "1")))
    (should (equal (denote-mcp--seq-tokens "7a10") '("7" "a" "10")))
    (should-not (denote-mcp--seq-tokens ""))
    (should (denote-mcp--seq-descendant-p "7a1" "7a1a"))
    (should-not (denote-mcp--seq-descendant-p "7a1" "7a10"))
    (should-not (denote-mcp--seq-descendant-p "7a1" "7a1"))
    (should (denote-mcp--seq-descendant-p "7a1" "7a1" t))
    (let* ((seqs '("7a10" "7a2" "7a1a" "7a1" "7"))
           (sorted (sort (copy-sequence seqs)
                         (lambda (a b)
                           (denote-mcp--seq-tokens<
                            (denote-mcp--seq-tokens a)
                            (denote-mcp--seq-tokens b))))))
      (should (equal sorted '("7" "7a1" "7a1a" "7a2" "7a10"))))
    ;; Subtree counts handle multi-digit siblings, missing gaps, and duplicate seqs.
    (let* ((entries (mapcar (lambda (s)
                              (cons (denote-mcp--note-create :seq s)
                                    (denote-mcp--seq-tokens s)))
                            '("7" "7a" "7a1" "7a1" "7a1b1" "7a2" "7a10")))
           (counts (denote-mcp--subtree-counts entries)))
      (should (equal (aref counts 0) '(1 . 6)))
      (should (equal (aref counts 1) '(4 . 5)))
      (should (equal (aref counts 2) '(1 . 1)))
      (should (equal (aref counts 3) '(1 . 1)))
      (should (equal (aref counts 4) '(0 . 0)))
      (should (equal (aref counts 5) '(0 . 0)))
      (should (equal (aref counts 6) '(0 . 0))))))

(ert-deftest test-denote-mcp/suggest-parent-ranks-and-proposes-next ()
  "`denote_suggest_parent' ranks nodes by IDF, compact by default, verbose opt-in."
  (test-mcpkit--with-temp-denote
    (let ((denote-sequence-scheme 'alphanumeric))
      (test-denote-mcp--note "Topic root" :keywords ["casap" "plan"] :sequence "1")
      (test-denote-mcp--note "Topic child" :keywords ["casap"] :sequence "1a")
      (test-denote-mcp--note "Other" :keywords ["knitting"] :sequence "2")
      (let* ((res (test-denote-mcp--call "denote_suggest_parent" :tags ["casap" "plan"] :top_n 3))
             (top (car res)))
        (should (equal (plist-get top :sequence) "1"))
        (should (plist-get top :id))
        (should (> (plist-get top :score) 0))
        (should (= 1 (plist-get top :child_count)))
        (should (equal (plist-get top :next_sequence) "1b"))
        (should (vectorp (plist-get top :match_reasons)))
        (should-not (plist-member top :path))
        (should-not (plist-member top :sample_children))
        (should-not (seq-find (lambda (r) (equal (plist-get r :sequence) "2")) res)))
      (let* ((vres (test-denote-mcp--call "denote_suggest_parent"
                                          :tags ["casap" "plan"] :top_n 3 :verbose t))
             (vtop (car vres)))
        (should (stringp (plist-get vtop :path)))
        (should (equal ["Topic child"] (plist-get vtop :sample_children)))))))

(ert-deftest test-denote-mcp/suggest-parent-token-boundary ()
  "`denote_suggest_parent' never merges 7a10 descendants into 7a1."
  (test-mcpkit--with-temp-denote
    (let ((denote-sequence-scheme 'alphanumeric))
      (test-denote-mcp--note "Emacs Configuration" :keywords ["emacs"] :sequence "7a1")
      (test-denote-mcp--note "Keybinding Setup" :keywords ["emacs"] :sequence "7a1a")
      (test-denote-mcp--note "Denote Tooling" :keywords ["denote"] :sequence "7a10")
      (test-denote-mcp--note "Denote Dash" :keywords ["denote"] :sequence "7a10a")
      (let* ((res (test-denote-mcp--call "denote_suggest_parent"
                                         :tags ["emacs"] :title "Configuration" :verbose t))
             (n7a1 (seq-find (lambda (r) (equal (plist-get r :sequence) "7a1")) res)))
        (should n7a1)
        (should (= 1 (plist-get n7a1 :child_count)))
        (should (equal ["Keybinding Setup"] (plist-get n7a1 :sample_children)))))))

(ert-deftest test-denote-mcp/suggest-parent-title-scoring ()
  "`denote_suggest_parent' always scores title/slug words with IDF alongside tags."
  (test-mcpkit--with-temp-denote
    (let ((denote-sequence-scheme 'alphanumeric))
      (test-denote-mcp--note "Service Architecture 2.0" :keywords ["architecture"] :sequence "1")
      (test-denote-mcp--note "Data Ingestion Pipeline" :keywords ["pipeline"] :sequence "1a")
      (test-denote-mcp--note "Knitting Sweaters" :keywords ["knitting"] :sequence "2")
      (let* ((res (test-denote-mcp--call "denote_suggest_parent"
                                         :tags ["unrelated" "tag"]
                                         :title "Service Ingestion Design"
                                         :top_n 3))
             (top (car res)))
        (should top)
        (should (equal (plist-get top :sequence) "1"))
        (should (> (plist-get top :score) 0))
        (should (seq-contains-p (append (plist-get top :match_reasons) nil) "service" #'equal))
        (should (equal (plist-get top :next_sequence) "1b"))
        (should-not (seq-find (lambda (r) (equal (plist-get r :sequence) "2")) res))))))

(ert-deftest test-denote-mcp/suggest-parent-combined-tag-and-title ()
  "`denote_suggest_parent' scores distinctive title words even when tags overlap."
  (test-mcpkit--with-temp-denote
    (let ((denote-sequence-scheme 'alphanumeric))
      (test-denote-mcp--note "Machine Learning Models" :keywords ["ai" "model"] :sequence "1")
      (test-denote-mcp--note "Distributed Architecture" :keywords ["infra"] :sequence "2")
      (let* ((res (test-denote-mcp--call "denote_suggest_parent"
                                         :tags ["ai"]
                                         :title "Distributed Architecture Survey"
                                         :top_n 3))
             (top (car res)))
        (should top)
        ;; Two distinctive title words outweigh one tag match.
        (should (equal (plist-get top :sequence) "2"))
        (should (seq-find (lambda (r) (equal (plist-get r :sequence) "1")) res))))))

(ert-deftest test-denote-mcp/suggest-parent-idf-generic-tags ()
  "`denote_suggest_parent' downweights boilerplate tags so titles pick the parent."
  (test-mcpkit--with-temp-denote
    (let ((denote-sequence-scheme 'alphanumeric))
      ;; Generic catch-all roots sharing agent/plan/emacs.
      (test-denote-mcp--note "Catchall Alpha" :keywords ["agent" "plan"] :sequence "7b")
      (test-denote-mcp--note "Catchall Beta" :keywords ["agent" "plan"] :sequence "7c")
      (test-denote-mcp--note "Emacs Config" :keywords ["agent" "emacs" "plan"] :sequence "7a1")
      ;; Domain containers for the 4 live regression queries.
      (test-denote-mcp--note "orgx extensions" :keywords ["agent" "emacs"] :sequence "7a17a")
      (test-denote-mcp--note "orgx capture shell" :keywords ["agent" "plan"] :sequence "7a17a5a")
      (test-denote-mcp--note "Odem Plans" :keywords ["agent" "plan"] :sequence "7e")
      (test-denote-mcp--note "singing calendar rules" :keywords ["agent" "plan"] :sequence "7e2")
      (test-denote-mcp--note "ci cache" :keywords ["agent" "plan"] :sequence "7b6c")
      (test-denote-mcp--note "ci cache pruner" :keywords ["agent" "plan"] :sequence "7b6c1")
      (test-denote-mcp--note "tychoish fun" :keywords ["agent" "plan"] :sequence "7f")
      (test-denote-mcp--note "fun confl" :keywords ["agent" "plan"] :sequence "7f4")
      (test-denote-mcp--note "confl subcommand env" :keywords ["agent" "plan"] :sequence "7f4d")
      (dolist (case '((("agent" "plan") "Orgx Capture Web" ("7a17a" "7a17a5a"))
                      (("agent" "plan") "Odem singing calendar sync" ("7e" "7e2"))
                      (("agent" "plan") "CI cache eviction policy" ("7b6c" "7b6c1"))
                      (("agent" "emacs" "plan") "confl subcommand flag validation" ("7f" "7f4" "7f4d"))))
        (let* ((res (test-denote-mcp--call "denote_suggest_parent"
                                           :tags (vconcat (nth 0 case))
                                           :title (nth 1 case)
                                           :top_n 3))
               (seqs (mapcar (lambda (r) (plist-get r :sequence)) res)))
          (should (cl-intersection seqs (nth 2 case) :test #'equal)))))))

(ert-deftest test-denote-mcp/suggest-parent-scoped-root-idf ()
  "`denote_suggest_parent' scopes candidates and IDF to root_sequence."
  (test-mcpkit--with-temp-denote
    (let ((denote-sequence-scheme 'alphanumeric))
      (test-denote-mcp--note "Casap Root" :keywords ["casap" "plan"] :sequence "7b")
      (test-denote-mcp--note "Parity Drift Audit" :keywords ["casap" "plan"] :sequence "7b8")
      (test-denote-mcp--note "Other Casap" :keywords ["casap" "plan"] :sequence "7b2")
      (test-denote-mcp--note "Parity Outside" :keywords ["casap" "plan"] :sequence "7c1")
      (let* ((res (test-denote-mcp--call "denote_suggest_parent"
                                         :tags ["casap" "plan"]
                                         :title "parity drift"
                                         :root_sequence "7b"
                                         :top_n 3))
             (seqs (mapcar (lambda (r) (plist-get r :sequence)) res)))
        (should (equal (car seqs) "7b8"))
        (should-not (member "7c1" seqs))))))

(ert-deftest test-denote-mcp/suggest-parent-includes-markdown ()
  "`denote_suggest_parent' indexes Markdown notes and ignores YAML frontmatter size."
  (test-mcpkit--with-temp-denote
    (let ((denote-sequence-scheme 'alphanumeric)
          (md (expand-file-name "20260714T084556==1--widget-hub__widgets.md" temp-dir))
          (md-long (expand-file-name "20260714T084557==2--widget-essay__widgets.md" temp-dir)))
      (with-temp-file md
        (insert "---\ntitle: \"Widget Hub\"\ntags: [\"widgets\"]\n"
                "identifier: \"20260714T084556\"\nsignature: \"1\"\n"
                "note: \"" (make-string 700 ?x) "\"\n---\n\nShort.\n"))
      (with-temp-file md-long
        (insert "---\ntitle: \"Widget Essay\"\ntags: [\"widgets\"]\n"
                "identifier: \"20260714T084557\"\nsignature: \"2\"\n---\n\n"
                (make-string 700 ?y) "\n"))
      (test-denote-mcp--note "Sub" :keywords ["gadgets"] :sequence "1a")
      (test-denote-mcp--note "Sub2" :keywords ["gadgets"] :sequence "2a")
      (let* ((res (test-denote-mcp--call "denote_suggest_parent"
                                         :tags ["widgets" "gadgets"] :top_n 5))
             (n1 (seq-find (lambda (r) (equal (plist-get r :sequence) "1")) res))
             (n2 (seq-find (lambda (r) (equal (plist-get r :sequence) "2")) res)))
        (should n1)
        (should (eq t (plist-get n1 :category)))
        (should (= 1 (plist-get n1 :child_count)))
        (should n2)
        (should (eq :json-false (plist-get n2 :category)))))))

(ert-deftest test-denote-mcp/suggest-parent-edge-cases ()
  "Cover title-only, stop words, Org category, N=1, duplicates, mixed schemes, numeric, and top_n."
  ;; Title-only call, stop-word filtering, mixed-case tags, Org category threshold, and top_n=1.
  (test-mcpkit--with-temp-denote
    (let ((denote-sequence-scheme 'alphanumeric))
      (test-denote-mcp--note "CI Cache Hub" :keywords ["devops"] :sequence "1")
      (test-denote-mcp--note "CI Long Essay" :keywords ["devops"] :sequence "2"
                             :content (make-string 700 ?a))
      (test-denote-mcp--note "Sub" :keywords ["devops"] :sequence "1a")
      (test-denote-mcp--note "Sub2" :keywords ["devops"] :sequence "2a")
      (let ((res (test-denote-mcp--call "denote_suggest_parent"
                                        :title "the CI-Cache and Policy?"
                                        :top_n 1)))
        (should (= 1 (length res)))
        (should (equal (plist-get (car res) :sequence) "1"))
        (should (eq t (plist-get (car res) :category)))
        (should-not (member "the" (append (plist-get (car res) :match_reasons) nil)))
        (should-not (member "and" (append (plist-get (car res) :match_reasons) nil))))
      (let ((res (test-denote-mcp--call "denote_suggest_parent" :tags ["DevOps" ""])))
        (should (eq :json-false
                    (plist-get (seq-find (lambda (r) (equal (plist-get r :sequence) "2")) res)
                               :category))))
      ;; Single-char titles return nil; invalid top_n errors.
      (should-not (test-denote-mcp--call "denote_suggest_parent" :tags [""] :title "a I"))
      (let ((tool (gethash "denote_suggest_parent" (mcpkit-service-tools denote-mcp-service))))
        (should (car (test-denote-mcp--await tool '(:tags ["devops"] :top_n 0))))
        (should (car (test-denote-mcp--await tool '(:tags ["devops"] :top_n "bad")))))))
  ;; Single-note corpus (N = 1) still returns a match.
  (test-mcpkit--with-temp-denote
    (let ((denote-sequence-scheme 'alphanumeric))
      (test-denote-mcp--note "Solo Note" :keywords ["solo"] :sequence "1")
      (let ((res (test-denote-mcp--call "denote_suggest_parent" :tags ["solo"])))
        (should (= 1 (length res)))
        (should (> (plist-get (car res) :score) 0)))))
  ;; Duplicate sequences share descendant attribution and compute child next_sequence.
  (test-mcpkit--with-temp-denote
    (let ((denote-sequence-scheme 'alphanumeric))
      (test-denote-mcp--note "Dup One" :keywords ["alpha"] :sequence "1a")
      (test-denote-mcp--note "Dup Two" :keywords ["alpha"] :sequence "1a")
      (let ((res (test-denote-mcp--call "denote_suggest_parent" :tags ["alpha"])))
        (should (= 2 (length res)))
        (should (= 0 (plist-get (car res) :child_count)))
        (should (equal "1a1" (plist-get (car res) :next_sequence))))
      (test-denote-mcp--note "Dup Child" :keywords ["beta"] :sequence "1a1")
      (let ((res (test-denote-mcp--call "denote_suggest_parent" :tags ["alpha"])))
        (should (= 2 (length res)))
        (should (= 1 (plist-get (nth 0 res) :child_count)))
        (should (= 1 (plist-get (nth 1 res) :child_count)))
        (should (equal "1a2" (plist-get (nth 0 res) :next_sequence))))))
  ;; Mixed-scheme files do not crash; numeric scheme respects = boundaries.
  (test-mcpkit--with-temp-denote
    (let ((denote-sequence-scheme 'alphanumeric))
      (test-denote-mcp--note "Alpha Note" :keywords ["mix"] :sequence "1a")
      (with-temp-file (expand-file-name "20260714T084559==1=2--num-note__mix.org" temp-dir)
        (insert "#+title: Num Note\n#+identifier: 20260714T084559\n#+signature: 1=2\n"))
      (let* ((res (test-denote-mcp--call "denote_suggest_parent" :tags ["mix"]))
             (num (seq-find (lambda (r) (equal (plist-get r :sequence) "1=2")) res)))
        (should (= 2 (length res)))
        (should num)
        (should (equal "1=2=1" (plist-get num :next_sequence))))))
  (test-mcpkit--with-temp-denote
    (let ((denote-sequence-scheme 'numeric))
      (test-denote-mcp--note "Topic" :keywords ["num"] :sequence "1=2")
      (test-denote-mcp--note "Sub" :keywords ["num"] :sequence "1=2=1")
      (test-denote-mcp--note "Sibling" :keywords ["other"] :sequence "1=20")
      (let ((res (test-denote-mcp--call "denote_suggest_parent"
                                        :tags ["num"] :root_sequence "1=2")))
        (should (equal (plist-get (car res) :sequence) "1=2"))
        (should (= 1 (plist-get (car res) :child_count)))))))

(ert-deftest test-denote-mcp/suggest-parent-deepest-tie-break ()
  "`denote_suggest_parent' prefers the deeper sequence and natural token order on ties."
  (test-mcpkit--with-temp-denote
    (let ((denote-sequence-scheme 'alphanumeric))
      (test-denote-mcp--note "Alpha" :keywords ["misc"] :sequence "1")
      (test-denote-mcp--note "Beta" :keywords ["misc"] :sequence "1a")
      (test-denote-mcp--note "Gamma" :keywords ["misc"] :sequence "1a1")
      (let* ((res (test-denote-mcp--call "denote_suggest_parent" :tags ["rare"] :title "beta" :top_n 3)))
        (should (equal (plist-get (car res) :sequence) "1a")))
      ;; Identical scores on 1a (depth 3) vs 1 (depth 1) favor deeper 1a.
      (test-denote-mcp--note "Delta" :keywords ["zebra"] :sequence "2")
      (test-denote-mcp--note "Epsilon" :keywords ["zebra"] :sequence "3a")
      (let ((res (test-denote-mcp--call "denote_suggest_parent" :tags ["zebra"] :top_n 3)))
        (should (equal (plist-get (car res) :sequence) "3a")))))
  ;; Identical score, depth, and child count prefer natural order "2" over "10".
  (test-mcpkit--with-temp-denote
    (let ((denote-sequence-scheme 'alphanumeric))
      (test-denote-mcp--note "Ten" :keywords ["yak"] :sequence "10")
      (test-denote-mcp--note "Two Root" :keywords ["yak"] :sequence "2")
      (let ((res (test-denote-mcp--call "denote_suggest_parent" :tags ["yak"] :top_n 5)))
        (should (equal (mapcar (lambda (r) (plist-get r :sequence)) res) '("2" "10")))))))

(ert-deftest test-denote-mcp/suggest-parent-zero-overlap-returns-nil ()
  "`denote_suggest_parent' returns nil when neither tags nor title match."
  (test-mcpkit--with-temp-denote
    (let ((denote-sequence-scheme 'alphanumeric))
      (test-denote-mcp--note "Knitting Sweaters" :keywords ["knitting"] :sequence "1")
      (should-not (test-denote-mcp--call "denote_suggest_parent" :tags []))
      (should-not (test-denote-mcp--call "denote_suggest_parent" :tags ["casap"]))
      (should-not (test-denote-mcp--call "denote_suggest_parent" :tags ["casap"] :title "Completely Unrelated"))
      (should-not (test-denote-mcp--call "denote_suggest_parent" :tags ["knitting"] :root_sequence "9")))))

(ert-deftest test-denote-mcp/seq-tree-outline-and-max-depth ()
  "`denote_seq_tree' enforces token boundaries, max_depth, and compact outline format."
  (test-mcpkit--with-temp-denote
    (let ((denote-sequence-scheme 'alphanumeric)
          (md (expand-file-name "20260714T084558==7b--md-branch__meta.md" temp-dir)))
      (test-denote-mcp--note "Agentic Texts" :sequence "7")
      (test-denote-mcp--note "Emacs Lisp" :sequence "7a")
      (test-denote-mcp--note "Emacs Config" :sequence "7a1")
      (test-denote-mcp--note "Keybinds" :sequence "7a1a")
      (test-denote-mcp--note "Denote Tooling" :sequence "7a10")
      (test-denote-mcp--note "Denote Dash" :sequence "7a10a")
      (with-temp-file md
        (insert "---\ntitle: \"MD Branch\"\nidentifier: \"20260714T084558\"\nsignature: \"7b\"\n---\n"))
      ;; Token boundary excludes 7a10* from root_sequence=7a1.
      (let* ((sub (test-denote-mcp--call "denote_seq_tree"
                                         :root_sequence "7a1" :format "outline"))
             (outline (plist-get sub :outline)))
        (should (equal (plist-get sub :format) "outline"))
        (should (= (plist-get sub :count) 2))
        (should (= (plist-get sub :total) 2))
        (should (equal outline "7a1 [1/1] Emacs Config\n  7a1a Keybinds")))
      ;; Top-level max_depth=1 without root_sequence shows roots with full counts.
      (let* ((top (test-denote-mcp--call "denote_seq_tree" :max_depth 1 :format "outline")))
        (should (= (plist-get top :count) 1))
        (should (= (plist-get top :total) 7))
        (should (equal (plist-get top :outline) "7 [2/6] Agentic Texts")))
      ;; format=json also honors max_depth and root_sequence.
      (let ((json-d2 (test-denote-mcp--call "denote_seq_tree" :root_sequence "7" :max_depth 2)))
        (should (= (plist-get json-d2 :count) 3))
        (should (equal (mapcar (lambda (r) (plist-get r :sequence))
                               (append (plist-get json-d2 :notes) nil))
                       '("7" "7a" "7b"))))
      ;; titles=false works with outline format and skips title subprocess.
      (let ((fast (test-denote-mcp--call "denote_seq_tree"
                                         :root_sequence "7" :max_depth 2
                                         :titles :json-false :format "outline")))
        (should (equal (plist-get fast :outline)
                       "7 [2/6] agentic-texts\n  7a [2/4] emacs-lisp\n  7b md-branch")))
      ;; max_depth=2 under root 7 reads titles only for shown nodes (including .md).
      (let ((batch-calls 0)
            (seen-inputs nil)
            (orig (symbol-function 'denote-mcp--run-batch-elisp-async)))
        (denote-mcp--notes)
        (cl-letf (((symbol-function 'denote-mcp--run-batch-elisp-async)
                   (lambda (code cb &optional input)
                     (cl-incf batch-calls)
                     (setq seen-inputs input)
                     (funcall orig code cb input))))
          (let* ((res (test-denote-mcp--call "denote_seq_tree"
                                             :root_sequence "7"
                                             :max_depth 2
                                             :format "outline"))
                 (outline (plist-get res :outline)))
            (should (= batch-calls 1))
            (should (= (length seen-inputs) 3))
            (should (= (plist-get res :count) 3))
            (should (= (plist-get res :total) 7))
            (should (equal outline "7 [2/6] Agentic Texts\n  7a [2/4] Emacs Lisp\n  7b MD Branch")))))
      ;; Unknown or invalid root and invalid parameters behave safely.
      (dolist (bad-root '("9" "!!!"))
        (let ((empty (test-denote-mcp--call "denote_seq_tree"
                                            :root_sequence bad-root :format "outline")))
          (should (= (plist-get empty :count) 0))
          (should (equal (plist-get empty :outline) ""))))
      (let ((tree-tool (gethash "denote_seq_tree" (mcpkit-service-tools denote-mcp-service))))
        (should (car (test-denote-mcp--await tree-tool '(:max_depth 0))))
        (should (car (test-denote-mcp--await tree-tool '(:format "xml")))))))
  ;; Missing intermediate/root note with children and numeric ordering.
  (test-mcpkit--with-temp-denote
    (let ((denote-sequence-scheme 'alphanumeric))
      (test-denote-mcp--note "Only Child" :sequence "7a")
      (let ((res (test-denote-mcp--call "denote_seq_tree"
                                        :root_sequence "7" :max_depth 2 :format "outline")))
        (should (= (plist-get res :count) 1))
        (should (equal (plist-get res :outline) "  7a Only Child")))))
  (test-mcpkit--with-temp-denote
    (let ((denote-sequence-scheme 'numeric))
      (test-denote-mcp--note "Root One" :sequence "1")
      (test-denote-mcp--note "Twenty" :sequence "1=20")
      (test-denote-mcp--note "Two" :sequence "1=2")
      (test-denote-mcp--note "Ten" :sequence "1=10")
      (let ((res (test-denote-mcp--call "denote_seq_tree" :format "outline")))
        (should (equal (plist-get res :outline)
                       "1 [3/3] Root One\n  1=2 Two\n  1=10 Ten\n  1=20 Twenty"))))))

;;; Redate across the enclosing repository

(ert-deftest test-denote-mcp/redate-reports-partial-success ()
  "Report failed link work after the rename while applying available matches."
  (dolist (failure '(notes-index notes-search repo-search link-rewrite))
    (test-mcpkit--with-temp-denote
      (let* ((old "20260101T120000")
             (new "20260925T120000")
             (target (expand-file-name (concat old "--target.org") denote-directory))
             (link (expand-file-name "20260102T120000--link.org" denote-directory))
             (bad (expand-file-name "20260103T120000--bad.org" denote-directory))
             (tool (map-elt (mcpkit-service-tools (denote-mcp-register)) "denote_redate"))
             (replace-links (symbol-function 'denote-mcp--apply-link-replacements)))
        (with-temp-file target (insert "#+title: Target\n#+identifier: " old "\n"))
        (dolist (path (list link bad))
          (with-temp-file path (insert "[[denote:" old "]]\n")))
        (make-directory (expand-file-name ".git" denote-directory))
        (cl-letf (((symbol-function 'denote-mcp--notes-async)
                   (lambda (_regexp callback)
                     (funcall callback (when (eq failure 'notes-index) "Index failed") nil)))
                  ((symbol-function 'denote-mcp--files-containing-async)
                   (lambda (_id _paths callback)
                     (if (eq failure 'notes-search)
                         (funcall callback "Note search failed" nil)
                       (funcall callback nil (if (eq failure 'link-rewrite)
                                                 (list bad link) (list link))))))
                  ((symbol-function 'denote-mcp--run-process-async)
                   (lambda (_command _args callback &optional _directory)
                     (funcall callback (if (eq failure 'repo-search) 128 1)
                              "" "Broken repository")))
                  ((symbol-function 'denote-mcp--apply-link-replacements)
                   (lambda (from to files)
                     (if (member bad files)
                         (error "Cannot rewrite file")
                       (funcall replace-links from to files)))))
          (let* ((outcome (test-denote-mcp--await
                           tool (list :file_or_slug target :new_identifier new :scope "repo")))
                 (result (cdr outcome))
                 (failed-work (plist-get result :failed_work)))
            (should-not (car outcome))
            (should (plist-get result :partial_success))
            (should (file-exists-p (plist-get result :new_path)))
            (should-not (file-exists-p target))
            (should (equal (plist-get (aref failed-work 0) :stage)
                           (symbol-name failure)))
            (when (eq failure 'link-rewrite)
              (should (equal (plist-get (aref failed-work 0) :path) bad)))
            (let ((updated (memq failure '(repo-search link-rewrite))))
              (should (= (plist-get result :links_updated) (if updated 1 0)))
              (should (equal (with-temp-buffer
                               (insert-file-contents link)
                               (buffer-string))
                             (concat "[[denote:" (if updated new old) "]]\n"))))
            (when (eq failure 'link-rewrite)
              (should (equal (with-temp-buffer
                               (insert-file-contents bad)
                               (buffer-string))
                             (concat "[[denote:" old "]]\n"))))))))))

(ert-deftest test-denote-mcp/redate-scope-repo-rewrites-non-note-files ()
  "`denote_redate' with scope=repo also rewrites git-tracked non-note files."
  (skip-unless (executable-find "git"))
  (test-mcpkit--with-temp-denote
    (let* ((default-directory temp-dir)
           (note (test-denote-mcp--note "Linked" :date "2026-01-01"))
           (old-id (plist-get (test-denote-mcp--call "denote_get_metadata" :file_or_slug note) :id))
           (other (expand-file-name "tracker.org" temp-dir)))
      (with-temp-file other (insert (format "see [[denote:%s][Linked]]\n" old-id)))
      (process-file "git" nil nil nil "init" "-q")
      (process-file "git" nil nil nil "add" "tracker.org")
      (let ((res (test-denote-mcp--call "denote_redate" :file_or_slug "linked"
                                        :new_identifier "20250505T050505" :scope "repo")))
        (should (> (plist-get res :links_updated) 0)))
      (with-temp-buffer
        (insert-file-contents other)
        (should (string-search "[[denote:20250505T050505]" (buffer-string)))))))

(ert-deftest test-denote-mcp/redate-sync-api ()
  "`denote-mcp-redate' synchronously renames and rewrites note and repo links."
  (skip-unless (executable-find "git"))
  (test-mcpkit--with-temp-denote
    (let* ((default-directory temp-dir)
           (target (test-denote-mcp--note "Origin Target" :date "2026-01-01"))
           (old-id (plist-get (test-denote-mcp--call "denote_get_metadata" :file_or_slug target) :id))
           (linker (test-denote-mcp--note "Linker" :date "2026-01-02"
                                          :content (format "See [[denote:%s][Origin]]\n" old-id)))
           (tracked (expand-file-name "README.org" temp-dir)))
      (with-temp-file tracked (insert (format "Ref [[denote:%s]]\n" old-id)))
      (process-file "git" nil nil nil "init" "-q")
      (process-file "git" nil nil nil "add" "README.org")
      (should-error (denote-mcp-redate "does-not-exist" "20250101T000000"))
      (let ((res (denote-mcp-redate target "20250203T040506" t)))
        (should (equal (plist-get res :old_identifier) old-id))
        (should (equal (plist-get res :new_identifier) "20250203T040506"))
        (should (file-exists-p (plist-get res :new_path)))
        (should-not (file-exists-p target))
        (should (= (plist-get res :links_updated) 2)))
      (dolist (path (list linker tracked))
        (with-temp-buffer
          (insert-file-contents path)
          (should (string-search "[[denote:20250203T040506]" (buffer-string))))))))

;;; Authorship search

(ert-deftest test-denote-mcp/find-authorship-earliest-commit ()
  "`denote_find_authorship' returns the oldest commit that added a phrase."
  (skip-unless (executable-find "git"))
  (test-mcpkit--with-temp-denote
    (let ((default-directory temp-dir))
      (process-file "git" nil nil nil "init" "-q")
      (process-file "git" nil nil nil "config" "user.email" "t@example.com")
      (process-file "git" nil nil nil "config" "user.name" "t")
      (with-temp-file (expand-file-name "a.org" temp-dir) (insert "a unique-xyzzy phrase\n"))
      (process-file "git" nil nil nil "add" ".")
      (process-file "git" nil nil nil "commit" "-q" "-m" "first")
      (with-temp-file (expand-file-name "b.org" temp-dir) (insert "copied unique-xyzzy phrase\n"))
      (process-file "git" nil nil nil "add" ".")
      (process-file "git" nil nil nil "commit" "-q" "-m" "second")
      (let ((hit (test-denote-mcp--call "denote_find_authorship" :phrase "unique-xyzzy" :show t)))
        (should (eq t (plist-get hit :found)))
        (should (equal "first" (plist-get hit :subject)))
        (should (string-search "unique-xyzzy" (plist-get hit :excerpt))))
      (should (eq :json-false (plist-get (test-denote-mcp--call "denote_find_authorship"
                                                                :phrase "never-written")
                                         :found))))))

;;; Execution mode metadata and async fast paths

(ert-deftest test-denote-mcp/execution-mode-metadata ()
  "Verify `:async t' and `:blocking t' metadata on migrated denote tools."
  (let ((tools (mcpkit-service-tools (denote-mcp-register))))
    (dolist (name '("denote_convert_to_org" "denote_redate"
                    "denote_find_authorship" "denote_find" "denote_seq_tree"))
      (let ((tool (gethash name tools)))
        (should tool)
        (should (eq (mcpkit-tool-async tool) t))
        (should-not (mcpkit-tool-blocking tool))
        (should (eq (mcpkit-tool-execution-mode tool) 'async))))
    (dolist (name '("denote_sync_frontmatter" "denote_verify" "denote_insert_dblock"))
      (let ((tool (gethash name tools)))
        (should tool)
        (should (eq (mcpkit-tool-blocking tool) t))
        (should-not (mcpkit-tool-async tool))
        (should (eq (mcpkit-tool-execution-mode tool) 'blocking))))))

(ert-deftest test-denote-mcp/find-warm-vs-cold-cache ()
  "`denote_find' skips subprocess on warm cache and scans async on cold cache."
  (test-mcpkit--with-temp-denote
    (test-denote-mcp--note "Cached Alpha" :keywords ["alpha"] :sequence "1")
    (denote-mcp-invalidate-cache)
    (let ((batch-calls 0)
          (orig (symbol-function 'denote-mcp--run-batch-elisp-async)))
      (cl-letf (((symbol-function 'denote-mcp--run-batch-elisp-async)
                 (lambda (code cb &optional input)
                   (cl-incf batch-calls)
                   (funcall orig code cb input))))
        ;; Cold cache runs async batch scan.
        (let ((res1 (test-denote-mcp--call "denote_find" :tags ["alpha"])))
          (should (= batch-calls 1))
          (should (= (length res1) 1))
          (should (equal (plist-get (car res1) :title) "Cached Alpha")))
        ;; Warm cache returns immediately with no batch scan.
        (let ((res2 (test-denote-mcp--call "denote_find" :tags ["alpha"])))
          (should (= batch-calls 1))
          (should (= (length res2) 1)))))))

(ert-deftest test-denote-mcp/seq-tree-filename-vs-titles ()
  "`denote_seq_tree' skips title scan when titles=false and warm."
  (test-mcpkit--with-temp-denote
    (test-denote-mcp--note "Pretty Title" :sequence "1")
    ;; Warm cache.
    (denote-mcp--notes)
    (let ((batch-calls 0)
          (orig (symbol-function 'denote-mcp--run-batch-elisp-async)))
      (cl-letf (((symbol-function 'denote-mcp--run-batch-elisp-async)
                 (lambda (code cb &optional input)
                   (cl-incf batch-calls)
                   (funcall orig code cb input))))
        ;; Pure filename mode stays fast without subprocess.
        (let ((fast (test-denote-mcp--call "denote_seq_tree" :titles :json-false)))
          (should (= batch-calls 0))
          (should (= (plist-get fast :count) 1))
          (should (equal (plist-get (aref (plist-get fast :notes) 0) :title)
                         "pretty-title")))
        ;; Default titles=true reads front matter titles asynchronously.
        (let ((full (test-denote-mcp--call "denote_seq_tree")))
          (should (= batch-calls 1))
          (should (= (plist-get full :count) 1))
          (should (equal (plist-get (aref (plist-get full :notes) 0) :title)
                         "Pretty Title")))))))

(ert-deftest test-denote-mcp/seq-set-markdown-yaml ()
  "`denote_seq_set' updates YAML front matter and renames Markdown notes."
  (test-mcpkit--with-temp-denote
    (let ((path (expand-file-name "20260714T084556==1a--md-note__alpha.md" temp-dir)))
      (with-temp-file path
        (insert "---\n"
                "title:      \"MD Note\"\n"
                "date:       2026-07-14T08:45:56-04:00\n"
                "tags:       [\"alpha\"]\n"
                "identifier: \"20260714T084556\"\n"
                "signature: \"1a\"\n"
                "---\n\nBody.\n"))
      (let* ((res (test-denote-mcp--call "denote_seq_set"
                                         :file_or_slug "20260714T084556"
                                         :sequence "2b"))
             (new-path (plist-get res :path)))
        (should (equal (plist-get res :sequence) "2b"))
        (should (string-search "==2b--" (file-name-nondirectory new-path)))
        (should-not (file-exists-p path))
        (with-temp-buffer
          (insert-file-contents new-path)
          (should (string-prefix-p "---\n" (buffer-string)))
          (should-not (string-search "#+signature:" (buffer-string)))
          (should (string-match-p "^signature: \"2b\"$" (buffer-string))))
        (let* ((cleared (test-denote-mcp--call "denote_seq_set"
                                               :file_or_slug "20260714T084556"
                                               :sequence ""))
               (cleared-path (plist-get cleared :path)))
          (should-not (string-search "==" (file-name-nondirectory cleared-path)))
          (with-temp-buffer
            (insert-file-contents cleared-path)
            (should (string-prefix-p "---\n" (buffer-string)))
            (should-not (string-match-p "^#?\\+?signature:" (buffer-string)))
            (should (string-match-p "^identifier: \"20260714T084556\"$"
                                    (buffer-string)))))))))

(ert-deftest test-denote-mcp/verify-fix-frontmatter-false-variants ()
  "`denote_verify' skips front matter sync when fix_frontmatter is nil or :json-false."
  (test-mcpkit--with-temp-denote
    (let ((path (expand-file-name "20260714T084556==2a--mismatch__alpha.org" temp-dir)))
      (with-temp-file path
        (insert "#+title:      Mismatch\n"
                "#+date:       [2026-07-14 Tue 08:45]\n"
                "#+filetags:   :alpha:\n"
                "#+identifier: 20260714T084556\n"
                "#+signature:  1a\n\nBody.\n"))
      (dolist (flag '(nil :json-false))
        (let ((res (test-denote-mcp--call "denote_verify" :fix_frontmatter flag)))
          (should (equal (plist-get res :frontmatter_changes) []))
          (with-temp-buffer
            (insert-file-contents path)
            (should (string-match-p "^#\\+signature:  1a$" (buffer-string))))))
      (let ((res (test-denote-mcp--call "denote_verify")))
        (should (> (length (plist-get res :frontmatter_changes)) 0))
        (with-temp-buffer
          (insert-file-contents path)
          (should (string-match-p "^#\\+signature:  2a$" (buffer-string))))))))

(ert-deftest test-denote-mcp/seq-tree-titles-nil-is-false ()
  "`denote_seq_tree' treats explicit :titles nil as false (mcpkit JSON false)."
  (test-mcpkit--with-temp-denote
    (test-denote-mcp--note "Pretty Title" :sequence "1")
    (denote-mcp--notes)
    (let ((batch-calls 0)
          (orig (symbol-function 'denote-mcp--run-batch-elisp-async)))
      (cl-letf (((symbol-function 'denote-mcp--run-batch-elisp-async)
                 (lambda (code cb &optional input)
                   (cl-incf batch-calls)
                   (funcall orig code cb input))))
        (let ((fast (test-denote-mcp--call "denote_seq_tree" :titles nil)))
          (should (= batch-calls 0))
          (should (equal (plist-get (aref (plist-get fast :notes) 0) :title)
                         "pretty-title")))))))

(ert-deftest test-denote-mcp/arg-bool ()
  "`denote-mcp--arg-bool' handles absent keys, t, nil, and :json-false."
  (should (eq t (denote-mcp--arg-bool nil :titles t)))
  (should-not (denote-mcp--arg-bool nil :titles nil))
  (should (eq t (denote-mcp--arg-bool '(:titles t) :titles nil)))
  (should-not (denote-mcp--arg-bool '(:titles nil) :titles t))
  (should-not (denote-mcp--arg-bool '(:titles :json-false) :titles t)))

(ert-deftest test-denote-mcp/seq-set-markdown-yaml-inserts-signature ()
  "`denote_seq_set' inserts YAML signature when a Markdown note lacks one."
  (test-mcpkit--with-temp-denote
    (let ((path (expand-file-name "20260714T084557--no-sig__alpha.md" temp-dir)))
      (with-temp-file path
        (insert "---\n"
                "title:      \"No Sig\"\n"
                "date:       2026-07-14T08:45:57-04:00\n"
                "tags:       [\"alpha\"]\n"
                "identifier: \"20260714T084557\"\n"
                "---\n\nBody.\n"))
      (let* ((res (test-denote-mcp--call "denote_seq_set"
                                         :file_or_slug "20260714T084557"
                                         :sequence "3c"))
             (new-path (plist-get res :path)))
        (should (string-search "==3c--" (file-name-nondirectory new-path)))
        (should-not (file-exists-p path))
        (with-temp-buffer
          (insert-file-contents new-path)
          (should (string-prefix-p "---\n" (buffer-string)))
          (should-not (string-search "#+signature:" (buffer-string)))
          (should (string-match-p "^signature: \"3c\"$" (buffer-string))))))))

(ert-deftest test-denote-mcp/seq-graft-markdown-yaml ()
  "`denote_seq_graft' updates and renames YAML Markdown notes alongside Org notes."
  (test-mcpkit--with-temp-denote
    (let ((md-path (expand-file-name "20260714T084558==1a--md-graft__alpha.md" temp-dir))
          (org-path (test-denote-mcp--note "Org Graft" :sequence "1b" :keywords ["alpha"])))
      (with-temp-file md-path
        (insert "---\n"
                "title:      \"MD Graft\"\n"
                "date:       2026-07-14T08:45:58-04:00\n"
                "tags:       [\"alpha\"]\n"
                "identifier: \"20260714T084558\"\n"
                "signature: \"1a\"\n"
                "---\n\nBody.\n"))
      (let* ((org-id (plist-get (test-denote-mcp--call "denote_get_metadata" :file_or_slug org-path) :id))
             (res (test-denote-mcp--call "denote_seq_graft"
                                         :pairs `[( :slug "20260714T084558" :new_sequence "4a")
                                                  ( :slug ,org-id :new_sequence "4b")]))
             (mods (plist-get res :modified))
             (md-entry (seq-find (lambda (e) (equal (plist-get e :slug) "20260714T084558")) mods))
             (md-new (plist-get md-entry :new_path)))
        (should md-entry)
        (should (string-search "==4a--" (file-name-nondirectory md-new)))
        (should-not (file-exists-p md-path))
        (with-temp-buffer
          (insert-file-contents md-new)
          (should (string-prefix-p "---\n" (buffer-string)))
          (should-not (string-search "#+signature:" (buffer-string)))
          (should (string-match-p "^signature: \"4a\"$" (buffer-string))))))))

(ert-deftest test-denote-mcp/characterize-batch-elisp-roundtrips ()
  "Characterize real batch execution, nil, Unicode, errors, and cleanup."
  (let* ((tmp (make-temp-file "denote-batch-char-" t))
         (temporary-file-directory tmp)
         (run (lambda (form &optional input)
                (let (res done-p)
                  (denote-mcp--run-batch-elisp-async
                   form (lambda (err val) (setq res (list err val) done-p t))
                   input)
                  (let ((deadline (+ (float-time) 10)))
                    (while (and (not done-p) (< (float-time) deadline))
                      (accept-process-output nil 0.02)))
                  (unless done-p (ert-fail "batch worker timed out"))
                  res))))
    (unwind-protect
        (progn
          (let ((ok (funcall run '(list (emacs-pid) (plist-get input :text) nil)
                             '(:text "café 日本語"))))
            (should-not (car ok))
            (should (/= (nth 0 (cadr ok)) (emacs-pid)))
            (should (equal (nth 1 (cadr ok)) "café 日本語"))
            (should-not (nth 2 (cadr ok))))
          (should (equal (funcall run 'nil) '(nil nil)))
          (let ((child-err (funcall run '(error "child failed"))))
            (should (equal (car child-err) "child failed"))
            (should-not (cadr child-err)))
          (let ((exit-err (funcall run '(kill-emacs 3))))
            (should (string-match-p "code 3" (car exit-err)))
            (should-not (cadr exit-err)))
          (should-not (directory-files tmp nil "\\`[^.]")))
      (delete-directory tmp t))))

(ert-deftest test-denote-mcp/characterize-batch-corrupt-output ()
  "Unreadable child output is reported as an error with no leftover files."
  (let* ((tmp (make-temp-file "denote-batch-corrupt-" t))
         (temporary-file-directory tmp)
         (result nil))
    (unwind-protect
        (progn
          (denote-mcp--run-batch-elisp-async
           '(progn (princ "(corrupt") (kill-emacs 0))
           (lambda (err val) (setq result (list err val))))
          (let ((deadline (+ (float-time) 10)))
            (while (and (not result) (< (float-time) deadline))
              (accept-process-output nil 0.02)))
          (should result)
          (should (stringp (car result)))
          (should-not (cadr result))
          (should-not (directory-files tmp nil "\\`sprite-")))
      (delete-directory tmp t))))

(ert-deftest test-denote-mcp/batch-cancel-skips-callback ()
  "Cancelling a batch job skips CALLBACK and cleans up."
  (let* ((tmp (make-temp-file "denote-batch-cancel-" t))
         (temporary-file-directory tmp)
         (called nil)
         (job (denote-mcp--run-batch-elisp-async
               '(sleep-for 30) (lambda (&rest _) (setq called t)))))
    (unwind-protect
        (progn
          (should (sprite-worker-cancel job))
          (let ((deadline (+ (float-time) 1)))
            (while (< (float-time) deadline)
              (accept-process-output nil 0.05)))
          (should-not called)
          (should-not (sprite-worker-cancel job))
          (should-not (directory-files tmp nil "\\`[^.]")))
      (delete-directory tmp t))))

(ert-deftest test-denote-mcp/tools-accept-note-alias ()
  (test-mcpkit--with-temp-denote
    (let ((path (expand-file-name "20260101T120000--alias__test.org" denote-directory)))
      (write-region "#+title: Alias\n#+identifier: 20260101T120000\n\nbody\n" nil path)
      (maphash (lambda (name tool)
                 (let ((properties (plist-get (mcpkit-tool-input-schema tool) :properties)))
                   (when (or (plist-member properties :file_or_slug)
                             (plist-member properties :target_slug))
                     (should (or (plist-member properties :note) (not name))))))
               (mcpkit-service-tools denote-mcp-service))
      (dolist (args (list (list :note path) (list :file_or_slug path)))
        (let (outcome)
          (funcall (mcpkit-tool-handler
                    (gethash "denote_get_metadata" (mcpkit-service-tools denote-mcp-service)))
                   args (lambda (err result) (setq outcome (cons err result))))
          (should-not (car outcome))
          (should (cdr outcome))))
      (let (outcome)
        (funcall (mcpkit-tool-handler
                  (gethash "denote_get_metadata" (mcpkit-service-tools denote-mcp-service)))
                 nil (lambda (err _) (setq outcome err)))
        (should (string-match-p "Supply note" outcome))))))

(provide 'test-denote-mcp)
;;; test-denote-mcp.el ends here
