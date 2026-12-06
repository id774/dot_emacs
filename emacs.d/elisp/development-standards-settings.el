;;; development-standards-settings.el --- Integrate project-provided team development standards -*- lexical-binding: t; -*-

;; Author: id774 (More info: https://id774.net)
;; Source Code: https://github.com/id774/dot_emacs
;; License: The GPL version 3, or LGPL version 3 (Dual License).
;; Contact: idnanashi@gmail.com

;; Support : Emacs 30+
;; Policy  : Preserve supported behavior and maintain backward compatibility.
;; Package : DOT_EMACS

;;; Commentary:
;; Part of the DOT_EMACS configuration.
;; See doc/GUIDELINES for compatibility and maintenance policy.
;;
;; Make the development capabilities a team development standard requires,
;; such as EditorConfig, Prettier, ESLint, SQL Formatter, Prisma, Vitest and
;; CSpell, available from Emacs, together with the language intelligence of
;; the XML, Tailwind CSS and Prisma language servers through the built-in
;; Eglot.  Reproducing another editor's extensions, user interface, command
;; palette, operating procedure, on-save execution, background execution,
;; continuous diagnostics, settings screens or other workflows is not a goal.
;; A capability may be provided through an Emacs-native explicit command or
;; key binding, and automatic behavior of the formatter, linter, test and
;; spelling integrations is used only where the development standard itself
;; or existing DOT_EMACS behavior requires it.
;;
;; A language server is started only by its explicit command.  Once started,
;; its long-running process and the completion, diagnostics, hover and
;; navigation it provides are the execution model of LSP and Eglot
;; themselves, not a reproduction of another editor's workflow.  Existing
;; Flymake backends are kept when Eglot starts managing a buffer.
;;
;; An upstream compatibility issue of a particular language server is
;; handled by a bridge limited to that server.  The Prisma server receives a
;; fallback workspace configuration only where no user or project
;; configuration exists.  On GNU Emacs 30.x, the Tailwind CSS server is told
;; that watched-file registration is unavailable, so it uses its own file
;; watcher.  Emacs file locking stays enabled for Prisma schemas, with lock
;; files placed where the schema scanner does not find them.  Unrelated
;; Eglot sessions and the formatter, linter and test integrations keep their
;; behavior.
;;
;; Project-provided configuration and project-local tools are the source of
;; truth wherever they exist.  DOT_EMACS does not define its own project
;; formatting, lint or schema rules.  A command that the user runs explicitly to
;; invoke an external tool may rely on the default behavior that tool itself
;; defines.  External tools, language servers included, are provided by the
;; user or the project and are never installed automatically.  The absence
;; of an optional external tool is never a startup failure.  No priority,
;; fallback, mutual exclusion or other coordination rule is added between
;; unrelated existing integrations.  This module is a version-gated
;; enhancement for GNU Emacs 30+ and does not change the behavior of GNU
;; Emacs 23.4 through 29.x.
;;
;; This module is intentionally loaded from source and excluded from byte
;; compilation.  Its functionality is available only on GNU Emacs 30 and
;; newer, while DOT_EMACS itself and its installer continue to support GNU
;; Emacs 23.4 and later.  Adding this file to the installer's ordinary byte
;; compilation targets would therefore make older supported Emacs versions
;; attempt to compile code that is not intended for them.
;;
;; The installer could add a separate Emacs-30-only compilation branch, but
;; this module mainly registers hooks, configures buffer-local integration,
;; and invokes external development tools.  The expected benefit from byte
;; compilation does not justify adding version-specific compilation control
;; flow to the installer solely for this module.  It is therefore source-loaded
;; only on Emacs 30+ and is also excluded from automatic asynchronous byte
;; compilation so that the source-load decision remains consistent.

;;; Code:

(require 'subr-x)
(require 'flymake)
(require 'editorconfig)

;; EditorConfig: the built-in support finds and applies .editorconfig files
(editorconfig-mode 1)

(defvar-local development-standards--prettier-executable nil
  "Prettier executable used to format this buffer, or nil when inactive.")

(defvar-local development-standards--eslint-executable nil
  "ESLint executable used to lint this buffer, or nil when inactive.")

(defvar-local development-standards--eslint-process nil
  "Current ESLint process for this buffer's Flymake check.")

(defun development-standards--find-executable (tool)
  "Return the executable for TOOL applicable to the current file, or nil.
The nearest node_modules/.bin/TOOL above the file comes first. `PATH'
is searched only when the project provides no local executable."
  (when buffer-file-name
    (let* ((local (concat "node_modules/.bin/" tool))
           (root (locate-dominating-file
                  buffer-file-name
                  (lambda (dir)
                    (file-executable-p (expand-file-name local dir))))))
      (if root
          (expand-file-name local root)
        (executable-find tool)))))

(defun development-standards--call (program &rest args)
  "Run PROGRAM with ARGS and return (STATUS . STDOUT).  Discard stderr."
  (let ((coding-system-for-read 'utf-8))
    (with-temp-buffer
      (let ((status (apply #'call-process program nil '(t nil) nil args)))
        (cons status (buffer-string))))))

(defun development-standards--parse-json (string)
  "Parse the JSON STRING, or return nil when it is not valid JSON."
  (condition-case nil
      (json-parse-string string :null-object nil :false-object nil)
    (json-error nil)))

(defun development-standards--prettier-applicable-p (prettier)
  "Return non-nil when PRETTIER has a configuration for the current file.
The file must also be supported by Prettier and not ignored by it."
  (let ((config (development-standards--call
                 prettier "--find-config-path" buffer-file-name)))
    (when (and (eq (car config) 0)
               (not (string-empty-p (string-trim (cdr config)))))
      (let* ((info (development-standards--call
                    prettier "--file-info" buffer-file-name))
             (json (and (eq (car info) 0)
                        (development-standards--parse-json (cdr info))))
             (parser (and (hash-table-p json)
                          (gethash "inferredParser" json))))
        (and (hash-table-p json)
             (not (gethash "ignored" json))
             (stringp parser)
             (not (string-empty-p parser)))))))

(defun development-standards-prettier-format-buffer ()
  "Format the current buffer with the project's Prettier configuration.
A Prettier failure leaves the buffer unchanged and shows a warning."
  (interactive)
  (unless development-standards--prettier-executable
    (user-error "Prettier integration is not active in this buffer"))
  (let ((output (generate-new-buffer " *development-standards-prettier*"))
        (stderr (make-temp-file "development-standards-prettier")))
    (unwind-protect
        (condition-case err
            (let* ((coding-system-for-read 'utf-8)
                   (coding-system-for-write 'utf-8)
                   (status (save-restriction
                             (widen)
                             (call-process-region
                              (point-min) (point-max)
                              development-standards--prettier-executable
                              nil (list output stderr) nil
                              "--stdin-filepath" buffer-file-name))))
              (if (eq status 0)
                  (save-restriction
                    (widen)
                    (replace-buffer-contents output))
                (display-warning
                 'development-standards
                 (format "Prettier failed (%s) for %s. The buffer is unchanged:\n%s"
                         status buffer-file-name
                         (with-temp-buffer
                           (insert-file-contents stderr)
                           (string-trim (buffer-string)))))))
          (error
           (display-warning
            'development-standards
            (format "Prettier failed for %s. The buffer is unchanged: %s"
                    buffer-file-name (error-message-string err)))))
      (kill-buffer output)
      (delete-file stderr))))

(defun development-standards--eslint-configured-p (eslint)
  "Return non-nil when ESLINT resolves a configuration for the current file."
  (let ((config (development-standards--call
                 eslint "--print-config" buffer-file-name)))
    (and (eq (car config) 0)
         (development-standards--parse-json (cdr config)))))

(defun development-standards--eslint-position (line column)
  "Return the position of 1-based LINE and COLUMN, or nil when invalid."
  (when (and (natnump line) (natnump column) (> line 0) (> column 0))
    (save-excursion
      (goto-char (point-min))
      (when (zerop (forward-line (1- line)))
        (let ((pos (+ (point) (1- column))))
          (when (<= pos (line-end-position))
            pos))))))

(defun development-standards--eslint-diagnostic (source message)
  "Return a Flymake diagnostic in SOURCE for the ESLint MESSAGE."
  (with-current-buffer source
    (save-restriction
      (widen)
      (let* ((line (gethash "line" message))
             (column (gethash "column" message))
             (start (development-standards--eslint-position line column))
             (end (development-standards--eslint-position
                   (gethash "endLine" message) (gethash "endColumn" message)))
             (region (if start
                         (cons start
                               (if (and end (> end start))
                                   end
                                 (cdr (flymake-diag-region source line column))))
                       (flymake-diag-region
                        source (if (natnump line) line 1))))
             (severity (gethash "severity" message))
             (rule (gethash "ruleId" message))
             (text (gethash "message" message)))
        (flymake-make-diagnostic
         source (car region) (cdr region)
         (cond ((eql severity 2) :error)
               ((eql severity 1) :warning)
               (t :note))
         (if rule (format "%s [%s]" text rule) text))))))

(defun development-standards--eslint-report (source proc report-fn)
  "Report the result of the finished ESLint PROC for SOURCE to REPORT-FN."
  (let ((status (process-exit-status proc))
        (results (and (eq (process-status proc) 'exit)
                      (memq (process-exit-status proc) '(0 1))
                      (with-current-buffer (process-buffer proc)
                        (development-standards--parse-json (buffer-string))))))
    (if (vectorp results)
        (funcall report-fn
                 (mapcan (lambda (result)
                           (mapcar (lambda (message)
                                     (development-standards--eslint-diagnostic
                                      source message))
                                   (gethash "messages" result)))
                         results))
      (funcall report-fn :panic
               :explanation
               (format "ESLint failed (%s %s): %s"
                       (process-status proc) status
                       (with-current-buffer (process-get proc 'stderr)
                         (string-trim (buffer-string))))))))

(defun development-standards-eslint-flymake (report-fn &rest _args)
  "Flymake backend that reports the project's ESLint diagnostics to REPORT-FN."
  (when (process-live-p development-standards--eslint-process)
    (kill-process development-standards--eslint-process))
  (let* ((source (current-buffer))
         (stderr (generate-new-buffer " *development-standards-eslint-stderr*"))
         (proc
          (make-process
           :name "development-standards-eslint"
           :buffer (generate-new-buffer " *development-standards-eslint*")
           :stderr stderr
           :command (list development-standards--eslint-executable
                          "--stdin" "--stdin-filename" buffer-file-name
                          "--format" "json")
           :coding 'utf-8
           :connection-type 'pipe
           :noquery t
           :sentinel
           (lambda (proc _event)
             (unless (process-live-p proc)
               (unwind-protect
                   (when (and (buffer-live-p source)
                              (eq proc (buffer-local-value
                                        'development-standards--eslint-process
                                        source)))
                     (development-standards--eslint-report
                      source proc report-fn))
                 (kill-buffer (process-buffer proc))
                 (kill-buffer stderr)))))))
    (process-put proc 'stderr stderr)
    (setq development-standards--eslint-process proc)
    (save-restriction
      (widen)
      (process-send-region proc (point-min) (point-max)))
    (process-send-eof proc)))

(defun development-standards--check-local-file (regexp kind)
  "Signal a user error unless the buffer visits a local KIND file.
The file name must match REGEXP."
  (unless (and buffer-file-name
               (not (file-remote-p buffer-file-name))
               (string-match-p regexp buffer-file-name))
    (user-error "Not visiting a local %s file" kind)))

(defun development-standards--require-executable (tool)
  "Return the executable for TOOL, or signal a user error when none exists."
  (or (development-standards--find-executable tool)
      (user-error "%s executable not found" tool)))

(defun development-standards-sql-format-buffer ()
  "Format the current SQL buffer with SQL Formatter.
SQL Formatter resolves its own configuration and defaults.  A failure
leaves the buffer unchanged and shows a warning.  The buffer is not saved."
  (interactive)
  (development-standards--check-local-file "\\.\\(sql\\|q\\)\\'" "SQL")
  (let ((sql-formatter
         (development-standards--require-executable "sql-formatter"))
        (default-directory (file-name-directory buffer-file-name))
        (output (generate-new-buffer " *development-standards-sql-formatter*"))
        (stderr (make-temp-file "development-standards-sql-formatter")))
    (unwind-protect
        (condition-case err
            (let* ((coding-system-for-read 'utf-8)
                   (coding-system-for-write 'utf-8)
                   (status (save-restriction
                             (widen)
                             (call-process-region
                              (point-min) (point-max) sql-formatter
                              nil (list output stderr) nil))))
              (if (eq status 0)
                  (save-restriction
                    (widen)
                    (replace-buffer-contents output))
                (display-warning
                 'development-standards
                 (format "SQL Formatter failed (%s) for %s. The buffer is unchanged:\n%s"
                         status buffer-file-name
                         (with-temp-buffer
                           (insert-file-contents stderr)
                           (string-trim (buffer-string)))))))
          (error
           (display-warning
            'development-standards
            (format "SQL Formatter failed for %s. The buffer is unchanged: %s"
                    buffer-file-name (error-message-string err)))))
      (kill-buffer output)
      (delete-file stderr))))

(defun development-standards--prisma-run (command unsaved-message)
  "Run Prisma COMMAND on the current schema file.
Signal a user error with UNSAVED-MESSAGE when the buffer is modified.
Return non-nil on success. On failure, show a warning and return nil."
  (development-standards--check-local-file "\\.prisma\\'" "Prisma")
  (when (buffer-modified-p)
    (user-error "%s" unsaved-message))
  (let* ((prisma (development-standards--require-executable "prisma"))
         (root (and (string-suffix-p "/node_modules/.bin/prisma" prisma)
                    (file-name-directory
                     (substring prisma 0 (- (length "node_modules/.bin/prisma"))))))
         (default-directory
          (if (and root (file-in-directory-p buffer-file-name root))
              root
            (file-name-directory buffer-file-name)))
         (file buffer-file-name))
    (with-temp-buffer
      (let ((status (condition-case err
                        (let ((coding-system-for-read 'utf-8))
                          (call-process prisma nil t nil
                                        command "--schema" file))
                      (error (error-message-string err)))))
        (or (eq status 0)
            (progn
              (display-warning
               'development-standards
               (format "Prisma %s failed (%s) for %s:\n%s"
                       command status file (string-trim (buffer-string))))
              nil))))))

(defun development-standards-prisma-format-file ()
  "Format the current Prisma schema file with Prisma and reload it.
The buffer must be saved first. It is not saved automatically."
  (interactive)
  (when (development-standards--prisma-run
         "format" "Save the Prisma buffer before formatting")
    (revert-buffer t t t)
    (message "Prisma formatted %s" buffer-file-name)))

(defun development-standards-prisma-validate-file ()
  "Validate the current Prisma schema file with Prisma.
The buffer must be saved first. It is not saved automatically."
  (interactive)
  (when (development-standards--prisma-run
         "validate" "Save the Prisma buffer before validation")
    (message "Prisma schema is valid: %s" buffer-file-name)))

(defvar development-standards-sql-bindings-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c F") 'development-standards-sql-format-buffer)
    map)
  "Key bindings for local SQL files.")

(define-minor-mode development-standards-sql-bindings-mode
  "Bind SQL Formatter commands in the current SQL buffer."
  :keymap development-standards-sql-bindings-mode-map)

(defvar development-standards-prisma-bindings-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c F") 'development-standards-prisma-format-file)
    (define-key map (kbd "C-c V") 'development-standards-prisma-validate-file)
    map)
  "Key bindings for local Prisma schema files.")

(define-minor-mode development-standards-prisma-bindings-mode
  "Bind Prisma commands in the current Prisma schema buffer."
  :keymap development-standards-prisma-bindings-mode-map)

(define-derived-mode development-standards-prisma-mode fundamental-mode "Prisma"
  "Major mode giving Prisma schema files a language identity for Eglot.
It adds no editing behavior of its own.  Its Emacs lock file is kept outside
the schema directory by default so Prisma language servers do not scan it."
  :syntax-table nil
  :abbrev-table nil
  ;; Existing transforms come first. Unmatched lock files go to the temp dir.
  (when buffer-file-name
    (setq-local lock-file-name-transforms
                (append lock-file-name-transforms
                        (list (list "\\`.*\\'"
                                    (expand-file-name
                                     (file-name-nondirectory buffer-file-name)
                                     temporary-file-directory)
                                    t))))))

(add-to-list 'auto-mode-alist
             '("\\.prisma\\'" . development-standards-prisma-mode))

(defun development-standards--project-root (tool executable)
  "Return the project root for running TOOL through EXECUTABLE.
This is the directory owning a project-local node_modules/.bin/TOOL, else
the nearest package.json directory, else the nearest .git directory, else
the directory of the current file."
  (let* ((local (concat "/node_modules/.bin/" tool))
         (owner (and (string-suffix-p local executable)
                     (file-name-as-directory
                      (substring executable 0 (- (length local)))))))
    (expand-file-name
     (if (and owner (file-in-directory-p buffer-file-name owner))
         owner
       (or (locate-dominating-file buffer-file-name "package.json")
           (locate-dominating-file buffer-file-name ".git")
           (file-name-directory buffer-file-name))))))

(defun development-standards--tool-context (tool &optional unsaved-message)
  "Return (EXECUTABLE . ROOT) for running TOOL on the current file.
Signal a user error unless the buffer visits a local file, when the buffer
is modified and UNSAVED-MESSAGE is non-nil, or when TOOL is not found."
  (unless (and buffer-file-name
               (not (file-remote-p buffer-file-name)))
    (user-error "Not visiting a local file"))
  (when (and unsaved-message (buffer-modified-p))
    (user-error "%s" unsaved-message))
  (let ((executable (development-standards--require-executable tool)))
    (cons executable
          (development-standards--project-root tool executable))))

(defun development-standards--compile (tool context &rest args)
  "Run TOOL from CONTEXT, (EXECUTABLE . ROOT), with ARGS in `compilation-mode'."
  (let ((default-directory (cdr context)))
    (compilation-start
     (mapconcat #'shell-quote-argument (cons (car context) args) " ")
     nil
     (lambda (_mode) (format "*development-standards-%s*" tool)))))

(defun development-standards-vitest-run-project ()
  "Run the project's Vitest tests once."
  (interactive)
  (development-standards--compile
   "vitest" (development-standards--tool-context "vitest") "run"))

(defun development-standards-vitest-run-file ()
  "Run the Vitest tests in the current file once.
The buffer must be saved first. It is not saved automatically."
  (interactive)
  (let ((context (development-standards--tool-context
                  "vitest" "Save the buffer before running Vitest")))
    (development-standards--compile
     "vitest" context "run"
     (file-relative-name buffer-file-name (cdr context)))))

(defun development-standards-vitest-run-test-at-point ()
  "Run the Vitest test at the current line once.
The buffer must be saved first. It is not saved automatically."
  (interactive)
  (let ((context (development-standards--tool-context
                  "vitest" "Save the buffer before running Vitest")))
    (development-standards--compile
     "vitest" context "run"
     (format "%s:%d"
             (file-relative-name buffer-file-name (cdr context))
             (line-number-at-pos nil t)))))

(defun development-standards-vitest-coverage-project ()
  "Run the project's Vitest tests once with coverage enabled."
  (interactive)
  (development-standards--compile
   "vitest" (development-standards--tool-context "vitest")
   "run" "--coverage"))

(defun development-standards-vitest-watch-project ()
  "Run Vitest in watch mode for the project in an interactive buffer.
An existing live watch process for the same project is reused."
  (interactive)
  (let* ((context (development-standards--tool-context "vitest"))
         (buffer (get-buffer-create
                  (format "*development-standards-vitest-watch: %s*"
                          (abbreviate-file-name (cdr context))))))
    (unless (process-live-p (get-buffer-process buffer))
      (with-current-buffer buffer
        (setq default-directory (cdr context))
        (let ((process-connection-type t))
          (make-comint-in-buffer "development-standards-vitest-watch" buffer
                                 (car context) nil "watch"))))
    (pop-to-buffer buffer)))

(defconst development-standards--cspell-options
  '("lint" "--no-progress" "--no-color" "--show-suggestions"
    "--issue-template"
    "$filename:$row:$col: $message ($text) Suggestions: [$suggestions]")
  "CSpell arguments that print issues as navigable file:line:column lines.")

(defun development-standards-cspell-check-file ()
  "Check the spelling of the current file with CSpell.
The buffer must be saved first. It is not saved automatically."
  (interactive)
  (let ((context (development-standards--tool-context
                  "cspell" "Save the buffer before checking spelling")))
    (apply #'development-standards--compile "cspell" context
           (append development-standards--cspell-options
                   (list (file-relative-name buffer-file-name
                                             (cdr context)))))))

(defun development-standards-cspell-check-project ()
  "Check the spelling of the saved files in the project with CSpell."
  (interactive)
  (apply #'development-standards--compile "cspell"
         (development-standards--tool-context "cspell")
         (append development-standards--cspell-options '("."))))

(defvar development-standards-vitest-bindings-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c T") 'development-standards-vitest-run-file)
    (define-key map (kbd "C-c t") 'development-standards-vitest-run-test-at-point)
    map)
  "Key bindings for files in projects with Vitest.")

(define-minor-mode development-standards-vitest-bindings-mode
  "Bind Vitest commands in the current buffer."
  :keymap development-standards-vitest-bindings-mode-map)

(defvar development-standards-cspell-bindings-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c S") 'development-standards-cspell-check-file)
    map)
  "Key bindings for files in projects with CSpell.")

(define-minor-mode development-standards-cspell-bindings-mode
  "Bind CSpell commands in the current buffer."
  :keymap development-standards-cspell-bindings-mode-map)

(defvar development-standards-lemminx-command '("lemminx")
  "Command list that starts the LemMinX XML language server over stdio.
The first element is the program, looked up on `PATH' unless it is an
absolute file name. The remaining elements are passed unchanged, for
example (\"java\" \"-jar\" \"/path/to/org.eclipse.lemminx-uber.jar\").")

(defconst development-standards--xml-modes
  '((nxml-mode . "xml")
    (xml-mode . "xml"))
  "Major modes handled by the XML language server and their language IDs.")

(defconst development-standards--tailwind-modes
  '((html-mode . "html")
    (mhtml-mode . "html")
    (rhtml-mode . "erb")
    (haml-mode . "haml")
    (php-mode . "php")
    (css-mode . "css")
    (scss-mode . "scss")
    (sass-mode . "sass")
    (sws-mode . "stylus")
    (js2-mode . "javascript"))
  "Major modes handled by the Tailwind CSS language server and their IDs.")

(defvar-local development-standards--flymake-backends nil
  "Flymake backends of this buffer from before its language server started.")

(defun development-standards--eglot-managed ()
  "Keep the saved Flymake backends while Eglot manages the current buffer."
  (if (eglot-managed-p)
      (when development-standards--flymake-backends
        (setq-local flymake-diagnostic-functions
                    (append flymake-diagnostic-functions
                            (seq-difference
                             development-standards--flymake-backends
                             flymake-diagnostic-functions)))
        (when flymake-mode
          (flymake-start)))
    (setq development-standards--flymake-backends nil)))

(with-eval-after-load 'eglot
  (defclass development-standards-tailwind-eglot-server (eglot-lsp-server) ()
    :documentation "Eglot server class for the Tailwind CSS language server.")

  (cl-defmethod eglot-client-capabilities :around
    ((_server development-standards-tailwind-eglot-server))
    "Report no dynamic watched-file registration to Tailwind CSS.
GNU Emacs 30.x Eglot cannot parse the nested-brace globs Tailwind CSS
registers, so the server falls back to its own file watcher instead."
    (let* ((capabilities (cl-call-next-method))
           (workspace (plist-get capabilities :workspace))
           (watched (plist-get workspace :didChangeWatchedFiles)))
      (plist-put (copy-sequence capabilities) :workspace
                 (plist-put (copy-sequence workspace) :didChangeWatchedFiles
                            (plist-put (copy-sequence watched)
                                       :dynamicRegistration :json-false)))))

  (defclass development-standards-prisma-eglot-server (eglot-lsp-server) ()
    :documentation "Eglot server class for the Prisma language server.")

  (cl-defmethod eglot-handle-request :around
    ((_server development-standards-prisma-eglot-server)
     (_method (eql workspace/configuration)) &key items)
    "Return a default value for a missing `prisma' configuration section.
The Prisma language server fails on a null section, so enable diagnostics
there. Configuration that Eglot resolved is returned unchanged."
    (let ((response (cl-call-next-method)))
      (dotimes (i (length items))
        (when (and (equal (plist-get (aref items i) :section) "prisma")
                   (null (aref response i)))
          (aset response i (list :enableDiagnostics t))))
      response))

  (add-hook 'eglot-managed-mode-hook #'development-standards--eglot-managed))

(defun development-standards--start-language-server (modes contact)
  "Start an Eglot language server for the current local file buffer.
MODES is an alist of (MAJOR-MODE . LANGUAGE-ID) the server handles, and
CONTACT is a function returning the server command list.  A buffer that
Eglot already serves is left as it is."
  (unless (and buffer-file-name
               (not (file-remote-p buffer-file-name)))
    (user-error "Not visiting a local file"))
  (let ((language-id (cdr (assq major-mode modes))))
    (unless language-id
      (user-error "No language server for %s" major-mode))
    (require 'eglot)
    (when (or (eglot-managed-p) (eglot-current-server))
      (user-error "Eglot already serves this buffer"))
    (let ((eglot-server-programs
           (list (cons (list (list major-mode :language-id language-id))
                       (funcall contact))))
          (current-prefix-arg nil))
      (setq development-standards--flymake-backends
            flymake-diagnostic-functions)
      (call-interactively #'eglot))))

(defun development-standards-xml-language-server ()
  "Start the LemMinX XML language server for the current buffer."
  (interactive)
  (development-standards--start-language-server
   development-standards--xml-modes
   (lambda ()
     (let ((command development-standards-lemminx-command))
       (unless (and (consp command) (seq-every-p #'stringp command))
         (user-error "%s is not a list of strings"
                     'development-standards-lemminx-command))
       (cons (if (file-name-absolute-p (car command))
                 (car command)
               (or (executable-find (car command))
                   (user-error "%s executable not found" (car command))))
             (cdr command))))))

(defun development-standards-tailwind-language-server ()
  "Start the Tailwind CSS language server for the current buffer."
  (interactive)
  (development-standards--start-language-server
   development-standards--tailwind-modes
   (lambda ()
     (let ((command (list (development-standards--require-executable
                           "tailwindcss-language-server")
                          "--stdio")))
       ;; GNU Emacs 30.x only. Newer Eglot handles Tailwind's watcher globs.
       (if (= emacs-major-version 30)
           (cons 'development-standards-tailwind-eglot-server command)
         command)))))

(defun development-standards-prisma-language-server ()
  "Start the Prisma language server for the current schema buffer."
  (interactive)
  (development-standards--check-local-file "\\.prisma\\'" "Prisma")
  (development-standards--start-language-server
   '((development-standards-prisma-mode . "prisma"))
   (lambda ()
     (list 'development-standards-prisma-eglot-server
           (development-standards--require-executable "prisma-language-server")
           "--stdio"))))

(defun development-standards-setup ()
  "Enable the development standards the visited file's project provides."
  (when (and buffer-file-name
             (not (file-remote-p buffer-file-name)))
    (let ((prettier (development-standards--find-executable "prettier")))
      (when (and prettier
                 (development-standards--prettier-applicable-p prettier))
        (setq development-standards--prettier-executable prettier)
        (add-hook 'before-save-hook
                  #'development-standards-prettier-format-buffer nil t)))
    (let ((eslint (development-standards--find-executable "eslint")))
      (when (and eslint
                 (development-standards--eslint-configured-p eslint))
        (setq development-standards--eslint-executable eslint)
        (add-hook 'flymake-diagnostic-functions
                  #'development-standards-eslint-flymake nil t)
        (flymake-mode 1)))
    (cond ((string-match-p "\\.\\(sql\\|q\\)\\'" buffer-file-name)
           (development-standards-sql-bindings-mode 1))
          ((string-match-p "\\.prisma\\'" buffer-file-name)
           (development-standards-prisma-bindings-mode 1)))
    (when (development-standards--find-executable "vitest")
      (development-standards-vitest-bindings-mode 1))
    (when (development-standards--find-executable "cspell")
      (development-standards-cspell-bindings-mode 1))))

(add-hook 'find-file-hook 'development-standards-setup)

;;; development-standards-settings.el ends here
