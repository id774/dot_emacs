;;; core-compat-bridge.el --- Small compatibility shims for older Emacs versions -*- lexical-binding: t; -*-

;; Author: id774 (More info: https://id774.net)
;; Source Code: https://github.com/id774/dot_emacs
;; License: The GPL version 3, or LGPL version 3 (Dual License).
;; Contact: idnanashi@gmail.com

;; Support : Emacs 23.4+
;; Policy  : Preserve supported behavior and maintain backward compatibility.
;; Package : DOT_EMACS

;;; Commentary:
;; Part of the DOT_EMACS configuration.
;; See doc/GUIDELINES for compatibility and maintenance policy.

;;; Code:

;; Version predicate shared by other compatibility layers.
(defconst core-compat--emacs-24.3+
  (or (> emacs-major-version 24)
      (and (= emacs-major-version 24)
           (>= emacs-minor-version 3)))
  "True on Emacs 24.3 or newer.")

;; Provide with-eval-after-load on very old Emacs versions.
(unless (fboundp 'with-eval-after-load)
  (defmacro with-eval-after-load (file &rest body)
    "Evaluate BODY after FILE is loaded on older Emacs versions."
    `(eval-after-load ,file
       '(progn ,@body))))

;; Provide setq-local on Emacs 24.1 and 24.2 for bundled markdown-mode 2.3.
(when (and (>= emacs-major-version 24)
           (not core-compat--emacs-24.3+)
           (not (fboundp 'setq-local)))
  (defmacro setq-local (variable value)
    "Make VARIABLE buffer-local in the current buffer and set it to VALUE."
    `(set (make-local-variable ',variable) ,value)))

;; Emacs 29 removed toggle-read-only, so restore it on top of read-only-mode.
;; Older Emacs versions still define it and keep their own implementation.
(unless (fboundp 'toggle-read-only)
  (defun toggle-read-only (&optional arg)
    "Toggle read-only status of the current buffer.
With prefix ARG, enable if ARG > 0, otherwise disable."
    (interactive "P")
    (let* ((n (and arg (prefix-numeric-value arg)))
           (mode-arg (if (null arg)
                         'toggle
                       (if (> n 0) 1 -1))))
      (read-only-mode mode-arg))))

;; Provide file-in-directory-p on Emacs 23.4, where bundled dired-async uses it.
(unless (fboundp 'file-in-directory-p)
  (defun file-in-directory-p (file dir)
    "Return non-nil if FILE is in existing DIR or DIR itself."
    (when (file-directory-p dir)
      (let ((directory (file-name-as-directory (file-truename dir)))
            (filename (file-name-as-directory (file-truename file))))
        (string-prefix-p directory filename)))))

;; Alias which-func-mode on older Emacs.
(unless (fboundp 'which-func-mode)
  (defalias 'which-func-mode 'which-function-mode))

;; auto-async-byte-compile's own `aabc/status' only treats exit status 1
;; as an error, so other nonzero exit statuses (e.g. 2, 126, 127) are
;; incorrectly treated as normal or warning statuses.  Provide a project-owned
;; replacement
;; that treats any nonzero EXITSTATUS as an error, and bridge it in once
;; auto-async-byte-compile is loaded, without editing the third-party file.
(defun dot-emacs-aabc-status (exitstatus buffer)
  "Return the async byte-compile status for EXITSTATUS and BUFFER.
Any nonzero EXITSTATUS is treated as an error.  When EXITSTATUS is
zero, BUFFER is checked for the \":Warning:\" marker to distinguish a
warning from a normal completion."
  (cond
   ((not (= exitstatus 0))
    'error)
   ((with-current-buffer buffer
      (goto-char (point-min))
      (search-forward ":Warning:" nil t))
    'warning)
   (t
    'normal)))

;; Use eval-after-load directly: the with-eval-after-load shim above is not
;; visible to the byte compiler while this file itself is being compiled.
(eval-after-load 'auto-async-byte-compile
  '(defalias 'aabc/status 'dot-emacs-aabc-status))

(provide 'core-compat-bridge)

;;; core-compat-bridge.el ends here
