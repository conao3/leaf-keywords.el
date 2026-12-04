;;; lint.el --- Check leaf-keywords in batch -*- lexical-binding: t; -*-

(require 'checkdoc)
(require 'package-lint)
(require 'rx)

(let ((package-user-dir (expand-file-name ".deps/lint-elpa"))
      (package-archives '(("melpa" . "https://melpa.org/packages/")))
      (legacy-names '("leaf-insert-list-after" "leaf-insert-list-before"
                      "leaf-key-chord" "leaf-key-chord*"
                      "leaf-key-chords" "leaf-key-chords*"))
      (file (expand-file-name "leaf-keywords.el"))
      failed)
  (package-read-all-archive-contents)
  (with-temp-buffer
    (insert-file-contents file t)
    (emacs-lisp-mode)
    (let ((package-lint--sane-prefixes
           (concat package-lint--sane-prefixes
                   "\\|\\`" (regexp-opt legacy-names) "\\'")))
      (pcase-dolist (`(,line ,column ,severity ,description) (package-lint-buffer))
        (unless (and (eq severity 'warning)
                     (save-excursion
                       (goto-char (point-min))
                       (forward-line (1- line))
                       (looking-at-p
                        (rx (* space)
                            (or (seq (or ":diminish" ":blackout") (+ space) "`((with-eval-after-load ")
                                "(setq form `(eval-after-load "
                                "(require 'cl nil t)")))))
          (setq failed t)
          (message "%s:%d:%d: %s: %s" file line column severity description))))
    (let ((checkdoc-diagnostic-buffer " *leaf-keywords-checkdoc*")
          (checkdoc-spellcheck-documentation-flag nil))
      (checkdoc-current-buffer t)
      (with-current-buffer checkdoc-diagnostic-buffer
        (goto-char (point-min))
        (when (re-search-forward "^.+:[0-9]+:" nil t)
          (setq failed t)
          (princ (buffer-string))))))
  (kill-emacs (if failed 1 0)))

;;; lint.el ends here
