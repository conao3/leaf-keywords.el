;;; leaf-keywords-tests.el ---                                -*- lexical-binding: t; -*-

;; Copyright (C) 2018  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Maintainer: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/leaf.el

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;;

;;; Code:

(load "cort-test")
(require 'leaf-keywords)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  test settings
;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  support legacy Emacs
;;

(when (not (fboundp 'autoload-do-load))
  (defun autoload-do-load (fundef &optional funname macro-only)
    (if (or (not (consp fundef)) (not (eql 'autoload (car fundef))))
        fundef
      (let ((kind (nth 4 fundef)))
        (if (and (eql macro-only 'macro)
                 (not (or (eql kind t)
                          (eql kind 'macro))))
            fundef)
        (if purify-flag
            (error "Attempt to autoload %s while preparing to dump" (symbol-name funnname)))
        (unwind-protect
            (let ((ignore-errors (if (or (eql kind t) (eql kind 'macro)) nil macro_only)))
              (load (cadr fundef) ignore-errors t nil t))
          ;; FIXME: revert partially performed defuns
          ())
        (if (or (not funname) ignore-errors)
            nil
          (let ((fun (indirect-function funname, nil)))
            (if (equal fun fundef)
                (error "Autoloading file %s failed to define function %s"
                       (caar load-history)
                       (symbol-name funname))
              fun)))))))

(when (not (fboundp 'macroexpand-1))
  (defun macroexpand-1 (form &optional environment)
    "Perform (at most) one step of macroexpansion."
    (cond
     ((consp form)
      (let* ((head (car form))
             (env-expander (assq head environment)))
        (if env-expander
            (if (cdr env-expander)
                (apply (cdr env-expander) (cdr form))
              form)
          (if (not (and (symbolp head) (fboundp head)))
              form
            (let ((def (autoload-do-load (symbol-function head) head 'macro)))
              (cond
               ;; Follow alias, but only for macros, otherwise we may end up
               ;; skipping an important compiler-macro (e.g. cl--block-wrapper).
               ((and (symbolp def) (macrop def)) (cons def (cdr form)))
               ((not (consp def)) form)
               (t
                (if (eq 'macro (car def))
                    (apply (cdr def) (cdr form))
                  form))))))))
     (t form))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  support macros for test definition
;;

(defmacro cort-deftest-with-macroexpand (name form &optional bindings)
  "Compare expansions in FORM by `equal' under NAME with optional BINDINGS.

Example
  (p (cort-deftest-with-equal leaf/disabled
       '((asdf asdf)
         (uiop uiop))))
   => (cort-deftest leaf/disabled
        '((:equal asdf asdf)
          (:equal uiop uiop)))"
  (declare (indent 1))
  `(cort-deftest ,name
     ',(mapcar (lambda (elm)
                 `(:equal
                   ',(cadr elm)
                   (let ,bindings (macroexpand-1 ',(car elm)))))
               (cadr form))))

(defmacro match-expansion-let (letform form expect)
  (declare (indent 1))
  `(:equal (let ,letform (macroexpand-1 ',form)) ,expect))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  test definition
;;

(setq leaf-expand-leaf-protect nil)
(setq leaf-expand-leaf-path nil)

(leaf-keywords-init)

(cort-deftest leaf/keyword-init
  '((:equal
     (let ((leaf-keywords (append leaf-keywords '(:test-keyword leaf--body)))
           (leaf-normalize (append leaf-normalize '(((eq leaf--key :test-keyword) leaf--value))))
           (leaf-keywords-raw-keywords leaf-keywords-raw-keywords)
           (leaf-keywords-raw-normalize leaf-keywords-raw-normalize)
           (leaf-keywords--installed-keywords
            (and (boundp 'leaf-keywords--installed-keywords) leaf-keywords--installed-keywords))
           (leaf-keywords--installed-normalize
            (and (boundp 'leaf-keywords--installed-normalize) leaf-keywords--installed-normalize)))
       (let ((keywords leaf-keywords) (normalize leaf-normalize))
         (leaf-keywords-init t)
         (list (equal keywords leaf-keywords)
               (equal normalize leaf-normalize))))
     '(t t))
    (:equal
     (mapcar (lambda (command) (and (fboundp command) t))
             '(transient-define-prefix el-get-bundle blackout))
     (list (and (locate-library "transient") t)
           (and (locate-library "el-get-bundle") t)
           t))
    (:equal
     (when (locate-library "transient")
       (eval '(leaf leaf-keywords-test
                :transient (leaf-keywords-test-menu ()
                             ["Actions" ("a" "Ignore" ignore)])))
       (prog1 (commandp 'leaf-keywords-test-menu)
         (fmakunbound 'leaf-keywords-test-menu)))
     (and (locate-library "transient") t))
    (:equal
     (let ((leaf-keywords-packages-list '(key-combo))
           loaded)
       (cl-letf (((symbol-function 'lexical-let) nil)
                 ((symbol-function 'locate-library) (lambda (&rest _) "key-combo.el"))
                 ((symbol-function 'require)
                  (lambda (feature &rest _) (push feature loaded))))
         (leaf-keywords-init))
       (nreverse loaded))
     '(cl key-combo))))

(defun leaf-keywords-tests--with-macro-library (library macro body)
  "Load leaf-keywords without LIBRARY, then call BODY.
BODY receives a function that installs a LIBRARY defining MACRO."
  (let* ((package (locate-library "leaf-keywords"))
         (dir (make-temp-file "leaf-keywords-" t))
         (load-path (list dir))
         (file (expand-file-name (concat library ".el") dir))
         (definition (and (fboundp macro) (symbol-function macro))))
    (unwind-protect
        (progn
          (fmakunbound macro)
          (load package nil t)
          (funcall body
                   (lambda ()
                     (with-temp-file file
                       (prin1 `(defmacro ,macro (&rest args) (list 'quote args))
                              (current-buffer))))))
      (if definition (fset macro definition) (fmakunbound macro))
      (delete-directory dir t))))

(cort-deftest leaf/keyword-macro-availability
  '((:equal
     (mapcar
      (lambda (elm)
        (leaf-keywords-tests--with-macro-library (nth 1 elm) (nth 2 elm)
          (lambda (_install)
            (equal (macroexpand-all `(leaf foo :when nil ,(car elm) (bar baz)))
                   (macroexpand-all `(prog1 'foo (when nil (,(nth 2 elm) bar baz))))))))
      '((:el-get "el-get-bundle" el-get-bundle)
        (:transient "transient" transient-define-prefix)
        (:general "general" general-def)))
     '(t t t))
    (:equal
     (mapcar
      (lambda (elm)
        (leaf-keywords-tests--with-macro-library (nth 1 elm) (nth 2 elm)
          (lambda (install)
            (funcall install)
            (equal (macroexpand-all `(leaf foo ,(car elm) (bar baz)))
                   '(prog1 'foo '(bar baz))))))
      '((:el-get "el-get-bundle" el-get-bundle)
        (:transient "transient" transient-define-prefix)
        (:general "general" general-def)))
     '(t t t))))

(cort-deftest leaf/chord-standalone-expansion
  '((:equal
     (let ((form (macroexpand-all '(leaf-key-chord "jk" 'undo)))
           symbols)
       (cl-labels ((walk (elm)
                         (cond ((consp elm) (walk (car elm)) (walk (cdr elm)))
                               ((symbolp elm) (push elm symbols)))))
         (walk form))
       (cl-remove-if-not
        (lambda (elm) (string-prefix-p "leaf-keywords-" (symbol-name elm)))
        symbols))
     nil)))

(cort-deftest leaf/keyword-customization
  '((:equal
     (let ((leaf-keywords leaf-keywords)
           (leaf-normalize leaf-normalize)
           (leaf-keywords-raw-keywords leaf-keywords-raw-keywords)
           (leaf-keywords-raw-normalize leaf-keywords-raw-normalize)
           (leaf-keywords--installed-keywords leaf-keywords--installed-keywords)
           (leaf-keywords--installed-normalize leaf-keywords--installed-normalize)
           (leaf-keywords-packages-list nil)
           (leaf-keywords-before-require leaf-keywords-before-require)
           (leaf-keywords-normalize leaf-keywords-normalize)
           (form '(leaf foo :test-raw a b :config (finish)))
           (definition '(:test-raw (cons (list 'run leaf--name leaf--value) leaf--body)))
           (rule '((eq leaf--key :test-raw) (reverse leaf--value))))
       (funcall (get 'leaf-keywords-before-require 'custom-set)
                'leaf-keywords-before-require
                (append leaf-keywords-before-require definition))
       (let ((before (macroexpand-1 form)))
         (funcall (get 'leaf-keywords-normalize 'custom-set)
                  'leaf-keywords-normalize (cons rule leaf-keywords-normalize))
         (let ((after (macroexpand-1 form))
               (keywords leaf-keywords)
               (normalize leaf-normalize))
           (dotimes (_ 3) (leaf-keywords-init t))
           (list before after (macroexpand-1 form)
                 (equal keywords leaf-keywords)
                 (equal normalize leaf-normalize)
                 (eq (plist-get leaf-keywords :test-raw) (cadr definition))
                 (eq (car leaf-normalize) rule)))))
     '((prog1 'foo (run foo (a b)) (finish))
       (prog1 'foo (run foo (b a)) (finish))
       (prog1 'foo (run foo (b a)) (finish))
       t t t t))))

(cort-deftest-with-macroexpand leaf/comment
  '(((leaf foo
       :comment "Notes about foo"
       :config (foo-init))
     (prog1 'foo
       (foo-init)))
    ((leaf foo
       :comment "First note" "Second note"
       :config (foo-init))
     (prog1 'foo
       (foo-init)))))

(cort-deftest-with-macroexpand leaf/diminish
  '(((leaf autorevert
       :diminish t)
     (prog1 'autorevert
       (with-eval-after-load 'autorevert
         (diminish 'autorevert-mode nil))))

    ((leaf autorevert
       :diminish autorevert-mode)
     (prog1 'autorevert
       (with-eval-after-load 'autorevert
         (diminish 'autorevert-mode nil))))

    ((leaf autorevert
       :diminish t
       :diminish autorevert-polyfill)
     (prog1 'autorevert
       (with-eval-after-load 'autorevert
         (diminish 'autorevert-mode nil)
         (diminish 'autorevert-polyfill-mode nil))))

    ((leaf autorevert
       :diminish t autorevert-polyfill)
     (prog1 'autorevert
       (with-eval-after-load 'autorevert
         (diminish 'autorevert-mode nil)
         (diminish 'autorevert-polyfill-mode nil))))

    ((leaf go-mode
       :diminish " Go")
     (prog1 'go-mode
       (with-eval-after-load 'go-mode
         (diminish 'go-mode " Go"))))

    ((leaf abbrev
       :diminish (abbrev-mode . " Abv"))
     (prog1 'abbrev
       (with-eval-after-load 'abbrev
         (diminish 'abbrev-mode " Abv"))))

    ((leaf projectile
       :diminish (projectile-mode . '(:eval (concat " " (projectile-project-name)))))
     (prog1 'projectile
       (with-eval-after-load 'projectile
         (diminish 'projectile-mode
                   '(:eval (concat " " (projectile-project-name)))))))))

(cort-deftest-with-macroexpand leaf/delight
  '(((leaf autorevert
       :delight t)
     (prog1 'autorevert
       (delight 'autorevert-mode)))

    ((leaf autorevert
       :delight autorevert)
     (prog1 'autorevert
       (delight 'autorevert-mode)))

    ((leaf autorevert
       :delight t
       :delight autorevert-polyfill)
     (prog1 'autorevert
       (delight 'autorevert-mode)
       (delight 'autorevert-polyfill-mode)))

    ((leaf autorevert
       :delight t autorevert-polyfill)
     (prog1 'autorevert
       (delight 'autorevert-mode)
       (delight 'autorevert-polyfill-mode)))

    ((leaf go-mode
       :delight " Go")
     (prog1 'go-mode
       (delight 'go-mode " Go")))

    ((leaf abbrev
       :delight (abbrev-mode " Abv"))
     (prog1 'abbrev
       (delight 'abbrev-mode " Abv")))

    ((leaf projectile
       :delight (projectile-mode '(:eval (concat " " (projectile-project-name)))))
     (prog1 'projectile
       (delight 'projectile-mode
                '(:eval
                  (concat " "
                          (projectile-project-name))))))

    ((leaf delight
       :delight ((abbrev-mode " Abv" "abbrev")
                 (smart-tab-mode " \\t" "smart-tab")
                 (eldoc-mode nil "eldoc")
                 (rainbow-mode)
                 (overwrite-mode " Ov" t)
                 (emacs-lisp-mode "Elisp" :major)))
     (prog1 'delight
       (delight 'abbrev-mode " Abv" "abbrev")
       (delight 'smart-tab-mode " \\t" "smart-tab")
       (delight 'eldoc-mode nil "eldoc")
       (delight 'rainbow-mode)
       (delight 'overwrite-mode " Ov" t)
       (delight 'emacs-lisp-mode "Elisp" :major)))))

(cort-deftest-with-macroexpand leaf/blackout
  '(
    ;; t will be converted leaf--name
    ((leaf foo-mode
       :blackout t)
     (prog1 'foo-mode
       (with-eval-after-load 'foo-mode
         (blackout 'foo-mode nil))))

    ;; guess leaf--name as mode-name
    ((leaf foo
       :blackout t)
     (prog1 'foo
       (with-eval-after-load 'foo
         (blackout 'foo-mode nil))))

    ;; blackout if specify symbol only
    ((leaf simple
       :blackout auto-fill-mode)
     (prog1 'simple
       (with-eval-after-load 'simple
         (blackout 'auto-fill-mode nil))))

    ;; expect cons-cell to change display of a mode
    ((leaf simple
       :blackout (auto-fill-mode . " Auto-Fill"))
     (prog1 'simple
       (with-eval-after-load 'simple
         (blackout 'auto-fill-mode " Auto-Fill"))))

    ;; change major-mode display by same way
    ((leaf elisp-mode
       :blackout (emacs-lisp-mode . "Elisp"))
     (prog1 'elisp-mode
       (with-eval-after-load 'elisp-mode
         (blackout 'emacs-lisp-mode "Elisp"))))

    ;; cons-cell list also accepted
    ((leaf simple
       :blackout ((auto-fill-mode . " Auto-Fill")
                  (overwrite-mode . " Overwrite")))
     (prog1 'simple
       (with-eval-after-load 'simple
         (blackout 'auto-fill-mode " Auto-Fill")
         (blackout 'overwrite-mode " Overwrite"))))

    ;; multi cons-cell also accepted
    ((leaf simple
       :blackout
       (auto-fill-mode . " Auto-Fill")
       (overwrite-mode . " Overwrite"))
     (prog1 'simple
       (with-eval-after-load 'simple
         (blackout 'auto-fill-mode " Auto-Fill")
         (blackout 'overwrite-mode " Overwrite"))))

    ;; multi keyword also accepted
    ((leaf simple
       :blackout (auto-fill-mode . " Auto-Fill")
       :blackout (overwrite-mode . " Overwrite"))
     (prog1 'simple
       (with-eval-after-load 'simple
         (blackout 'auto-fill-mode " Auto-Fill")
         (blackout 'overwrite-mode " Overwrite"))))))

(cort-deftest-with-macroexpand leaf/feather
  '(
    ;; 't will be converted leaf--name
    ((leaf leaf
       :init (leaf-pre-init)
       :feather t
       :config (leaf-init))
     (prog1 'leaf
       (leaf-handler-package leaf leaf nil)
       (feather-add-after-installed-hook-sexp leaf
         (leaf-pre-init)
         (leaf-init))))

    ;; multi symbols will be accepted
    ((leaf leaf
       :init (leaf-pre-init)
       :feather leaf leaf-polyfill
       :config (leaf-init))
     (prog1 'leaf
       (leaf-handler-package leaf leaf nil)
       (leaf-handler-package leaf leaf-polyfill nil)
       (feather-add-after-installed-hook-sexp leaf-polyfill
         (leaf-pre-init)
         (leaf-init))))

    ;; multi symbols in list will be accepted
    ((leaf leaf
       :feather (feather leaf-key leaf-browser)
       :config (leaf-init))
     (prog1 'leaf
       (leaf-handler-package leaf feather nil)
       (leaf-handler-package leaf leaf-key nil)
       (leaf-handler-package leaf leaf-browser nil)
       (feather-add-after-installed-hook-sexp leaf-browser
         (leaf-init))))

    ;; multi keyword will be accepted
    ((leaf leaf
       :init (leaf-pre-init)
       :feather t
       :feather leaf-polyfill
       :config (leaf-init))
     (prog1 'leaf
       (leaf-handler-package leaf leaf nil)
       (leaf-handler-package leaf leaf-polyfill nil)
       (feather-add-after-installed-hook-sexp leaf-polyfill
         (leaf-pre-init)
         (leaf-init))))

    ;; keywords such as :preface that expand before :feather
    ;; are not registered in the hook of feather
    ((leaf leaf
       :preface (leaf-preface)
       :init (leaf-pre-init)
       :feather t
       :config (leaf-init))
     (prog1 'leaf
       (leaf-preface)
       (leaf-handler-package leaf leaf nil)
       (feather-add-after-installed-hook-sexp leaf
         (leaf-pre-init)
         (leaf-init))))))

(cort-deftest-with-macroexpand leaf/el-get
  '(((leaf leaf
       :init (leaf-pre-init)
       :el-get t
       :config (leaf-init))
     (prog1 'leaf
       (el-get-bundle leaf)
       (leaf-pre-init)
       (leaf-init)))

    ((leaf leaf
       :init (leaf-pre-init)
       :el-get nil leaf-polyfill
       :config (leaf-init))
     (prog1 'leaf
       (leaf-pre-init)
       (leaf-init)))

    ((leaf leaf
       :init (leaf-pre-init)
       :el-get leaf leaf-polyfill
       :config (leaf-init))
     (prog1 'leaf
       (el-get-bundle leaf)
       (el-get-bundle leaf-polyfill)
       (leaf-pre-init)
       (leaf-init)))

    ((leaf leaf
       :init (leaf-pre-init)
       :el-get t
       :el-get leaf-polyfill
       :config (leaf-init))
     (prog1 'leaf
       (el-get-bundle leaf)
       (el-get-bundle leaf-polyfill)
       (leaf-pre-init)
       (leaf-init)))

    ((leaf leaf
       :init (leaf-pre-init)
       :el-get t leaf-polyfill
       :config (leaf-init))
     (prog1 'leaf
       (el-get-bundle leaf)
       (el-get-bundle leaf-polyfill)
       (leaf-pre-init)
       (leaf-init)))

    ((leaf leaf
       :init (leaf-pre-init)
       :el-get (zenburn-theme
                :url "https://raw.githubusercontent.com/bbatsov/zenburn-emacs/master/zenburn-theme.el"
                (load-theme 'zenburn t))
       :config (leaf-init))
     (prog1 'leaf
       (el-get-bundle zenburn-theme :url "https://raw.githubusercontent.com/bbatsov/zenburn-emacs/master/zenburn-theme.el"
         (load-theme 'zenburn t))
       (leaf-pre-init)
       (leaf-init)))

    ((leaf leaf
       :init (leaf-pre-init)
       :el-get
       (yaicomplete
        :url "https://github.com/tarao/elisp.git"
        :features yaicomplete)
       (zenburn-theme
        :url "https://raw.githubusercontent.com/bbatsov/zenburn-emacs/master/zenburn-theme.el"
        (load-theme 'zenburn t))
       (kazu-yamamoto/Mew :name mew :build ("./configure" "make"))
       :config (leaf-init))
     (prog1 'leaf
       (el-get-bundle yaicomplete :url "https://github.com/tarao/elisp.git" :features yaicomplete)
       (el-get-bundle zenburn-theme :url "https://raw.githubusercontent.com/bbatsov/zenburn-emacs/master/zenburn-theme.el"
         (load-theme 'zenburn t))
       (el-get-bundle kazu-yamamoto/Mew :name mew :build
         ("./configure" "make"))
       (leaf-pre-init)
       (leaf-init)))))

(cort-deftest-with-macroexpand leaf/straight
  '(((leaf leaf
       :init (leaf-pre-init)
       :straight t
       :config (leaf-init))
     (prog1 'leaf
       (straight-use-package 'leaf)
       (leaf-pre-init)
       (leaf-init)))

    ((leaf leaf
       :init (leaf-pre-init)
       :straight nil t
       :config (leaf-init))
     (prog1 'leaf
       (leaf-pre-init)
       (leaf-init)))

    ((leaf leaf
       :init (leaf-pre-init)
       :straight leaf leaf-polyfill
       :config (leaf-init))
     (prog1 'leaf
       (straight-use-package 'leaf)
       (straight-use-package 'leaf-polyfill)
       (leaf-pre-init)
       (leaf-init)))

    ((leaf leaf
       :init (leaf-pre-init)
       :straight t
       :straight leaf-polyfill
       :config (leaf-init))
     (prog1 'leaf
       (straight-use-package 'leaf)
       (straight-use-package 'leaf-polyfill)
       (leaf-pre-init)
       (leaf-init)))

    ((leaf leaf
       :init (leaf-pre-init)
       :straight t leaf-polyfill
       :config (leaf-init))
     (prog1 'leaf
       (straight-use-package 'leaf)
       (straight-use-package 'leaf-polyfill)
       (leaf-pre-init)
       (leaf-init)))

    ((leaf leaf
       :init (leaf-pre-init)
       :straight (zenburn-theme :type git :host github :repo "fake/fake")
       :config (leaf-init))
     (prog1 'leaf
       (straight-use-package '(zenburn-theme :type git :host github :repo "fake/fake"))
       (leaf-pre-init)
       (leaf-init)))

    ((leaf leaf
       :init (leaf-pre-init)
       :straight
       (zenburn-theme :type git :host github :repo "fake/fake")
       (yaicomplete :type git :host github :repo "fake/faker")
       (mew :type git :host gitlab :repo "fake/fakest" :no-build)
       :config (leaf-init))
     (prog1 'leaf
       (straight-use-package '(zenburn-theme :type git :host github :repo "fake/fake"))
       (straight-use-package '(yaicomplete :type git :host github :repo "fake/faker"))
       (straight-use-package '(mew :type git :host gitlab :repo "fake/fakest" :no-build))
       (leaf-pre-init)
       (leaf-init)))))


(cort-deftest-with-macroexpand leaf/elpaca
  '(((leaf leaf
       :init (leaf-pre-init)
       :elpaca t
       :config (leaf-init))
     (prog1 'leaf
       (elpaca leaf
         (leaf-pre-init)
         (leaf-init))))

    ((leaf leaf
       :init (leaf-pre-init)
       :elpaca nil t
       :config (leaf-init))
     (prog1 'leaf
       (leaf-pre-init)
       (leaf-init)))

    ((leaf leaf
       :init (leaf-pre-init)
       :elpaca leaf leaf-polyfill
       :config (leaf-init))
     (prog1 'leaf
       (elpaca leaf)
       (elpaca leaf-polyfill
         (leaf-pre-init)
         (leaf-init))))

    ((leaf leaf
       :init (leaf-pre-init)
       :elpaca t
       :elpaca leaf-polyfill
       :config (leaf-init))
     (prog1 'leaf
       (elpaca leaf)
       (elpaca leaf-polyfill
         (leaf-pre-init)
         (leaf-init))))

    ((leaf leaf
       :init (leaf-pre-init)
       :elpaca t leaf-polyfill
       :config (leaf-init))
     (prog1 'leaf
       (elpaca leaf)
       (elpaca leaf-polyfill
         (leaf-pre-init)
         (leaf-init))))

    ((leaf leaf
       :init (leaf-pre-init)
       :elpaca (zenburn-theme :host github :repo "fake/fake")
       :config (leaf-init))
     (prog1 'leaf
       (elpaca (zenburn-theme :host github :repo "fake/fake")
         (leaf-pre-init)
         (leaf-init))))

    ((leaf leaf
       :init (leaf-pre-init)
       :elpaca
       (zenburn-theme :host github :repo "fake/fake")
       (yaicomplete :host github :repo "fake/faker")
       (mew :host gitlab :repo "fake/fakest")
       :config (leaf-init))
     (prog1 'leaf
       (elpaca (zenburn-theme :host github :repo "fake/fake"))
       (elpaca (yaicomplete :host github :repo "fake/faker"))
       (elpaca (mew :host gitlab :repo "fake/fakest")
         (leaf-pre-init)
         (leaf-init))))))

(cort-deftest-with-macroexpand leaf/key-combo
  '(((leaf key-combo
       :combo (("="   . (" = " " == " " === " ))
               ("=>"  . " => ")
               ("C-a" . (back-to-indentation move-beginning-of-line beginning-of-buffer key-combo-return))
               ("C-e" . (move-end-of-line end-of-buffer key-combo-return))))
     (prog1 'key-combo
       (unless (fboundp 'back-to-indentation) (autoload #'back-to-indentation "key-combo" nil t))
       (unless (fboundp 'move-beginning-of-line) (autoload #'move-beginning-of-line "key-combo" nil t))
       (unless (fboundp 'beginning-of-buffer) (autoload #'beginning-of-buffer "key-combo" nil t))
       (unless (fboundp 'key-combo-return) (autoload #'key-combo-return "key-combo" nil t))
       (unless (fboundp 'move-end-of-line) (autoload #'move-end-of-line "key-combo" nil t))
       (unless (fboundp 'end-of-buffer) (autoload #'end-of-buffer "key-combo" nil t))
       (declare-function back-to-indentation "key-combo")
       (declare-function move-beginning-of-line "key-combo")
       (declare-function beginning-of-buffer "key-combo")
       (declare-function key-combo-return "key-combo")
       (declare-function move-end-of-line "key-combo")
       (declare-function end-of-buffer "key-combo")
       (key-combo-define global-map "=" '(" = " " == " " === " ))
       (key-combo-define global-map "=>" " => ")
       (key-combo-define global-map "C-a" '(back-to-indentation move-beginning-of-line beginning-of-buffer key-combo-return))
       (key-combo-define global-map "C-e" '(move-end-of-line end-of-buffer key-combo-return))))

    ((leaf key-combo
       :combo (emacs-lisp-mode-map
               ("="   . (" = " " == " " === " ))
               ("=>"  . " => ")
               ("C-a" . (back-to-indentation move-beginning-of-line beginning-of-buffer key-combo-return))
               ("C-e" . (move-end-of-line end-of-buffer key-combo-return))))
     (prog1 'key-combo
       (unless (fboundp 'back-to-indentation) (autoload #'back-to-indentation "key-combo" nil t))
       (unless (fboundp 'move-beginning-of-line) (autoload #'move-beginning-of-line "key-combo" nil t))
       (unless (fboundp 'beginning-of-buffer) (autoload #'beginning-of-buffer "key-combo" nil t))
       (unless (fboundp 'key-combo-return) (autoload #'key-combo-return "key-combo" nil t))
       (unless (fboundp 'move-end-of-line) (autoload #'move-end-of-line "key-combo" nil t))
       (unless (fboundp 'end-of-buffer) (autoload #'end-of-buffer "key-combo" nil t))
       (declare-function back-to-indentation "key-combo")
       (declare-function move-beginning-of-line "key-combo")
       (declare-function beginning-of-buffer "key-combo")
       (declare-function key-combo-return "key-combo")
       (declare-function move-end-of-line "key-combo")
       (declare-function end-of-buffer "key-combo")
       (key-combo-define emacs-lisp-mode-map "=" '(" = " " == " " === "))
       (key-combo-define emacs-lisp-mode-map "=>" " => ")
       (key-combo-define emacs-lisp-mode-map "C-a" '(back-to-indentation move-beginning-of-line beginning-of-buffer key-combo-return))
       (key-combo-define emacs-lisp-mode-map "C-e" '(move-end-of-line end-of-buffer key-combo-return))))

    ((leaf key-combo
       :combo ((("="   . (" = " " == " " === " ))
                ("=>"  . " => ")
                ("C-a" . (back-to-indentation move-beginning-of-line beginning-of-buffer key-combo-return))
                ("C-e" . (move-end-of-line end-of-buffer key-combo-return)))
               (emacs-lisp-mode-map
                ("."  . ("." " . "))
                ("="  . ("= " "eq " "equal ")))))
     (prog1 'key-combo
       (unless (fboundp 'back-to-indentation) (autoload #'back-to-indentation "key-combo" nil t))
       (unless (fboundp 'move-beginning-of-line) (autoload #'move-beginning-of-line "key-combo" nil t))
       (unless (fboundp 'beginning-of-buffer) (autoload #'beginning-of-buffer "key-combo" nil t))
       (unless (fboundp 'key-combo-return) (autoload #'key-combo-return "key-combo" nil t))
       (unless (fboundp 'move-end-of-line) (autoload #'move-end-of-line "key-combo" nil t))
       (unless (fboundp 'end-of-buffer) (autoload #'end-of-buffer "key-combo" nil t))
       (declare-function back-to-indentation "key-combo")
       (declare-function move-beginning-of-line "key-combo")
       (declare-function beginning-of-buffer "key-combo")
       (declare-function key-combo-return "key-combo")
       (declare-function move-end-of-line "key-combo")
       (declare-function end-of-buffer "key-combo")
       (key-combo-define global-map "=" '(" = " " == " " === " ))
       (key-combo-define global-map "=>" " => ")
       (key-combo-define global-map "C-a" '(back-to-indentation move-beginning-of-line beginning-of-buffer key-combo-return))
       (key-combo-define global-map "C-e" '(move-end-of-line end-of-buffer key-combo-return))
       (key-combo-define emacs-lisp-mode-map "." '("." " . "))
       (key-combo-define emacs-lisp-mode-map "=" '("= " "eq " "equal "))))))

(cort-deftest-with-macroexpand leaf/key-combo*
  '(((leaf key-combo
       :combo* (("="   . (" = " " == " " === " ))
                ("=>"  . " => ")
                ("C-a" . (back-to-indentation move-beginning-of-line beginning-of-buffer key-combo-return))
                ("C-e" . (move-end-of-line end-of-buffer key-combo-return))))
     (prog1 'key-combo
       (unless (fboundp 'back-to-indentation) (autoload #'back-to-indentation "key-combo" nil t))
       (unless (fboundp 'move-beginning-of-line) (autoload #'move-beginning-of-line "key-combo" nil t))
       (unless (fboundp 'beginning-of-buffer) (autoload #'beginning-of-buffer "key-combo" nil t))
       (unless (fboundp 'key-combo-return) (autoload #'key-combo-return "key-combo" nil t))
       (unless (fboundp 'move-end-of-line) (autoload #'move-end-of-line "key-combo" nil t))
       (unless (fboundp 'end-of-buffer) (autoload #'end-of-buffer "key-combo" nil t))
       (declare-function back-to-indentation "key-combo")
       (declare-function move-beginning-of-line "key-combo")
       (declare-function beginning-of-buffer "key-combo")
       (declare-function key-combo-return "key-combo")
       (declare-function move-end-of-line "key-combo")
       (declare-function end-of-buffer "key-combo")
       (key-combo-define leaf-key-override-global-map "=" '(" = " " == " " === " ))
       (key-combo-define leaf-key-override-global-map "=>" " => ")
       (key-combo-define leaf-key-override-global-map "C-a" '(back-to-indentation move-beginning-of-line beginning-of-buffer key-combo-return))
       (key-combo-define leaf-key-override-global-map "C-e" '(move-end-of-line end-of-buffer key-combo-return))))

    ((leaf key-combo
       :combo* (emacs-lisp-mode-map
                ("="   . (" = " " == " " === " ))
                ("=>"  . " => ")
                ("C-a" . (back-to-indentation move-beginning-of-line beginning-of-buffer key-combo-return))
                ("C-e" . (move-end-of-line end-of-buffer key-combo-return))))
     (prog1 'key-combo
       (unless (fboundp 'back-to-indentation) (autoload #'back-to-indentation "key-combo" nil t))
       (unless (fboundp 'move-beginning-of-line) (autoload #'move-beginning-of-line "key-combo" nil t))
       (unless (fboundp 'beginning-of-buffer) (autoload #'beginning-of-buffer "key-combo" nil t))
       (unless (fboundp 'key-combo-return) (autoload #'key-combo-return "key-combo" nil t))
       (unless (fboundp 'move-end-of-line) (autoload #'move-end-of-line "key-combo" nil t))
       (unless (fboundp 'end-of-buffer) (autoload #'end-of-buffer "key-combo" nil t))
       (declare-function back-to-indentation "key-combo")
       (declare-function move-beginning-of-line "key-combo")
       (declare-function beginning-of-buffer "key-combo")
       (declare-function key-combo-return "key-combo")
       (declare-function move-end-of-line "key-combo")
       (declare-function end-of-buffer "key-combo")
       (key-combo-define emacs-lisp-mode-map "=" '(" = " " == " " === "))
       (key-combo-define emacs-lisp-mode-map "=>" " => ")
       (key-combo-define emacs-lisp-mode-map "C-a" '(back-to-indentation move-beginning-of-line beginning-of-buffer key-combo-return))
       (key-combo-define emacs-lisp-mode-map "C-e" '(move-end-of-line end-of-buffer key-combo-return))))

    ((leaf key-combo
       :combo* ((("="   . (" = " " == " " === " ))
                 ("=>"  . " => ")
                 ("C-a" . (back-to-indentation move-beginning-of-line beginning-of-buffer key-combo-return))
                 ("C-e" . (move-end-of-line end-of-buffer key-combo-return)))
                (emacs-lisp-mode-map
                 ("."  . ("." " . "))
                 ("="  . ("= " "eq " "equal ")))))
     (prog1 'key-combo
       (unless (fboundp 'back-to-indentation) (autoload #'back-to-indentation "key-combo" nil t))
       (unless (fboundp 'move-beginning-of-line) (autoload #'move-beginning-of-line "key-combo" nil t))
       (unless (fboundp 'beginning-of-buffer) (autoload #'beginning-of-buffer "key-combo" nil t))
       (unless (fboundp 'key-combo-return) (autoload #'key-combo-return "key-combo" nil t))
       (unless (fboundp 'move-end-of-line) (autoload #'move-end-of-line "key-combo" nil t))
       (unless (fboundp 'end-of-buffer) (autoload #'end-of-buffer "key-combo" nil t))
       (declare-function back-to-indentation "key-combo")
       (declare-function move-beginning-of-line "key-combo")
       (declare-function beginning-of-buffer "key-combo")
       (declare-function key-combo-return "key-combo")
       (declare-function move-end-of-line "key-combo")
       (declare-function end-of-buffer "key-combo")
       (key-combo-define leaf-key-override-global-map "=" '(" = " " == " " === " ))
       (key-combo-define leaf-key-override-global-map "=>" " => ")
       (key-combo-define leaf-key-override-global-map "C-a" '(back-to-indentation move-beginning-of-line beginning-of-buffer key-combo-return))
       (key-combo-define leaf-key-override-global-map "C-e" '(move-end-of-line end-of-buffer key-combo-return))
       (key-combo-define emacs-lisp-mode-map "." '("." " . "))
       (key-combo-define emacs-lisp-mode-map "=" '("= " "eq " "equal "))))))

(cort-deftest-with-macroexpand leaf/ensure-system-package
  '(
    ;; specify a symbol to set to autoload function
    ((leaf leaf
       :ensure-system-package rg
       :config (leaf-init))
     (prog1 'leaf
       (unless (executable-find "rg") (system-packages-install "rg"))
       (leaf-init)))

    ;; multi symbols will be accepted
    ((leaf leaf
       :ensure-system-package rg exa bat)
     (prog1 'leaf
       (unless (executable-find "rg") (system-packages-install "rg"))
       (unless (executable-find "exa") (system-packages-install "exa"))
       (unless (executable-find "bat") (system-packages-install "bat"))))

    ;; multi symbols in list will be accepted
    ((leaf leaf
       :ensure-system-package (rg exa bat))
     (prog1 'leaf
       (unless (executable-find "rg") (system-packages-install "rg"))
       (unless (executable-find "exa") (system-packages-install "exa"))
       (unless (executable-find "bat") (system-packages-install "bat"))))

    ;; It is accepted even if you specify symbol and list at the same time
    ((leaf leaf
       :ensure-system-package openssl (rg exa bat))
     (prog1 'leaf
       (unless (executable-find "openssl") (system-packages-install "openssl"))
       (unless (executable-find "rg") (system-packages-install "rg"))
       (unless (executable-find "exa") (system-packages-install "exa"))
       (unless (executable-find "bat") (system-packages-install "bat"))))

    ;; if you specify t, use leaf--name
    ((leaf rg
       :ensure-system-package t)
     (prog1 'rg
       (unless (executable-find "rg") (system-packages-install "rg"))))

    ;; Specify the package the package name for given symbol
    ((leaf leaf
       :ensure-system-package (rg . ripgrep))
     (prog1 'leaf
       (unless (executable-find "rg") (system-packages-install "ripgrep"))))

    ;; Install package if the presence of file is nil
    ((leaf vterm
       :ensure-system-package (("/usr/lib/libvterm.so" . libvterm)
                               (cmake libtool)))
     (prog1 'vterm
       (unless (file-exists-p "/usr/lib/libvterm.so") (system-packages-install "libvterm"))
       (unless (executable-find "cmake") (system-packages-install "cmake"))
       (unless (executable-find "libtool") (system-packages-install "libtool"))))

    ;; you can specify install shell command
    ((leaf vterm
       :ensure-system-package (prettier . "npm i -g prettier-plugin-svelte"))
     (prog1 'vterm
       (unless (executable-find "prettier") (async-shell-command "npm i -g prettier-plugin-svelte"))))))

(cort-deftest-with-macroexpand leaf/general
  '(((leaf foo
       :general (:keymaps 'foo-mode-map :states 'normal "r" #'foo-run))
     (prog1 'foo
       (general-def :keymaps 'foo-mode-map :states 'normal "r" #'foo-run)))

    ((leaf foo
       :general (normal foo-mode-map "r" #'foo-run))
     (prog1 'foo
       (general-def normal foo-mode-map "r" #'foo-run)))

    ((leaf foo
       :general ("C-c a" #'foo-a)
                ("C-c b" #'foo-b)
       :general ("C-c c" #'foo-c))
     (prog1 'foo
       (general-def "C-c a" #'foo-a)
       (general-def "C-c b" #'foo-b)
       (general-def "C-c c" #'foo-c)))

    ((leaf foo
       :general (:states '(normal visual)
                 "x" (lambda () (interactive) (foo-run))
                 "y" '(foo-y :which-key "Run Y")))
     (prog1 'foo
       (general-def :states '(normal visual)
                    "x" (lambda () (interactive) (foo-run))
                    "y" '(foo-y :which-key "Run Y"))))

    ((leaf foo :general nil :config (foo-init))
     (prog1 'foo (foo-init)))

    ((leaf foo :general nil ("a" #'foo-a) nil :require t)
     (prog1 'foo
       (general-def "a" #'foo-a)
       (require 'foo)))

    ((leaf foo
       :commands foo-run
       :general ("C-c r" #'foo-run)
       :config (foo-init))
     (prog1 'foo
       (unless (fboundp 'foo-run) (autoload #'foo-run "foo" nil t))
       (declare-function foo-run "foo")
       (general-def "C-c r" #'foo-run)
       (eval-after-load 'foo '(progn (foo-init)))))))

(cort-deftest-with-macroexpand leaf/general-disabled
  '(((leaf foo :general ("C-c r" #'foo-run) :config (foo-init))
     (prog1 'foo (foo-init))))
  ((leaf-expand-general nil)))

(cort-deftest leaf/general-autoload
  '((:equal
     (and (fboundp 'general-def) (symbol-function 'general-def))
     (and (locate-library "general") '(autoload "general" nil nil macro)))
    (:equal (memq 'general leaf-keywords-packages-list) nil)))

(cort-deftest-with-macroexpand leaf/chord
  '(((leaf macrostep
       :ensure t
       :chord (("jk" . macrostep-expand)))
     (prog1 'macrostep
       (unless (fboundp 'macrostep-expand) (autoload #'macrostep-expand "macrostep" nil t))
       (declare-function macrostep-expand "macrostep")
       (leaf-handler-package macrostep macrostep nil)
       (leaf-key-chords
        (("jk" . macrostep-expand)))))

    ((leaf macrostep
       :ensure t
       :chord ("jk" . macrostep-expand))
     (prog1 'macrostep
       (unless (fboundp 'macrostep-expand) (autoload #'macrostep-expand "macrostep" nil t))
       (declare-function macrostep-expand "macrostep")
       (leaf-handler-package macrostep macrostep nil)
       (leaf-key-chords
        (("jk" . macrostep-expand)))))

    ((leaf color-moccur
       :chord
       ("jk" . moccur)
       ("fi" . isearch-moccur))
     (prog1 'color-moccur
       (unless (fboundp 'moccur) (autoload #'moccur "color-moccur" nil t))
       (unless (fboundp 'isearch-moccur) (autoload #'isearch-moccur "color-moccur" nil t))
       (declare-function moccur "color-moccur")
       (declare-function isearch-moccur "color-moccur")
       (leaf-key-chords
        (("jk" . moccur)
         ("fi" . isearch-moccur)))))

    ((leaf color-moccur
       :chord (("jk" . moccur)
               ("fi" . isearch-moccur)))
     (prog1 'color-moccur
       (unless (fboundp 'moccur) (autoload #'moccur "color-moccur" nil t))
       (unless (fboundp 'isearch-moccur) (autoload #'isearch-moccur "color-moccur" nil t))
       (declare-function moccur "color-moccur")
       (declare-function isearch-moccur "color-moccur")
       (leaf-key-chords
        (("jk" . moccur)
         ("fi" . isearch-moccur)))))

    ((leaf color-moccur
       :chord
       ("jk" . nil)
       ("fi" . isearch-moccur))
     (prog1 'color-moccur
       (unless (fboundp 'isearch-moccur) (autoload #'isearch-moccur "color-moccur" nil t))
       (declare-function isearch-moccur "color-moccur")
       (leaf-key-chords
        (("jk")
         ("fi" . isearch-moccur)))))

    ((leaf color-moccur
       :chord (("jk" . nil)
               ("fi" . isearch-moccur)))
     (prog1 'color-moccur
       (unless (fboundp 'isearch-moccur) (autoload #'isearch-moccur "color-moccur" nil t))
       (declare-function isearch-moccur "color-moccur")
       (leaf-key-chords
        (("jk")
         ("fi" . isearch-moccur)))))

    ((leaf color-moccur
       :chord
       ("jk" . moccur)
       (:isearch-mode-map
        :package isearch
        ("ji" . isearch-moccur)
        ("jo" . isearch-moccur-all)))
     (prog1 'color-moccur
       (unless (fboundp 'moccur) (autoload #'moccur "color-moccur" nil t))
       (unless (fboundp 'isearch-moccur) (autoload #'isearch-moccur "color-moccur" nil t))
       (unless (fboundp 'isearch-moccur-all) (autoload #'isearch-moccur-all "color-moccur" nil t))
       (declare-function moccur "color-moccur")
       (declare-function isearch-moccur "color-moccur")
       (declare-function isearch-moccur-all "color-moccur")
       (leaf-key-chords
        (("jk" . moccur)
         (:isearch-mode-map :package isearch
                            ("ji" . isearch-moccur)
                            ("jo" . isearch-moccur-all))))))

    ((leaf color-moccur
       :chord (("jk" . moccur)
               (:isearch-mode-map
                :package isearch
                ("ji" . isearch-moccur)
                ("jo" . isearch-moccur-all))))
     (prog1 'color-moccur
       (unless (fboundp 'moccur) (autoload #'moccur "color-moccur" nil t))
       (unless (fboundp 'isearch-moccur) (autoload #'isearch-moccur "color-moccur" nil t))
       (unless (fboundp 'isearch-moccur-all) (autoload #'isearch-moccur-all "color-moccur" nil t))
       (declare-function moccur "color-moccur")
       (declare-function isearch-moccur "color-moccur")
       (declare-function isearch-moccur-all "color-moccur")
       (leaf-key-chords
        (("jk" . moccur)
         (:isearch-mode-map :package isearch
                            ("ji" . isearch-moccur)
                            ("jo" . isearch-moccur-all))))))

    ;; you also use symbol instead of keyword to specify keymap
    ((leaf color-moccur
       :chord (("jk" . moccur)
               (isearch-mode-map
                :package isearch
                ("ji" . isearch-moccur)
                ("jo" . isearch-moccur-all))))
     (prog1 'color-moccur
       (unless (fboundp 'moccur) (autoload #'moccur "color-moccur" nil t))
       (unless (fboundp 'isearch-moccur) (autoload #'isearch-moccur "color-moccur" nil t))
       (unless (fboundp 'isearch-moccur-all) (autoload #'isearch-moccur-all "color-moccur" nil t))
       (declare-function moccur "color-moccur")
       (declare-function isearch-moccur "color-moccur")
       (declare-function isearch-moccur-all "color-moccur")
       (leaf-key-chords
        (("jk" . moccur)
         (isearch-mode-map :package isearch
                           ("ji" . isearch-moccur)
                           ("jo" . isearch-moccur-all))))))))

(cort-deftest-with-macroexpand leaf/chord*
  '(((leaf macrostep
       :ensure t
       :chord* (("jk" . macrostep-expand)))
     (prog1 'macrostep
       (unless (fboundp 'macrostep-expand) (autoload #'macrostep-expand "macrostep" nil t))
       (declare-function macrostep-expand "macrostep")
       (leaf-handler-package macrostep macrostep nil)
       (leaf-key-chords*
        (("jk" . macrostep-expand)))))

    ((leaf macrostep
       :ensure t
       :chord* ("jk" . macrostep-expand))
     (prog1 'macrostep
       (unless (fboundp 'macrostep-expand) (autoload #'macrostep-expand "macrostep" nil t))
       (declare-function macrostep-expand "macrostep")
       (leaf-handler-package macrostep macrostep nil)
       (leaf-key-chords*
        (("jk" . macrostep-expand)))))

    ((leaf color-moccur
       :chord*
       ("jk" . moccur)
       ("fi" . isearch-moccur))
     (prog1 'color-moccur
       (unless (fboundp 'moccur) (autoload #'moccur "color-moccur" nil t))
       (unless (fboundp 'isearch-moccur) (autoload #'isearch-moccur "color-moccur" nil t))
       (declare-function moccur "color-moccur")
       (declare-function isearch-moccur "color-moccur")
       (leaf-key-chords*
        (("jk" . moccur)
         ("fi" . isearch-moccur)))))

    ((leaf color-moccur
       :chord* (("jk" . moccur)
                ("fi" . isearch-moccur)))
     (prog1 'color-moccur
       (unless (fboundp 'moccur) (autoload #'moccur "color-moccur" nil t))
       (unless (fboundp 'isearch-moccur) (autoload #'isearch-moccur "color-moccur" nil t))
       (declare-function moccur "color-moccur")
       (declare-function isearch-moccur "color-moccur")
       (leaf-key-chords*
        (("jk" . moccur)
         ("fi" . isearch-moccur)))))

    ((leaf color-moccur
       :chord*
       ("jk" . nil)
       ("fi" . isearch-moccur))
     (prog1 'color-moccur
       (unless (fboundp 'isearch-moccur) (autoload #'isearch-moccur "color-moccur" nil t))
       (declare-function isearch-moccur "color-moccur")
       (leaf-key-chords*
        (("jk")
         ("fi" . isearch-moccur)))))

    ((leaf color-moccur
       :chord* (("jk" . nil)
                ("fi" . isearch-moccur)))
     (prog1 'color-moccur
       (unless (fboundp 'isearch-moccur) (autoload #'isearch-moccur "color-moccur" nil t))
       (declare-function isearch-moccur "color-moccur")
       (leaf-key-chords*
        (("jk")
         ("fi" . isearch-moccur)))))

    ((leaf color-moccur
       :chord*
       ("jk" . moccur)
       (:isearch-mode-map
        :package isearch
        ("ji" . isearch-moccur)
        ("jo" . isearch-moccur-all)))
     (prog1 'color-moccur
       (unless (fboundp 'moccur) (autoload #'moccur "color-moccur" nil t))
       (unless (fboundp 'isearch-moccur) (autoload #'isearch-moccur "color-moccur" nil t))
       (unless (fboundp 'isearch-moccur-all) (autoload #'isearch-moccur-all "color-moccur" nil t))
       (declare-function moccur "color-moccur")
       (declare-function isearch-moccur "color-moccur")
       (declare-function isearch-moccur-all "color-moccur")
       (leaf-key-chords*
        (("jk" . moccur)
         (:isearch-mode-map :package isearch
                            ("ji" . isearch-moccur)
                            ("jo" . isearch-moccur-all))))))

    ((leaf color-moccur
       :chord* (("jk" . moccur)
                (:isearch-mode-map
                 :package isearch
                 ("ji" . isearch-moccur)
                 ("jo" . isearch-moccur-all))))
     (prog1 'color-moccur
       (unless (fboundp 'moccur) (autoload #'moccur "color-moccur" nil t))
       (unless (fboundp 'isearch-moccur) (autoload #'isearch-moccur "color-moccur" nil t))
       (unless (fboundp 'isearch-moccur-all) (autoload #'isearch-moccur-all "color-moccur" nil t))
       (declare-function moccur "color-moccur")
       (declare-function isearch-moccur "color-moccur")
       (declare-function isearch-moccur-all "color-moccur")
       (leaf-key-chords*
        (("jk" . moccur)
         (:isearch-mode-map :package isearch
                            ("ji" . isearch-moccur)
                            ("jo" . isearch-moccur-all))))))))

(cort-deftest-with-macroexpand leaf/grugru
  '(
    ;; grugru difinition with :grugru keyword
    ((leaf cc-mode
       :grugru
       (c-mode
        (symbol "true" "false")))
     (prog1 'cc-mode
       (grugru-define-multiple
        (c-mode (symbol "true" "false")))))

    ;; definition list also accepted
    ((leaf cc-mode
       :grugru
       ((c-mode
         (symbol "true" "false"))))
     (prog1 'cc-mode
       (grugru-define-multiple
        (c-mode (symbol "true" "false")))))

    ;; grugru definition with major-mode list
    ((leaf cc-mode
       :grugru
       ((c-mode c++-mode)
        (symbol "true" "false")))
     (prog1 'cc-mode
       (grugru-define-multiple
        ((c-mode c++-mode)
         (symbol "true" "false")))))

    ;; definition list with major-mode list
    ((leaf cc-mode
       :grugru
       (((c-mode c++-mode)
         (symbol "true" "false"))))
     (prog1 'cc-mode
       (grugru-define-multiple
        ((c-mode c++-mode) (symbol "true" "false")))))

    ;; simple listed definition are inferred to be for leaf--name
    ((leaf lisp-mode
       :grugru
       (symbol "nil" "t")
       (emacs-lisp-mode
        (word "add" "remove")))
     (prog1 'lisp-mode
       (grugru-define-multiple
        (lisp-mode (symbol "nil" "t"))
        (emacs-lisp-mode (word "add" "remove")))))

    ;; simple listed definition list are inferred to be for leaf--name
    ((leaf lisp-mode
       :grugru
       ((symbol "nil" "t")
        (emacs-lisp-mode
         (word "add" "remove"))))
     (prog1 'lisp-mode
       (grugru-define-multiple
        (lisp-mode (symbol "nil" "t"))
        (emacs-lisp-mode (word "add" "remove")))))

    ;; assume major-mode name from leaf--name
    ((leaf gnuplot
       :grugru
       ((symbol "sin" "cos" "tan")
        (symbol "log" "log10")))
     (prog1 'gnuplot
       (grugru-define-multiple
        (gnuplot-mode
         (symbol "sin" "cos" "tan"))
        (gnuplot-mode
         (symbol "log" "log10")))))

    ;; shuffle variation
    ((leaf lisp-mode
       :grugru
       (emacs-lisp-mode
        (word "add" "remove"))
       (symbol "nil" "t"))
     (prog1 'lisp-mode
       (grugru-define-multiple
        (emacs-lisp-mode (word "add" "remove"))
        (lisp-mode (symbol "nil" "t")))))

    ;; shuffle variation
    ((leaf lisp-mode
       :grugru
       ((emacs-lisp-mode
         (word "add" "remove"))
        (symbol "nil" "t")))
     (prog1 'lisp-mode
       (grugru-define-multiple
        (emacs-lisp-mode (word "add" "remove"))
        (lisp-mode (symbol "nil" "t")))))))

(cort-deftest-with-macroexpand leaf/mode-hook
  '((;; you can place sexp(s) like :config
     (leaf cc-mode
       :mode-hook
       (electric-pair-mode 1)
       (delete-selection-mode 1))
     (prog1 'cc-mode
       (leaf-keywords-handler-mode-hook cc-mode cc-mode-hook
         (electric-pair-mode 1)
         (delete-selection-mode 1))))

    (;; you can configure multiple mode hooks
     (leaf cc-mode
       :config
       (setq-default c-basic-offset 8)
       :mode-hook
       (c-mode-common-hook . ((setq-local tab-width 8)))
       (java-mode-hook . ((setq-local tab-width 4)
                          (setq-local c-basic-offset 4))))
     (prog1 'cc-mode
       (leaf-keywords-handler-mode-hook cc-mode c-mode-common-hook
         (setq-local tab-width 8))
       (leaf-keywords-handler-mode-hook cc-mode java-mode-hook
         (setq-local tab-width 4)
         (setq-local c-basic-offset 4))
       (setq-default c-basic-offset 8)))

    (;; you can apply same sexp to multiple mode hooks
     (leaf cc-mode
       :config
       (setq-default c-basic-offset 8)
       :mode-hook
       (c-mode-common-hook emacs-lisp-mode-hook lisp-mode-hook . ((setq-local tab-width 8)))
       (java-mode-hook . ((setq-local tab-width 4)
                          (setq-local c-basic-offset 4))))
     (prog1 'cc-mode
       (leaf-keywords-handler-mode-hook cc-mode c-mode-common-hook
         (setq-local tab-width 8))
       (leaf-keywords-handler-mode-hook cc-mode emacs-lisp-mode-hook
         (setq-local tab-width 8))
       (leaf-keywords-handler-mode-hook cc-mode lisp-mode-hook
         (setq-local tab-width 8))
       (leaf-keywords-handler-mode-hook cc-mode java-mode-hook
         (setq-local tab-width 4)
         (setq-local c-basic-offset 4))
       (setq-default c-basic-offset 8)))

    (;; you can mix abobe two specification method
     (leaf cc-mode
       :config
       (setq-default c-basic-offset 8)
       :mode-hook
       (setq-local tab-width 8)
       (java-mode-hook . ((setq-local tab-width 4)
                          (setq-local c-basic-offset 4))))
     (prog1 'cc-mode
       (leaf-keywords-handler-mode-hook cc-mode cc-mode-hook
         (setq-local tab-width 8))
       (leaf-keywords-handler-mode-hook cc-mode java-mode-hook
         (setq-local tab-width 4)
         (setq-local c-basic-offset 4))
       (setq-default c-basic-offset 8)))

    (;; multiple keyword specification is supported
     (leaf cc-mode
       :config
       (setq-default c-basic-offset 8)
       :mode-hook
       (setq-local tab-width 8)
       (c-mode-common-hook . ((setq-local tab-width 8)))
       :mode-hook
       (java-mode-hook . ((setq-local tab-width 4)
                          (setq-local c-basic-offset 4))))
     (prog1 'cc-mode
       (leaf-keywords-handler-mode-hook cc-mode cc-mode-hook
         (setq-local tab-width 8))
       (leaf-keywords-handler-mode-hook cc-mode c-mode-common-hook
         (setq-local tab-width 8))
       (leaf-keywords-handler-mode-hook cc-mode java-mode-hook
         (setq-local tab-width 4)
         (setq-local c-basic-offset 4))
       (setq-default c-basic-offset 8)))

    (;; leaf-keywords-handler-mode-hook expand like below
     (leaf-keywords-handler-mode-hook cc-mode cc-mode-hook
       (electric-pair-mode 1)
       (delete-selection-mode 1))
     (add-hook 'cc-mode-hook
               (defun leaf-keywords-mode-hook--cc-mode--cc-mode-hook ()
                 "Function autogenerated by leaf-keywords.

leaf-block: `cc-mode'
hook: `cc-mode-hook'"
                 (electric-pair-mode 1)
                 (delete-selection-mode 1))))))

(cort-deftest-with-macroexpand leaf/smartrep
  '(((leaf multiple-cursors
       :smartrep ("C-t"
                  (("C-p" . mc/mark-previous-like-this)
                   ("C-n" . mc/mark-next-like-this)
                   ("u"   . mc/unmark-next-like-this)
                   ("U"   . mc/unmark-previous-like-this)
                   ("s"   . mc/skip-to-next-like-this)
                   ("S"   . mc/skip-to-previous-like-this)
                   ("*"   . mc/mark-all-like-this))))
     (prog1 'multiple-cursors
       (unless (fboundp 'mc/mark-previous-like-this) (autoload #'mc/mark-previous-like-this "multiple-cursors" nil t))
       (unless (fboundp 'mc/mark-next-like-this) (autoload #'mc/mark-next-like-this "multiple-cursors" nil t))
       (unless (fboundp 'mc/unmark-next-like-this) (autoload #'mc/unmark-next-like-this "multiple-cursors" nil t))
       (unless (fboundp 'mc/unmark-previous-like-this) (autoload #'mc/unmark-previous-like-this "multiple-cursors" nil t))
       (unless (fboundp 'mc/skip-to-next-like-this) (autoload #'mc/skip-to-next-like-this "multiple-cursors" nil t))
       (unless (fboundp 'mc/skip-to-previous-like-this) (autoload #'mc/skip-to-previous-like-this "multiple-cursors" nil t))
       (unless (fboundp 'mc/mark-all-like-this) (autoload #'mc/mark-all-like-this "multiple-cursors" nil t))
       (declare-function mc/mark-previous-like-this "multiple-cursors")
       (declare-function mc/mark-next-like-this "multiple-cursors")
       (declare-function mc/unmark-next-like-this "multiple-cursors")
       (declare-function mc/unmark-previous-like-this "multiple-cursors")
       (declare-function mc/skip-to-next-like-this "multiple-cursors")
       (declare-function mc/skip-to-previous-like-this "multiple-cursors")
       (declare-function mc/mark-all-like-this "multiple-cursors")
       (smartrep-define-key global-map "C-t"
                            '(("C-p" . mc/mark-previous-like-this)
                              ("C-n" . mc/mark-next-like-this)
                              ("u" . mc/unmark-next-like-this)
                              ("U" . mc/unmark-previous-like-this)
                              ("s" . mc/skip-to-next-like-this)
                              ("S" . mc/skip-to-previous-like-this)
                              ("*" . mc/mark-all-like-this)))))

    ((leaf multiple-cursors
       :smartrep (global-map
                  "C-t"
                  (("C-p" . mc/mark-previous-like-this)
                   ("C-n" . mc/mark-next-like-this))))
     (prog1 'multiple-cursors
       (unless (fboundp 'mc/mark-previous-like-this) (autoload #'mc/mark-previous-like-this "multiple-cursors" nil t))
       (unless (fboundp 'mc/mark-next-like-this) (autoload #'mc/mark-next-like-this "multiple-cursors" nil t))
       (declare-function mc/mark-previous-like-this "multiple-cursors")
       (declare-function mc/mark-next-like-this "multiple-cursors")
       (smartrep-define-key global-map "C-t"
                            '(("C-p" . mc/mark-previous-like-this)
                              ("C-n" . mc/mark-next-like-this)))))

    ((leaf multiple-cursors
       :smartrep (global-map
                  "C-t"
                  (("C-p" . 'mc/mark-previous-like-this)
                   ("C-n" . 'mc/mark-next-like-this))))
     (prog1 'multiple-cursors
       (unless (fboundp 'mc/mark-previous-like-this) (autoload #'mc/mark-previous-like-this "multiple-cursors" nil t))
       (unless (fboundp 'mc/mark-next-like-this) (autoload #'mc/mark-next-like-this "multiple-cursors" nil t))
       (declare-function mc/mark-previous-like-this "multiple-cursors")
       (declare-function mc/mark-next-like-this "multiple-cursors")
       (smartrep-define-key global-map "C-t"
                            '(("C-p" quote mc/mark-previous-like-this)
                              ("C-n" quote mc/mark-next-like-this)))))

    ((leaf multiple-cursors
       :smartrep (global-map
                  "C-t"
                  '(("C-p" . 'mc/mark-previous-like-this)
                    ("C-n" . 'mc/mark-next-like-this))))
     (prog1 'multiple-cursors
       (unless (fboundp 'mc/mark-previous-like-this) (autoload #'mc/mark-previous-like-this "multiple-cursors" nil t))
       (unless (fboundp 'mc/mark-next-like-this) (autoload #'mc/mark-next-like-this "multiple-cursors" nil t))
       (declare-function mc/mark-previous-like-this "multiple-cursors")
       (declare-function mc/mark-next-like-this "multiple-cursors")
       (smartrep-define-key global-map "C-t"
                            '(("C-p" quote mc/mark-previous-like-this)
                              ("C-n" quote mc/mark-next-like-this)))))

    ((leaf org
       :smartrep (org-mode-map
                  "C-c"
                  (("C-n" . (outline-next-visible-heading 1))
                   ("C-p" . (outline-previous-visible-heading 1)))))
     (prog1 'org
       (smartrep-define-key org-mode-map "C-c"
                            '(("C-n" outline-next-visible-heading 1)
                              ("C-p" outline-previous-visible-heading 1)))))

    ((leaf org
       :smartrep ((org-mode-map
                   "C-c"
                   (("C-n" . (outline-next-visible-heading 1))
                    ("C-p" . (outline-previous-visible-heading 1))))
                  ("s-c"
                   (("M-n" . (outline-next-visible-heading 1))
                    ("M-p" . (outline-previous-visible-heading 1))))))
     (prog1 'org
       (smartrep-define-key org-mode-map "C-c"
                            '(("C-n" outline-next-visible-heading 1)
                              ("C-p" outline-previous-visible-heading 1)))
       (smartrep-define-key global-map "s-c"
                            '(("M-n" outline-next-visible-heading 1)
                              ("M-p" outline-previous-visible-heading 1)))))))

(cort-deftest-with-macroexpand leaf/smartrep*
  '(((leaf multiple-cursors
       :smartrep* ("C-t"
                   (("C-p" . mc/mark-previous-like-this)
                    ("C-n" . mc/mark-next-like-this)
                    ("u"   . mc/unmark-next-like-this)
                    ("U"   . mc/unmark-previous-like-this)
                    ("s"   . mc/skip-to-next-like-this)
                    ("S"   . mc/skip-to-previous-like-this)
                    ("*"   . mc/mark-all-like-this))))
     (prog1 'multiple-cursors
       (unless (fboundp 'mc/mark-previous-like-this) (autoload #'mc/mark-previous-like-this "multiple-cursors" nil t))
       (unless (fboundp 'mc/mark-next-like-this) (autoload #'mc/mark-next-like-this "multiple-cursors" nil t))
       (unless (fboundp 'mc/unmark-next-like-this) (autoload #'mc/unmark-next-like-this "multiple-cursors" nil t))
       (unless (fboundp 'mc/unmark-previous-like-this) (autoload #'mc/unmark-previous-like-this "multiple-cursors" nil t))
       (unless (fboundp 'mc/skip-to-next-like-this) (autoload #'mc/skip-to-next-like-this "multiple-cursors" nil t))
       (unless (fboundp 'mc/skip-to-previous-like-this) (autoload #'mc/skip-to-previous-like-this "multiple-cursors" nil t))
       (unless (fboundp 'mc/mark-all-like-this) (autoload #'mc/mark-all-like-this "multiple-cursors" nil t))
       (declare-function mc/mark-previous-like-this "multiple-cursors")
       (declare-function mc/mark-next-like-this "multiple-cursors")
       (declare-function mc/unmark-next-like-this "multiple-cursors")
       (declare-function mc/unmark-previous-like-this "multiple-cursors")
       (declare-function mc/skip-to-next-like-this "multiple-cursors")
       (declare-function mc/skip-to-previous-like-this "multiple-cursors")
       (declare-function mc/mark-all-like-this "multiple-cursors")
       (smartrep-define-key leaf-key-override-global-map "C-t"
                            '(("C-p" . mc/mark-previous-like-this)
                              ("C-n" . mc/mark-next-like-this)
                              ("u" . mc/unmark-next-like-this)
                              ("U" . mc/unmark-previous-like-this)
                              ("s" . mc/skip-to-next-like-this)
                              ("S" . mc/skip-to-previous-like-this)
                              ("*" . mc/mark-all-like-this)))))

    ((leaf org
       :smartrep* ((org-mode-map
                    "C-c"
                    (("C-n" . (outline-next-visible-heading 1))
                     ("C-p" . (outline-previous-visible-heading 1))))
                   ("s-c"
                    (("M-n" . (outline-next-visible-heading 1))
                     ("M-p" . (outline-previous-visible-heading 1))))))
     (prog1 'org
       (smartrep-define-key org-mode-map "C-c"
                            '(("C-n" outline-next-visible-heading 1)
                              ("C-p" outline-previous-visible-heading 1)))
       (smartrep-define-key leaf-key-override-global-map "s-c"
                            '(("M-n" outline-next-visible-heading 1)
                              ("M-p" outline-previous-visible-heading 1)))))))

(cort-deftest-with-macroexpand leaf/hydra
  '(((leaf face-remap
       :hydra (hydra-zoom
               (global-map "<f2>")
               "zoom"
               ("g" text-scale-increase "in")
               ("l" text-scale-decrease "out")))
     (prog1 'face-remap
       (unless (fboundp 'text-scale-increase) (autoload #'text-scale-increase "face-remap" nil t))
       (unless (fboundp 'text-scale-decrease) (autoload #'text-scale-decrease "face-remap" nil t))
       (declare-function text-scale-increase "face-remap")
       (declare-function text-scale-decrease "face-remap")
       (defhydra hydra-zoom
         (global-map "<f2>")
         "zoom"
         ("g" text-scale-increase "in")
         ("l" text-scale-decrease "out"))))

    ((leaf yasnippet
       :bind (:yas-minor-mode-map
              ("<f3>" . hydra-yas-primary/body)
              ("<f2>" . hydra-yas/body))
       :hydra ((hydra-yas-primary
                (:hint nil)
                "yas-primary"
                ("i" yas-insert-snippet)
                ("n" yas-new-snippet)
                ("v" yas-visit-snippet-file))
               (hydra-yas
                (:color blue :hint nil)
                "
              ^YASnippets^
--------------------------------------------
  Modes:    Load/Visit:    Actions:

 _g_lobal  _d_irectory    _i_nsert
 _m_inor   _f_ile         _t_ryout
 _e_xtra   _l_ist         _n_ew
         _a_ll
"
                ("d" yas-load-directory)
                ("e" yas-activate-extra-mode)
                ("i" yas-insert-snippet)
                ("f" yas-visit-snippet-file :color blue)
                ("n" yas-new-snippet)
                ("t" yas-tryout-snippet)
                ("l" yas-describe-tables)
                ("g" yas/global-mode)
                ("m" yas/minor-mode)
                ("a" yas-reload-all))))
     (prog1 'yasnippet
       (unless (fboundp 'yas-insert-snippet) (autoload #'yas-insert-snippet "yasnippet" nil t))
       (unless (fboundp 'yas-new-snippet) (autoload #'yas-new-snippet "yasnippet" nil t))
       (unless (fboundp 'yas-visit-snippet-file) (autoload #'yas-visit-snippet-file "yasnippet" nil t))
       (unless (fboundp 'yas-load-directory) (autoload #'yas-load-directory "yasnippet" nil t))
       (unless (fboundp 'yas-activate-extra-mode) (autoload #'yas-activate-extra-mode "yasnippet" nil t))
       (unless (fboundp 'yas-tryout-snippet) (autoload #'yas-tryout-snippet "yasnippet" nil t))
       (unless (fboundp 'yas-describe-tables) (autoload #'yas-describe-tables "yasnippet" nil t))
       (unless (fboundp 'yas/global-mode) (autoload #'yas/global-mode "yasnippet" nil t))
       (unless (fboundp 'yas/minor-mode) (autoload #'yas/minor-mode "yasnippet" nil t))
       (unless (fboundp 'yas-reload-all) (autoload #'yas-reload-all "yasnippet" nil t))
       (unless (fboundp 'hydra-yas-primary/body) (autoload #'hydra-yas-primary/body "yasnippet" nil t))
       (unless (fboundp 'hydra-yas/body) (autoload #'hydra-yas/body "yasnippet" nil t))
       (declare-function yas-insert-snippet "yasnippet")
       (declare-function yas-new-snippet "yasnippet")
       (declare-function yas-visit-snippet-file "yasnippet")
       (declare-function yas-load-directory "yasnippet")
       (declare-function yas-activate-extra-mode "yasnippet")
       (declare-function yas-tryout-snippet "yasnippet")
       (declare-function yas-describe-tables "yasnippet")
       (declare-function yas/global-mode "yasnippet")
       (declare-function yas/minor-mode "yasnippet")
       (declare-function yas-reload-all "yasnippet")
       (declare-function hydra-yas-primary/body "yasnippet")
       (declare-function hydra-yas/body "yasnippet")
       (defvar yas-minor-mode-map)
       (leaf-keys
        ((yas-minor-mode-map :package yasnippet
                             ("<f3>" . hydra-yas-primary/body)
                             ("<f2>" . hydra-yas/body))))
       (defhydra hydra-yas-primary
         (:hint nil)
         "yas-primary"
         ("i" yas-insert-snippet)
         ("n" yas-new-snippet)
         ("v" yas-visit-snippet-file))
       (defhydra hydra-yas
         (:color blue :hint nil)
         "
              ^YASnippets^
--------------------------------------------
  Modes:    Load/Visit:    Actions:

 _g_lobal  _d_irectory    _i_nsert
 _m_inor   _f_ile         _t_ryout
 _e_xtra   _l_ist         _n_ew
         _a_ll
"
         ("d" yas-load-directory)
         ("e" yas-activate-extra-mode)
         ("i" yas-insert-snippet)
         ("f" yas-visit-snippet-file :color blue)
         ("n" yas-new-snippet)
         ("t" yas-tryout-snippet)
         ("l" yas-describe-tables)
         ("g" yas/global-mode)
         ("m" yas/minor-mode)
         ("a" yas-reload-all))))))

(cort-deftest-with-macroexpand leaf/mode-hydra
  '(
    ;; assume leaf--name as major-mode and no body
    ((leaf go-mode
       :ensure t
       :mode "\\.go\\'"
       :mode-hydra
       ("Doc"
        (("d" godoc-at-point "doc at point"))
        "Imports"
        (("ia" go-import-add "add")
         ("ir" go-remove-unused-imports "cleanup"))))

     (prog1 'go-mode
       (unless (fboundp 'godoc-at-point) (autoload #'godoc-at-point "go-mode" nil t))
       (unless (fboundp 'go-import-add) (autoload #'go-import-add "go-mode" nil t))
       (unless (fboundp 'go-remove-unused-imports) (autoload #'go-remove-unused-imports "go-mode" nil t))
       (unless (fboundp 'go-mode) (autoload #'go-mode "go-mode" nil t))
       (declare-function godoc-at-point "go-mode")
       (declare-function go-import-add "go-mode")
       (declare-function go-remove-unused-imports "go-mode")
       (declare-function go-mode "go-mode")
       (leaf-handler-package go-mode go-mode nil)
       (add-to-list 'auto-mode-alist '("\\.go\\'" . go-mode))
       (major-mode-hydra-define+ go-mode nil
	 ("Doc"
	  (("d" godoc-at-point "doc at point"))
	  "Imports"
	  (("ia" go-import-add "add")
	   ("ir" go-remove-unused-imports "cleanup"))))))

    ;; assume leaf--name as major-mode and spesific body
    ((leaf go-mode
       :ensure t
       :mode "\\.go\\'"
       :mode-hydra
       ((:title "Go Commands")
        ("Doc"
         (("d" godoc-at-point "doc at point"))
         "Imports"
         (("ia" go-import-add "add")
          ("ir" go-remove-unused-imports "cleanup")))))

     (prog1 'go-mode
       (unless (fboundp 'godoc-at-point) (autoload #'godoc-at-point "go-mode" nil t))
       (unless (fboundp 'go-import-add) (autoload #'go-import-add "go-mode" nil t))
       (unless (fboundp 'go-remove-unused-imports) (autoload #'go-remove-unused-imports "go-mode" nil t))
       (unless (fboundp 'go-mode) (autoload #'go-mode "go-mode" nil t))
       (declare-function godoc-at-point "go-mode")
       (declare-function go-import-add "go-mode")
       (declare-function go-remove-unused-imports "go-mode")
       (declare-function go-mode "go-mode")
       (leaf-handler-package go-mode go-mode nil)
       (add-to-list 'auto-mode-alist '("\\.go\\'" . go-mode))
       (major-mode-hydra-define+ go-mode
	 (:title "Go Commands")
	 ("Doc"
	  (("d" godoc-at-point "doc at point"))
	  "Imports"
	  (("ia" go-import-add "add")
	   ("ir" go-remove-unused-imports "cleanup"))))))

    ;; specify major-mode and body
    ((leaf go-mode
       :ensure t
       :mode "\\.go\\'"
       :mode-hydra
       (go-mode
        (:title "Go Commands")
        ("Doc"
         (("d" godoc-at-point "doc at point"))
         "Imports"
         (("ia" go-import-add "add")
          ("ir" go-remove-unused-imports "cleanup")))))

     (prog1 'go-mode
       (unless (fboundp 'godoc-at-point) (autoload #'godoc-at-point "go-mode" nil t))
       (unless (fboundp 'go-import-add) (autoload #'go-import-add "go-mode" nil t))
       (unless (fboundp 'go-remove-unused-imports) (autoload #'go-remove-unused-imports "go-mode" nil t))
       (unless (fboundp 'go-mode) (autoload #'go-mode "go-mode" nil t))
       (declare-function godoc-at-point "go-mode")
       (declare-function go-import-add "go-mode")
       (declare-function go-remove-unused-imports "go-mode")
       (declare-function go-mode "go-mode")
       (leaf-handler-package go-mode go-mode nil)
       (add-to-list 'auto-mode-alist '("\\.go\\'" . go-mode))
       (major-mode-hydra-define+ go-mode
	 (:title "Go Commands")
	 ("Doc"
	  (("d" godoc-at-point "doc at point"))
	  "Imports"
	  (("ia" go-import-add "add")
	   ("ir" go-remove-unused-imports "cleanup"))))))

    ;; define two or more :mode-hydra at once
    ((leaf elisp-mode
       :mode-hydra
       (emacs-lisp-mode
        (:title "Emacs-lisp Commands")
        ("Eval"
         (("b" eval-buffer "buffer")
          ("e" eval-defun "defun")
          ("r" eval-region "region"))))

       (lisp-interaction-mode
        (:title "Lisp interaction Commands")
        ("Eval"
         (("t" eval-print-last-sexp "this")))))

     (prog1 'elisp-mode
       (unless (fboundp 'eval-buffer) (autoload #'eval-buffer "elisp-mode" nil t))
       (unless (fboundp 'eval-defun) (autoload #'eval-defun "elisp-mode" nil t))
       (unless (fboundp 'eval-region) (autoload #'eval-region "elisp-mode" nil t))
       (unless (fboundp 'eval-print-last-sexp) (autoload #'eval-print-last-sexp "elisp-mode" nil t))
       (declare-function eval-buffer "elisp-mode")
       (declare-function eval-defun "elisp-mode")
       (declare-function eval-region "elisp-mode")
       (declare-function eval-print-last-sexp "elisp-mode")
       (major-mode-hydra-define+ emacs-lisp-mode
	 (:title "Emacs-lisp Commands")
	 ("Eval"
	  (("b" eval-buffer "buffer")
	   ("e" eval-defun "defun")
	   ("r" eval-region "region"))))
       (major-mode-hydra-define+ lisp-interaction-mode
	 (:title "Lisp interaction Commands")
	 ("Eval"
	  (("t" eval-print-last-sexp "this"))))))))

(cort-deftest-with-macroexpand leaf/pretty-hydra
  '(
    ;; assume leaf--name as major-mode and no body
    ((leaf go-mode
       :ensure t
       :mode "\\.go\\'"
       :pretty-hydra
       ("Doc"
        (("d" godoc-at-point "doc at point"))
        "Imports"
        (("ia" go-import-add "add")
         ("ir" go-remove-unused-imports "cleanup"))))

     (prog1 'go-mode
       (unless (fboundp 'godoc-at-point) (autoload #'godoc-at-point "go-mode" nil t))
       (unless (fboundp 'go-import-add) (autoload #'go-import-add "go-mode" nil t))
       (unless (fboundp 'go-remove-unused-imports) (autoload #'go-remove-unused-imports "go-mode" nil t))
       (unless (fboundp 'go-mode) (autoload #'go-mode "go-mode" nil t))
       (declare-function godoc-at-point "go-mode")
       (declare-function go-import-add "go-mode")
       (declare-function go-remove-unused-imports "go-mode")
       (declare-function go-mode "go-mode")
       (leaf-handler-package go-mode go-mode nil)
       (add-to-list 'auto-mode-alist '("\\.go\\'" . go-mode))
       (pretty-hydra-define+ go-mode nil
	 ("Doc"
	  (("d" godoc-at-point "doc at point"))
	  "Imports"
	  (("ia" go-import-add "add")
	   ("ir" go-remove-unused-imports "cleanup"))))))

    ;; assume leaf--name as major-mode and spesific body
    ((leaf go-mode
       :ensure t
       :mode "\\.go\\'"
       :pretty-hydra
       ((:title "Go Commands")
        ("Doc"
         (("d" godoc-at-point "doc at point"))
         "Imports"
         (("ia" go-import-add "add")
          ("ir" go-remove-unused-imports "cleanup")))))

     (prog1 'go-mode
       (unless (fboundp 'godoc-at-point) (autoload #'godoc-at-point "go-mode" nil t))
       (unless (fboundp 'go-import-add) (autoload #'go-import-add "go-mode" nil t))
       (unless (fboundp 'go-remove-unused-imports) (autoload #'go-remove-unused-imports "go-mode" nil t))
       (unless (fboundp 'go-mode) (autoload #'go-mode "go-mode" nil t))
       (declare-function godoc-at-point "go-mode")
       (declare-function go-import-add "go-mode")
       (declare-function go-remove-unused-imports "go-mode")
       (declare-function go-mode "go-mode")
       (leaf-handler-package go-mode go-mode nil)
       (add-to-list 'auto-mode-alist '("\\.go\\'" . go-mode))
       (pretty-hydra-define+ go-mode
	 (:title "Go Commands")
	 ("Doc"
	  (("d" godoc-at-point "doc at point"))
	  "Imports"
	  (("ia" go-import-add "add")
	   ("ir" go-remove-unused-imports "cleanup"))))))

    ;; specify major-mode and body
    ((leaf go-mode
       :ensure t
       :mode "\\.go\\'"
       :pretty-hydra
       (go-mode
        (:title "Go Commands")
        ("Doc"
         (("d" godoc-at-point "doc at point"))
         "Imports"
         (("ia" go-import-add "add")
          ("ir" go-remove-unused-imports "cleanup")))))

     (prog1 'go-mode
       (unless (fboundp 'godoc-at-point) (autoload #'godoc-at-point "go-mode" nil t))
       (unless (fboundp 'go-import-add) (autoload #'go-import-add "go-mode" nil t))
       (unless (fboundp 'go-remove-unused-imports) (autoload #'go-remove-unused-imports "go-mode" nil t))
       (unless (fboundp 'go-mode) (autoload #'go-mode "go-mode" nil t))
       (declare-function godoc-at-point "go-mode")
       (declare-function go-import-add "go-mode")
       (declare-function go-remove-unused-imports "go-mode")
       (declare-function go-mode "go-mode")
       (leaf-handler-package go-mode go-mode nil)
       (add-to-list 'auto-mode-alist '("\\.go\\'" . go-mode))
       (pretty-hydra-define+ go-mode
	 (:title "Go Commands")
	 ("Doc"
	  (("d" godoc-at-point "doc at point"))
	  "Imports"
	  (("ia" go-import-add "add")
	   ("ir" go-remove-unused-imports "cleanup"))))))

    ;; define two or more :pretty-hydra at once
    ((leaf elisp-mode
       :pretty-hydra
       (emacs-lisp-mode
        (:title "Emacs-lisp Commands")
        ("Eval"
         (("b" eval-buffer "buffer")
          ("e" eval-defun "defun")
          ("r" eval-region "region"))))

       (lisp-interaction-mode
        (:title "Lisp interaction Commands")
        ("Eval"
         (("t" eval-print-last-sexp "this")))))

     (prog1 'elisp-mode
       (unless (fboundp 'eval-buffer) (autoload #'eval-buffer "elisp-mode" nil t))
       (unless (fboundp 'eval-defun) (autoload #'eval-defun "elisp-mode" nil t))
       (unless (fboundp 'eval-region) (autoload #'eval-region "elisp-mode" nil t))
       (unless (fboundp 'eval-print-last-sexp) (autoload #'eval-print-last-sexp "elisp-mode" nil t))
       (declare-function eval-buffer "elisp-mode")
       (declare-function eval-defun "elisp-mode")
       (declare-function eval-region "elisp-mode")
       (declare-function eval-print-last-sexp "elisp-mode")
       (pretty-hydra-define+ emacs-lisp-mode
	 (:title "Emacs-lisp Commands")
	 ("Eval"
	  (("b" eval-buffer "buffer")
	   ("e" eval-defun "defun")
	   ("r" eval-region "region"))))
       (pretty-hydra-define+ lisp-interaction-mode
	 (:title "Lisp interaction Commands")
	 ("Eval"
	  (("t" eval-print-last-sexp "this"))))))))

(cort-deftest-with-macroexpand leaf/transient
  '(((leaf dired-git
       :transient
       (transient-dwim-dired-mode--git
        ()
        "Transient-dwim for `dired-mode--git'."
        [["Worktree"
          ("c" "Commit" dired-git-commit)
          ("S" "Stage" dired-git-stage)
          ("U" "Unstage" dired-git-unstage)
          ("zz" "Stash" dired-git-stash)
          ("zp" "Stash pop" dired-git-stash-pop)
          ("X" "Reset --hard" dired-git-reset-hard)]
         ["Branch"
          ("b" "Branch" dired-git-branch)
          ("t" "Tag" dired-git-tag)
          ("f" "Fetch" dired-git-fetch)
          ("F" "Pull" dired-git-pull)
          ("m" "Merge" dired-git-merge)
          ("P" "Push" dired-git-push)
          ("!" "Run" dired-git-run)]]))

     (prog1 'dired-git
       (transient-define-prefix transient-dwim-dired-mode--git ()
         "Transient-dwim for `dired-mode--git'."
         [["Worktree"
           ("c" "Commit" dired-git-commit)
           ("S" "Stage" dired-git-stage)
           ("U" "Unstage" dired-git-unstage)
           ("zz" "Stash" dired-git-stash)
           ("zp" "Stash pop" dired-git-stash-pop)
           ("X" "Reset --hard" dired-git-reset-hard)]
          ["Branch"
           ("b" "Branch" dired-git-branch)
           ("t" "Tag" dired-git-tag)
           ("f" "Fetch" dired-git-fetch)
           ("F" "Pull" dired-git-pull)
           ("m" "Merge" dired-git-merge)
           ("P" "Push" dired-git-push)
           ("!" "Run" dired-git-run)]])))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  Support leaf macros
;;

(cort-deftest-with-macroexpand leaf/leaf-key-chord
  '(((leaf-key-chord "jj" 'undo 'c-mode-map)
     (let ((binding (leaf-key [key-chord 106 106] 'undo 'c-mode-map)))
       (when binding
         (when (fboundp 'key-chord-register-keys)
           (key-chord-register-keys 106 106)))
       binding))

    ((leaf-key-chord "jk" 'undo 'c-mode-map)
     (let ((binding (progn
                      (leaf-key [key-chord 106 107] 'undo 'c-mode-map)
                      (leaf-key [key-chord 107 106] 'undo 'c-mode-map))))
       (when binding
         (when (fboundp 'key-chord-register-keys)
           (key-chord-register-keys 106 107)))
       binding))

    ((leaf-key-chord "jj" 'undo)
     (let ((binding (leaf-key [key-chord 106 106] 'undo nil)))
       (when binding
         (when (fboundp 'key-chord-register-keys)
           (key-chord-register-keys 106 106)))
       binding))

    ((leaf-key-chord "jk" 'undo)
     (let ((binding (progn
                      (leaf-key [key-chord 106 107] 'undo nil)
                      (leaf-key [key-chord 107 106] 'undo nil))))
       (when binding
         (when (fboundp 'key-chord-register-keys)
           (key-chord-register-keys 106 107)))
       binding))

    ((leaf-key-chord [106 107] 'undo)
     (let ((binding (progn
                      (leaf-key [key-chord 106 107] 'undo nil)
                      (leaf-key [key-chord 107 106] 'undo nil))))
       (when binding
         (when (fboundp 'key-chord-register-keys)
           (key-chord-register-keys 106 107)))
       binding))))

(cort-deftest leaf/chord-validation
  '((:equal
     (mapcar (lambda (form)
               (condition-case err
                   (progn (macroexpand-1 form) nil)
                 (error
                  (string-match-p "^A key chord must contain exactly two byte values:"
                                  (error-message-string err)))))
             '((leaf-key-chord "a" #'ignore)
               (leaf-key-chord [97 256] #'ignore)
               (leaf example :chord ("abc" . ignore))
               (leaf example :chord* (:example-map ("ab" . ignore) ("c" . ignore)))))
     '(0 0 0 0))))

(cort-deftest leaf/chord-input
  '((:equal
     (when (featurep 'key-chord)
       (let ((leaf-keywords-test-map (make-sparse-keymap))
             (leaf-key-bindlist nil)
             (key-chord-keys-in-use (make-vector 256 nil))
             (key-chord-use-key-tracking t)
             (key-chord-typing-detection nil)
             (key-chord-last-unmatched nil))
         (with-temp-buffer
           (use-local-map leaf-keywords-test-map)
           (eval '(leaf example
                    :chord (:leaf-keywords-test-map :package leaf-keywords ("jk" . ignore))))
           (cl-letf (((symbol-function 'read-event) (lambda (&rest _) ?k)))
             (key-chord-input-method ?j)))))
     (and (featurep 'key-chord) '(key-chord ?j ?k)))))

(cort-deftest-with-macroexpand leaf/leaf-key-chord*
  '(((leaf-key-chord* "jj" 'undo)
     (leaf-key-chord "jj" 'undo 'leaf-key-override-global-map))

    ((leaf-key-chord* "jk" 'undo)
     (leaf-key-chord "jk" 'undo 'leaf-key-override-global-map))))

(cort-deftest-with-macroexpand leaf/leaf-key-chords
  '(((leaf-key-chords ("jk" . undo))
     (leaf-key-chord "jk" #'undo))

    ((leaf-key-chords (("jk" . undo)
                       ("fi" . find-file)))
     (progn
       (leaf-key-chord "jk" #'undo)
       (leaf-key-chord "fi" #'find-file)))

    ((leaf-key-chords (:c-mode-map ("jk" . undo)))
     (progn
       (leaf-key-chord "jk" #'undo 'c-mode-map)))

    ((leaf-key-chords (:c-mode-map (("jk" . undo)
                                    ("fi" . find-file))))
     (progn
       (leaf-key-chord "jk" #'undo 'c-mode-map)
       (leaf-key-chord "fi" #'find-file 'c-mode-map)))))

(cort-deftest-with-macroexpand leaf/leaf-key-chords*
  '(((leaf-key-chords* ("jk" . undo))
     (leaf-key-chords (:leaf-key-override-global-map
                       ("jk" . undo))))

    ((leaf-key-chords* (("jk" . undo)
                        ("fi" . find-file)))
     (leaf-key-chords (:leaf-key-override-global-map
                       ("jk" . undo)
                       ("fi" . find-file))))))

(defvar leaf-keywords-test-map)
(defvar leaf-keywords-test-mode-hook)
(defvar leaf-keywords-test-other-mode-hook)
(defvar leaf-keywords-test-events)

(cort-deftest leaf/chord-expansion-edge-cases
  '((:equal
     (macroexpand-1
      '(leaf-key-chords (:leaf-keywords-test-map ([106 107] . #'ignore)) example))
     ''(((:leaf-keywords-test-map :package example ([106 107] function ignore)))
        (ignore)))
    (:equal
     (macroexpand-1 '(leaf example :chord nil :chord* nil :config (ignore)))
     '(prog1 'example (ignore)))
    (:equal
     (macroexpand-1
      '(leaf example :chord ("jk" . (lambda () (interactive) :inline))))
     '(prog1 'example
        (leaf-key-chords (("jk" . (lambda () (interactive) :inline))))))))

(cort-deftest leaf/chord-keymap-runtime
  '((:equal
     '(t :first :first :local :last ignore nil nil nil)
     (let ((leaf-key-override-global-map (make-sparse-keymap))
           (leaf-keywords-test-map (make-sparse-keymap))
           (leaf-key-bindlist nil))
       (eval '(leaf leaf-keywords-test
                :chord* ((("jk" . (lambda () (interactive) :first)))
                         (:leaf-keywords-test-map :package nil
                          (("ui" . #'ignore))
                          (([110 109] . (lambda () (interactive) :local))))
                         ("lm" . (lambda () (interactive) :last)))))
       (let ((first (lookup-key leaf-key-override-global-map [key-chord ?j ?k]))
             (reverse (lookup-key leaf-key-override-global-map [key-chord ?k ?j]))
             (local (lookup-key leaf-keywords-test-map [key-chord ?m ?n]))
             (last (lookup-key leaf-key-override-global-map [key-chord ?l ?m])))
         (eval '(leaf leaf-keywords-test
                  :chord* ("jk" . nil)))
         (list (commandp first) (funcall first) (funcall reverse)
               (funcall local) (funcall last)
               (lookup-key leaf-keywords-test-map [key-chord ?u ?i])
               (commandp (lookup-key leaf-key-override-global-map [key-chord ?j ?k]))
               (commandp (lookup-key leaf-key-override-global-map [key-chord ?k ?j]))
               (commandp (lookup-key leaf-key-override-global-map [key-chord ?u ?i]))))))
    (:equal
     '(nil nil ignore ignore)
     (let ((features (copy-sequence features))
           (after-load-alist nil)
           (load-file-name nil)
           (leaf-keywords-test-map (make-sparse-keymap))
           (leaf-key-bindlist nil))
       (eval '(leaf leaf-keywords-test-owner
                :chord (:leaf-keywords-test-map ("ab" . ignore))
                :chord (:leaf-keywords-test-map
                        :package (leaf-keywords-test-a leaf-keywords-test-b)
                        ("cd" . ignore))))
       (let ((before (commandp (lookup-key leaf-keywords-test-map [key-chord ?a ?b]))))
         (provide 'leaf-keywords-test-owner)
         (provide 'leaf-keywords-test-b)
         (let ((partial (commandp (lookup-key leaf-keywords-test-map [key-chord ?c ?d]))))
           (provide 'leaf-keywords-test-a)
           (list before partial
                 (lookup-key leaf-keywords-test-map [key-chord ?a ?b])
                 (lookup-key leaf-keywords-test-map [key-chord ?d ?c]))))))
    (:equal
     '((?j ?k) (?l ?l))
     (let ((leaf-keywords-test-map (make-sparse-keymap))
           (leaf-key-bindlist nil)
           registered)
       (cl-letf (((symbol-function 'key-chord-register-keys)
                  (lambda (key1 key2) (push (list key1 key2) registered))))
         (eval '(leaf leaf-keywords-test
                  :chord (:leaf-keywords-test-map :package nil
                          ("jk" . ignore) ("ll" . ignore) ("jk" . nil)))))
       (nreverse registered)))))

(cort-deftest leaf/repeated-mode-hook
  '((:equal
     '(1 (:first :shared :last) (:shared))
     (let ((leaf-keywords-test-mode-hook nil)
           (leaf-keywords-test-other-mode-hook nil)
           (leaf-keywords-test-events nil))
       (unwind-protect
           (progn
             (eval '(leaf leaf-keywords-test
                      :mode-hook
                      (push :first leaf-keywords-test-events)
                      (leaf-keywords-test-mode-hook leaf-keywords-test-other-mode-hook
                       . ((push :shared leaf-keywords-test-events)))
                      :mode-hook
                      (push :last leaf-keywords-test-events)))
             (run-hooks 'leaf-keywords-test-mode-hook)
             (let ((default (reverse leaf-keywords-test-events)))
               (setq leaf-keywords-test-events nil)
               (run-hooks 'leaf-keywords-test-other-mode-hook)
               (list (length leaf-keywords-test-mode-hook)
                     default leaf-keywords-test-events)))
         (fmakunbound 'leaf-keywords-mode-hook--leaf-keywords-test--leaf-keywords-test-mode-hook)
         (fmakunbound 'leaf-keywords-mode-hook--leaf-keywords-test--leaf-keywords-test-other-mode-hook))))))

(cort-deftest leaf/mode-hook-docstring-and-byte-compile
  '((:equal
     t
     (let* ((long-name (intern (make-string 68 ?a)))
            (long-hook (intern (concat (make-string 69 ?b) "-hook")))
            (doc (leaf-keywords--mode-hook-docstring long-name long-hook)))
       (cl-every (lambda (line) (<= (length line) 80))
                 (split-string doc "\n"))))
    (:equal
     '(t t (:protected :unprotected))
     (progn
       (require 'bytecomp)
       (let* ((tmp (make-temp-file "leaf-keywords-mode-hook-" nil ".el"))
              (elc (byte-compile-dest-file tmp))
              (leaf-keywords-test-mode-hook nil)
              (leaf-keywords-test-other-mode-hook nil)
              (leaf-keywords-test-events nil)
              (fn-protected 'leaf-keywords-mode-hook--package--leaf-keywords-test-mode-hook)
              (fn-unprotected 'leaf-keywords-mode-hook--package--leaf-keywords-test-other-mode-hook))
         (unwind-protect
             (progn
               (with-temp-file tmp
                 (insert ";;; leaf-keywords-mode-hook-test.el --- test -*- lexical-binding: t; -*-\n"
                         "(defvar leaf-keywords-test-mode-hook nil)\n"
                         "(defvar leaf-keywords-test-other-mode-hook nil)\n"
                         "(defvar leaf-keywords-test-events nil)\n"
                         "(leaf package\n"
                         "  :leaf-protect t\n"
                         "  :mode-hook\n"
                         "  (leaf-keywords-test-mode-hook . ((push :protected leaf-keywords-test-events))))\n"
                         "(leaf package\n"
                         "  :leaf-protect nil\n"
                         "  :mode-hook\n"
                         "  (leaf-keywords-test-other-mode-hook . ((push :unprotected leaf-keywords-test-events))))\n"))
               (let ((byte-compile-error-on-warn t)
                     (byte-compile-warnings t)
                     (leaf-expand-leaf-protect t))
                 (let ((compiled (byte-compile-file tmp)))
                   (load elc nil t)
                   (run-hooks 'leaf-keywords-test-mode-hook)
                   (run-hooks 'leaf-keywords-test-other-mode-hook)
                   (list (and compiled t)
                         (and (byte-code-function-p (symbol-function fn-protected))
                              (byte-code-function-p (symbol-function fn-unprotected))
                              (cl-every (lambda (line) (<= (length line) 80))
                                        (split-string (documentation fn-protected t) "\n"))
                              t)
                         (nreverse leaf-keywords-test-events)))))
           (when (fboundp fn-protected) (fmakunbound fn-protected))
           (when (fboundp fn-unprotected) (fmakunbound fn-unprotected))
           (when (file-exists-p tmp) (delete-file tmp))
           (when (file-exists-p elc) (delete-file elc))))))))

;; (provide 'leaf-keywords-tests)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; leaf-keywords-tests.el ends here
