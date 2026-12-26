;;; leaf-keywords.el --- Additional leaf.el keywords for external packages       -*- lexical-binding: t; -*-

;; Copyright (C) 2018-2019  Naoya Yamashita <conao3@gmail.com>

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Maintainer: Naoya Yamashita <conao3@gmail.com>
;; Keywords: lisp settings
;; Version: 2.0.8
;; URL: https://github.com/conao3/leaf-keywords.el
;; Package-Requires: ((emacs "24.4") (leaf "4.5.5"))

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

;; leaf-keywords.el provides additional keywords for leaf.el
;; This package defines keywords that are dependent on an external package.
;;
;; More information is [[https://github.com/conao3/leaf-keywords.el][here]]


;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'leaf)

(defgroup leaf-keywords nil
  "Additional keywords for `leaf'."
  :group 'lisp)

;;; custom variable setters

(defvar leaf-keywords-init-frg nil)

(defun leaf-keywords-set-keywords (sym val)
  "Set SYM as VAL and modify `leaf-keywords'."
  (set-default sym val)
  (when leaf-keywords-init-frg
    (leaf-keywords-init)))

(defun leaf-keywords-set-normalize (sym val)
  "Set SYM as VAL and modify `leaf-normalize'."
  (set-default sym val)
  (when leaf-keywords-init-frg
    (leaf-keywords-init)))

;;; Keyword declarations

(defconst leaf-keywords--specs
  '((before-protection)
    (documentation-keywords
     (:comment nil leaf-keywords--expand-comment))
    (before-conditions)
    (after-conditions
     (:feather leaf-keywords--normalize-pairs leaf-keywords--expand-feather
               :package (10 feather))
     (:straight leaf-keywords--normalize-recipes leaf-keywords--expand-straight)
     (:elpaca leaf-keywords--normalize-recipes leaf-keywords--expand-elpaca)
     (:el-get leaf-keywords--normalize-el-get leaf-keywords--expand-el-get
              :package (20 el-get) :autoload ("el-get-bundle" el-get-bundle macro))
     (:ensure-system-package leaf-keywords--normalize-pairs
                             leaf-keywords--expand-system-package
                             :package (30 system-packages)))
    (before-require
     (:hydra leaf-keywords--normalize-hydra leaf-keywords--expand-hydra
             :package (40 hydra))
     (:mode-hydra leaf-keywords--normalize-pretty-hydra leaf-keywords--expand-mode-hydra
                  :package (50 major-mode-hydra))
     (:pretty-hydra leaf-keywords--normalize-pretty-hydra leaf-keywords--expand-pretty-hydra
                    :package (60 pretty-hydra))
     (:transient leaf-keywords--normalize-transient leaf-keywords--expand-transient
                 :autoload ("transient" transient-define-prefix macro))
     (:combo leaf-keywords--normalize-combo leaf-keywords--expand-combo
             :package (70 key-combo))
     (:combo* leaf-keywords--normalize-combo leaf-keywords--expand-combo)
     (:smartrep leaf-keywords--normalize-smartrep leaf-keywords--expand-smartrep
                :package (80 smartrep))
     (:smartrep* leaf-keywords--normalize-smartrep leaf-keywords--expand-smartrep)
     (:chord leaf-keywords--normalize-chord leaf-keywords--expand-chord
             :package (90 key-chord))
     (:chord* leaf-keywords--normalize-chord leaf-keywords--expand-chord)
     (:general leaf-keywords--normalize-general leaf-keywords--expand-general
               :autoload ("general" general-def macro))
     (:mode-hook leaf-keywords--normalize-mode-hook leaf-keywords--expand-mode-hook))
    (after-require
     (:delight leaf-keywords--normalize-delight leaf-keywords--expand-delight
               :package (120 delight))
     (:diminish leaf-keywords--normalize-pairs leaf-keywords--expand-mode-line
                :package (110 diminish))
     (:blackout leaf-keywords--normalize-pairs leaf-keywords--expand-mode-line
                :autoload ("blackout" blackout))
     (:grugru leaf-keywords--normalize-grugru leaf-keywords--expand-grugru
              :package (100 grugru)))
    (after-config))
  "Default keyword definitions grouped by insertion position.
Each entry is (KEY NORMALIZER EXPANDER &rest OPTIONS).  A nil
normalizer leaves normalization to Leaf.  The :autoload option
gives (FILE FUNCTION TYPE) for `autoload'.  The :package option
gives (ORDER FEATURE) to preserve package load order independently
of expansion order.")

(defun leaf-keywords--register-autoload (entry)
  "Register the :autoload option of the keyword definition ENTRY.
A macro is registered only when its library is available, because
expanding a call to an autoloaded macro loads the library."
  (let ((args (plist-get (nthcdr 3 entry) :autoload)))
    (when (and args
               (not (fboundp (cadr args)))
               (or (null (nth 2 args)) (locate-library (car args))))
      (autoload (cadr args) (car args) nil nil (nth 2 args)))))

(dolist (slot leaf-keywords--specs)
  (mapc #'leaf-keywords--register-autoload (cdr slot)))

(defun leaf-keywords--default-packages ()
  "Return dependent packages in load order."
  (let (packages)
    (dolist (slot leaf-keywords--specs)
      (dolist (entry (cdr slot))
        (let ((package (plist-get (nthcdr 3 entry) :package)))
          (when package (push package packages)))))
    (mapcar #'cadr (sort packages (lambda (a b) (< (car a) (car b)))))))

(defun leaf-keywords--default-keywords (position)
  "Return default expansion forms for POSITION."
  (cl-mapcan
   (lambda (entry)
     (list (car entry) `(,(nth 2 entry) leaf--key leaf--name leaf--value leaf--body)))
   (cdr (assq position leaf-keywords--specs))))

(defun leaf-keywords--default-normalize ()
  "Return default normalization rules in declaration order."
  (let (rules)
    (dolist (slot leaf-keywords--specs)
      (dolist (entry (cdr slot))
        (when (cadr entry)
          (push `((eq leaf--key ,(car entry))
                  (,(cadr entry) leaf--key leaf--name leaf--value))
                rules))))
    (nreverse rules)))

(defvar leaf-keywords-packages-list
  (leaf-keywords--default-packages)
  "List of dependent packages.")

(defcustom leaf-keywords-before-protection
  (leaf-keywords--default-keywords 'before-protection)
  "Additional `leaf-keywords' before protection.
:disabled <this place> :leaf-protect"
  :set #'leaf-keywords-set-keywords
  :type 'sexp
  :group 'leaf-keywords)

(defcustom leaf-keywords-documentation-keywords
  (leaf-keywords--default-keywords 'documentation-keywords)
  "Additional `leaf-keywords' documentation keywords.
:doc :req :tag <this place> :file :url"
  :set #'leaf-keywords-set-keywords
  :type 'sexp
  :group 'leaf-keywords)

(defcustom leaf-keywords-before-conditions
  (leaf-keywords--default-keywords 'before-conditions)
  "Additional `leaf-keywords' before conditional branching.
:leaf-protect ... :preface <this place> :when :unless :if"
  :set #'leaf-keywords-set-keywords
  :type 'sexp
  :group 'leaf-keywords)

(defcustom leaf-keywords-after-conditions
  (leaf-keywords--default-keywords 'after-conditions)
  "Additional `leaf-keywords' after conditional branching.
:when :unless :if ... :ensure <this place> :after"
  :set #'leaf-keywords-set-keywords
  :type 'sexp
  :group 'leaf-keywords)

(defcustom leaf-keywords-before-require
  (leaf-keywords--default-keywords 'before-require)
  "Additional `leaf-keywords' before wait loading.
:after ... <this place> :require"
  :set #'leaf-keywords-set-keywords
  :type 'sexp
  :group 'leaf-keywords)

(defcustom leaf-keywords-after-require
  (leaf-keywords--default-keywords 'after-require)
  "Additional `leaf-keywords' after require.
:require <this place> :config"
  :set #'leaf-keywords-set-keywords
  :type 'sexp
  :group 'leaf-keywords)

(defcustom leaf-keywords-after-config
  (leaf-keywords--default-keywords 'after-config)
  "Additional `leaf-keywords' after config.
:config <this place> :setq"
  :set #'leaf-keywords-set-keywords
  :type 'sexp
  :group 'leaf-keywords)

(defcustom leaf-keywords-normalize
  (leaf-keywords--default-normalize)
  "Additional `leaf-normalize'."
  :set #'leaf-keywords-set-normalize
  :type 'sexp
  :group 'leaf-keywords)

;;; Normalization

(defun leaf-keywords--normalize-chord (_key name value)
  "Collect chord bindings and commands for NAME from VALUE."
  (leaf-keywords--expand-chords value name))

(defun leaf-keywords--normalize-general (_key _name value)
  "Keep each nonempty argument list in VALUE intact."
  (cl-remove-if-not #'consp value))

(defun leaf-keywords--normalize-pairs (key name value)
  "Normalize VALUE into pairs for KEY, using NAME as the default."
  (mapcar (lambda (elm)
            (cond
             ((leaf-pairp elm)
              (if (eq t (car elm)) `(,name . ,(cdr elm)) elm))
             ((memq key '(:feather :ensure-system-package))
              (if (equal '(t) elm) `(,name . nil) `(,@elm . nil)))
             ((memq key '(:diminish :blackout))
              (let ((elm* (car elm)))
                (cond
                 ((equal t elm*) `(,(leaf-mode-sym name) . nil))
                 ((symbolp elm*) `(,(leaf-mode-sym elm*) . nil))
                 ((stringp elm*) `(,(leaf-mode-sym name) . ,elm*)))))
             (t
              elm)))
          (cl-mapcan
           (lambda (elm) (leaf-normalize-list-in-list elm 'dotlistp))
           value)))

(defun leaf-keywords--normalize-hydra (_key _name value)
  "Collect Hydra definitions and their commands from VALUE."
  (let ((definitions (leaf-keywords--grouped-definitions value))
        commands)
    (dolist (definition definitions)
      (let ((heads (nthcdr (if (stringp (nth 2 definition)) 3 2) definition)))
        (dolist (head heads) (push (cadr head) commands))))
    (list definitions (nreverse commands))))

(defun leaf-keywords--normalize-pretty-hydra (_key name value)
  "Collect grouped Hydra definitions for NAME and commands from VALUE."
  (let (definitions commands)
    (dolist (entry value)
      (let ((definition (cond
                         ((stringp (car-safe entry)) (list name nil entry))
                         ((listp (car-safe entry)) (cons name entry))
                         ((symbolp (car-safe entry)) entry))))
        (when definition
          (push definition definitions)
          (dolist (group (nth 2 definition))
            (when (listp group)
              (dolist (head group)
                (push (when (listp head) (cadr head)) commands)))))))
    (list (nreverse definitions) (nreverse commands))))

(defun leaf-keywords--normalize-transient (_key _name value)
  "Flatten one level of grouped transient definitions in VALUE."
  (leaf-keywords--grouped-definitions value))

(defun leaf-keywords--grouped-definitions (value)
  "Flatten one level of grouped definitions in VALUE."
  (cl-mapcan (lambda (elm)
               (when (consp elm)
                 (if (listp (car elm)) (copy-sequence elm) (list elm))))
             value))

(defun leaf-keywords--normalize-combo (key _name value)
  "Collect bindings and commands from VALUE for the combo variant KEY."
  (let ((map (if (eq key :combo) 'global-map 'leaf-key-override-global-map))
        bindings commands)
    (dolist (entry value)
      (when (listp entry)
        (dolist (group (if (and (listp (car entry)) (listp (caar entry)))
                           entry (list entry)))
          (let ((local-map (and (symbolp (car group)) (car group))))
            (dolist (binding (if local-map (cdr group) group))
              (let ((def (cdr binding)))
                (dolist (command (if (listp def) def (list def)))
                  (when (and command (symbolp command)) (push command commands)))
                (push (list (or local-map map) (car binding)
                            (if (stringp def) def `',def))
                      bindings)))))))
    (list (nreverse bindings) (nreverse commands))))

(defun leaf-keywords--unquote (form)
  "Remove one literal quote from FORM."
  (if (eq (car-safe form) 'quote) (cadr form) form))

(defun leaf-keywords--normalize-smartrep (key _name value)
  "Collect bindings and commands from VALUE for the smartrep variant KEY."
  (let ((map (if (eq key :smartrep) 'global-map 'leaf-key-override-global-map))
        bindings commands)
    (dolist (entry value)
      (when (listp entry)
        (dolist (group (if (listp (car entry)) entry (list entry)))
          (let* ((global (stringp (car group)))
                 (prefix (if global (car group) (leaf-keywords--unquote (cadr group))))
                 (keys (leaf-keywords--unquote (if global (cadr group) (nth 2 group)))))
            (dolist (binding keys)
              (let ((command (cdr binding)))
                (when (or (symbolp command) (eq (car-safe command) 'quote))
                  (push (leaf-keywords--unquote command) commands))))
            (push (list (if global map (car group)) prefix `',keys) bindings)))))
    (list (nreverse bindings) (delq nil (nreverse commands)))))

(defun leaf-keywords--normalize-delight (_key name value)
  "Construct delight arguments from VALUE for NAME."
  (cl-mapcan
   (lambda (elm)
     (cond
      ((eq t elm) `((',(leaf-mode-sym name))))
      ((symbolp elm) `((',(leaf-mode-sym elm))))
      ((stringp elm) `((',(leaf-mode-sym name) ,elm)))
      ((and (listp elm) (listp (car elm))) (mapcar (lambda (el) `(',(car el) ,@(cdr el))) elm))
      ((listp elm) `((',(car elm) ,@(cdr elm))))))
   value))

(defun leaf-keywords--normalize-el-get (_key name value)
  "Construct el-get bundles from VALUE for NAME."
  (when (car-safe value)
    (mapcar
     (lambda (elm)
       (leaf-keywords-normalize-list-in-list (if (eq t elm) name elm) 'allow-dotlist))
     value)))

(defun leaf-keywords--normalize-recipes (_key name value)
  "Replace t in VALUE with the default package NAME."
  (when (car-safe value)
    (mapcar
     (lambda (elm)
       (if (eq t elm) name elm))
     value)))

(defun leaf-keywords--normalize-grugru (_key name value)
  "Supply the default mode for NAME in grugru definitions in VALUE."
  (cl-flet ((rightvaluep
             (obj)
             (when obj
               (or
                (functionp obj)
                (and (listp obj) (cl-every #'stringp obj))))))
    (mapcar
     (lambda (arg)
       (if (rightvaluep (cdr arg))
           (list (leaf-mode-sym name) arg)
         arg))
     (if (or
          (rightvaluep (cdar value))
          (and
           (not
            (or (rightvaluep (cdr-safe (caar value)))
                (rightvaluep (cdr-safe (car-safe (cdr-safe (caar value)))))))
           (rightvaluep (cdar (cdar value)))))
         value (car value)))))

(defun leaf-keywords--hook-symbol-p (object)
  "Return non-nil if OBJECT is a symbol ending in -hook."
  (and (symbolp object) (string-suffix-p "-hook" (symbol-name object))))

(defun leaf-keywords--mode-hook-groups (value)
  "Group consecutive implicit hook forms in VALUE and unwrap named groups."
  (let (groups pending)
    (dolist (entry value)
      (let ((named (leaf-keywords--hook-symbol-p (car-safe entry)))
            (nested (leaf-keywords--hook-symbol-p (car-safe (car-safe entry)))))
        (if (or named nested)
            (progn
              (when pending
                (push (nreverse pending) groups)
                (setq pending nil))
              (if nested
                  (dolist (group entry) (push group groups))
                (push entry groups)))
          (push entry pending))))
    (when pending (push (nreverse pending) groups))
    (nreverse groups)))

(defun leaf-keywords--normalize-mode-hook (_key name value)
  "Collect hook names and bodies from VALUE for NAME."
  (let* ((mode (symbol-name name))
         (default (cond
                   ((string-suffix-p "-hook" mode) name)
                   ((string-suffix-p "-mode" mode) (intern (concat mode "-hook")))
                   (t (intern (concat mode "-mode-hook")))))
         entries)
    (dolist (group (leaf-keywords--mode-hook-groups value))
      (if (leaf-keywords--hook-symbol-p (car group))
          (let (hooks)
            (while (leaf-keywords--hook-symbol-p (car group))
              (push (pop group) hooks))
            (dolist (hook (nreverse hooks))
              (push (list hook group) entries)))
        (push (list default group) entries)))
    (nreverse entries)))

;;; Expansion

(defun leaf-keywords--expand-comment (_key _name _value body)
  "Ignore comments and return BODY."
  body)

(defun leaf-keywords--expand-feather (_key name value body)
  "Install packages in VALUE for NAME and run BODY after installation."
  `(,@(mapcar (lambda (elm) `(leaf-handler-package ,name ,(car elm) ,(cdr elm))) value)
    (feather-add-after-installed-hook-sexp ,(caar (last value)) ,@body)))

(defun leaf-keywords--expand-straight (_key _name value body)
  "Install recipes in VALUE using straight before BODY."
  (append (mapcar (lambda (elm) `(straight-use-package ',elm)) value) body))

(defun leaf-keywords--expand-elpaca (_key _name value body)
  "Queue recipes in VALUE with BODY in the last Elpaca order."
  (if value
      `(,@(mapcar (lambda (elm) `(elpaca ,elm)) (butlast value))
        (elpaca ,@(last value) ,@body))
    body))

(defun leaf-keywords--expand-macro-calls (key macro value body)
  "Call MACRO for KEY with each argument list in VALUE before BODY."
  (dolist (slot leaf-keywords--specs)
    (let ((entry (assq key (cdr slot))))
      (when entry (leaf-keywords--register-autoload entry))))
  (append (mapcar (lambda (elm) (cons macro elm)) value) body))

(defun leaf-keywords--expand-el-get (key _name value body)
  "Expand bundles for KEY in VALUE before BODY."
  (leaf-keywords--expand-macro-calls key 'el-get-bundle value body))

(defun leaf-keywords--expand-system-package (_key _name value body)
  "Install missing system packages from VALUE before BODY."
  (append
   (mapcar
    (lambda (elm)
      (let ((target (car elm)) (installer (cdr elm)))
        (cond
         ((null installer)
          `(unless (executable-find ,(symbol-name target))
             (system-packages-install ,(symbol-name target))))
         ((or (symbolp installer) (stringp installer))
          `(unless ,(if (stringp target) `(file-exists-p ,target)
                       `(executable-find ,(symbol-name target)))
             ,(if (symbolp installer)
                  `(system-packages-install ,(symbol-name installer))
                `(async-shell-command ,installer)))))))
    value)
   body))

(defun leaf-keywords--expand-bindings (operator name value body)
  "Register commands for NAME and apply OPERATOR to bindings in VALUE before BODY."
  (leaf-register-autoload (cadr value) name)
  (append (mapcar (lambda (elm) (cons operator elm)) (car value)) body))

(defun leaf-keywords--expand-hydra (_key name value body)
  "Expand hydra definitions for NAME from VALUE before BODY."
  (leaf-keywords--expand-bindings 'defhydra name value body))

(defun leaf-keywords--expand-mode-hydra (_key name value body)
  "Expand mode-hydra definitions for NAME from VALUE before BODY."
  (leaf-keywords--expand-bindings 'major-mode-hydra-define+ name value body))

(defun leaf-keywords--expand-pretty-hydra (_key name value body)
  "Expand pretty-hydra definitions for NAME from VALUE before BODY."
  (leaf-keywords--expand-bindings 'pretty-hydra-define+ name value body))

(defun leaf-keywords--expand-combo (_key name value body)
  "Expand combo definitions for NAME from VALUE before BODY."
  (leaf-keywords--expand-bindings 'key-combo-define name value body))

(defun leaf-keywords--expand-smartrep (_key name value body)
  "Expand smartrep definitions for NAME from VALUE before BODY."
  (leaf-keywords--expand-bindings 'smartrep-define-key name value body))

(defun leaf-keywords--expand-transient (key _name value body)
  "Expand transient definitions for KEY in VALUE before BODY."
  (leaf-keywords--expand-macro-calls key 'transient-define-prefix value body))

(defun leaf-keywords--expand-chord (key name value body)
  "Expand chord variant KEY for NAME from VALUE before BODY."
  (leaf-register-autoload (cadr value) name)
  (if (car value)
      (cons (list (if (eq key :chord) 'leaf-key-chords 'leaf-key-chords*)
                  (car value))
            body)
    body))

(defun leaf-keywords--expand-general (key _name value body)
  "Pass each argument list for KEY in VALUE to `general-def' before BODY."
  (leaf-keywords--expand-macro-calls key 'general-def value body))

(defun leaf-keywords--expand-mode-hook (_key name value body)
  "Expand hook definitions for NAME from VALUE before BODY."
  (append (mapcar (lambda (elm) `(leaf-keywords-handler-mode-hook ,name ,@elm))
                  (leaf-keywords--combine-mode-hooks value))
          body))

(defun leaf-keywords--expand-delight (_key _name value body)
  "Expand delight definitions in VALUE before BODY."
  (append (mapcar (lambda (elm) (cons 'delight elm)) value) body))

(defun leaf-keywords--expand-mode-line (key name value body)
  "Arrange for KEY to change the mode line for NAME using VALUE before BODY."
  (let ((operator (if (eq key :diminish) 'diminish 'blackout)))
    (cons (cl-list* 'with-eval-after-load `',name
                    (mapcar (lambda (elm) `(,operator ',(car elm) ,(cdr elm))) value))
          body)))

(defun leaf-keywords--expand-grugru (_key _name value body)
  "Expand grugru definitions in VALUE before BODY."
  `((grugru-define-multiple ,@value) ,@body))


;;;; Utility functions

(defun leaf-insert-list-after (lst aelm targetlst)
  "Insert TARGETLST after AELM in LST."
  (declare (indent 2))
  (let ((retlst) (frg))
    (dolist (elm lst)
      (if (eq elm aelm)
          (setq frg t
                retlst (append `(,@(reverse targetlst) ,aelm) retlst))
        (setq retlst (cons elm retlst))))
    (unless frg
      (warn "%s is not found in given list" aelm))
    (nreverse retlst)))

(defun leaf-insert-list-before (lst belm targetlst)
  "Insert TARGETLST before BELM in LST."
  (declare (indent 2))
  (let ((retlst) (frg))
    (dolist (elm lst)
      (if (eq elm belm)
          (setq frg t
                retlst (append `(,belm ,@(reverse targetlst)) retlst))
        (setq retlst (cons elm retlst))))
    (unless frg
      (warn "%s is not found in given list" belm))
    (nreverse retlst)))

(defun leaf-keywords-normalize-list-in-list (lst &optional dotlistp distribute)
  "Return normalized list from LST.

Example:
  - when DOTLISTP is nil
    a                 => (a)
    (a b c)           => (a b c)
    (a . b)           => (a . b)
    (a . nil)         => (a . nil)
    (a)               => (a . nil)
    ((a . b) (c . d)) => ((a . b) (c . d))
    ((a) (b) (c))     => ((a) (b) (c))
    ((a b c) . d)     => ((a b c) . d)

  - when DOTLISTP is non-nil
    a                 => (a)
    (a b c)           => (a b c)
    (a . b)           => ((a . b))
    (a . nil)         => ((a . nil))
    (a)               => ((a . nil))
    ((a . b) (c . d)) => ((a . b) (c . d))
    ((a) (b) (c))     => ((a) (b) (c))
    ((a b c) . d)     => (((a b c) . d))

  - when DISTRIBUTE is non-nil (NEED DOTLISTP is also non-nil)
    ((a b c) . d)           => ((a . d) (b . d) (c . d))
    ((x . y) ((a b c) . d)) => ((x . y) (a . d) (b . d) (c . d))"
  (cond
   ((not dotlistp)
    (if (atom lst) (list lst) lst))
   ((and dotlistp (not distribute))
    (if (or (atom lst)
            (and (leaf-pairp lst 'allow)
                 (not (leaf-pairp (car lst) 'allow)))) ; not list of pairs
        (list lst) lst))
   ((and dotlistp distribute)
    (if (and (listp lst)
             (and (listp (car lst)) (leaf-dotlistp lst)))
        (let ((dist (cdr lst)))
          (mapcar (lambda (elm) `(,elm . ,dist)) (car lst)))
      (if (or (atom lst) (leaf-dotlistp lst))
          (list lst)
        (mapcan (lambda (elm) (leaf-keywords-normalize-list-in-list elm t t))
                lst))))))


;;;; Support functions

(defun leaf-keywords--check-chord (chord)
  "Signal an error unless CHORD contains exactly two byte values."
  (unless (and (or (stringp chord) (vectorp chord))
               (= (length chord) 2)
               (cl-every (lambda (key) (and (integerp key) (<= 0 key 255))) chord))
    (error "A key chord must contain exactly two byte values: %S" chord)))

(defun leaf-keywords--track-chord-form (key1 key2 form)
  "Return code that registers KEY1 and KEY2 when FORM binds a command.
The code returns the value of FORM and does not need this package at
run time."
  `(let ((binding ,form))
     (when binding
       (when (fboundp 'key-chord-register-keys)
         (key-chord-register-keys ,key1 ,key2)))
     binding))

;;;###autoload
(defmacro leaf-key-chord (chord command &optional keymap)
  "Bind CHORD to COMMAND in KEYMAP (`global-map' if not passed).

CHORD must be a string or vector containing two byte values.
COMMAND must be an interactive function or lambda form.

KEYMAP, if present, should be the quoted name of a keymap.
For example:
  (leaf-key-chord \"jk\" #\\='undo \\='c-mode-map)"
  (leaf-keywords--check-chord chord)
  (let ((key1 (aref chord 0))
        (key2 (aref chord 1)))
    (leaf-keywords--track-chord-form
     key1 key2
     (if (eq key1 key2)
         `(leaf-key [key-chord ,key1 ,key2] ,command ,keymap)
       `(progn
          (leaf-key [key-chord ,key1 ,key2] ,command ,keymap)
          (leaf-key [key-chord ,key2 ,key1] ,command ,keymap))))))

(defmacro leaf-key-chord* (key command)
  "Similar to `leaf-key-chord', but overrides any mode-specific bindings.
Bind COMMAND at KEY."
  `(leaf-key-chord ,key ,command 'leaf-key-override-global-map))

(defun leaf-keywords--chord-pair-p (entry)
  "Return non-nil if ENTRY has a literal chord as its key."
  (and (consp entry)
       (or (stringp (car entry)) (vectorp (car entry)))))

(defun leaf-keywords--map-chords (entries bind-fn map-fn)
  "Walk ENTRIES in order, calling BIND-FN for pairs and MAP-FN for maps."
  (cond
   ((null entries) nil)
   ((leaf-keywords--chord-pair-p entries) (funcall bind-fn entries))
   ((not (consp entries)) (error "Invalid key chord entry: %S" entries))
   ((and (car entries) (symbolp (car entries))) (funcall map-fn entries))
   (t (dolist (entry entries)
        (leaf-keywords--map-chords entry bind-fn map-fn)))))

(defun leaf-keywords--expand-chords (bind &optional dryrun-name)
  "Generate forms for BIND, or return normalized data for DRYRUN-NAME.
The normalized data contains bindings and autoload candidates."
  (let (forms bindings commands)
    (cl-labels
        ((pair-form
          (entry map)
          (let ((key (car entry)) (command (cdr entry)))
            (leaf-keywords--check-chord key)
            (push (if (memq (car-safe command) '(quote function))
                      (cadr command)
                    command)
                  commands)
            (let ((form (if (memq (car-safe command) '(quote function))
                            command
                          `#',command)))
              (if map
                  `(leaf-key-chord ,key ,form ',map)
                `(leaf-key-chord ,key ,form)))))
         (add-pair
          (entry)
          (push (pair-form entry nil) forms)
          (push entry bindings))
         (add-map
          (entry)
          (let* ((map (if (keywordp (car entry))
                          (intern (substring (symbol-name (car entry)) 1))
                        (car entry)))
                 (items (cdr entry))
                 (explicit (eq (car items) :package))
                 (pkg (when explicit
                        (unless (cdr items)
                          (error "Missing :package value for chord map %S" map))
                        (pop items)
                        (pop items)))
                 map-bindings map-forms)
            (leaf-keywords--map-chords
             items
             (lambda (pair)
               (push (pair-form pair map) map-forms)
               (push pair map-bindings))
             (lambda (nested)
               (error "Expected a chord binding in %S, got %S" map nested)))
            (when map-bindings
              (push (if explicit
                        entry
                      `(,(intern (concat ":" (symbol-name map)))
                        :package ,dryrun-name ,@(nreverse map-bindings)))
                    bindings)
              (let ((form (cons 'progn (nreverse map-forms))))
                (dolist (feature (if (listp pkg) pkg (list pkg)))
                  (setq form `(eval-after-load ',feature ',form)))
                (push form forms))))))
      (leaf-keywords--map-chords bind #'add-pair #'add-map))
    (cond
     (dryrun-name (list (nreverse bindings) (nreverse commands)))
     ((cdr forms) (cons 'progn (nreverse forms)))
     (t (car forms)))))

;;;###autoload
(defmacro leaf-key-chords (bind &optional dryrun-name)
  "Bind the chord pairs in BIND.
Each pair is (KEY . COMMAND), where COMMAND can be an interactive
function symbol, a lambda form, or nil to clear the binding.

A named map group has the form (MAP [:package FEATURE] PAIR ...).
MAP can be a symbol or keyword.  An explicit FEATURE delays
binding until it loads; a list waits for each of its features.
An explicit nil FEATURE binds immediately.

If DRYRUN-NAME is non-nil, return a quoted list of the normalized
bindings and autoload candidates instead of binding anything.
Named maps without an explicit :package get DRYRUN-NAME."
  (let ((result (leaf-keywords--expand-chords bind dryrun-name)))
    (if dryrun-name `',result result)))

;;;###autoload
(defmacro leaf-key-chords* (bind)
  "Bind the chord pairs in BIND, defaulting to the override map.
Explicitly named maps retain their meaning from `leaf-key-chords'."
  (let (pairs groups)
    (leaf-keywords--map-chords
     bind
     (lambda (pair) (push pair pairs))
     (lambda (group)
       (when pairs
         (push (cons :leaf-key-override-global-map (nreverse pairs)) groups)
         (setq pairs nil))
       (push group groups)))
    (when pairs
      (push (cons :leaf-key-override-global-map (nreverse pairs)) groups))
    (when groups
      `(leaf-key-chords ,(if (cdr groups) (nreverse groups) (car groups))))))


;;; Handlers

(defun leaf-keywords--combine-mode-hooks (entries)
  "Group normalized ENTRIES by hook, preserving the order of each body."
  (let (groups)
    (dolist (entry entries)
      (let ((group (assq (car entry) groups)))
        (unless group
          (setq group (list (car entry)))
          (push group groups))
        (dolist (form (cadr entry))
          (push form (cdr group)))))
    (dolist (group groups)
      (setcdr group (nreverse (cdr group))))
    (nreverse groups)))

(defun leaf-keywords--mode-hook-docstring (name hook)
  "Return documentation string for a `:mode-hook' function for HOOK in NAME."
  (let ((block-line (format "leaf-block: `%s'" name))
        (hook-line (format "hook: `%s'" hook)))
    (format "Function autogenerated by leaf-keywords.\n\n%s\n%s"
            (if (> (length block-line) 80)
                (format "leaf-block:\n`%s'" name)
              block-line)
            (if (> (length hook-line) 80)
                (format "hook:\n`%s'" hook)
              hook-line))))

(defmacro leaf-keywords-handler-mode-hook (name hook &rest body)
  "Handler define hook function for HOOK in NAME leaf block."
  (declare (indent 2))
  (let ((fnsym (intern (format "leaf-keywords-mode-hook--%s--%s" name hook))))
    `(add-hook ',hook
               (defun ,fnsym ()
                 ,(leaf-keywords--mode-hook-docstring name hook)
                 ,@body))))


;;;; Main initializer

(defvar leaf-keywords-raw-keywords nil
  "Raw `leaf-keywords' before being modified by this package.")

(defvar leaf-keywords-raw-normalize nil
  "Raw `leaf-normalize' before being modified by this package.")

(defvar leaf-keywords--installed-keywords nil
  "Keyword definitions added by the last call to `leaf-keywords-init'.")

(defvar leaf-keywords--installed-normalize nil
  "Normalization rules added by the last call to `leaf-keywords-init'.")

(defun leaf-keywords--without-installed-keywords (keywords)
  "Return KEYWORDS with previously installed definitions removed."
  (let (result)
    (while keywords
      (let* ((key (pop keywords))
             (definition (pop keywords))
             (installed (plist-member leaf-keywords--installed-keywords key)))
        (unless (and installed (eq definition (cadr installed)))
          (push key result)
          (push definition result))))
    (nreverse result)))

;;;###autoload
(defun leaf-keywords-init (&optional renew)
  "Add additional keywords to `leaf'.
If RENEW is non-nil, renew leaf-{keywords, normalize} cache."
  (setq leaf-keywords-init-frg t)

  (when renew
    (setq leaf-keywords-raw-keywords
          (leaf-keywords--without-installed-keywords leaf-keywords)
          leaf-keywords-raw-normalize
          (cl-remove-if (lambda (rule) (memq rule leaf-keywords--installed-normalize))
                        leaf-normalize)))

  (unless leaf-keywords-raw-keywords (setq leaf-keywords-raw-keywords leaf-keywords))
  (unless leaf-keywords-raw-normalize (setq leaf-keywords-raw-normalize leaf-normalize))

  ;; restore raw `leaf-keywords'
  (setq leaf-keywords leaf-keywords-raw-keywords)
  (setq leaf-normalize leaf-keywords-raw-normalize)

  ;; :disabled <this place> :leaf-protect
  (setq leaf-keywords
        (leaf-insert-list-before leaf-keywords :leaf-protect
          leaf-keywords-before-protection))

  ;; :leaf-protect ... :preface <this place> :when :unless :if
  (setq leaf-keywords
        (leaf-insert-list-before leaf-keywords :when
          leaf-keywords-before-conditions))

  ;; :doc :req :tag <this place> :file :url
  (setq leaf-keywords
        (leaf-insert-list-before leaf-keywords :file
          leaf-keywords-documentation-keywords))

  ;; :when :unless :if :ensure <this place> :after
  (setq leaf-keywords
        (leaf-insert-list-before leaf-keywords :after
          leaf-keywords-after-conditions))

  ;; :after ... <this place> :require
  (setq leaf-keywords
        (leaf-insert-list-before leaf-keywords :require
          leaf-keywords-before-require))

  ;; :require ... <this place> :leaf-defer
  (setq leaf-keywords
        (leaf-insert-list-before leaf-keywords :leaf-defer
          leaf-keywords-after-require))

  ;; :config <this place> :setq
  (setq leaf-keywords
        (leaf-insert-list-before leaf-keywords :setq
          leaf-keywords-after-config))

  ;; add additional normalize on the top
  (setq leaf-normalize
        (append leaf-keywords-normalize leaf-keywords-raw-normalize))

  (setq leaf-keywords--installed-keywords
        (append leaf-keywords-before-protection
                leaf-keywords-before-conditions
                leaf-keywords-documentation-keywords
                leaf-keywords-after-conditions
                leaf-keywords-before-require
                leaf-keywords-after-require
                leaf-keywords-after-config)
        leaf-keywords--installed-normalize leaf-keywords-normalize)

  ;; define new leaf-expand-* variable
  (eval
   `(progn
      ,@(mapcar
         (lambda (elm)
           (let ((keyname (substring (symbol-name elm) 1)))
             `(defcustom ,(intern (format "leaf-expand-%s" keyname)) t
                ,(format "If nil, do not expand values for :%s." keyname)
                :type 'boolean
                :group 'leaf)))
         (leaf-plist-keys leaf-keywords))))

  ;; require all dependent packages
  (dolist (pkg leaf-keywords-packages-list)
    (when (and (eq pkg 'key-combo)
               (not (fboundp 'lexical-let))
               (locate-library "key-combo"))
      (require 'cl nil t))
    (require pkg nil 'no-error)))

(provide 'leaf-keywords)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; leaf-keywords.el ends here
