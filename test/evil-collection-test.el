;;; evil-collection-test.el --- Tests for evil-collection -*- lexical-binding: t -*-
(require 'evil-collection)

(ert-deftest evil-collection-zero-test ()
  "Zero check blank test."
  (should (equal 0 0)))

(ert-deftest evil-collection-filtering-states-test ()
  "Test `evil-collection--filter-states'."
  (let ((evil-collection-state-denylist '())
        (evil-collection-state-passlist '()))
    (should
     (equal nil
            (evil-collection--filter-states nil)))
    (should
     (equal '(normal)
            (evil-collection--filter-states 'normal)))
    (should
     (equal '(normal)
            (evil-collection--filter-states '(normal)))))
  (let ((evil-collection-state-denylist '(insert))
        (evil-collection-state-passlist '()))
    (should
     (equal '()
            (evil-collection--filter-states 'insert)))
    (should
     (equal '(visual)
            (evil-collection--filter-states '(visual insert)))))
  (let ((evil-collection-state-denylist '(insert))
        (evil-collection-state-passlist '(normal visual)))
    (should
     (equal '()
            (evil-collection--filter-states '())))
    (should
     (equal '(visual)
            (evil-collection--filter-states '(insert visual))))
    (should
     (seq-set-equal-p '(visual normal)
                      (evil-collection--filter-states '(motion normal visual insert))))))


;;; Theme mechanism

(ert-deftest evil-collection-binding-defaults-lookup ()
  "Resolver returns the default plist values when no override is set."
  (let ((evil-collection-binding-defaults
         '((demo :enabled t :state (normal insert) :key "C-c C-z")))
        (evil-collection-binding-overrides nil))
    (should (eq t (evil-collection-binding-enabled-p 'demo)))
    (should (equal '(normal insert) (evil-collection-binding-states 'demo)))
    (should (equal '("C-c C-z") (evil-collection-binding-keys 'demo)))))

(ert-deftest evil-collection-theme-override-wins-per-property ()
  "Override property replaces the default; unset properties fall through."
  (let ((evil-collection-binding-defaults
         '((demo :enabled t :state (normal insert) :key "C-c C-z")))
        (evil-collection-binding-overrides
         '((demo :state normal))))
    (should (eq t (evil-collection-binding-enabled-p 'demo)))
    (should (equal '(normal) (evil-collection-binding-states 'demo)))
    (should (equal '("C-c C-z") (evil-collection-binding-keys 'demo)))))

(ert-deftest evil-collection-theme-override-multiple-props ()
  "Overrides may replace multiple properties at once."
  (let ((evil-collection-binding-defaults
         '((demo :enabled t :state (normal insert) :key "C-c C-z")))
        (evil-collection-binding-overrides
         '((demo :state normal :key ("C-c j" "C-c k")))))
    (should (equal '(normal) (evil-collection-binding-states 'demo)))
    (should (equal '("C-c j" "C-c k") (evil-collection-binding-keys 'demo)))))

(ert-deftest evil-collection-theme-enabled-nil-disables ()
  "An explicit :enabled nil disables the feature and beats the default t."
  (let ((evil-collection-binding-defaults '((demo :enabled t)))
        (evil-collection-binding-overrides '((demo :enabled nil))))
    (should (null (evil-collection-binding-enabled-p 'demo)))))

(ert-deftest evil-collection-theme-enabled-function ()
  ":enabled may be a function; it is funcalled with (map-sym id keys command)."
  (let ((evil-collection-binding-defaults
         `((demo :enabled ,(lambda (_map-sym _id _keys _command) (= 1 1)))
           (off  :enabled ,(lambda (_map-sym _id _keys _command) nil))))
        (evil-collection-binding-overrides nil))
    (should (eq t (evil-collection-binding-enabled-p 'demo)))
    (should (null (evil-collection-binding-enabled-p 'off)))))

(ert-deftest evil-collection-theme-enabled-function-receives-context ()
  ":enabled gets the bind-site context (map-sym, id, keys, command)."
  (let* ((calls nil)
         (record (lambda (map-sym id keys command)
                   (push (list map-sym id keys command) calls)
                   t))
         (evil-collection-binding-defaults
          `((demo :enabled ,record :state normal :key ("X" "Y"))))
         (evil-collection-binding-overrides nil))
    (defvar evil-collection-theme-test--ctx-map nil)
    (setq evil-collection-theme-test--ctx-map (make-sparse-keymap))
    (evil-collection-bind 'evil-collection-theme-test--ctx-map
                          'demo #'ignore)
    (should (equal (list 'evil-collection-theme-test--ctx-map
                         'demo
                         '("X" "Y")
                         #'ignore)
                   (car calls)))))

(ert-deftest evil-collection-theme-enabled-function-can-skip-by-map ()
  "A user :enabled lambda can disable a binding for a specific map-sym."
  (let* ((evil-collection-binding-defaults
          '((demo :enabled t :state normal :key "X")))
         (evil-collection-binding-overrides
          `((demo :enabled ,(lambda (map-sym _id _keys _command)
                              (not (eq map-sym
                                       'evil-collection-theme-test--skip-map)))))))
    (defvar evil-collection-theme-test--skip-map nil)
    (defvar evil-collection-theme-test--keep-map nil)
    (setq evil-collection-theme-test--skip-map (make-sparse-keymap)
          evil-collection-theme-test--keep-map (make-sparse-keymap))
    (evil-collection-bind 'evil-collection-theme-test--skip-map
                          'demo #'ignore)
    (evil-collection-bind 'evil-collection-theme-test--keep-map
                          'demo #'ignore)
    (should (null (lookup-key (evil-get-auxiliary-keymap
                               evil-collection-theme-test--skip-map 'normal)
                              (kbd "X"))))
    (should (eq #'ignore
                (lookup-key (evil-get-auxiliary-keymap
                             evil-collection-theme-test--keep-map 'normal)
                            (kbd "X"))))))

(ert-deftest evil-collection-theme-enabled-missing-defaults-to-t ()
  "Missing :enabled is treated as t."
  (let ((evil-collection-binding-defaults '((demo :state normal)))
        (evil-collection-binding-overrides nil))
    (should (eq t (evil-collection-binding-enabled-p 'demo))))
  (let ((evil-collection-binding-defaults nil)
        (evil-collection-binding-overrides nil))
    (should (eq t (evil-collection-binding-enabled-p 'never-declared)))))

(ert-deftest evil-collection-theme-state-normalization ()
  "Singular :state is wrapped to a list; list passes through; nil stays nil."
  (let ((evil-collection-binding-overrides nil))
    (let ((evil-collection-binding-defaults '((demo :state normal))))
      (should (equal '(normal) (evil-collection-binding-states 'demo))))
    (let ((evil-collection-binding-defaults '((demo :state (normal insert)))))
      (should (equal '(normal insert) (evil-collection-binding-states 'demo))))
    (let ((evil-collection-binding-defaults '((demo :state nil))))
      (should (null (evil-collection-binding-states 'demo))))
    (let ((evil-collection-binding-defaults '((demo))))
      (should (null (evil-collection-binding-states 'demo))))))

(ert-deftest evil-collection-theme-key-normalization ()
  "Singular :key is wrapped to a list; list passes through; nil stays nil."
  (let ((evil-collection-binding-overrides nil))
    (let ((evil-collection-binding-defaults '((demo :key "C-c C-z"))))
      (should (equal '("C-c C-z") (evil-collection-binding-keys 'demo))))
    (let ((evil-collection-binding-defaults '((demo :key ("C-c C-z" "C-c j")))))
      (should (equal '("C-c C-z" "C-c j") (evil-collection-binding-keys 'demo))))
    (let ((evil-collection-binding-defaults '((demo :key nil))))
      (should (null (evil-collection-binding-keys 'demo))))))

(ert-deftest evil-collection-theme-unknown-id ()
  "Unknown ids: enabled-p returns t (missing -> t); states/keys return nil."
  (let ((evil-collection-binding-defaults nil)
        (evil-collection-binding-overrides nil))
    (should (eq t (evil-collection-binding-enabled-p 'no-such-thing)))
    (should (null (evil-collection-binding-states 'no-such-thing)))
    (should (null (evil-collection-binding-keys 'no-such-thing)))))

(ert-deftest evil-collection-theme-override-introduces-new-id ()
  "An override may declare an id not present in the defaults."
  (let ((evil-collection-binding-defaults nil)
        (evil-collection-binding-overrides
         '((novel :enabled t :state normal :key "X"))))
    (should (eq t (evil-collection-binding-enabled-p 'novel)))
    (should (equal '(normal) (evil-collection-binding-states 'novel)))
    (should (equal '("X") (evil-collection-binding-keys 'novel)))))

(ert-deftest evil-collection-bind-skips-when-disabled ()
  "`evil-collection-bind' is a no-op when the entry is disabled."
  (let ((evil-collection-binding-defaults '((demo :enabled t :state normal :key "X")))
        (evil-collection-binding-overrides '((demo :enabled nil)))
        (test-map (make-sparse-keymap))
        (test-map-sym nil))
    (defvar evil-collection-theme-test--map nil)
    (setq evil-collection-theme-test--map test-map
          test-map-sym 'evil-collection-theme-test--map)
    (evil-collection-bind 'demo test-map-sym #'ignore)
    (should (null (lookup-key test-map (kbd "X"))))))

(ert-deftest evil-collection-bind-binds-all-keys ()
  "Every key in :key gets bound across every state in :state."
  (let ((evil-collection-binding-defaults
         '((demo :enabled t :state (normal insert) :key ("X" "Y"))))
        (evil-collection-binding-overrides nil))
    (defvar evil-collection-theme-test--map2 nil)
    (setq evil-collection-theme-test--map2 (make-sparse-keymap))
    (evil-collection-bind 'evil-collection-theme-test--map2
                                'demo
                                #'ignore)
    (dolist (state '(normal insert))
      (dolist (key '("X" "Y"))
        (should (eq #'ignore
                    (lookup-key (evil-get-auxiliary-keymap
                                 evil-collection-theme-test--map2 state)
                                (kbd key))))))))

(ert-deftest evil-collection-theme-shipped-term-toggle-escape ()
  "Sanity check the shipped default entry for `term-toggle-escape'."
  (should (eq t (evil-collection-binding-enabled-p 'term-toggle-escape)))
  (should (equal '(normal insert)
                 (evil-collection-binding-states 'term-toggle-escape)))
  (should (equal '("C-c C-z")
                 (evil-collection-binding-keys 'term-toggle-escape))))

(ert-deftest evil-collection-theme-shipped-action-keys ()
  "Sanity check the shipped default entries for action bindings."
  (dolist (id '(action action-other action-stay))
    (should (eq t (evil-collection-binding-enabled-p id)))
    (should (equal '(normal) (evil-collection-binding-states id))))
  (should (equal '("RET" "<return>")
                 (evil-collection-binding-keys 'action)))
  (should (equal '("S-<return>" "S-RET" "go")
                 (evil-collection-binding-keys 'action-other)))
  (should (equal '("M-<return>" "M-RET" "gO")
                 (evil-collection-binding-keys 'action-stay))))

(ert-deftest evil-collection-theme-function-valued-state ()
  ":state may be a function; it is funcalled at lookup time."
  (let* ((dynamic-state 'normal)
         (evil-collection-binding-defaults
          `((demo :state ,(lambda (_map-sym _id _keys _command) dynamic-state))))
         (evil-collection-binding-overrides nil))
    (should (equal '(normal) (evil-collection-binding-states 'demo)))
    (setq dynamic-state 'insert)
    (should (equal '(insert) (evil-collection-binding-states 'demo)))
    (setq dynamic-state '(normal insert))
    (should (equal '(normal insert) (evil-collection-binding-states 'demo)))))

(ert-deftest evil-collection-theme-function-valued-key ()
  ":key may be a function; it is funcalled at lookup time."
  (let* ((dynamic-key "C-c j")
         (evil-collection-binding-defaults
          `((demo :key ,(lambda (_map-sym _id _keys _command) dynamic-key))))
         (evil-collection-binding-overrides nil))
    (should (equal '("C-c j") (evil-collection-binding-keys 'demo)))
    (setq dynamic-key '("C-c j" "C-c k"))
    (should (equal '("C-c j" "C-c k") (evil-collection-binding-keys 'demo)))))

(ert-deftest evil-collection-theme-state-function-receives-context ()
  ":state gets the bind-site context (map-sym, id, keys, command)."
  (let* ((calls nil)
         (record (lambda (map-sym id keys command)
                   (push (list map-sym id keys command) calls)
                   'normal))
         (evil-collection-binding-defaults
          `((demo :enabled t :state ,record :key ("X" "Y"))))
         (evil-collection-binding-overrides nil))
    (defvar evil-collection-theme-test--state-ctx-map nil)
    (setq evil-collection-theme-test--state-ctx-map (make-sparse-keymap))
    (evil-collection-bind 'evil-collection-theme-test--state-ctx-map
                          'demo #'ignore)
    (should (equal (list 'evil-collection-theme-test--state-ctx-map
                         'demo
                         '("X" "Y")
                         #'ignore)
                   (car calls)))))

(ert-deftest evil-collection-theme-key-override-receives-default-keys ()
  "An override `:key' function receives the resolved default keys."
  (let* ((calls nil)
         (record (lambda (map-sym id keys command)
                   (push (list map-sym id keys command) calls)
                   keys))
         (evil-collection-binding-defaults
          '((demo :enabled t :state normal :key ("X" "Y"))))
         (evil-collection-binding-overrides
          `((demo :key ,record))))
    (should (equal '("X" "Y") (evil-collection-binding-keys
                               'demo 'some-map #'ignore)))
    (should (equal (list 'some-map 'demo '("X" "Y") #'ignore)
                   (car calls)))))

(ert-deftest evil-collection-theme-key-default-function-receives-nil ()
  "A default `:key' function gets KEYS=nil and is called exactly once."
  (let* ((calls nil)
         (record (lambda (map-sym id keys command)
                   (push (list map-sym id keys command) calls)
                   "X"))
         (evil-collection-binding-defaults
          `((demo :enabled t :state normal :key ,record)))
         (evil-collection-binding-overrides nil))
    (should (equal '("X") (evil-collection-binding-keys
                           'demo 'some-map #'ignore)))
    (should (= 1 (length calls)))
    (should (equal (list 'some-map 'demo nil #'ignore)
                   (car calls)))))

(ert-deftest evil-collection-theme-symbol-is-data-not-callable ()
  "Symbols with function bindings (e.g. `insert') are data, not funcalled.
This guards against the trap where `:state insert' would otherwise be
funcalled because `(functionp \\='insert)' returns t."
  (cl-assert (fboundp 'insert) nil
             "Test premise: `insert' must be function-bound.")
  (let ((evil-collection-binding-defaults '((demo :state insert)))
        (evil-collection-binding-overrides nil))
    (should (equal '(insert) (evil-collection-binding-states 'demo)))))

(ert-deftest evil-collection-theme-shipped-repl-submit-states ()
  "Shipped `repl-submit' submits in normal state; `repl-newline' inserts."
  (let ((evil-collection-binding-overrides nil))
    (should (equal '(normal) (evil-collection-binding-states 'repl-submit)))
    (should (equal '(insert) (evil-collection-binding-states 'repl-newline)))))

(ert-deftest evil-collection-theme-shipped-repl-key-set ()
  "Both `repl-submit' and `repl-newline' default to the unified key set."
  (should (equal '("RET" "<return>" "C-m")
                 (evil-collection-binding-keys 'repl-submit)))
  (should (equal '("RET" "<return>" "C-m")
                 (evil-collection-binding-keys 'repl-newline))))

(ert-deftest evil-collection-theme-repl-submit-overlap-both-states ()
  "Override allows submit to bind in both states simultaneously."
  (let ((evil-collection-binding-overrides
         '((repl-submit  :state (normal insert))
           (repl-newline :enabled nil))))
    (should (equal '(normal insert)
                   (evil-collection-binding-states 'repl-submit)))
    (should (null (evil-collection-binding-enabled-p 'repl-newline)))))

(ert-deftest evil-collection-theme-shipped-repl-force-newline-always-both-states ()
  "Default `repl-force-newline' is bound in both states."
  (let ((evil-collection-binding-overrides nil))
    (should (equal '(normal insert)
                   (evil-collection-binding-states 'repl-force-newline)))))

(ert-deftest evil-collection-theme-repl-force-newline-user-state-wins ()
  "Explicit `repl-force-newline' :state replaces the default."
  (let ((evil-collection-binding-overrides
         '((repl-force-newline :state normal))))
    (should (equal '(normal)
                   (evil-collection-binding-states 'repl-force-newline)))))

(ert-deftest evil-collection-theme-shipped-repl-force-newline-keys ()
  "Default `repl-force-newline' key set."
  (should (equal '("S-<return>" "S-RET")
                 (evil-collection-binding-keys 'repl-force-newline))))

(ert-deftest evil-collection-bind-minor-mode-skips-when-disabled ()
  "`evil-collection-bind-minor-mode' is a no-op when disabled."
  (let ((evil-collection-binding-defaults '((demo :enabled t :state normal :key "X")))
        (evil-collection-binding-overrides '((demo :enabled nil))))
    ;; If the helper called through to `evil-define-minor-mode-key' with an
    ;; unbound mode it would error.  Confirm it stays silent when disabled.
    (should-not (evil-collection-bind-minor-mode
                 'demo 'evil-collection-theme-test--no-such-mode #'ignore))))

(ert-deftest evil-collection-section-2-keys-in-built-in-modes ()
  "Modes with one kind of section bind it to both [[ / ]] and C-k / C-j."
  (dolist (entry '((comint comint-mode-map
                           comint-next-prompt comint-previous-prompt)
                   (ibuffer ibuffer-mode-map
                            ibuffer-forward-filter-group
                            ibuffer-backward-filter-group)
                   (tar-mode tar-mode-map tar-next-line tar-previous-line)
                   (vc-dir vc-dir-mode-map
                           vc-dir-next-directory vc-dir-previous-directory)))
    (cl-destructuring-bind (mode map next prev) entry
      (require mode)
      (evil-collection-require mode)
      (funcall (intern (format "evil-collection-%s-setup" mode)))
      (let ((aux (evil-get-auxiliary-keymap (symbol-value map) 'normal)))
        (should (eq next (lookup-key aux (kbd "]]"))))
        (should (eq prev (lookup-key aux (kbd "[["))))
        (should (eq next (lookup-key aux (kbd "C-j"))))
        (should (eq prev (lookup-key aux (kbd "C-k"))))))))

(defvar evil-collection-test--operator-map nil)

(defun evil-collection-test--bind-operator-key ()
  "Bind \"yob\" in a new map and return its binding there, if any."
  (setq evil-collection-test--operator-map (make-sparse-keymap))
  (evil-collection-define-operator-key
    'yank 'evil-collection-test--operator-map "ob" #'ignore)
  (let ((aux (evil-get-auxiliary-keymap
              evil-collection-test--operator-map 'operator))
        (evil-this-operator 'evil-yank))
    (and aux (functionp (lookup-key aux "ob")))))

(ert-deftest evil-collection-define-operator-key-respects-key-lists ()
  "Operator keys are checked like the keys of `evil-collection-define-key'."
  (should (evil-collection-test--bind-operator-key))
  (dolist (key '("yo" "yob"))
    (let ((evil-collection-key-blacklist (list key)))
      (should-not (evil-collection-test--bind-operator-key))
      (let ((evil-collection-key-whitelist '("yob")))
        (should (evil-collection-test--bind-operator-key)))))
  (let ((evil-collection-key-blacklist '("yy")))
    (should (evil-collection-test--bind-operator-key))))

(ert-deftest evil-collection-define-operator-key-respects-state-lists ()
  "Operator keys are not bound when their states are excluded."
  (dolist (state '(normal operator))
    (let ((evil-collection-state-denylist (list state)))
      (should-not (evil-collection-test--bind-operator-key))))
  (let ((evil-collection-state-passlist '(insert)))
    (should-not (evil-collection-test--bind-operator-key)))
  (let ((evil-collection-state-passlist '(normal)))
    (should (evil-collection-test--bind-operator-key))))

(ert-deftest evil-collection-define-operator-key-keeps-other-operators ()
  "A multi-key binding for one operator does not hide keys of another."
  (evil-collection-test--bind-operator-key)
  (evil-collection-define-operator-key
    'yank 'evil-collection-test--operator-map "oc" #'ignore "od" #'ignore)
  (let ((aux (evil-get-auxiliary-keymap
              evil-collection-test--operator-map 'operator)))
    (let ((evil-this-operator 'evil-delete))
      (should-not (lookup-key aux "o")))
    (let ((evil-this-operator 'evil-yank)
          (evil-inhibit-operator nil))
      (should (keymapp (lookup-key aux "o")))
      ;; Only a complete key cancels the operator.
      (should-not evil-inhibit-operator)
      ;; "ob" was bound by an earlier call.
      (dolist (key '("ob" "oc" "od"))
        (should (eq #'ignore (lookup-key aux key))))
      (should evil-inhibit-operator))))

;;; Unimpaired

(defmacro evil-collection-test--with-unimpaired (&rest body)
  "Run BODY in a normal state buffer with the unimpaired bindings."
  (declare (indent 0) (debug t))
  `(progn
     (evil-collection-require 'unimpaired)
     (evil-collection-unimpaired-setup)
     (save-window-excursion
       (with-temp-buffer
         (switch-to-buffer (current-buffer))
         (insert "one two\nthree four\n")
         (goto-char (point-min))
         (evil-local-mode 1)
         (evil-collection-unimpaired-mode 1)
         (evil-normal-state)
         ,@body))))

(ert-deftest evil-collection-unimpaired-option-keys ()
  "\"[o\", \"]o\" and \"yo\" turn options on, off and over."
  (evil-collection-test--with-unimpaired
    (dolist (option `(("c" . ,(lambda () (bound-and-true-p hl-line-mode)))
                      ("n" . ,(lambda () (eq display-line-numbers t)))
                      ("r" . ,(lambda () (eq display-line-numbers 'relative)))
                      ("t" . ,(lambda ()
                                (bound-and-true-p
                                 display-fill-column-indicator-mode)))
                      ("w" . ,(lambda () (not truncate-lines)))))
      (pcase-let ((`(,key . ,on-p) option))
        (dolist (step '(("[o" . t) ("[o" . t) ("]o" . nil) ("]o" . nil)
                        ("yo" . t) ("yo" . nil)))
          (execute-kbd-macro (concat (car step) key))
          (ert-info ((concat (car step) key))
            (should (eq (cdr step) (and (funcall on-p) t)))
            (should (evil-normal-state-p))))))))

(ert-deftest evil-collection-unimpaired-toggle-keeps-operators ()
  "\"yo\" yanks nothing, and other operators and motions are unaffected."
  (evil-collection-test--with-unimpaired
    (let ((kill-ring (list "old"))
          (kill-ring-yank-pointer nil)
          (interprogram-cut-function nil)
          (interprogram-paste-function nil)
          (text (buffer-string)))
      (forward-char 2)
      (execute-kbd-macro "yoc")
      (should (equal kill-ring '("old")))
      (should (equal (buffer-string) text))
      (should (= (point) 3))
      ;; "doc" and "coc" stay undefined.
      (evil-operator-state)
      (dolist (operator '(evil-delete evil-change))
        (let ((evil-this-operator operator))
          (should-not (key-binding "oc"))))
      (evil-normal-state)
      (goto-char (point-min))
      (execute-kbd-macro "yw")
      (should (equal (car kill-ring) "one "))
      (execute-kbd-macro "yy")
      (should (equal (substring-no-properties (car kill-ring)) "one two\n"))
      (execute-kbd-macro "dw")
      (should (equal (buffer-string) "two\nthree four\n")))))

(ert-deftest evil-collection-unimpaired-relative-numbers-restore ()
  "Turning relative numbers off brings back absolute ones if they were on."
  (evil-collection-test--with-unimpaired
    (execute-kbd-macro "[on")
    (execute-kbd-macro "yor")
    (should (eq display-line-numbers 'relative))
    (execute-kbd-macro "yor")
    (should (eq display-line-numbers t))))

(ert-deftest evil-collection-unimpaired-relative-numbers-from-config ()
  "Relative numbers that were on from the start give way to absolute ones."
  (evil-collection-test--with-unimpaired
    (setq-local display-line-numbers-type 'relative)
    (display-line-numbers-mode 1)
    (execute-kbd-macro "yor")
    (should (eq display-line-numbers t))
    (execute-kbd-macro "yor")
    (should (eq display-line-numbers 'relative))))

(ert-deftest evil-collection-unimpaired-relative-numbers-off-while-hidden ()
  "Relative numbers can be turned off while no numbers are shown."
  (evil-collection-test--with-unimpaired
    (dolist (keys '("[or" "]on" "]or"))
      (execute-kbd-macro keys))
    (should-not display-line-numbers)
    (execute-kbd-macro "[on")
    (should (eq display-line-numbers t))))

(ert-deftest evil-collection-unimpaired-cursor-line-global-mode ()
  "The current line option can be turned off under `global-hl-line-mode'."
  (require 'hl-line)
  (evil-collection-test--with-unimpaired
    (unwind-protect
        (progn
          (global-hl-line-mode 1)
          (execute-kbd-macro "yoc")
          (should-not (or hl-line-mode global-hl-line-mode))
          (should (default-value 'global-hl-line-mode))
          (execute-kbd-macro "yoc")
          (should hl-line-mode))
      (kill-local-variable 'global-hl-line-mode)
      (global-hl-line-mode -1))))

(ert-deftest evil-collection-unimpaired-wrap-restores-visual-line-mode ()
  "Turning wrapping off and on again keeps `visual-line-mode'."
  (evil-collection-test--with-unimpaired
    (visual-line-mode 1)
    (execute-kbd-macro "yow")
    (should truncate-lines)
    (should-not visual-line-mode)
    (execute-kbd-macro "yow")
    (should-not truncate-lines)
    (should visual-line-mode)))

(ert-deftest evil-collection-unimpaired-wrap-with-visual-line-mode ()
  "Turning wrapping on can always turn on `visual-line-mode'."
  (evil-collection-test--with-unimpaired
    (execute-kbd-macro "[ow")
    (should-not visual-line-mode)
    (let ((evil-collection-unimpaired-wrap-with-visual-line-mode t))
      ;; Already wrapping, but without `visual-line-mode'.
      (execute-kbd-macro "[ow")
      (should visual-line-mode)
      (should-not truncate-lines)
      (visual-line-mode -1)
      (setq truncate-lines t)
      (execute-kbd-macro "yow")
      (should visual-line-mode)
      (should-not truncate-lines)
      (execute-kbd-macro "yow")
      (should-not visual-line-mode)
      (should truncate-lines))))

(ert-deftest evil-collection-unimpaired-search-highlight ()
  "Search highlighting is only available with the `evil-search' module."
  (evil-collection-test--with-unimpaired
    (let ((evil-ex-search-highlight-all t))
      (let ((evil-search-module 'isearch))
        (should-error (execute-kbd-macro "yoh") :type 'user-error)
        (evil-normal-state)
        (should evil-ex-search-highlight-all))
      (let ((evil-search-module 'evil-search)
            (evil-ex-search-pattern (evil-ex-make-search-pattern "t")))
        (execute-kbd-macro "[oh")
        (should (evil-ex-hl-active-p 'evil-ex-search))
        (execute-kbd-macro "yoh")
        (should-not evil-ex-search-highlight-all)
        (should-not (evil-ex-hl-active-p 'evil-ex-search))))))

;;; evil-collection-test.el ends here
