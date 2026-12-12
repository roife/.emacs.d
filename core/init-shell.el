;;; -*- lexical-binding: t -*-

;; [eshell] Emacs command shell
(use-package esh-mode
  :defines eshell-prompt-function
  :functions eshell/alias
  :hook (eshell-mode . compilation-shell-minor-mode)
  :bind (("C-`" . +eshell-toggle)
         ("C-·" . +eshell-toggle)
         :map eshell-mode-map
         ("M-s" . consult-history))
  :config
  (setq
   ;; banner
   eshell-banner-message ""

   ;; scrolling
   eshell-scroll-to-bottom-on-input 'all
   eshell-scroll-to-bottom-on-output 'all

   ;; exit
   eshell-kill-processes-on-exit t

   ;; history
   eshell-hist-ignoredups t
   eshell-input-filter #'eshell-input-filter-initial-space

   ;; Aliases are defined below in Lisp.
   eshell-aliases-file nil

   ;; em-glob
   eshell-glob-case-insensitive t
   eshell-error-if-no-glob t

   ;; prefer eshell functions
   eshell-prefer-lisp-functions t

   ;; Visual commands require a proper terminal. Eshell can't handle that
   eshell-visual-commands '("top" "htop" "telnet")
   eshell-visual-subcommands '(("git" "help" "lg" "log" "diff" "show"))

   ;; Completion like bash
   eshell-cmpl-ignore-case t
   eshell-cmpl-cycle-completions nil)

  (defun +eshell-popup-close-window-h ()
    "Close the popup window when its Eshell buffer exits."
    (when-let* ((win (get-buffer-window (current-buffer))))
      (ignore-errors (delete-window win))))

  (defun +eshell-toggle (&optional arg)
    "Toggle a persistent Eshell (or Ghostel with prefix ARG) popup window."
    (interactive "P")
    (let* ((project (project-current))
           (dir-name (directory-file-name default-directory))
           (root (if project (project-root project) dir-name))
           (root-name (file-name-nondirectory (directory-file-name root)))
           (remote (and arg (file-remote-p root)))
           (remote-suffix (when remote
                            (format "@%s" (string-trim remote "/" ":"))))
           (popup-buffer-name (format "%s-popup: %s%s"
                                      (if arg "Ghostel" "Eshell")
                                      root-name
                                      (or remote-suffix "")))
           (win (get-buffer-window popup-buffer-name)))
      (if win
          (if (eq (selected-window) win)
              (ignore-errors (delete-window win))
            (select-window win))
        (let ((display-buffer-alist
               (cons `(,(concat "\\`" (regexp-quote popup-buffer-name) "\\'")
                       (display-buffer-reuse-window display-buffer-at-bottom)
                       (inhibit-same-window . t)
                       (window-height . 0.5))
                     display-buffer-alist)))
          (if arg
              (with-current-buffer (ghostel-project)
                (display-buffer (current-buffer)))
            (require 'eshell)
            (let ((eshell-buffer-name popup-buffer-name))
              (with-current-buffer (eshell)
                (unless (string= dir-name (directory-file-name default-directory))
                  (eshell/cd dir-name)
                  (eshell-send-input))
                (add-hook! eshell-exit-hook :local
                  #'+eshell-popup-close-window-h))))))))

  (add-hook! eshell-first-time-mode-hook
    (defun +eshell/define-alias ()
      "Define alias for eshell"
      (pcase-dolist (`(,name . ,command)
                     '((eshell/f . find-file)
                       (eshell/fo . find-file-other-window)
                       (eshell/d . dired)
                       (eshell/q . eshell/exit)
                       (eshell/vim . find-file)
                       (eshell/vi . find-file)))
        (defalias name command))
      (pcase-dolist (`(,name . ,definition)
                     '(("l" . "ls -lah $*")
                       ("ll" . "ls -laG $*")
                       ("rg" . "rg --color=always $*")
                       ("gst" . "git status $*")
                       ("ga" . "git add $*")
                       ("gc" . "git commit $*")
                       ("gp" . "git push $*")
                       ("gb" . "git branch $*")
                       ("gch" . "git checkout $*")
                       ("gcb" . "git checkout -b $*")))
        (eshell/alias name definition))))

  ;;; A bunch of eshell functions
  ;; [emacs, e, ec, ecc]
  (defun eshell/emacs (&rest args)
    "Open a file (ARGS) in Emacs."
    (if (null args)
        ;; If I just ran "emacs"
        (bury-buffer)
      ;; We have to expand the file names or else naming a directory in an
      ;; argument causes later arguments to be looked for in that directory,
      ;; not the starting directory
      (mapc #'find-file (mapcar #'expand-file-name (flatten-tree (reverse args))))))
  (defalias 'eshell/e #'eshell/emacs)
  (defalias 'eshell/ec #'eshell/emacs)

  ;; [ebc]
  (defun eshell/ebc (&rest args)
    "Compile a file (ARGS) in Emacs. Use `compile' to do background make."
    (if (eshell-interactive-output-p)
        (let* ((env (eshell-copy-environment))
               (compilation-process-setup-function
                (lambda ()
                  (setq process-environment env))))
          (compile (eshell-flatten-and-stringify args))
          (pop-to-buffer next-error-last-buffer))
      (throw 'eshell-replace-command
             (let ((l (eshell-stringify-list (flatten-tree args))))
               (eshell-parse-command (car l) (cdr l))))))
  (put 'eshell/ebc 'eshell-no-numeric-conversions t)

  ;; [less, more]
  (defun eshell/less (&rest args)
    "Invoke `view-file' on a file (ARGS).
\"less +42 foo\" will go to line 42 in the buffer for foo."
    (while args
      (if (string-match "\\`\\+\\([0-9]+\\)\\'" (car args))
          (let* ((line (string-to-number (match-string 1 (pop args))))
                 (file (pop args)))
            (+eshell-view-file file)
            (forward-line line))
        (+eshell-view-file (pop args)))))
  (defalias 'eshell/more #'eshell/less)

  ;; [bat]
  (defun eshell/bat (file)
    "cat FILE with syntax highlight."
    (with-temp-buffer
      (insert-file-contents file)
      (let ((buffer-file-name file))
        (delay-mode-hooks (set-auto-mode) (font-lock-ensure)))
      (buffer-string)))

  ;; [bd]
  (defun eshell/bd ()
    "cd to parent directory with completions."
    (let ((dir default-directory)
          dirs)
      (while (not (string-empty-p dir))
        (push (file-name-directory dir) dirs)
        (setq dir (substring dir 0 -1)))
      (let ((dir (completing-read "Directory: " dirs nil t)))
        (eshell/cd dir))))


  ;; view file
  (defun +eshell-view-file (file)
    "View FILE.  A version of `view-file' which properly resets the eshell prompt."
    (interactive "fView file: ")
    (unless (file-exists-p file) (error "%s does not exist" file))
    (let ((buffer (find-file-noselect file)))
      (if (eq (get (buffer-local-value 'major-mode buffer) 'mode-class)
              'special)
          (progn
            (switch-to-buffer buffer)
            (message "Not using View mode because the major mode is special"))
        (let ((undo-window (list (window-buffer) (window-start)
                                 (+ (window-point)
                                    (length (funcall eshell-prompt-function))))))
          (switch-to-buffer buffer)
          (view-mode-enter (cons (selected-window) (cons nil undo-window))
                           'kill-buffer)))))

  ;; Sync buffer name
  (add-hook! (eshell-directory-change-hook eshell-mode-hook)
    (defun +eshell-sync-dir-buffer-name ()
      "Change eshell buffer name by directory change."
      (when (and (equal major-mode 'eshell-mode)
                 ;; avoid renaming buffer name like Eshell-popup: ...
                 (not (string-match-p "^Eshell-popup: " (buffer-name))))
        (rename-buffer (concat "Esh: " (abbreviate-file-name default-directory)) t)))))


;; [esh-syntax-highlighting] Fish-like syntax highlighting
(use-package eshell-syntax-highlighting
  :straight t
  :hook (eshell-mode . eshell-syntax-highlighting-mode))


;; [eshell-z] `cd' to frequent directory in `eshell'
(use-package eshell-z
  :straight t
  :after eshell
  :commands (eshell/z))


(use-package esh-autosuggest-corfu
  :straight (:host github :repo "roife/esh-autosuggest-corfu")
  :hook (eshell-mode . esh-autosuggest-corfu-mode))


(use-package esh-help
  :straight t
  :preface
  (defun +eshell-setup-esh-help-eldoc ()
    "Use `esh-help' as the Eldoc backend in Eshell."
    (require 'esh-help)
    (add-hook 'eldoc-documentation-functions #'esh-help-eldoc-command nil t))
  :hook ((eshell-mode . +eshell-setup-esh-help-eldoc)
         (eshell-mode . eldoc-mode))
  :config
  (defadvice! +eshell-esh-help-eldoc-man-minibuffer-string-a (cmd)
    :override #'esh-help-eldoc-man-minibuffer-string
    (if-let* ((cache-result (gethash cmd esh-help-man-cache)))
        (unless (eql 'none cache-result)
          cache-result)
      (let ((str (split-string (esh-help-man-string cmd) "\n")))
        (if (equal (concat "No manual entry for " cmd) (car str))
            (ignore (puthash cmd 'none esh-help-man-cache))
          (puthash
           cmd (when-let* ((str (seq-drop-while (lambda (s) (not (string-match-p "^SYNOPSIS$" s))) str))
                           (str (nth 1 str)))
                 (substring str (string-match-p "[^\s\t]" str)))
           esh-help-man-cache))))))


;; [esh-tldr] Browse local tldr pages
(use-package esh-tldr
  :straight (:host github :repo "roife/esh-tldr")
  :commands (esh-tldr esh-tldr-dwim consult-esh-tldr)
  :bind ("C-h t" . esh-tldr-dwim)
  :config
  (setq esh-tldr-use-tempel t))


(use-package eshell-did-you-mean
  :straight t
  :after esh-mode
  :demand t
  :config
  (eshell-did-you-mean-setup)
  ;; HACK: `pcomplete-completions' returns a function, but
  ;;   `eshell-did-you-mean--get-all-commands' unconditionally expects it to
  ;;   return a list of strings, causing wrong-type-arg errors in many cases.
  ;;   `all-completions' handles all these cases.
  (defadvice! +eshell--fix-eshell-did-you-mean-a (&rest _)
    :override #'eshell-did-you-mean--get-all-commands
    (unless eshell-did-you-mean--all-commands
      (setq eshell-did-you-mean--all-commands
            (all-completions "" (pcomplete-completions))))))


(use-package ghostel
  :straight t
  :preface
  (defun +ghostel-send-C-k-and-kill ()
    "Send `C-k' to ghostel.
Like normal Emacs `C-k'.  Kill to end of line and put content in kill-ring."
    (interactive)
    (kill-ring-save (point) (line-end-position))
    (ghostel-send-key "k" "ctrl"))

  (defun +ghostel-history-prev ()
    "Send `C-p' to Ghostel for previous shell history entry."
    (interactive)
    (ghostel-send-key "p" "ctrl"))

  (defun +ghostel-history-next ()
    "Send `C-n' to Ghostel for next shell history entry."
    (interactive)
    (ghostel-send-key "n" "ctrl"))

  :bind (("C-x m" . ghostel)
         :map ghostel-semi-char-mode-map
         ("C-g"  . keyboard-quit)
         ("C-k"  . +ghostel-send-C-k-and-kill)
         ;; I'm used to go up/down the shell history with M-n/p from eshell
         ;; Simulate this behavior in ghostel by sending C-p and C-n
         ("M-p" . +ghostel-history-prev)
         ("M-n" . +ghostel-history-next)
         :map project-prefix-map
         ("m" . ghostel-project)
         ("M" . ghostel-project-list-buffers))
  :init
  (setq ghostel-module-directory
        (no-littering-expand-var-file-name "ghostel/")
        ghostel-module-auto-install 'download
        ghostel-enable-osc52 t
        ghostel-max-scrollback (* 50 1024 1024))
  (with-eval-after-load 'project
    (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t)
    (add-to-list 'project-switch-commands '(ghostel-project-list-buffers "Ghostel buffers") t))
  :config
  (make-directory ghostel-module-directory t)
  (defadvice! +ghostel-project-popup-buffer-name (_orig root)
    :around #'ghostel--project-buffer-name
    "Name `ghostel-project' buffers as Popper popup buffers for ROOT."
    (let* ((project-name (file-name-nondirectory
                          (directory-file-name root)))
           (remote (file-remote-p root))
           (remote-suffix (when remote
                            (format "@%s" (string-trim remote "/" ":")))))
      (format "Ghostel-popup: %s%s" project-name (or remote-suffix ""))))

  (add-to-list 'ghostel-eval-cmds '("magit-status-setup-buffer" magit-status-setup-buffer)))


(use-package ghostel-eshell
  :hook (eshell-load . ghostel-eshell-visual-command-mode))
