;;; -*- lexical-binding: t -*-

;; [kill-ring]
(setq
 ;; Do not add the duplicates that the same as the last one to kill-ring
 kill-do-not-save-duplicates t
 ;; Save clipboard contents into kill-ring before replace them
 save-interprogram-paste-before-kill t)

(kill-ring-deindent-mode)


;; Make script file executable with `chmod +x' after save
(add-hook! after-save-hook #'executable-make-buffer-file-executable-if-script-p)


;; [autorevert]
(use-package autorevert
  :hook (find-file . +auto-revert-mode)
  :config
  (setq auto-revert-verbose t
        auto-revert-use-notify nil
        auto-revert-stop-on-user-input nil
        ;; Only prompts for confirmation when buffer is unsaved.
        revert-without-query (list "."))

  (defun +auto-revert-buffer-h (&rest _)
    "Auto revert current buffer when it is stale."
    (unless (or (active-minibuffer-window)
                (and (not auto-revert-remote-files)
                     buffer-file-name
                     (file-remote-p buffer-file-name)))
      (let ((auto-revert-mode t))
        (auto-revert-handler))))

  (defun +auto-revert-window-buffer-h (window &rest _)
    "Auto revert WINDOW's buffer when it is stale."
    (when (window-live-p window)
      (with-current-buffer (window-buffer window)
        (+auto-revert-buffer-h))))

  (defun +auto-revert-selected-window-h (&optional frame)
    "Auto revert the selected window's buffer in FRAME."
    (+auto-revert-window-buffer-h
     (frame-selected-window (or frame (selected-frame)))))

  (defun +auto-revert-visible-buffers-h (&rest _)
    "Auto revert visible stale buffers."
    (dolist (buffer (delete-dups (mapcar #'window-buffer (window-list-1 nil 'no-minibuf t))))
      (with-current-buffer buffer
        (+auto-revert-buffer-h))))

  (defun +auto-revert-focus-change-h ()
    "Auto revert visible stale buffers when a frame gains focus."
    (when (frame-focus-state)
      (+auto-revert-visible-buffers-h)))

  (define-minor-mode +auto-revert-mode
    "A lazy alternative to `global-auto-revert-mode'."
    :global t
    (when global-auto-revert-mode
      (setq +auto-revert-mode nil))
    (let ((fn (if +auto-revert-mode #'add-hook #'remove-hook)))
      (funcall fn 'window-buffer-change-functions #'+auto-revert-window-buffer-h)
      (funcall fn 'window-selection-change-functions #'+auto-revert-selected-window-h)
      (funcall fn 'after-save-hook #'+auto-revert-visible-buffers-h)
      (funcall fn 'server-switch-hook #'+auto-revert-buffer-h)
      (funcall fn 'magit-post-refresh-hook #'+auto-revert-visible-buffers-h))
    (if +auto-revert-mode
        (add-function :after after-focus-change-function #'+auto-revert-focus-change-h)
      (remove-function after-focus-change-function #'+auto-revert-focus-change-h))))


;; [ws-butler] Remove trailing whitespace with lines touched
(use-package ws-butler
  :straight t
  :hook ((prog-mode markdown-ts-mode) . ws-butler-mode))


;; [editorconfig] Respect project-local formatting rules
(use-package editorconfig
  :hook (after-init . editorconfig-mode))


;; [apheleia] Format buffers asynchronously without moving point
(use-package apheleia
  :straight t
  :bind (("C-c r f" . apheleia-format-buffer))
  :hook (after-init . apheleia-global-mode)
  :config
  (setq apheleia-hide-log-buffers t))


;; [ispell] Spell-checker backend
(use-package ispell
  :preface
  (defun +ispell-org-skip-regions-h ()
    "Exclude Org blocks and inline markup from spell checking."
    (setq-local ispell-skip-region-alist
                (append '((org-property-drawer-re)
                          ("~" "~") ("=" "=")
                          ("^#\\+BEGIN_SRC" "^#\\+END_SRC")
                          ("\\\\(" "\\\\)") ("\\[" "\\]")
                          ("^\\\\begin{[^}]+}" "^\\\\end{[^}]+}"))
                        ispell-skip-region-alist)))

  (defun +ispell-markdown-skip-regions-h ()
    "Exclude Markdown code and inline markup from spell checking."
    (setq-local ispell-skip-region-alist
                (append '(("`" "`")
                          ("^```" "^```")
                          ("{{" "}}")
                          ("\\\\(" "\\\\)") ("\\[" "\\]")
                          ("^\\\\begin{[^}]+}" "^\\\\end{[^}]+}"))
                        ispell-skip-region-alist)))
  :hook ((org-mode . +ispell-org-skip-regions-h)
         ((markdown-mode markdown-ts-mode) . +ispell-markdown-skip-regions-h))
  :config
  (setq ispell-program-name "aspell"
        ispell-extra-args nil
        ispell-dictionary "en_US"
        ispell-personal-dictionary (no-littering-expand-var-file-name "ispell/.pws")))


;; [flyspell] Spell-checking overlays for writing modes
(use-package flyspell
  :hook ((org-mode markdown-mode markdown-ts-mode typst-ts-mode
                   tex-mode TeX-mode) . flyspell-mode)
  :bind (:map flyspell-mode-map
              ("C-c s ]" . flyspell-goto-next-error)
              ("C-c s [" . +flyspell-goto-previous-error)
              ("C-c s s" . flyspell-auto-correct-word)
              ("C-;" . nil)
              ("C-," . nil)
              ("C-." . nil))
  :config
  (defun +flyspell-goto-previous-error ()
    "Go to the previous Flyspell error."
    (interactive)
    (flyspell-goto-next-error t))

  (setq flyspell-issue-message-flag nil
        flyspell-issue-welcome-flag nil
        flyspell-use-meta-tab nil
        flyspell-delay-use-timer t))


;; [ediff] Diff & patch
(use-package ediff
  :hook ((ediff-before-setup . +ediff-save-window-config)
         ((ediff-quit ediff-suspend) . +ediff-restore-window-config))
  :config
  ;; unfold outlines when using ediff
  (with-eval-after-load 'outline
    (add-hook! ediff-prepare-buffer-hook #'outline-show-all))

  ;; Restore window config after quitting ediff
  (defvar +ediff-saved-window-config nil)
  (defun +ediff-save-window-config ()
    (setq +ediff-saved-window-config (current-window-configuration)))
  (defun +ediff-restore-window-config ()
    (when (window-configuration-p +ediff-saved-window-config)
      (set-window-configuration +ediff-saved-window-config)))

  (setq ediff-window-setup-function 'ediff-setup-windows-plain
        ediff-split-window-function 'split-window-horizontally
        ediff-merge-split-window-function 'split-window-horizontally
        ediff-highlight-all-diffs t
        ;; turn off whitespace checking
        ediff-diff-options "-w"))


;; [codediff] Editable comparisons and merge views for Ediff
(use-package codediff
  :straight `(codediff :type git :host github :repo "roife/codediff"
                       :files ("codediff*.el"
                               ,(concat "native/target/release/"
                                        (unless (eq system-type 'windows-nt) "lib")
                                        "codediff_native" module-file-suffix))
                       :pre-build ("cargo" "build" "--manifest-path" "native/Cargo.toml"
                                   "--release" "--locked"))
  :demand t
  :config
  (with-eval-after-load 'ediff
    (codediff-ediff-mode 1)))


;; [elec-pair] Automatic parenthesis pairing
(use-package elec-pair
  :preface
  (defun +electric-pair-shell-setup ()
    "Pair delimiters within shell input fields, ignoring process output."
    (setq-local electric-pair-field-search-size 4096)
    (electric-pair-local-mode 1))
  :hook (((prog-mode conf-mode yaml-ts-mode org-mode markdown-ts-mode minibuffer-mode) . electric-pair-local-mode)
         ((comint-mode eshell-mode) . +electric-pair-shell-setup)))


;; [mwim] Better C-a C-e for programming
(use-package mwim
  :straight t
  :bind (([remap move-beginning-of-line] . mwim-beginning-of-code-or-line)
         ([remap move-end-of-line] . mwim-end-of-code-or-line)))


;; [beginend] Better M-< M-> for programming
(use-package beginend
  :straight t
  :hook (after-init . beginend-global-mode)
  :config
  (beginend-define-mode telega-root-mode
    (progn
      (goto-char (max (point-min)
                      (1- telega-root-view--ewocs-marker)))
      (telega-button-forward 1 nil 'no-error))
    (progn
      (telega-button-backward 1 nil 'no-error)))

  ;; Install explicitly in case `beginend-global-mode' is already enabled.
  (add-hook! telega-root-mode-hook #'beginend-telega-root-mode))


;; Alternatives to [hungry-delete]
(setq backward-delete-char-untabify-method 'hungry)


;; [subword] Handling capitalized subwords
(use-package subword
  :hook ((prog-mode minibuffer-setup) . subword-mode))


;; [easy-kill] Kill & Mark things easily, extends functionality of M-w
(use-package easy-kill
  :straight t
  :bind (([remap kill-ring-save] . easy-kill)
         ([remap mark-sexp] . easy-mark)))


;; [sudo-edit] edit file with su permissions
(use-package sudo-edit
  :straight t
  :config
  (sudo-edit-indicator-mode 1))


;; [puni]
(use-package puni
  :straight t
  :hook ((prog-mode sgml-mode nxml-mode tex-mode eval-expression-minibuffer-setup) . puni-mode)
  :bind (:map puni-mode-map
              ("DEL" . +puni-hungry-delete))
  :config
  (defun +puni-hungry-delete ()
    (interactive)
    (if (looking-back "^[[:blank:]]+" (line-beginning-position))
        (let* ((puni-mode nil)
               (original-func (key-binding (kbd "DEL"))))
          ;; original-func is what `DEL' would be if puni-mode were disabled
          (if (eq original-func 'delete-backward-char)
              (backward-delete-char-untabify 1)
            (call-interactively original-func)))
      (puni-backward-delete-char))))

;; [dtrt-indent] Detect indentation size
(use-package dtrt-indent
  :straight t
  :hook (prog-mode . dtrt-indent-mode))

;; [dogears] Jump to the last edit location
(use-package dogears
  :straight t
  :hook (after-init . dogears-mode)
  :bind (("M-g d" . dogears-go)
         ("M-g M-b" . dogears-back)
         ("M-g M-f" . dogears-forward)
         ("M-g M-d" . dogears-list)
         ("M-g M-D" . dogears-sidebar))
  :config
  (setq dogears-idle 1
        dogears-limit 200
        dogears-position-delta 20
        dogears-functions '(find-file
                            recenter-top-bottom
                            other-window switch-to-buffer
                            aw-select
                            windmove-do-window-select
                            tab-bar-select-tab
                            pop-to-mark-command
                            pop-global-mark
                            xref-go-back
                            xref-find-definitions
                            xref-find-references))

  (defadvice! +dogears--keep-record-style-only-a (fn &rest args)
    :around #'dogears--place
    (mapcar (lambda (item)
              (cond ((stringp item) (substring-no-properties item))
                    ((and (consp item) (stringp (cdr item)))
                     (cons (car item) (substring-no-properties (cdr item))))
                    (t item)))
            (apply fn args)))

  (defadvice! +dogears--format-record-a (record)
    :override #'dogears--format-record
    (apply #'format
           "%s %-3.3s %-30.30s %-30.30s %-0.15s %0.0s %0.0s%-s"
           (dogears--format-record-list record)))

  (defadvice! +dogears--relevance-without-remote-access-a (fn record)
    :around #'dogears--relevance
    (let ((filename (map-elt (cdr record) 'filename)))
      (if (and (stringp filename) (file-remote-p filename))
          ;; In particular, do not ask Tramp to expand the remote `~' or
          ;; let `project-current' inspect the remote directory.
          (let (file-name-handler-alist)
            (funcall fn record))
        (funcall fn record))))

  (defvar consult--source-dogears
    (list :name "Dogears"
          :narrow ?d
          :category 'dogears
          :items (lambda ()
                   (mapcar (lambda (place)
                             (propertize (dogears--format-record place)
                                         'consult--candidate place))
                           dogears-list))
          :action (lambda (cand)
                    (dogears-go (get-text-property 0 'consult--candidate cand)))))
  (with-eval-after-load 'consult
    (add-to-list 'consult-buffer-sources 'consult--source-dogears 'append)))


;; [expreg]
(use-package expreg
  :straight t
  :bind (("C-=" . expreg-expand)
         ("C--" . expreg-contract)))
