;;; -*- lexical-binding: t -*-

(defun cargo-xtask-install-server ()
  (interactive)
  (let ((default-directory (locate-dominating-file default-directory "crates")))
    (if (and default-directory
             (string= (file-name-nondirectory (directory-file-name default-directory)) "rust-analyzer"))
        (compile "cargo xtask install --server --mimalloc")
      (message "Not in rust-analyzer project"))))

(with-eval-after-load 'rust-mode
  (keymap-set rust-mode-map "C-c C-x C-i" #'cargo-xtask-install-server))
(with-eval-after-load 'rust-ts-mode
  (keymap-set rust-ts-mode-map "C-c C-x C-i" #'cargo-xtask-install-server))

(defun restart-eglot-and-switch-logs ()
  "Restart Eglot in the current buffer and display its events buffer."
  (interactive)
  (require 'eglot)
  (if-let* ((server (eglot-current-server)))
      (eglot-reconnect server)
    (call-interactively #'eglot))
  (when-let* ((server (eglot-current-server))
              (log-buffer (eglot-events-buffer server)))
    (let ((current-window (selected-window))
          (log-window (or (get-buffer-window log-buffer)
                          (split-window-right))))
      (set-window-buffer log-window log-buffer)
      (select-window current-window))))
