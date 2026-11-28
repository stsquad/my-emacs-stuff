;;; my-python --- Python configuration
;;
;; Copyright (C) 2014 Alex Bennée
;;
;; Author: Alex Bennée <alex@bennee.com>
;;
;; This file is not part of GNU Emacs.
;;
;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.
;;
;;; Commentary:
;;
;; There are two python modes, one supplied with Emacs (python.el) and
;; a Python community one called python-mode.el. elpy works with the
;; Emacs version. Annoyingly both these modes clash so hi-jinks can
;; ensue when your not sure what you are running.
;;
;;; Code:

(require 'use-package)
(require 'my-flycheck)

;; https://stackoverflow.com/questions/2905575/emacs-pass-arguments-to-inferior-python-shell-during-buffer-evaluation
(defun my-python-send-buffer-with-my-args (args)
  (interactive "sPython arguments: ")
  (let ((source-buffer (current-buffer)))
    (with-temp-buffer
      (insert "import sys; sys.argv = '''" args "'''.split()\n")
      (insert-buffer-substring source-buffer)
      (python-shell-send-buffer t))))

(defun my-return-source-if-in-qemu-tree()
  "Return the root of source when in QEMU code."
  (when-let ((src (expand-file-name (locate-dominating-file default-directory ".git"))))
    (if (file-exists-p (concat src "/qemu-options.hx"))
        src)))

(defun my-set-qemu-python-path()
  "Set local python environment for QEMU."
  (when-let ((root (my-return-source-if-in-qemu-tree)))
    (setq-local process-environment (copy-sequence process-environment))
    (setenv "PYTHONPATH" (concat (expand-file-name "python" root) ":"
                                 (expand-file-name "tests/functional" root)))))

(use-package python
  :bind (:map python-mode-map
              ("C-c C-a" . my-python-send-buffer-with-my-args))
  :hook ((python-mode python-ts-mode) . my-set-qemu-python-path)
  :config
  (setq python-shell-interpreter "python3"
        python-shell-interpreter-args "-i"))


(provide 'my-python)
;;; my-python.el ends here
