;;; init-git.el --- Git integration -*- lexical-binding: t; -*-

(use-package magit
  :bind
  (("C-x g" . magit-status)
   ("C-c g l" . magit-log-current)
   ("C-c g b" . magit-blame))
  :custom
  (magit-diff-refine-hunk 'all)
  (magit-display-buffer-function
   #'magit-display-buffer-fullframe-status-v1))

(use-package diff-hl
  :init
  (global-diff-hl-mode +1)
  (global-diff-hl-show-hunk-mouse-mode +1)
  (diff-hl-margin-mode +1)
  :hook ((magit-pre-refresh . diff-hl-magit-pre-refresh)
         (magit-post-refresh . diff-hl-magit-post-refresh)
         (dired-mode . diff-hl-dired-mode)))

(provide 'init-git)
;;; init-git.el ends here
