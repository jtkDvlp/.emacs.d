;;; init-vc.el --- Version control -*- lexical-binding: t; -*-

;;; Commentary:

;; magit, including pushes for review to Gerrit; magit-blame colours
;; its headings (and in the GUI the fringe) by the age of the commit.

;;; Code:

(use-package
  magit
  :custom
  (magit-display-buffer-function #'jtk-vc-display-buffer)
  ;; NOTE: q brings back the windows as they were before the buffer
  ;; showed up, the full-frame status and logs included.
  (magit-bury-buffer-function #'magit-restore-window-configuration)
  ;; NOTE: A hunk takes the colours of its file's mode once the cursor
  ;; reaches it, from the file as it was and as it is; on a file's
  ;; heading, all hunks of that file.  Experimental in magit and done
  ;; synchronously.  Opening a diff of 23 files (53 hunks) took 0.11 s so
  ;; against 0.72 s for all at once and 0.06 s without; reaching a hunk
  ;; of another file 0.2 s (Emacs 31.1, cloud, batch).
  (magit-diff-fontify-hunk t)
  (magit-diff-use-indicator-faces t)

  :bind
  (:prefix-map jtk-vc-map
   :prefix "M-v"
   :prefix-docstring "Git: status, logs and blame."
   ("g" . magit-status)
   ("l" . magit-log-current)
   ("L" . magit-log-all)
   ("b" . magit-blame)
   ("B" . magit-log-buffer-file))

  :init
  (defun jtk-vc-display-buffer (buffer)
    "Display the magit BUFFER; status and logs fill the frame."
    (if (with-current-buffer buffer
          (derived-mode-p 'magit-status-mode 'magit-log-mode))
        (let ((window (display-buffer buffer
                                      '((display-buffer-reuse-window
                                         display-buffer-same-window
                                         display-buffer-pop-up-window)))))
          (delete-other-windows window)
          window)
      (magit-display-buffer-traditional buffer)))

  (defun jtk-vc-gerrit-push-to-branch (source target)
    "Push SOURCE, a branch or commit, to Gerrit for review on TARGET."
    (interactive
     (list (magit-read-local-branch-or-commit "Push")
           (magit-read-local-branch-or-commit "On")))
    (magit-git-command-topdir
     (format "git push origin %s:refs/for/%s" source target)))

  (defun jtk-vc-gerrit-push (source)
    "Push SOURCE, a branch or commit, to Gerrit for review on itself."
    (interactive
     (list (magit-read-local-branch-or-commit "Push")))
    (jtk-vc-gerrit-push-to-branch source source))

  (defun jtk-vc-gerrit-push-current-branch ()
    "Push the current branch to Gerrit for review."
    (interactive)
    (jtk-vc-gerrit-push (magit-get-current-branch)))

  :config
  (transient-append-suffix 'magit-push "e"
    '("P" "Push current branch to Gerrit" jtk-vc-gerrit-push-current-branch))
  (transient-append-suffix 'magit-push "e"
    '("U" "Push branch / commit to Gerrit" jtk-vc-gerrit-push))
  (transient-append-suffix 'magit-push "e"
    '("A" "Push branch / commit to Gerrit on branch"
      jtk-vc-gerrit-push-to-branch))

  ;; WATCHOUT: doom-one colours the text of added and removed lines
  ;; green and red, in bold; their code would stay so where its mode
  ;; gives no colour.  `magit-diff-specify-hunk-foreground' does not
  ;; reach a theme's faces, hence taken away here, once magit's faces
  ;; exist; the background and the indicators still tell the lines
  ;; apart.  Loading a theme again brings the colours back.
  (dolist (face '(magit-diff-added magit-diff-added-highlight
                  magit-diff-removed magit-diff-removed-highlight))
    (set-face-attribute face nil
                        :foreground 'unspecified :weight 'unspecified)))

;; NOTE: Enabled once magit-blame is loaded rather than on
;; `magit-blame-mode-hook', as its README has it: the mode puts its own
;; function on that hook while the hook runs, so the first blame would
;; stay uncoloured.
(use-package
  magit-blame-color-by-age
  :ensure (:host github :repo "jdtsmith/magit-blame-color-by-age")
  :after magit-blame
  :config
  (magit-blame-color-by-age-mode))

(provide 'init-vc)

;;; init-vc.el ends here
