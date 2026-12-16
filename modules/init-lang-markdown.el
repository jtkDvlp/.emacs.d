;;; init-lang-markdown.el --- Markdown -*- lexical-binding: t; -*-

;;; Commentary:

;; md-mode for Markdown, on trial: styled while editable, and C-c C-v
;; renders the buffer in place, tables included, without a browser.
;; markdown-mode stays at hand (M-x markdown-mode, gfm-mode).

;;; Code:

(declare-function md-mode-show-source "md-mode")
(declare-function md-mode-render "md-mode")
(defvar ediff-buffer-A)
(defvar ediff-buffer-B)
(defvar ediff-buffer-C)

(use-package
  textui
  :ensure (:host github :repo "yibie/textui"))

;; WATCHOUT: md-mode sets `truncate-lines' itself on every
;; fontification, so that wide table rows stay reachable by scrolling
;; sideways; `toggle-truncate-lines' lasts only until the next redisplay.
;; md-mode lets lines wrap only under `visual-line-mode'.  An advice
;; rather than a remap, which keys follow but M-x does not.
(defun jtk-markdown-toggle-wrapping (toggle &rest args)
  "In md-mode toggle `visual-line-mode', elsewhere call TOGGLE with ARGS.
Meant as advice around `toggle-truncate-lines'."
  (if (derived-mode-p 'md-mode)
      (visual-line-mode 'toggle)
    (apply toggle args)))

(advice-add 'toggle-truncate-lines :around #'jtk-markdown-toggle-wrapping)

(use-package
  md-mode
  :ensure (:host github :repo "yibie/md-mode")
  :mode
  ("\\.\\(md\\|markdown\\)\\'" . md-mode)

  ;; NOTE: The rendered view wraps long lines, as one reads it; the edit
  ;; view keeps them whole, so table rows stay on one line.
  :custom
  (md-render-wrap-lines t)

  ;; NOTE: Rendering is to Markdown what evaluating the buffer is to
  ;; code, so it takes that key as well as md-mode's own C-c C-v.
  :bind
  (:map md-mode-map
        ("C-c M-k" . md-mode-toggle-markup)))

;; NOTE: ediff compares the source.  It takes a buffer already open as
;; it is, so a file in the rendered view was compared as rendered:
;; tables as frames, links without their target.  The view comes back
;; when ediff quits.
(defvar-local jtk-markdown--rendered-before-ediff nil
  "Non-nil if ediff switched this buffer from the rendered view.")

(defun jtk-markdown-ediff-show-source ()
  "Show the source of a rendered Markdown buffer that ediff compares.
Meant for `ediff-prepare-buffer-hook'."
  (when (bound-and-true-p md-render-view-mode)
    (md-mode-show-source)
    (setq jtk-markdown--rendered-before-ediff t)))

(defun jtk-markdown-ediff-render-again ()
  "Render again the buffers `jtk-markdown-ediff-show-source' switched.
Meant for `ediff-quit-hook', run in ediff's control buffer."
  (dolist (buffer (list ediff-buffer-A ediff-buffer-B ediff-buffer-C))
    (when (and (buffer-live-p buffer)
               (buffer-local-value 'jtk-markdown--rendered-before-ediff
                                   buffer))
      (with-current-buffer buffer
        (setq jtk-markdown--rendered-before-ediff nil)
        (md-mode-render)))))

(add-hook 'ediff-prepare-buffer-hook #'jtk-markdown-ediff-show-source)
;; WATCHOUT: Ahead of `ediff-cleanup-mess', which kills the control
;; buffer and with it the names of the buffers.  ediff puts that first
;; when it loads, hence added after: `add-hook' puts it first in turn.
(with-eval-after-load 'ediff-init
  (add-hook 'ediff-quit-hook #'jtk-markdown-ediff-render-again))

(use-package
  markdown-mode
  :commands (markdown-mode gfm-mode)
  :init (setq markdown-command "multimarkdown"))

(provide 'init-lang-markdown)

;;; init-lang-markdown.el ends here
