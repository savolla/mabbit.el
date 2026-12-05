;;; mabbit-evil.el --- Evil key bindings for mabbit.el  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Version: 0.3.0
;; Package-Requires: ((emacs "29.1") (evil "1.15"))
;; Keywords: tools comm
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of mabbit.el.

;;; Commentary:

;; Evil support for mabbit.el.  It is loaded automatically once both
;; evil and mabbit.el are present (see `mabbit-evil-auto-setup').
;;
;; The buffers are read-only views, so they start in Motion state and
;; all of evil's movement and search keys (`j' `k' `gg' `G' `/' `n' `N'
;; `C-d' ...) keep working.  Commands live on keys evil does not need
;; here, mostly behind `g', in the way evil-collection treats Magit:
;;
;;   RET  visit               TAB / za  toggle section    zo / zc  open / close
;;   C-j / C-k  next / previous section
;;   gj / gk  next / previous sibling     gh  parent section
;;   gr  refresh              ga  toggle auto refresh
;;   gv  view menu            ?   command menu
;;   gp  peek messages        gP  publish
;;   c   create               e   edit            x  delete / revoke / close
;;   X   purge                R   restart shovel  gw  set user password
;;   gf  filter by name       gs  sort queues     gV  choose vhost
;;   gC  switch broker        q   quit window
;;
;; The message compose buffer starts in Insert state; finish it with
;; `C-c C-c' (send) or `C-c C-k' (cancel) as usual.

;;; Code:

(require 'evil)
(require 'mabbit)

(defcustom mabbit-evil-initial-state 'motion
  "Evil state in which mabbit.el buffers start.
Motion is right for read-only views.  Use `emacs' to get the plain
Emacs bindings back inside these buffers."
  :type '(choice (const motion) (const normal) (const emacs))
  :group 'mabbit)

(defconst mabbit-evil-bindings
  '(("RET"    . mabbit-visit)
    ("TAB"    . magit-section-toggle)
    ("<tab>"  . magit-section-toggle)
    ("za"     . magit-section-toggle)
    ("zo"     . magit-section-show)
    ("zc"     . magit-section-hide)
    ("C-j"    . magit-section-forward)
    ("C-k"    . magit-section-backward)
    ("gj"     . magit-section-forward-sibling)
    ("gk"     . magit-section-backward-sibling)
    ("gh"     . magit-section-up)
    ("gr"     . mabbit-refresh)
    ("ga"     . mabbit-auto-refresh-mode)
    ("gv"     . mabbit-views-dispatch)
    ("?"      . mabbit-dispatch)
    ("gp"     . mabbit-queue-peek)
    ("gP"     . mabbit-publish)
    ("c"      . mabbit-create-dispatch)
    ("e"      . mabbit-edit)
    ("x"      . mabbit-delete)
    ("X"      . mabbit-purge)
    ("R"      . mabbit-restart-shovel)
    ("gw"     . mabbit-user-set-password)
    ("gf"     . mabbit-filter)
    ("gs"     . mabbit-sort)
    ("gV"     . mabbit-set-vhost)
    ("gC"     . mabbit-switch-profile)
    ("q"      . quit-window))
  "Key bindings installed in mabbit.el buffers, as (KEY . COMMAND).
Keys are in `kbd' syntax.  They apply in Motion and Normal state.")

;;;###autoload
(defun mabbit-evil-setup ()
  "Install the Evil states and key bindings for mabbit.el buffers."
  (interactive)
  (evil-set-initial-state 'mabbit-mode mabbit-evil-initial-state)
  (evil-set-initial-state 'mabbit-compose-mode 'insert)
  (dolist (b mabbit-evil-bindings)
    (evil-define-key* '(motion normal) mabbit-mode-map
      (kbd (car b)) (cdr b)))
  ;; Buffers that already exist pick the new maps up on their next state change.
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (and (derived-mode-p 'mabbit-mode) (bound-and-true-p evil-local-mode))
        (evil-normalize-keymaps)))))

(mabbit-evil-setup)

(provide 'mabbit-evil)
;;; mabbit-evil.el ends here
