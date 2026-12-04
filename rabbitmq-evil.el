;;; rabbitmq-evil.el --- Evil key bindings for rabbitmq.el  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Version: 0.3.0
;; Package-Requires: ((emacs "29.1") (evil "1.15"))
;; Keywords: tools comm
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of rabbitmq.el.

;;; Commentary:

;; Evil support for rabbitmq.el.  It is loaded automatically once both
;; evil and rabbitmq.el are present (see `rabbitmq-evil-auto-setup').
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
(require 'rabbitmq)

(defcustom rabbitmq-evil-initial-state 'motion
  "Evil state in which rabbitmq.el buffers start.
Motion is right for read-only views.  Use `emacs' to get the plain
Emacs bindings back inside these buffers."
  :type '(choice (const motion) (const normal) (const emacs))
  :group 'rabbitmq)

(defconst rabbitmq-evil-bindings
  '(("RET"    . rabbitmq-visit)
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
    ("gr"     . rabbitmq-refresh)
    ("ga"     . rabbitmq-auto-refresh-mode)
    ("gv"     . rabbitmq-views-dispatch)
    ("?"      . rabbitmq-dispatch)
    ("gp"     . rabbitmq-queue-peek)
    ("gP"     . rabbitmq-publish)
    ("c"      . rabbitmq-create-dispatch)
    ("e"      . rabbitmq-edit)
    ("x"      . rabbitmq-delete)
    ("X"      . rabbitmq-purge)
    ("R"      . rabbitmq-restart-shovel)
    ("gw"     . rabbitmq-user-set-password)
    ("gf"     . rabbitmq-filter)
    ("gs"     . rabbitmq-sort)
    ("gV"     . rabbitmq-set-vhost)
    ("gC"     . rabbitmq-switch-profile)
    ("q"      . quit-window))
  "Key bindings installed in rabbitmq.el buffers, as (KEY . COMMAND).
Keys are in `kbd' syntax.  They apply in Motion and Normal state.")

;;;###autoload
(defun rabbitmq-evil-setup ()
  "Install the Evil states and key bindings for rabbitmq.el buffers."
  (interactive)
  (evil-set-initial-state 'rabbitmq-mode rabbitmq-evil-initial-state)
  (evil-set-initial-state 'rabbitmq-compose-mode 'insert)
  (dolist (b rabbitmq-evil-bindings)
    (evil-define-key* '(motion normal) rabbitmq-mode-map
                      (kbd (car b)) (cdr b)))
  ;; Buffers that already exist pick the new maps up on their next state change.
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (and (derived-mode-p 'rabbitmq-mode) (bound-and-true-p evil-local-mode))
        (evil-normalize-keymaps)))))

(rabbitmq-evil-setup)

(provide 'rabbitmq-evil)
;;; rabbitmq-evil.el ends here
