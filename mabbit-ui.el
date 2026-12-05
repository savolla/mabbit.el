;;; mabbit-ui.el --- Shared UI plumbing for rabbitmq.el  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (magit-section "4.0"))
;; Keywords: tools comm
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of rabbitmq.el.

;;; Commentary:

;; Faces, formatting helpers, the parent major mode, and the redraw
;; machinery shared by every rabbitmq.el buffer.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'magit-section)
(require 'rabbitmq-api)

;; Commands bound in `mabbit-mode-map' but defined in later files.
(declare-function rabbitmq-visit "rabbitmq-views")
(declare-function rabbitmq-queue-peek "rabbitmq-views")
(declare-function rabbitmq-publish "rabbitmq-views")
(declare-function rabbitmq-purge "rabbitmq-views")
(declare-function rabbitmq-delete "rabbitmq-views")
(declare-function rabbitmq-dispatch "rabbitmq")
(declare-function rabbitmq-create-dispatch "rabbitmq")
(declare-function rabbitmq-filter "rabbitmq")
(declare-function rabbitmq-sort "rabbitmq")
(declare-function rabbitmq-set-vhost "rabbitmq")
(declare-function rabbitmq-switch-profile "rabbitmq")
(declare-function rabbitmq-views-dispatch "rabbitmq")
(declare-function rabbitmq-edit "rabbitmq-admin")
(declare-function rabbitmq-user-set-password "rabbitmq-admin")
(declare-function rabbitmq-restart-shovel "rabbitmq-links")

;;;; Options

(defcustom rabbitmq-refresh-interval 5
  "Seconds between refreshes while `rabbitmq-auto-refresh-mode' is on."
  :type 'number
  :group 'rabbitmq)

(defcustom rabbitmq-confirm-destructive 'name
  "How to confirm destructive commands such as deleting or purging.
`name' makes you type the object's name, `yes' asks yes-or-no, and
nil never asks."
  :type '(choice (const :tag "Type the name" name)
                 (const :tag "Answer yes or no" yes)
                 (const :tag "Do not ask" nil))
  :group 'rabbitmq)

(defcustom rabbitmq-hide-system-exchanges t
  "When non-nil, put the default and amq.* exchanges in a collapsed group."
  :type 'boolean
  :group 'rabbitmq)

(defcustom mabbit-evil-auto-setup t
  "When non-nil, load the Evil key bindings as soon as Evil is available.
Set this to nil before loading rabbitmq.el to keep the plain Emacs
bindings, or to load `mabbit-evil' yourself."
  :type 'boolean
  :group 'rabbitmq)

(defcustom rabbitmq-peek-count 10
  "Default number of messages fetched by `rabbitmq-queue-peek'."
  :type 'integer
  :group 'rabbitmq)

;;;; Faces

(defface rabbitmq-name '((t :inherit font-lock-function-name-face))
  "Face for queue, exchange and node names."
  :group 'rabbitmq)

(defface rabbitmq-label '((t :inherit shadow))
  "Face for labels and de-emphasized text."
  :group 'rabbitmq)

(defface rabbitmq-ok '((t :inherit success))
  "Face for healthy states."
  :group 'rabbitmq)

(defface rabbitmq-warn '((t :inherit warning))
  "Face for states that deserve attention, such as a backlog without consumers."
  :group 'rabbitmq)

(defface rabbitmq-bad '((t :inherit error))
  "Face for failed states and active alarms."
  :group 'rabbitmq)

;;;; Buffer-local state

(defvar-local rabbitmq--profile nil
  "The profile (NAME . PLIST) this buffer talks to.")

(defvar-local rabbitmq--refresh-function nil
  "Function of no arguments that refetches and redraws this buffer.")

(defvar-local rabbitmq--auto-refresh-timer nil
  "Timer driving `rabbitmq-auto-refresh-mode' in this buffer.")

(defvar-local rabbitmq--last-refresh nil
  "Time of this buffer's last successful refresh.")

(defvar rabbitmq--vhost-filter)
(defvar rabbitmq--name-filter)
(defvar rabbitmq-auto-refresh-mode)

;;;; Data helpers

(defun rabbitmq--get (alist &rest keys)
  "Follow KEYS through nested ALIST, returning nil on any miss."
  (let ((v alist))
    (dolist (k keys v)
      (setq v (and (consp v) (alist-get k v))))))

(defun rabbitmq--vhost-name (vhost)
  "Display name for VHOST."
  (if (string-empty-p vhost) "(none)" vhost))

;;;; Formatting

(defun rabbitmq--count (n)
  "Format message or object count N compactly."
  (cond ((not (numberp n)) "-")
        ((>= n 10000000) (format "%.1fM" (/ n 1e6)))
        ((>= n 100000) (format "%dk" (/ n 1000)))
        (t (format "%d" n))))

(defun rabbitmq--rate (r)
  "Format the per-second rate R."
  (if (numberp r) (format "%.1f/s" r) "-"))

(defun rabbitmq--bytes (n)
  "Format byte count N."
  (if (numberp n) (file-size-human-readable n 'iec) "-"))

(defun rabbitmq--duration (ms)
  "Format the millisecond duration MS."
  (if (not (numberp ms))
      "-"
    (let* ((s (truncate (/ ms 1000)))
           (d (/ s 86400))
           (h (/ (% s 86400) 3600))
           (m (/ (% s 3600) 60)))
      (cond ((> d 0) (format "%dd %dh" d h))
            ((> h 0) (format "%dh %dm" h m))
            (t (format "%dm %ds" m (% s 60)))))))

(defun rabbitmq--pad (string width &optional right)
  "Truncate or pad STRING to WIDTH columns; right-align when RIGHT."
  (let ((s (truncate-string-to-width (or string "") width 0 nil "…")))
    (if right
        (string-pad s width ?\s t)
      (string-pad s width))))

(defun rabbitmq--state-face (state)
  "Return the face for a queue, node or connection STATE string."
  (pcase state
    ((or "running" "idle" "Running" "up") 'rabbitmq-ok)
    ((or "flow" "blocking" "blocked" "syncing") 'rabbitmq-warn)
    ((pred null) 'rabbitmq-label)
    (_ 'rabbitmq-bad)))

(defun rabbitmq--format-args (args)
  "Render the alist ARGS as \"key=value, ...\"."
  (if (null args)
      "-"
    (mapconcat (lambda (kv) (format "%s=%s" (car kv) (cdr kv))) args ", ")))

(defun rabbitmq--label (string)
  "Return STRING propertized as a label."
  (propertize string 'face 'rabbitmq-label))

(defvar rabbitmq--kv-indent "  "
  "Indentation of `rabbitmq--kv' lines; bound deeper for nested details.")

(defun rabbitmq--kv (label value &optional face)
  "Insert an indented LABEL: VALUE line; VALUE may carry FACE."
  (insert rabbitmq--kv-indent (rabbitmq--label (string-pad label 14))
          (if face (propertize (format "%s" value) 'face face)
            (format "%s" value))
          "\n"))

(defun rabbitmq--heading (title count &optional icon)
  "Return the heading text for a section TITLE with COUNT entries.
ICON, a kind known to `rabbitmq--icon', is drawn in front of it."
  (concat (if icon (rabbitmq--icon icon) "")
          (propertize title 'face 'magit-section-heading)
          (rabbitmq--label (format " (%d)" count))))

(defun rabbitmq--read-profile ()
  "Return a profile chosen by the user, without prompting when only one exists."
  (cond ((null rabbitmq-profiles)
         (user-error "Set `rabbitmq-profiles' first"))
        ((null (cdr rabbitmq-profiles)) (car rabbitmq-profiles))
        (t (rabbitmq-api-profile
            (completing-read "RabbitMQ profile: "
                             (mapcar #'car rabbitmq-profiles) nil t)))))

;;;; Icons and colors

(declare-function nerd-icons-mdicon "nerd-icons")

(defcustom rabbitmq-icons 'auto
  "Which icons to draw next to objects.
`auto' uses `nerd-icons' when it is installed and the frame is
graphical, and plain Unicode symbols otherwise.  `nerd-icons' insists
on it (falling back to Unicode if it is missing), `unicode' always uses
symbols, and nil draws no icons at all."
  :type '(choice (const :tag "Automatic" auto)
                 (const :tag "nerd-icons" nerd-icons)
                 (const :tag "Unicode symbols" unicode)
                 (const :tag "None" nil))
  :group 'rabbitmq)

(defcustom rabbitmq-count-high 1000
  "Message counts at or above this are drawn with `rabbitmq-count-high'."
  :type 'integer
  :group 'rabbitmq)

(defcustom rabbitmq-count-critical 100000
  "Message counts at or above this are drawn with `rabbitmq-count-critical'."
  :type 'integer
  :group 'rabbitmq)

(defcustom rabbitmq-show-bars t
  "When non-nil, draw small inline bars for queue backlog and node memory."
  :type 'boolean
  :group 'rabbitmq)

(defface rabbitmq-header '((t :inherit font-lock-keyword-face :weight bold))
  "Face for the broker name."
  :group 'rabbitmq)

(defface rabbitmq-count-zero '((t :inherit shadow))
  "Face for a count of zero."
  :group 'rabbitmq)

(defface rabbitmq-count-high '((t :inherit warning))
  "Face for a count above `rabbitmq-count-high'."
  :group 'rabbitmq)

(defface rabbitmq-count-critical '((t :inherit error :weight bold))
  "Face for a count above `rabbitmq-count-critical'."
  :group 'rabbitmq)

(defface rabbitmq-type-classic '((t :inherit shadow))
  "Face for classic queues."
  :group 'rabbitmq)

(defface rabbitmq-type-quorum '((t :inherit font-lock-keyword-face))
  "Face for quorum queues."
  :group 'rabbitmq)

(defface rabbitmq-type-stream '((t :inherit font-lock-builtin-face))
  "Face for streams."
  :group 'rabbitmq)

(defface rabbitmq-xtype-direct '((t :inherit font-lock-string-face))
  "Face for direct exchanges."
  :group 'rabbitmq)

(defface rabbitmq-xtype-topic '((t :inherit font-lock-keyword-face))
  "Face for topic exchanges."
  :group 'rabbitmq)

(defface rabbitmq-xtype-fanout '((t :inherit font-lock-builtin-face))
  "Face for fanout exchanges."
  :group 'rabbitmq)

(defface rabbitmq-xtype-headers '((t :inherit font-lock-constant-face))
  "Face for headers exchanges."
  :group 'rabbitmq)

(defface rabbitmq-bar-empty '((t :inherit shadow))
  "Face for the unfilled part of an inline bar, and for zero in a sparkline."
  :group 'rabbitmq)

(defface rabbitmq-spark '((t :inherit font-lock-constant-face))
  "Face for the non-zero part of a sparkline."
  :group 'rabbitmq)

(defcustom rabbitmq-icon-faces
  '((broker . font-lock-keyword-face) (node . font-lock-keyword-face)
    (queue . font-lock-function-name-face)
    (queue-quorum . font-lock-function-name-face)
    (queue-stream . font-lock-function-name-face)
    (exchange . font-lock-type-face) (connection . font-lock-constant-face)
    (binding . shadow) (policy . font-lock-string-face)
    (user . font-lock-variable-name-face) (admin . warning)
    (permission . font-lock-variable-name-face)
    (shovel . font-lock-builtin-face) (federation . font-lock-builtin-face)
    (consumer . font-lock-constant-face) (message . font-lock-doc-face)
    (memory . shadow) (disk . shadow))
  "Face used for each kind of icon."
  :type '(alist :key-type symbol :value-type face)
  :group 'rabbitmq)

(defconst rabbitmq--icon-table
  '((broker "nf-md-rabbit" "◆") (node "nf-md-server" "▣")
    (queue "nf-md-inbox" "≡") (queue-quorum "nf-md-inbox_multiple" "≣")
    (queue-stream "nf-md-waves" "≋")
    (exchange "nf-md-swap_horizontal" "⇄") (exchange-direct "nf-md-arrow_right_bold" "→")
    (exchange-topic "nf-md-call_split" "↠") (exchange-fanout "nf-md-broadcast" "⇉")
    (exchange-headers "nf-md-format_list_bulleted" "▦")
    (connection "nf-md-lan_connect" "↔") (binding "nf-md-link_variant" "↳")
    (policy "nf-md-file_cog" "§") (user "nf-md-account" "◉")
    (admin "nf-md-shield_account" "◈") (permission "nf-md-key_variant" "✱")
    (shovel "nf-md-transfer" "⇆") (federation "nf-md-share_variant" "⇋")
    (consumer "nf-md-account_group" "◔") (message "nf-md-email_outline" "✉")
    (memory "nf-md-memory" "▤") (disk "nf-md-harddisk" "▥"))
  "Each icon kind with its nerd-icons glyph name and Unicode fallback.")

(defun rabbitmq--icon-mode ()
  "Return the icon style in effect: `nerd-icons', `unicode' or nil."
  (let ((want rabbitmq-icons))
    (cond ((null want) nil)
          ((eq want 'unicode) 'unicode)
          ((and (or (eq want 'nerd-icons) (display-graphic-p))
                (require 'nerd-icons nil t)
                (fboundp 'nerd-icons-mdicon))
           'nerd-icons)
          (t 'unicode))))

(defun rabbitmq--icon (kind &optional face)
  "Return the icon for KIND followed by a space, or \"\" when icons are off.
FACE overrides the default face from `rabbitmq-icon-faces'."
  (let ((mode (rabbitmq--icon-mode))
        (entry (assq kind rabbitmq--icon-table)))
    (if (or (null mode) (null entry))
        ""
      (let* ((base (car (split-string (symbol-name kind) "-")))
             (face (or face (alist-get kind rabbitmq-icon-faces)
                       (alist-get (intern base) rabbitmq-icon-faces)
                       'rabbitmq-label)))
        (concat
         (or (and (eq mode 'nerd-icons)
                  (ignore-errors (nerd-icons-mdicon (nth 1 entry) :face face)))
             (propertize (nth 2 entry) 'face face))
         " ")))))

(defun rabbitmq--icon-pad ()
  "Return spaces as wide as an icon, to align headings with icon rows."
  (make-string (length (rabbitmq--icon 'queue)) ?\s))

(defun rabbitmq--queue-icon (type)
  "Return the icon for a queue of TYPE, a string."
  (rabbitmq--icon (pcase type
                    ("quorum" 'queue-quorum) ("stream" 'queue-stream)
                    (_ 'queue))))

(defun rabbitmq--exchange-icon (type name)
  "Return the icon for an exchange of TYPE called NAME."
  (rabbitmq--icon (pcase type
                    ((guard (string-empty-p (or name ""))) 'exchange)
                    ("direct" 'exchange-direct) ("topic" 'exchange-topic)
                    ("fanout" 'exchange-fanout) ("headers" 'exchange-headers)
                    (_ 'exchange))
                  'font-lock-type-face))

(defun rabbitmq--queue-type-face (type)
  "Return the face for queue TYPE."
  (pcase type
    ("quorum" 'rabbitmq-type-quorum) ("stream" 'rabbitmq-type-stream)
    (_ 'rabbitmq-type-classic)))

(defun rabbitmq--exchange-type-face (type)
  "Return the face for exchange TYPE."
  (pcase type
    ("direct" 'rabbitmq-xtype-direct) ("topic" 'rabbitmq-xtype-topic)
    ("fanout" 'rabbitmq-xtype-fanout) ("headers" 'rabbitmq-xtype-headers)
    (_ 'rabbitmq-label)))

(defun rabbitmq--count-face (n)
  "Return the face for the message count N."
  (cond ((not (numberp n)) 'rabbitmq-label)
        ((<= n 0) 'rabbitmq-count-zero)
        ((>= n rabbitmq-count-critical) 'rabbitmq-count-critical)
        ((>= n rabbitmq-count-high) 'rabbitmq-count-high)
        (t 'default)))

(defun rabbitmq--count-cell (n width)
  "Return the count N right-aligned in WIDTH columns, colored by size."
  (propertize (rabbitmq--pad (rabbitmq--count n) width t)
              'face (rabbitmq--count-face n)))

(defun rabbitmq--fontify-json (text)
  "Return TEXT, pretty-printed JSON, with keys, strings and literals colored."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (while (re-search-forward
            "\"\\(?:[^\"\\\\\n]\\|\\\\.\\)*\"\\(\\s-*:\\)?" nil t)
      (put-text-property (match-beginning 0)
                         (if (match-beginning 1) (match-beginning 1) (match-end 0))
                         'face
                         (if (match-beginning 1)
                             'font-lock-variable-name-face
                           'font-lock-string-face)))
    (goto-char (point-min))
    (while (re-search-forward
            "\\_<\\(?:-?[0-9]+\\(?:\\.[0-9]+\\)?\\(?:[eE][+-]?[0-9]+\\)?\\|true\\|false\\|null\\)\\_>"
            nil t)
      (unless (get-text-property (match-beginning 0) 'face)
        (put-text-property (match-beginning 0) (match-end 0)
                           'face 'font-lock-constant-face)))
    (buffer-string)))

(defun rabbitmq--perm-cell (pattern width)
  "Return the permission regexp PATTERN padded to WIDTH and colored by meaning.
\".*\" means everything, an empty pattern means nothing."
  (let ((p (or pattern "")))
    (cond ((equal p ".*")
           (propertize (rabbitmq--pad "all" width) 'face 'rabbitmq-ok))
          ((string-empty-p p)
           (propertize (rabbitmq--pad "none" width) 'face 'rabbitmq-count-zero))
          (t (propertize (rabbitmq--pad p width) 'face 'font-lock-string-face)))))

(defun rabbitmq--count-str (n)
  "Return the count N as text colored by size, without padding."
  (propertize (rabbitmq--count n) 'face (rabbitmq--count-face n)))

(defun rabbitmq--level-face (fraction)
  "Return the face for how full something is, FRACTION from 0 to 1."
  (cond ((>= fraction 0.9) 'rabbitmq-bad)
        ((>= fraction 0.7) 'rabbitmq-warn)
        (t 'rabbitmq-ok)))

(defun rabbitmq--bar (fraction width face)
  "Return a WIDTH column bar filled to FRACTION (0 to 1) in FACE.
Any non-zero fraction fills at least one cell, so small values stay visible."
  (let* ((f (max 0.0 (min 1.0 (float (or fraction 0)))))
         (n (if (> f 0) (max 1 (round (* f width))) 0)))
    (concat (propertize (make-string n ?━) 'face face)
            (propertize (make-string (- width n) ?─) 'face 'rabbitmq-bar-empty))))

;;;; Sparklines

(defconst rabbitmq--spark-bars "▁▂▃▄▅▆▇█"
  "Characters used to draw sparklines, lowest first.")

(defun rabbitmq--sparkline (values)
  "Return a sparkline string for the list of numbers VALUES.
The scale runs from zero to the largest value, so a flat non-zero
series is drawn as a flat line, and any non-zero value is visibly above
a zero one."
  (let ((peak (apply #'max 0 values)))
    (mapconcat
     (lambda (v)
       (let ((i (cond ((or (<= v 0) (<= peak 0)) 0)
                      (t (max 1 (min 7 (floor (* 7.999 (/ v (float peak))))))))))
         ;; zero stays dim, so activity stands out from the baseline
         (propertize (string (aref rabbitmq--spark-bars i))
                     'face (if (= i 0) 'rabbitmq-bar-empty 'rabbitmq-spark))))
     values "")))

(defun rabbitmq--gauge-series (details)
  "Return the values of a gauge's DETAILS samples, oldest first.
DETAILS is an alist such as the API's `messages_ready_details'."
  (mapcar (lambda (s) (alist-get 'sample s))
          (reverse (alist-get 'samples details))))

(defun rabbitmq--rate-series (details)
  "Return per-second rates derived from a counter's DETAILS samples.
The API reports counters as running totals, newest sample first; the
result has one value per interval, oldest first."
  (let ((samples (reverse (alist-get 'samples details)))
        out)
    (cl-loop for (a b) on samples
             while b
             do (let ((dt (/ (- (alist-get 'timestamp b)
                                (alist-get 'timestamp a))
                             1000.0)))
                  (push (if (> dt 0)
                            (max 0 (/ (- (alist-get 'sample b)
                                         (alist-get 'sample a))
                                      dt))
                          0)
                        out)))
    (nreverse out)))

(defun rabbitmq--spark-kv (label series formatter)
  "Insert a LABEL line drawing SERIES, with its peak shown by FORMATTER.
Does nothing when SERIES is empty, e.g. when statistics are disabled."
  (when series
    (rabbitmq--kv label
                  (concat (rabbitmq--sparkline series)
                          (rabbitmq--label
                           (format "   last 10 min, peak %s"
                                   (funcall formatter (apply #'max series))))))))

;;;; Parent mode

(defvar-keymap mabbit-mode-map
  :parent magit-section-mode-map
  "g"   #'rabbitmq-refresh
  "G"   #'rabbitmq-auto-refresh-mode
  "RET" #'rabbitmq-visit
  "?"   #'rabbitmq-dispatch
  "m"   #'rabbitmq-queue-peek
  "P"   #'rabbitmq-publish
  "X"   #'rabbitmq-purge
  "k"   #'rabbitmq-delete
  "c"   #'rabbitmq-create-dispatch
  "/"   #'rabbitmq-filter
  "s"   #'rabbitmq-sort
  "V"   #'rabbitmq-set-vhost
  "C"   #'rabbitmq-switch-profile
  "e"   #'rabbitmq-edit
  "W"   #'rabbitmq-user-set-password
  "R"   #'rabbitmq-restart-shovel
  "v"   #'rabbitmq-views-dispatch)

(defun rabbitmq--header-line ()
  "Return the header line: broker, URL, active filters and refresh state."
  (let ((p rabbitmq--profile))
    (when p
      (concat
       " " (rabbitmq--icon 'broker)
       (propertize (car p) 'face 'rabbitmq-header)
       (rabbitmq--label (format "  %s" (rabbitmq-api--prop p :url)))
       (if (bound-and-true-p rabbitmq--vhost-filter)
           (propertize (format "   vhost %s" rabbitmq--vhost-filter)
                       'face 'rabbitmq-warn)
         "")
       (if (bound-and-true-p rabbitmq--name-filter)
           (propertize (format "   filter %s" rabbitmq--name-filter)
                       'face 'rabbitmq-warn)
         "")
       (if rabbitmq--last-refresh
           (rabbitmq--label (format-time-string "   updated %H:%M:%S"
                                                rabbitmq--last-refresh))
         "")
       (if (bound-and-true-p rabbitmq-auto-refresh-mode)
           (propertize (format "   auto %ss" rabbitmq-refresh-interval)
                       'face 'rabbitmq-ok)
         "")))))

(define-derived-mode rabbitmq-mode magit-section-mode "RabbitMQ"
  "Parent mode of all rabbitmq.el buffers.

\\{mabbit-mode-map}"
  :group 'rabbitmq
  (setq-local revert-buffer-function (lambda (&rest _) (rabbitmq-refresh)))
  (setq header-line-format '(:eval (rabbitmq--header-line)))
  (add-hook 'kill-buffer-hook #'rabbitmq--cancel-timer nil t))

(defun rabbitmq--make-buffer (name mode profile refresh)
  "Return buffer NAME in MODE bound to PROFILE.
REFRESH is stored as `rabbitmq--refresh-function'."
  (let ((buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (unless (eq major-mode mode)
        (funcall mode))
      (setq rabbitmq--profile profile
            rabbitmq--refresh-function refresh))
    buffer))

(defun rabbitmq--display (buffer)
  "Show BUFFER."
  (pop-to-buffer-same-window buffer))

;;;; Redraw

(defun rabbitmq--redraw (fetch insert)
  "Replace this buffer's contents with fresh data.
FETCH is called with no arguments and returns the data; INSERT is then
called with that data inside the buffer to draw it.  API errors are
reported and leave the old contents untouched.  Point, scroll position
and section identity are preserved where possible."
  (let (data ok)
    (condition-case err
        (setq data (funcall fetch) ok t)
      (rabbitmq-api-error
       (message "RabbitMQ: %s" (cadr err))))
    (when ok
      (setq rabbitmq--last-refresh (current-time))
      (let* ((inhibit-read-only t)
             (section (magit-current-section))
             (ident (and section (magit-section-ident section)))
             (line (line-number-at-pos))
             (starts (mapcar (lambda (w)
                               (cons w (line-number-at-pos (window-start w))))
                             (get-buffer-window-list nil nil t))))
        (erase-buffer)
        (funcall insert data)
        (rabbitmq--sync-visibility)
        (goto-char (point-min))
        (let ((target (and ident (magit-get-section ident))))
          (if target
              (goto-char (oref target start))
            (forward-line (1- line))))
        (dolist (s starts)
          (save-excursion
            (goto-char (point-min))
            (forward-line (1- (cdr s)))
            (set-window-start (car s) (point)))
          (set-window-point (car s) (point)))))))

(defun rabbitmq--sync-visibility ()
  "Make hidden-by-default sections really hidden.
Sections inserted with the HIDE argument carry `hidden' = t but no
invisibility overlay, so the first \\`TAB' would \"hide\" an already
visible body.  Apply the overlay so the flag and the display agree."
  (when (bound-and-true-p magit-root-section)
    (magit-map-sections
     (lambda (s)
       (when (and (oref s hidden) (oref s content)
                  (not (eq s magit-root-section)))
         (magit-section-hide s))))))

(defun rabbitmq-refresh ()
  "Refetch and redraw the current rabbitmq.el buffer."
  (interactive)
  (unless rabbitmq--refresh-function
    (user-error "Nothing to refresh here"))
  (funcall rabbitmq--refresh-function))

;;;; Auto refresh

(defun rabbitmq--cancel-timer ()
  "Cancel this buffer's auto-refresh timer."
  (when (timerp rabbitmq--auto-refresh-timer)
    (cancel-timer rabbitmq--auto-refresh-timer))
  (setq rabbitmq--auto-refresh-timer nil))

(defun rabbitmq--auto-refresh (buffer)
  "Refresh BUFFER if it is visible and Emacs is idle enough."
  (when (and (buffer-live-p buffer)
             (get-buffer-window buffer)
             (not (active-minibuffer-window))
             (not (input-pending-p)))
    (with-current-buffer buffer
      (condition-case nil
          (let ((inhibit-message t))
            (rabbitmq-refresh))
        (error nil)))))

(define-minor-mode rabbitmq-auto-refresh-mode
  "Refresh this buffer every `rabbitmq-refresh-interval' seconds."
  :lighter " Auto"
  (rabbitmq--cancel-timer)
  (when rabbitmq-auto-refresh-mode
    (setq rabbitmq--auto-refresh-timer
          (run-with-timer rabbitmq-refresh-interval rabbitmq-refresh-interval
                          #'rabbitmq--auto-refresh (current-buffer)))))

;;;; Sections at point

(defun rabbitmq--section-of (types)
  "Return the nearest section at or above point whose type is in TYPES."
  (let ((s (magit-current-section)))
    (while (and s (not (memq (oref s type) types)))
      (setq s (oref s parent)))
    s))

(defun rabbitmq--thing-at-point ()
  "Return (TYPE . VALUE) for the actionable object at point, or nil."
  (when-let ((s (rabbitmq--section-of '(rabbitmq-queue rabbitmq-exchange
                                                       rabbitmq-connection rabbitmq-binding
                                                       rabbitmq-policy rabbitmq-user
                                                       rabbitmq-permission rabbitmq-shovel
                                                       rabbitmq-fedlink))))
    (cons (oref s type) (oref s value))))

(defun rabbitmq--require-thing (type what)
  "Return the value of the TYPE object at point, or signal a `user-error'.
WHAT is a noun for the error message."
  (let ((thing (rabbitmq--thing-at-point)))
    (if (and thing (eq (car thing) type))
        (cdr thing)
      (user-error "No %s at point" what))))

;;;; Confirmation

(defun rabbitmq--confirm (verb noun name &optional detail)
  "Ask before VERB-ing the NOUN called NAME; return non-nil to proceed.
DETAIL is extra text shown in the prompt.  Honors
`rabbitmq-confirm-destructive'."
  (let ((what (format "%s %s `%s'%s" verb noun name
                      (if detail (format " (%s)" detail) ""))))
    (pcase rabbitmq-confirm-destructive
      ('nil t)
      ('yes (yes-or-no-p (concat what "? ")))
      (_ (string= (read-string (format "%s.  Type the name to confirm: " what))
                  name)))))

(provide 'rabbitmq-ui)
;;; mabbit-ui.el ends here
