;;; mabbit-ui.el --- Shared UI plumbing for mabbit.el  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (magit-section "4.0"))
;; Keywords: tools comm
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of mabbit.el.

;;; Commentary:

;; Faces, formatting helpers, the parent major mode, and the redraw
;; machinery shared by every mabbit.el buffer.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'magit-section)
(require 'mabbit-api)

;; Commands bound in `mabbit-mode-map' but defined in later files.
(declare-function mabbit-visit "mabbit-views")
(declare-function mabbit-queue-peek "mabbit-views")
(declare-function mabbit-publish "mabbit-views")
(declare-function mabbit-purge "mabbit-views")
(declare-function mabbit-delete "mabbit-views")
(declare-function mabbit-dispatch "mabbit")
(declare-function mabbit-create-dispatch "mabbit")
(declare-function mabbit-filter "mabbit")
(declare-function mabbit-sort "mabbit")
(declare-function mabbit-set-vhost "mabbit")
(declare-function mabbit-switch-profile "mabbit")
(declare-function mabbit-views-dispatch "mabbit")
(declare-function mabbit-edit "mabbit-admin")
(declare-function mabbit-user-set-password "mabbit-admin")
(declare-function mabbit-restart-shovel "mabbit-links")

;;;; Options

(defcustom mabbit-refresh-interval 5
  "Seconds between refreshes while `mabbit-auto-refresh-mode' is on."
  :type 'number
  :group 'mabbit)

(defcustom mabbit-confirm-destructive 'name
  "How to confirm destructive commands such as deleting or purging.
`name' makes you type the object's name, `yes' asks yes-or-no, and
nil never asks."
  :type '(choice (const :tag "Type the name" name)
                 (const :tag "Answer yes or no" yes)
                 (const :tag "Do not ask" nil))
  :group 'mabbit)

(defcustom mabbit-hide-system-exchanges t
  "When non-nil, put the default and amq.* exchanges in a collapsed group."
  :type 'boolean
  :group 'mabbit)

(defcustom mabbit-evil-auto-setup t
  "When non-nil, load the Evil key bindings as soon as Evil is available.
Set this to nil before loading mabbit.el to keep the plain Emacs
bindings, or to load `mabbit-evil' yourself."
  :type 'boolean
  :group 'mabbit)

(defcustom mabbit-peek-count 10
  "Default number of messages fetched by `mabbit-queue-peek'."
  :type 'integer
  :group 'mabbit)

;;;; Faces

(defface mabbit-name '((t :inherit font-lock-function-name-face))
  "Face for queue, exchange and node names."
  :group 'mabbit)

(defface mabbit-label '((t :inherit shadow))
  "Face for labels and de-emphasized text."
  :group 'mabbit)

(defface mabbit-ok '((t :inherit success))
  "Face for healthy states."
  :group 'mabbit)

(defface mabbit-warn '((t :inherit warning))
  "Face for states that deserve attention, such as a backlog without consumers."
  :group 'mabbit)

(defface mabbit-bad '((t :inherit error))
  "Face for failed states and active alarms."
  :group 'mabbit)

;;;; Buffer-local state

(defvar-local mabbit--profile nil
  "The profile (NAME . PLIST) this buffer talks to.")

(defvar-local mabbit--refresh-function nil
  "Function of no arguments that refetches and redraws this buffer.")

(defvar-local mabbit--auto-refresh-timer nil
  "Timer driving `mabbit-auto-refresh-mode' in this buffer.")

(defvar-local mabbit--last-refresh nil
  "Time of this buffer's last successful refresh.")

(defvar mabbit--vhost-filter)
(defvar mabbit--name-filter)
(defvar mabbit-auto-refresh-mode)

;;;; Data helpers

(defun mabbit--get (alist &rest keys)
  "Follow KEYS through nested ALIST, returning nil on any miss."
  (let ((v alist))
    (dolist (k keys v)
      (setq v (and (consp v) (alist-get k v))))))

(defun mabbit--vhost-name (vhost)
  "Display name for VHOST."
  (if (string-empty-p vhost) "(none)" vhost))

;;;; Formatting

(defun mabbit--count (n)
  "Format message or object count N compactly."
  (cond ((not (numberp n)) "-")
        ((>= n 10000000) (format "%.1fM" (/ n 1e6)))
        ((>= n 100000) (format "%dk" (/ n 1000)))
        (t (format "%d" n))))

(defun mabbit--rate (r)
  "Format the per-second rate R."
  (if (numberp r) (format "%.1f/s" r) "-"))

(defun mabbit--bytes (n)
  "Format byte count N."
  (if (numberp n) (file-size-human-readable n 'iec) "-"))

(defun mabbit--duration (ms)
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

(defun mabbit--pad (string width &optional right)
  "Truncate or pad STRING to WIDTH columns; right-align when RIGHT."
  (let ((s (truncate-string-to-width (or string "") width 0 nil "…")))
    (if right
        (string-pad s width ?\s t)
      (string-pad s width))))

(defun mabbit--state-face (state)
  "Return the face for a queue, node or connection STATE string."
  (pcase state
    ((or "running" "idle" "Running" "up") 'mabbit-ok)
    ((or "flow" "blocking" "blocked" "syncing") 'mabbit-warn)
    ((pred null) 'mabbit-label)
    (_ 'mabbit-bad)))

(defun mabbit--format-args (args)
  "Render the alist ARGS as \"key=value, ...\"."
  (if (null args)
      "-"
    (mapconcat (lambda (kv) (format "%s=%s" (car kv) (cdr kv))) args ", ")))

(defun mabbit--label (string)
  "Return STRING propertized as a label."
  (propertize string 'face 'mabbit-label))

(defvar mabbit--kv-indent "  "
  "Indentation of `mabbit--kv' lines; bound deeper for nested details.")

(defun mabbit--kv (label value &optional face)
  "Insert an indented LABEL: VALUE line; VALUE may carry FACE."
  (insert mabbit--kv-indent (mabbit--label (string-pad label 14))
          (if face (propertize (format "%s" value) 'face face)
            (format "%s" value))
          "\n"))

(defun mabbit--heading (title count &optional icon)
  "Return the heading text for a section TITLE with COUNT entries.
ICON, a kind known to `mabbit--icon', is drawn in front of it."
  (concat (if icon (mabbit--icon icon) "")
          (propertize title 'face 'magit-section-heading)
          (mabbit--label (format " (%d)" count))))

(defun mabbit--read-profile ()
  "Return a profile chosen by the user, without prompting when only one exists."
  (cond ((null mabbit-profiles)
         (user-error "Set `mabbit-profiles' first"))
        ((null (cdr mabbit-profiles)) (car mabbit-profiles))
        (t (mabbit-api-profile
            (completing-read "RabbitMQ profile: "
                             (mapcar #'car mabbit-profiles) nil t)))))

;;;; Icons and colors

(declare-function nerd-icons-mdicon "nerd-icons")

(defcustom mabbit-icons 'auto
  "Which icons to draw next to objects.
`auto' uses `nerd-icons' when it is installed and the frame is
graphical, and plain Unicode symbols otherwise.  `nerd-icons' insists
on it (falling back to Unicode if it is missing), `unicode' always uses
symbols, and nil draws no icons at all."
  :type '(choice (const :tag "Automatic" auto)
                 (const :tag "nerd-icons" nerd-icons)
                 (const :tag "Unicode symbols" unicode)
                 (const :tag "None" nil))
  :group 'mabbit)

(defcustom mabbit-count-high 1000
  "Message counts at or above this are drawn with `mabbit-count-high'."
  :type 'integer
  :group 'mabbit)

(defcustom mabbit-count-critical 100000
  "Message counts at or above this are drawn with `mabbit-count-critical'."
  :type 'integer
  :group 'mabbit)

(defcustom mabbit-show-bars t
  "When non-nil, draw small inline bars for queue backlog and node memory."
  :type 'boolean
  :group 'mabbit)

(defface mabbit-header '((t :inherit font-lock-keyword-face :weight bold))
  "Face for the broker name."
  :group 'mabbit)

(defface mabbit-count-zero '((t :inherit shadow))
  "Face for a count of zero."
  :group 'mabbit)

(defface mabbit-count-high '((t :inherit warning))
  "Face for a count above `mabbit-count-high'."
  :group 'mabbit)

(defface mabbit-count-critical '((t :inherit error :weight bold))
  "Face for a count above `mabbit-count-critical'."
  :group 'mabbit)

(defface mabbit-type-classic '((t :inherit shadow))
  "Face for classic queues."
  :group 'mabbit)

(defface mabbit-type-quorum '((t :inherit font-lock-keyword-face))
  "Face for quorum queues."
  :group 'mabbit)

(defface mabbit-type-stream '((t :inherit font-lock-builtin-face))
  "Face for streams."
  :group 'mabbit)

(defface mabbit-xtype-direct '((t :inherit font-lock-string-face))
  "Face for direct exchanges."
  :group 'mabbit)

(defface mabbit-xtype-topic '((t :inherit font-lock-keyword-face))
  "Face for topic exchanges."
  :group 'mabbit)

(defface mabbit-xtype-fanout '((t :inherit font-lock-builtin-face))
  "Face for fanout exchanges."
  :group 'mabbit)

(defface mabbit-xtype-headers '((t :inherit font-lock-constant-face))
  "Face for headers exchanges."
  :group 'mabbit)

(defface mabbit-bar-empty '((t :inherit shadow))
  "Face for the unfilled part of an inline bar, and for zero in a sparkline."
  :group 'mabbit)

(defface mabbit-spark '((t :inherit font-lock-constant-face))
  "Face for the non-zero part of a sparkline."
  :group 'mabbit)

(defcustom mabbit-icon-faces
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
  :group 'mabbit)

(defconst mabbit--icon-table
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

(defun mabbit--icon-mode ()
  "Return the icon style in effect: `nerd-icons', `unicode' or nil."
  (let ((want mabbit-icons))
    (cond ((null want) nil)
          ((eq want 'unicode) 'unicode)
          ((and (or (eq want 'nerd-icons) (display-graphic-p))
                (require 'nerd-icons nil t)
                (fboundp 'nerd-icons-mdicon))
           'nerd-icons)
          (t 'unicode))))

(defun mabbit--icon (kind &optional face)
  "Return the icon for KIND followed by a space, or \"\" when icons are off.
FACE overrides the default face from `mabbit-icon-faces'."
  (let ((mode (mabbit--icon-mode))
        (entry (assq kind mabbit--icon-table)))
    (if (or (null mode) (null entry))
        ""
      (let* ((base (car (split-string (symbol-name kind) "-")))
             (face (or face (alist-get kind mabbit-icon-faces)
                       (alist-get (intern base) mabbit-icon-faces)
                       'mabbit-label)))
        (concat
         (or (and (eq mode 'nerd-icons)
                  (ignore-errors (nerd-icons-mdicon (nth 1 entry) :face face)))
             (propertize (nth 2 entry) 'face face))
         " ")))))

(defun mabbit--icon-pad ()
  "Return spaces as wide as an icon, to align headings with icon rows."
  (make-string (length (mabbit--icon 'queue)) ?\s))

(defun mabbit--queue-icon (type)
  "Return the icon for a queue of TYPE, a string."
  (mabbit--icon (pcase type
                    ("quorum" 'queue-quorum) ("stream" 'queue-stream)
                    (_ 'queue))))

(defun mabbit--exchange-icon (type name)
  "Return the icon for an exchange of TYPE called NAME."
  (mabbit--icon (pcase type
                    ((guard (string-empty-p (or name ""))) 'exchange)
                    ("direct" 'exchange-direct) ("topic" 'exchange-topic)
                    ("fanout" 'exchange-fanout) ("headers" 'exchange-headers)
                    (_ 'exchange))
                  'font-lock-type-face))

(defun mabbit--queue-type-face (type)
  "Return the face for queue TYPE."
  (pcase type
    ("quorum" 'mabbit-type-quorum) ("stream" 'mabbit-type-stream)
    (_ 'mabbit-type-classic)))

(defun mabbit--exchange-type-face (type)
  "Return the face for exchange TYPE."
  (pcase type
    ("direct" 'mabbit-xtype-direct) ("topic" 'mabbit-xtype-topic)
    ("fanout" 'mabbit-xtype-fanout) ("headers" 'mabbit-xtype-headers)
    (_ 'mabbit-label)))

(defun mabbit--count-face (n)
  "Return the face for the message count N."
  (cond ((not (numberp n)) 'mabbit-label)
        ((<= n 0) 'mabbit-count-zero)
        ((>= n mabbit-count-critical) 'mabbit-count-critical)
        ((>= n mabbit-count-high) 'mabbit-count-high)
        (t 'default)))

(defun mabbit--count-cell (n width)
  "Return the count N right-aligned in WIDTH columns, colored by size."
  (propertize (mabbit--pad (mabbit--count n) width t)
              'face (mabbit--count-face n)))

(defun mabbit--fontify-json (text)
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

(defun mabbit--perm-cell (pattern width)
  "Return the permission regexp PATTERN padded to WIDTH and colored by meaning.
\".*\" means everything, an empty pattern means nothing."
  (let ((p (or pattern "")))
    (cond ((equal p ".*")
           (propertize (mabbit--pad "all" width) 'face 'mabbit-ok))
          ((string-empty-p p)
           (propertize (mabbit--pad "none" width) 'face 'mabbit-count-zero))
          (t (propertize (mabbit--pad p width) 'face 'font-lock-string-face)))))

(defun mabbit--count-str (n)
  "Return the count N as text colored by size, without padding."
  (propertize (mabbit--count n) 'face (mabbit--count-face n)))

(defun mabbit--level-face (fraction)
  "Return the face for how full something is, FRACTION from 0 to 1."
  (cond ((>= fraction 0.9) 'mabbit-bad)
        ((>= fraction 0.7) 'mabbit-warn)
        (t 'mabbit-ok)))

(defun mabbit--bar (fraction width face)
  "Return a WIDTH column bar filled to FRACTION (0 to 1) in FACE.
Any non-zero fraction fills at least one cell, so small values stay visible."
  (let* ((f (max 0.0 (min 1.0 (float (or fraction 0)))))
         (n (if (> f 0) (max 1 (round (* f width))) 0)))
    (concat (propertize (make-string n ?━) 'face face)
            (propertize (make-string (- width n) ?─) 'face 'mabbit-bar-empty))))

;;;; Sparklines

(defconst mabbit--spark-bars "▁▂▃▄▅▆▇█"
  "Characters used to draw sparklines, lowest first.")

(defun mabbit--sparkline (values)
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
         (propertize (string (aref mabbit--spark-bars i))
                     'face (if (= i 0) 'mabbit-bar-empty 'mabbit-spark))))
     values "")))

(defun mabbit--gauge-series (details)
  "Return the values of a gauge's DETAILS samples, oldest first.
DETAILS is an alist such as the API's `messages_ready_details'."
  (mapcar (lambda (s) (alist-get 'sample s))
          (reverse (alist-get 'samples details))))

(defun mabbit--rate-series (details)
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

(defun mabbit--spark-kv (label series formatter)
  "Insert a LABEL line drawing SERIES, with its peak shown by FORMATTER.
Does nothing when SERIES is empty, e.g. when statistics are disabled."
  (when series
    (mabbit--kv label
                  (concat (mabbit--sparkline series)
                          (mabbit--label
                           (format "   last 10 min, peak %s"
                                   (funcall formatter (apply #'max series))))))))

;;;; Parent mode

(defvar-keymap mabbit-mode-map
  :parent magit-section-mode-map
  "g"   #'mabbit-refresh
  "G"   #'mabbit-auto-refresh-mode
  "RET" #'mabbit-visit
  "?"   #'mabbit-dispatch
  "m"   #'mabbit-queue-peek
  "P"   #'mabbit-publish
  "X"   #'mabbit-purge
  "k"   #'mabbit-delete
  "c"   #'mabbit-create-dispatch
  "/"   #'mabbit-filter
  "s"   #'mabbit-sort
  "V"   #'mabbit-set-vhost
  "C"   #'mabbit-switch-profile
  "e"   #'mabbit-edit
  "W"   #'mabbit-user-set-password
  "R"   #'mabbit-restart-shovel
  "v"   #'mabbit-views-dispatch)

(defun mabbit--header-line ()
  "Return the header line: broker, URL, active filters and refresh state."
  (let ((p mabbit--profile))
    (when p
      (concat
       " " (mabbit--icon 'broker)
       (propertize (car p) 'face 'mabbit-header)
       (mabbit--label (format "  %s" (mabbit-api--prop p :url)))
       (if (bound-and-true-p mabbit--vhost-filter)
           (propertize (format "   vhost %s" mabbit--vhost-filter)
                       'face 'mabbit-warn)
         "")
       (if (bound-and-true-p mabbit--name-filter)
           (propertize (format "   filter %s" mabbit--name-filter)
                       'face 'mabbit-warn)
         "")
       (if mabbit--last-refresh
           (mabbit--label (format-time-string "   updated %H:%M:%S"
                                                mabbit--last-refresh))
         "")
       (if (bound-and-true-p mabbit-auto-refresh-mode)
           (propertize (format "   auto %ss" mabbit-refresh-interval)
                       'face 'mabbit-ok)
         "")))))

(define-derived-mode mabbit-mode magit-section-mode "RabbitMQ"
  "Parent mode of all mabbit.el buffers.

\\{mabbit-mode-map}"
  :group 'mabbit
  (setq-local revert-buffer-function (lambda (&rest _) (mabbit-refresh)))
  (setq header-line-format '(:eval (mabbit--header-line)))
  (add-hook 'kill-buffer-hook #'mabbit--cancel-timer nil t))

(defun mabbit--make-buffer (name mode profile refresh)
  "Return buffer NAME in MODE bound to PROFILE.
REFRESH is stored as `mabbit--refresh-function'."
  (let ((buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (unless (eq major-mode mode)
        (funcall mode))
      (setq mabbit--profile profile
            mabbit--refresh-function refresh))
    buffer))

(defun mabbit--display (buffer)
  "Show BUFFER."
  (pop-to-buffer-same-window buffer))

;;;; Redraw

(defun mabbit--redraw (fetch insert)
  "Replace this buffer's contents with fresh data.
FETCH is called with no arguments and returns the data; INSERT is then
called with that data inside the buffer to draw it.  API errors are
reported and leave the old contents untouched.  Point, scroll position
and section identity are preserved where possible."
  (let (data ok)
    (condition-case err
        (setq data (funcall fetch) ok t)
      (mabbit-api-error
       (message "RabbitMQ: %s" (cadr err))))
    (when ok
      (setq mabbit--last-refresh (current-time))
      (let* ((inhibit-read-only t)
             (section (magit-current-section))
             (ident (and section (magit-section-ident section)))
             (line (line-number-at-pos))
             (starts (mapcar (lambda (w)
                               (cons w (line-number-at-pos (window-start w))))
                             (get-buffer-window-list nil nil t))))
        (erase-buffer)
        (funcall insert data)
        (mabbit--sync-visibility)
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

(defun mabbit--sync-visibility ()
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

(defun mabbit-refresh ()
  "Refetch and redraw the current mabbit.el buffer."
  (interactive)
  (unless mabbit--refresh-function
    (user-error "Nothing to refresh here"))
  (funcall mabbit--refresh-function))

;;;; Auto refresh

(defun mabbit--cancel-timer ()
  "Cancel this buffer's auto-refresh timer."
  (when (timerp mabbit--auto-refresh-timer)
    (cancel-timer mabbit--auto-refresh-timer))
  (setq mabbit--auto-refresh-timer nil))

(defun mabbit--auto-refresh (buffer)
  "Refresh BUFFER if it is visible and Emacs is idle enough."
  (when (and (buffer-live-p buffer)
             (get-buffer-window buffer)
             (not (active-minibuffer-window))
             (not (input-pending-p)))
    (with-current-buffer buffer
      (condition-case nil
          (let ((inhibit-message t))
            (mabbit-refresh))
        (error nil)))))

(define-minor-mode mabbit-auto-refresh-mode
  "Refresh this buffer every `mabbit-refresh-interval' seconds."
  :lighter " Auto"
  (mabbit--cancel-timer)
  (when mabbit-auto-refresh-mode
    (setq mabbit--auto-refresh-timer
          (run-with-timer mabbit-refresh-interval mabbit-refresh-interval
                          #'mabbit--auto-refresh (current-buffer)))))

;;;; Sections at point

(defun mabbit--section-of (types)
  "Return the nearest section at or above point whose type is in TYPES."
  (let ((s (magit-current-section)))
    (while (and s (not (memq (oref s type) types)))
      (setq s (oref s parent)))
    s))

(defun mabbit--thing-at-point ()
  "Return (TYPE . VALUE) for the actionable object at point, or nil."
  (when-let ((s (mabbit--section-of '(mabbit-queue mabbit-exchange
                                                       mabbit-connection mabbit-binding
                                                       mabbit-policy mabbit-user
                                                       mabbit-permission mabbit-shovel
                                                       mabbit-fedlink))))
    (cons (oref s type) (oref s value))))

(defun mabbit--require-thing (type what)
  "Return the value of the TYPE object at point, or signal a `user-error'.
WHAT is a noun for the error message."
  (let ((thing (mabbit--thing-at-point)))
    (if (and thing (eq (car thing) type))
        (cdr thing)
      (user-error "No %s at point" what))))

;;;; Confirmation

(defun mabbit--confirm (verb noun name &optional detail)
  "Ask before VERB-ing the NOUN called NAME; return non-nil to proceed.
DETAIL is extra text shown in the prompt.  Honors
`mabbit-confirm-destructive'."
  (let ((what (format "%s %s `%s'%s" verb noun name
                      (if detail (format " (%s)" detail) ""))))
    (pcase mabbit-confirm-destructive
      ('nil t)
      ('yes (yes-or-no-p (concat what "? ")))
      (_ (string= (read-string (format "%s.  Type the name to confirm: " what))
                  name)))))

(provide 'mabbit-ui)
;;; mabbit-ui.el ends here
