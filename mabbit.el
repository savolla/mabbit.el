;;; mabbit.el --- A Magit-style interface to RabbitMQ  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (magit-section "4.0") (transient "0.7"))
;; Keywords: tools comm
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of mabbit.el.

;;; Commentary:

;; `M-x mabbit' opens a status buffer for a broker described in
;; `mabbit-profiles'.  It lists cluster health, nodes, queues,
;; exchanges and connections as collapsible sections, like Magit's
;; status buffer.  Press `?' for the command menu.
;;
;;   TAB      toggle a section        RET  visit queue / exchange
;;   g        refresh                 G    toggle auto refresh
;;   m        peek at messages        P    publish a message
;;   X        purge a queue           k    delete / close object at point
;;   c        create (queue, exchange, binding)
;;   /        filter by name          s    change queue sort order
;;   V        choose a vhost          C    switch broker profile
;;
;; Evil users: see mabbit-evil.el, which is loaded automatically.
;;
;; Everything talks to the management plugin's HTTP API, so the
;; `rabbitmq_management' plugin must be enabled on the broker.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'transient)
(require 'magit-section)
(require 'mabbit-api)
(require 'mabbit-ui)
(require 'mabbit-views)
(require 'mabbit-admin)
(require 'mabbit-links)

;;;; Status buffer state

(defvar-local mabbit--vhost-filter nil
  "Show only this vhost in the status buffer; nil means all of them.")

(defvar-local mabbit--name-filter nil
  "Regexp that queue, exchange and connection names must match, or nil.")

(defvar-local mabbit--queue-sort 'name
  "Queue sort key: `name', `messages', `ready', `unacked' or `consumers'.")

(defconst mabbit--queue-sorts
  '(name messages ready unacked consumers memory)
  "Sort orders offered by `mabbit-sort'.")

;;;; Fetching

(defun mabbit--fetch-status (profile vhost)
  "Collect everything the status buffer shows for PROFILE.
Restrict queues and exchanges to VHOST when non-nil."
  (list :overview (mabbit-api-overview profile t)
        :nodes (mabbit-api-nodes profile)
        :queues (mabbit-api-queues profile vhost)
        :exchanges (mabbit-api-exchanges profile vhost)
        :connections (mabbit-api-connections profile)))

;;;; Filtering and sorting

(defun mabbit--match-p (name)
  "Non-nil when NAME passes the buffer's name filter."
  (or (null mabbit--name-filter)
      (string-match-p mabbit--name-filter (or name ""))))

(defun mabbit--queue-sort-value (q)
  "Return the numeric sort value of queue Q under the current sort order."
  (or (pcase mabbit--queue-sort
        ('messages (alist-get 'messages q))
        ('ready (alist-get 'messages_ready q))
        ('unacked (alist-get 'messages_unacknowledged q))
        ('consumers (alist-get 'consumers q))
        ('memory (alist-get 'memory q)))
      0))

(defun mabbit--sort-queues (queues)
  "Return QUEUES sorted by the buffer's order; numeric orders go descending."
  (if (eq mabbit--queue-sort 'name)
      (sort (copy-sequence queues)
            (lambda (a b) (string< (alist-get 'name a) (alist-get 'name b))))
    (sort (copy-sequence queues)
          (lambda (a b) (> (mabbit--queue-sort-value a)
                           (mabbit--queue-sort-value b))))))

;;;; Rendering

(defun mabbit--insert-overview (profile data vhost)
  "Insert the header section for PROFILE using overview DATA and VHOST."
  (let* ((ov (plist-get data :overview))
         (totals (alist-get 'object_totals ov))
         (qt (alist-get 'queue_totals ov))
         (rates (alist-get 'message_stats ov)))
    (magit-insert-section (mabbit-overview)
      (magit-insert-heading
        (mabbit--icon 'broker)
        (propertize "Broker " 'face 'magit-section-heading)
        (propertize (car profile) 'face 'mabbit-header)
        (mabbit--label (format "   %s   RabbitMQ %s, Erlang %s"
                                 (mabbit-api--prop profile :url)
                                 (or (alist-get 'rabbitmq_version ov) "?")
                                 (or (alist-get 'erlang_version ov) "?"))))
      (mabbit--kv "Cluster" (or (alist-get 'cluster_name ov) "-"))
      (mabbit--kv "Vhost" (if vhost vhost "all")
                    (and vhost 'mabbit-warn))
      (mabbit--kv "Filter" (or mabbit--name-filter "-")
                    (and mabbit--name-filter 'mabbit-warn))
      (mabbit--kv "Objects"
                    (format "%s queues, %s exchanges, %s connections, %s channels, %s consumers"
                            (mabbit--count (alist-get 'queues totals))
                            (mabbit--count (alist-get 'exchanges totals))
                            (mabbit--count (alist-get 'connections totals))
                            (mabbit--count (alist-get 'channels totals))
                            (mabbit--count (alist-get 'consumers totals))))
      (mabbit--kv "Messages"
                    (format "%s ready, %s unacked"
                            (mabbit--count-str (alist-get 'messages_ready qt))
                            (mabbit--count-str
                             (alist-get 'messages_unacknowledged qt))))
      (mabbit--kv "Rates"
                    (format "publish %s   deliver %s   ack %s"
                            (mabbit--rate (mabbit--get rates 'publish_details 'rate))
                            (mabbit--rate (mabbit--get rates 'deliver_get_details 'rate))
                            (mabbit--rate (mabbit--get rates 'ack_details 'rate))))
      (let ((per-sec (lambda (r) (format "%.1f/s" r))))
        (mabbit--spark-kv "Publish"
                            (mabbit--rate-series
                             (alist-get 'publish_details rates))
                            per-sec)
        (mabbit--spark-kv "Deliver"
                            (mabbit--rate-series
                             (alist-get 'deliver_get_details rates))
                            per-sec))
      (mabbit--spark-kv "Ready depth"
                          (mabbit--gauge-series
                           (alist-get 'messages_ready_details qt))
                          #'mabbit--count)
      (insert "\n"))))

(defun mabbit--insert-nodes (nodes)
  "Insert the section listing cluster NODES."
  (magit-insert-section (mabbit-nodes)
    (magit-insert-heading (mabbit--heading "Nodes" (length nodes) 'node))
    (dolist (n nodes)
      (let* ((running (alist-get 'running n))
             (alarms (delq nil (list (and (alist-get 'mem_alarm n) "memory")
                                     (and (alist-get 'disk_free_alarm n) "disk")))))
        (magit-insert-section (mabbit-node (alist-get 'name n))
          (magit-insert-heading
            "  " (mabbit--icon 'node)
            (propertize (if running "●" "○")
                        'face (if running 'mabbit-ok 'mabbit-bad))
            " " (propertize (alist-get 'name n) 'face 'mabbit-name)
            (mabbit--label "   uptime ")
            (mabbit--duration (alist-get 'uptime n))
            (mabbit--label "   mem ")
            (let ((used (alist-get 'mem_used n))
                  (limit (alist-get 'mem_limit n)))
              (concat
               (if (and mabbit-show-bars (numberp used) (numberp limit)
                        (> limit 0))
                   (let ((f (/ (float used) limit)))
                     (concat (mabbit--bar f 8 (mabbit--level-face f)) " "))
                 "")
               (format "%s/%s" (mabbit--bytes used) (mabbit--bytes limit))))
            (mabbit--label "   disk free ")
            (mabbit--bytes (alist-get 'disk_free n))
            (if alarms
                (propertize (format "   ALARM: %s" (string-join alarms ", "))
                            'face 'mabbit-bad)
              "")))))
    (insert "\n")))

(defun mabbit--queue-line (q max-ready)
  "Return the one-line summary of queue Q.
MAX-READY is the largest backlog being listed, the scale of the bar."
  (let* ((ready (alist-get 'messages_ready q))
         (unacked (alist-get 'messages_unacknowledged q))
         (consumers (alist-get 'consumers q))
         (backlog (and (eql consumers 0) (numberp ready) (> ready 0)))
         (state (alist-get 'state q))
         (type (alist-get 'type q))
         (ready-face (mabbit--count-face ready)))
    (concat
     "  " (mabbit--queue-icon type)
     (propertize (mabbit--pad (alist-get 'name q) 44)
                 'face (if backlog 'mabbit-warn 'mabbit-name))
     " " (propertize (mabbit--pad type 7) 'face (mabbit--queue-type-face type))
     " " (propertize (mabbit--pad (or state "-") 8)
                     'face (mabbit--state-face state))
     " " (mabbit--count-cell ready 8)
     " " (mabbit--count-cell unacked 8)
     " " (propertize (mabbit--pad (mabbit--count consumers) 5 t)
                     'face (cond (backlog 'mabbit-warn)
                                 ((eql consumers 0) 'mabbit-count-zero)
                                 (t 'default)))
     (if mabbit-show-bars
         (concat " " (mabbit--bar (if (and (numberp ready) (> max-ready 0))
                                        (/ (float ready) max-ready) 0)
                                    6
                                    (if (memq ready-face
                                              '(default mabbit-count-zero))
                                        'mabbit-ok ready-face)))
       "")
     " " (mabbit--label (mabbit--pad (alist-get 'vhost q) 12)))))

(defun mabbit--insert-queues (queues)
  "Insert the section listing QUEUES."
  (let ((shown (mabbit--sort-queues
                (cl-remove-if-not (lambda (q) (mabbit--match-p
                                               (alist-get 'name q)))
                                  queues))))
    (magit-insert-section (mabbit-queues)
      (magit-insert-heading
        (mabbit--heading
         (format "Queues, by %s" mabbit--queue-sort) (length shown) 'queue))
      (insert (mabbit--label
               (format "  %s%s %s %s %s %s %s%s %s\n"
                       (mabbit--icon-pad)
                       (mabbit--pad "name" 44) (mabbit--pad "type" 7)
                       (mabbit--pad "state" 8) (mabbit--pad "ready" 8 t)
                       (mabbit--pad "unacked" 8 t)
                       (mabbit--pad "cons" 5 t)
                       (if mabbit-show-bars (concat " " (mabbit--pad "load" 6))
                         "")
                       "vhost")))
      (let ((max-ready (apply #'max 1 (mapcar (lambda (q)
                                                (or (alist-get 'messages_ready q) 0))
                                              shown))))
        (dolist (q shown)
          (magit-insert-section (mabbit-queue (cons (alist-get 'vhost q)
                                                      (alist-get 'name q)))
            (magit-insert-heading (mabbit--queue-line q max-ready)))))
      (insert "\n"))))

(defun mabbit--system-exchange-p (x)
  "Non-nil when exchange X is built in: the default one or amq.*."
  (let ((name (alist-get 'name x)))
    (or (string-empty-p name) (string-prefix-p "amq." name))))

(defun mabbit--exchange-line (x)
  "Return the one-line summary of exchange X."
  (concat "  " (mabbit--exchange-icon (alist-get 'type x) (alist-get 'name x))
          (propertize (mabbit--pad (mabbit--exchange-display
                                      (alist-get 'name x))
                                     44)
                      'face 'mabbit-name)
          " " (propertize (mabbit--pad (alist-get 'type x) 8)
                          'face (mabbit--exchange-type-face (alist-get 'type x)))
          " " (mabbit--label (mabbit--pad (mabbit--flags x) 20))
          " " (mabbit--label (alist-get 'vhost x))))

(defun mabbit--insert-exchange-list (title exchanges &optional hidden)
  "Insert section TITLE listing EXCHANGES, collapsed when HIDDEN."
  (when exchanges
    (magit-insert-section (mabbit-exchanges title hidden)
      (magit-insert-heading (mabbit--heading title (length exchanges) 'exchange))
      (dolist (x exchanges)
        (magit-insert-section (mabbit-exchange (cons (alist-get 'vhost x)
                                                       (alist-get 'name x)))
          (magit-insert-heading (mabbit--exchange-line x))))
      (insert "\n"))))

(defun mabbit--insert-exchanges (exchanges)
  "Insert exchange sections for EXCHANGES, honoring the name filter."
  (let* ((shown (sort (cl-remove-if-not
                       (lambda (x) (mabbit--match-p (alist-get 'name x)))
                       exchanges)
                      (lambda (a b) (string< (alist-get 'name a)
                                             (alist-get 'name b)))))
         (user (cl-remove-if #'mabbit--system-exchange-p shown))
         (system (cl-remove-if-not #'mabbit--system-exchange-p shown)))
    (if mabbit-hide-system-exchanges
        (progn (mabbit--insert-exchange-list "Exchanges" user)
               (mabbit--insert-exchange-list "Built-in exchanges" system t))
      (mabbit--insert-exchange-list "Exchanges" shown))))

(defun mabbit--connection-line (c)
  "Return the one-line summary of connection C."
  (let ((state (alist-get 'state c)))
    (concat "  " (mabbit--icon 'connection)
            (propertize (mabbit--pad (alist-get 'name c) 44) 'face 'mabbit-name)
            " " (propertize (mabbit--pad (or state "-") 9)
                            'face (mabbit--state-face state))
            " " (mabbit--pad (or (alist-get 'user c) "-") 12)
            " " (mabbit--pad (format "%s ch" (or (alist-get 'channels c) 0)) 6 t)
            " " (mabbit--label (alist-get 'vhost c)))))

(defun mabbit--insert-connections (connections)
  "Insert the section listing CONNECTIONS, collapsed by default."
  (let ((shown (cl-remove-if-not (lambda (c) (mabbit--match-p
                                              (alist-get 'name c)))
                                 connections)))
    (magit-insert-section (mabbit-connections nil t)
      (magit-insert-heading
        (mabbit--heading "Connections" (length shown) 'connection))
      (dolist (c shown)
        (magit-insert-section (mabbit-connection (alist-get 'name c))
          (magit-insert-heading (mabbit--connection-line c))))
      (insert "\n"))))

(defun mabbit--insert-status (profile data)
  "Draw the full status buffer for PROFILE from DATA."
  (magit-insert-section (mabbit-status)
    (mabbit--insert-overview profile data mabbit--vhost-filter)
    (mabbit--insert-nodes (plist-get data :nodes))
    (mabbit--insert-queues (plist-get data :queues))
    (mabbit--insert-exchanges (plist-get data :exchanges))
    (mabbit--insert-connections
     (let ((v mabbit--vhost-filter))
       (if v
           (cl-remove-if-not (lambda (c) (equal (alist-get 'vhost c) v))
                             (plist-get data :connections))
         (plist-get data :connections))))))

(define-derived-mode mabbit-status-mode mabbit-mode "RabbitMQ"
  "Major mode for the mabbit.el status buffer.")

(defun mabbit--status-refresh ()
  "Refetch and redraw the status buffer."
  (let ((profile mabbit--profile) (vhost mabbit--vhost-filter))
    (mabbit--redraw
     (lambda () (mabbit--fetch-status profile vhost))
     (lambda (data) (mabbit--insert-status profile data)))))

;;;; Entry point

;;;###autoload
(defun mabbit (&optional profile)
  "Open the status buffer for PROFILE, asking when several are configured.
PROFILE is a profile name or a (NAME . PLIST) cell."
  (interactive)
  (let* ((profile (cond ((stringp profile) (mabbit-api-profile profile))
                        (profile profile)
                        (t (mabbit--read-profile))))
         (buffer (mabbit--make-buffer
                  (format "*mabbit: %s*" (car profile))
                  'mabbit-status-mode profile #'mabbit--status-refresh)))
    (with-current-buffer buffer
      (when-let ((v (mabbit-api--prop profile :vhost)))
        (unless mabbit--vhost-filter (setq mabbit--vhost-filter v)))
      (condition-case err
          (mabbit-refresh)
        (mabbit-api-error
         (message "RabbitMQ: %s" (cadr err)))))
    (mabbit--display buffer)))

;;;; Status buffer commands

(defun mabbit--require-status ()
  "Signal a `user-error' unless the current buffer is a status buffer."
  (unless (derived-mode-p 'mabbit-status-mode)
    (user-error "This command works in the status buffer only")))

(defun mabbit-filter (regexp)
  "Show only objects whose name matches REGEXP; empty input clears it."
  (interactive
   (progn (mabbit--require-status)
          (list (read-regexp "Filter names (empty clears): "
                             nil nil))))
  (mabbit--require-status)
  (setq mabbit--name-filter (and (not (string-empty-p regexp)) regexp))
  (mabbit-refresh))

(defun mabbit-sort (order)
  "Sort queues by ORDER, one of `mabbit--queue-sorts'."
  (interactive
   (progn (mabbit--require-status)
          (list (intern (completing-read
                         "Sort queues by: "
                         (mapcar #'symbol-name mabbit--queue-sorts)
                         nil t)))))
  (mabbit--require-status)
  (setq mabbit--queue-sort order)
  (mabbit-refresh))

(defun mabbit-set-vhost ()
  "Restrict the status buffer to one vhost, or choose all."
  (interactive)
  (mabbit--require-status)
  (let* ((vhosts (mabbit--api-guard (mabbit-api-vhosts mabbit--profile)))
         (names (mapcar (lambda (v) (alist-get 'name v)) vhosts))
         (choice (completing-read "Vhost: " (cons "(all)" names) nil t)))
    (setq mabbit--vhost-filter (and (not (equal choice "(all)")) choice))
    (mabbit-refresh)))

(defun mabbit-switch-profile ()
  "Open the status buffer of another broker profile."
  (interactive)
  (mabbit (mabbit--read-profile)))

;;;; Menus

(transient-define-prefix mabbit-create-dispatch ()
  "Create RabbitMQ objects."
  [["Messaging"
    ("q" "Queue" mabbit-create-queue)
    ("e" "Exchange" mabbit-create-exchange)
    ("b" "Binding" mabbit-create-binding)]
   ["Administration"
    ("p" "Policy" mabbit-create-policy)
    ("u" "User" mabbit-create-user)
    ("g" "Grant permissions (user at point)" mabbit-grant-permissions)]])

;;;###autoload (autoload 'mabbit-views-dispatch "mabbit" nil t)
(transient-define-prefix mabbit-views-dispatch ()
  "Switch between the views of the current broker."
  ["Views"
   ("s" "Status" (lambda () (interactive) (mabbit mabbit--profile)))
   ("p" "Policies" mabbit-policies)
   ("u" "Users and permissions" mabbit-users)
   ("l" "Shovels and federation" mabbit-links)])

;;;###autoload (autoload 'mabbit-dispatch "mabbit" nil t)
(transient-define-prefix mabbit-dispatch ()
  "Command menu for mabbit.el buffers."
  [["Inspect"
    ("RET" "Visit" mabbit-visit)
    ("m" "Peek messages" mabbit-queue-peek)
    ("g" "Refresh" mabbit-refresh)
    ("G" "Auto refresh" mabbit-auto-refresh-mode)]
   ["Change"
    ("P" "Publish message" mabbit-publish)
    ("c" "Create..." mabbit-create-dispatch)
    ("e" "Edit policy / user / permissions" mabbit-edit)
    ("X" "Purge queue" mabbit-purge)
    ("k" "Delete / revoke / close" mabbit-delete)]
   ["Users and links"
    ("W" "Set user password" mabbit-user-set-password)
    ("R" "Restart shovel" mabbit-restart-shovel)]
   ["View"
    ("v" "Other views..." mabbit-views-dispatch)
    ("/" "Filter by name" mabbit-filter)
    ("s" "Sort queues" mabbit-sort)
    ("V" "Vhost" mabbit-set-vhost)
    ("C" "Switch broker" mabbit-switch-profile)]])

(provide 'mabbit)

;; Evil users get their key bindings without extra configuration.
(with-eval-after-load 'evil
  (when mabbit-evil-auto-setup
    (require 'mabbit-evil)))

;;; mabbit.el ends here
