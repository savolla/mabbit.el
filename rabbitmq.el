;;; rabbitmq.el --- A Magit-style interface to RabbitMQ  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (magit-section "4.0") (transient "0.7"))
;; Keywords: tools comm
;; URL: https://example.com/rabbitmq.el
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of rabbitmq.el.

;;; Commentary:

;; `M-x rabbitmq' opens a status buffer for a broker described in
;; `rabbitmq-profiles'.  It lists cluster health, nodes, queues,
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
;; Evil users: see rabbitmq-evil.el, which is loaded automatically.
;;
;; Everything talks to the management plugin's HTTP API, so the
;; `rabbitmq_management' plugin must be enabled on the broker.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'transient)
(require 'magit-section)
(require 'rabbitmq-api)
(require 'rabbitmq-ui)
(require 'rabbitmq-views)
(require 'rabbitmq-admin)
(require 'rabbitmq-links)

;;;; Status buffer state

(defvar-local rabbitmq--vhost-filter nil
  "Show only this vhost in the status buffer; nil means all of them.")

(defvar-local rabbitmq--name-filter nil
  "Regexp that queue, exchange and connection names must match, or nil.")

(defvar-local rabbitmq--queue-sort 'name
  "Queue sort key: `name', `messages', `ready', `unacked' or `consumers'.")

(defconst rabbitmq--queue-sorts
  '(name messages ready unacked consumers memory)
  "Sort orders offered by `rabbitmq-sort'.")

;;;; Fetching

(defun rabbitmq--fetch-status (profile vhost)
  "Collect everything the status buffer shows for PROFILE.
Restrict queues and exchanges to VHOST when non-nil."
  (list :overview (rabbitmq-api-overview profile t)
        :nodes (rabbitmq-api-nodes profile)
        :queues (rabbitmq-api-queues profile vhost)
        :exchanges (rabbitmq-api-exchanges profile vhost)
        :connections (rabbitmq-api-connections profile)))

;;;; Filtering and sorting

(defun rabbitmq--match-p (name)
  "Non-nil when NAME passes the buffer's name filter."
  (or (null rabbitmq--name-filter)
      (string-match-p rabbitmq--name-filter (or name ""))))

(defun rabbitmq--queue-sort-value (q)
  "Return the numeric sort value of queue Q under the current sort order."
  (or (pcase rabbitmq--queue-sort
        ('messages (alist-get 'messages q))
        ('ready (alist-get 'messages_ready q))
        ('unacked (alist-get 'messages_unacknowledged q))
        ('consumers (alist-get 'consumers q))
        ('memory (alist-get 'memory q)))
      0))

(defun rabbitmq--sort-queues (queues)
  "Return QUEUES sorted by the buffer's order; numeric orders go descending."
  (if (eq rabbitmq--queue-sort 'name)
      (sort (copy-sequence queues)
            (lambda (a b) (string< (alist-get 'name a) (alist-get 'name b))))
    (sort (copy-sequence queues)
          (lambda (a b) (> (rabbitmq--queue-sort-value a)
                           (rabbitmq--queue-sort-value b))))))

;;;; Rendering

(defun rabbitmq--insert-overview (profile data vhost)
  "Insert the header section for PROFILE using overview DATA and VHOST."
  (let* ((ov (plist-get data :overview))
         (totals (alist-get 'object_totals ov))
         (qt (alist-get 'queue_totals ov))
         (rates (alist-get 'message_stats ov)))
    (magit-insert-section (rabbitmq-overview)
      (magit-insert-heading
        (rabbitmq--icon 'broker)
        (propertize "Broker " 'face 'magit-section-heading)
        (propertize (car profile) 'face 'rabbitmq-header)
        (rabbitmq--label (format "   %s   RabbitMQ %s, Erlang %s"
                                 (rabbitmq-api--prop profile :url)
                                 (or (alist-get 'rabbitmq_version ov) "?")
                                 (or (alist-get 'erlang_version ov) "?"))))
      (rabbitmq--kv "Cluster" (or (alist-get 'cluster_name ov) "-"))
      (rabbitmq--kv "Vhost" (if vhost vhost "all")
                    (and vhost 'rabbitmq-warn))
      (rabbitmq--kv "Filter" (or rabbitmq--name-filter "-")
                    (and rabbitmq--name-filter 'rabbitmq-warn))
      (rabbitmq--kv "Objects"
                    (format "%s queues, %s exchanges, %s connections, %s channels, %s consumers"
                            (rabbitmq--count (alist-get 'queues totals))
                            (rabbitmq--count (alist-get 'exchanges totals))
                            (rabbitmq--count (alist-get 'connections totals))
                            (rabbitmq--count (alist-get 'channels totals))
                            (rabbitmq--count (alist-get 'consumers totals))))
      (rabbitmq--kv "Messages"
                    (format "%s ready, %s unacked"
                            (rabbitmq--count-str (alist-get 'messages_ready qt))
                            (rabbitmq--count-str
                             (alist-get 'messages_unacknowledged qt))))
      (rabbitmq--kv "Rates"
                    (format "publish %s   deliver %s   ack %s"
                            (rabbitmq--rate (rabbitmq--get rates 'publish_details 'rate))
                            (rabbitmq--rate (rabbitmq--get rates 'deliver_get_details 'rate))
                            (rabbitmq--rate (rabbitmq--get rates 'ack_details 'rate))))
      (let ((per-sec (lambda (r) (format "%.1f/s" r))))
        (rabbitmq--spark-kv "Publish"
                            (rabbitmq--rate-series
                             (alist-get 'publish_details rates))
                            per-sec)
        (rabbitmq--spark-kv "Deliver"
                            (rabbitmq--rate-series
                             (alist-get 'deliver_get_details rates))
                            per-sec))
      (rabbitmq--spark-kv "Ready depth"
                          (rabbitmq--gauge-series
                           (alist-get 'messages_ready_details qt))
                          #'rabbitmq--count)
      (insert "\n"))))

(defun rabbitmq--insert-nodes (nodes)
  "Insert the section listing cluster NODES."
  (magit-insert-section (rabbitmq-nodes)
    (magit-insert-heading (rabbitmq--heading "Nodes" (length nodes) 'node))
    (dolist (n nodes)
      (let* ((running (alist-get 'running n))
             (alarms (delq nil (list (and (alist-get 'mem_alarm n) "memory")
                                     (and (alist-get 'disk_free_alarm n) "disk")))))
        (magit-insert-section (rabbitmq-node (alist-get 'name n))
          (magit-insert-heading
            "  " (rabbitmq--icon 'node)
            (propertize (if running "●" "○")
                        'face (if running 'rabbitmq-ok 'rabbitmq-bad))
            " " (propertize (alist-get 'name n) 'face 'rabbitmq-name)
            (rabbitmq--label "   uptime ")
            (rabbitmq--duration (alist-get 'uptime n))
            (rabbitmq--label "   mem ")
            (let ((used (alist-get 'mem_used n))
                  (limit (alist-get 'mem_limit n)))
              (concat
               (if (and rabbitmq-show-bars (numberp used) (numberp limit)
                        (> limit 0))
                   (let ((f (/ (float used) limit)))
                     (concat (rabbitmq--bar f 8 (rabbitmq--level-face f)) " "))
                 "")
               (format "%s/%s" (rabbitmq--bytes used) (rabbitmq--bytes limit))))
            (rabbitmq--label "   disk free ")
            (rabbitmq--bytes (alist-get 'disk_free n))
            (if alarms
                (propertize (format "   ALARM: %s" (string-join alarms ", "))
                            'face 'rabbitmq-bad)
              "")))))
    (insert "\n")))

(defun rabbitmq--queue-line (q max-ready)
  "Return the one-line summary of queue Q.
MAX-READY is the largest backlog being listed, the scale of the bar."
  (let* ((ready (alist-get 'messages_ready q))
         (unacked (alist-get 'messages_unacknowledged q))
         (consumers (alist-get 'consumers q))
         (backlog (and (eql consumers 0) (numberp ready) (> ready 0)))
         (state (alist-get 'state q))
         (type (alist-get 'type q))
         (ready-face (rabbitmq--count-face ready)))
    (concat
     "  " (rabbitmq--queue-icon type)
     (propertize (rabbitmq--pad (alist-get 'name q) 44)
                 'face (if backlog 'rabbitmq-warn 'rabbitmq-name))
     " " (propertize (rabbitmq--pad type 7) 'face (rabbitmq--queue-type-face type))
     " " (propertize (rabbitmq--pad (or state "-") 8)
                     'face (rabbitmq--state-face state))
     " " (rabbitmq--count-cell ready 8)
     " " (rabbitmq--count-cell unacked 8)
     " " (propertize (rabbitmq--pad (rabbitmq--count consumers) 5 t)
                     'face (cond (backlog 'rabbitmq-warn)
                                 ((eql consumers 0) 'rabbitmq-count-zero)
                                 (t 'default)))
     (if rabbitmq-show-bars
         (concat " " (rabbitmq--bar (if (and (numberp ready) (> max-ready 0))
                                        (/ (float ready) max-ready) 0)
                                    6
                                    (if (memq ready-face
                                              '(default rabbitmq-count-zero))
                                        'rabbitmq-ok ready-face)))
       "")
     " " (rabbitmq--label (rabbitmq--pad (alist-get 'vhost q) 12)))))

(defun rabbitmq--insert-queues (queues)
  "Insert the section listing QUEUES."
  (let ((shown (rabbitmq--sort-queues
                (cl-remove-if-not (lambda (q) (rabbitmq--match-p
                                               (alist-get 'name q)))
                                  queues))))
    (magit-insert-section (rabbitmq-queues)
      (magit-insert-heading
        (rabbitmq--heading
         (format "Queues, by %s" rabbitmq--queue-sort) (length shown) 'queue))
      (insert (rabbitmq--label
               (format "  %s%s %s %s %s %s %s%s %s\n"
                       (rabbitmq--icon-pad)
                       (rabbitmq--pad "name" 44) (rabbitmq--pad "type" 7)
                       (rabbitmq--pad "state" 8) (rabbitmq--pad "ready" 8 t)
                       (rabbitmq--pad "unacked" 8 t)
                       (rabbitmq--pad "cons" 5 t)
                       (if rabbitmq-show-bars (concat " " (rabbitmq--pad "load" 6))
                         "")
                       "vhost")))
      (let ((max-ready (apply #'max 1 (mapcar (lambda (q)
                                                (or (alist-get 'messages_ready q) 0))
                                              shown))))
        (dolist (q shown)
          (magit-insert-section (rabbitmq-queue (cons (alist-get 'vhost q)
                                                      (alist-get 'name q)))
            (magit-insert-heading (rabbitmq--queue-line q max-ready)))))
      (insert "\n"))))

(defun rabbitmq--system-exchange-p (x)
  "Non-nil when exchange X is built in: the default one or amq.*."
  (let ((name (alist-get 'name x)))
    (or (string-empty-p name) (string-prefix-p "amq." name))))

(defun rabbitmq--exchange-line (x)
  "Return the one-line summary of exchange X."
  (concat "  " (rabbitmq--exchange-icon (alist-get 'type x) (alist-get 'name x))
          (propertize (rabbitmq--pad (rabbitmq--exchange-display
                                      (alist-get 'name x))
                                     44)
                      'face 'rabbitmq-name)
          " " (propertize (rabbitmq--pad (alist-get 'type x) 8)
                          'face (rabbitmq--exchange-type-face (alist-get 'type x)))
          " " (rabbitmq--label (rabbitmq--pad (rabbitmq--flags x) 20))
          " " (rabbitmq--label (alist-get 'vhost x))))

(defun rabbitmq--insert-exchange-list (title exchanges &optional hidden)
  "Insert section TITLE listing EXCHANGES, collapsed when HIDDEN."
  (when exchanges
    (magit-insert-section (rabbitmq-exchanges title hidden)
      (magit-insert-heading (rabbitmq--heading title (length exchanges) 'exchange))
      (dolist (x exchanges)
        (magit-insert-section (rabbitmq-exchange (cons (alist-get 'vhost x)
                                                       (alist-get 'name x)))
          (magit-insert-heading (rabbitmq--exchange-line x))))
      (insert "\n"))))

(defun rabbitmq--insert-exchanges (exchanges)
  "Insert exchange sections for EXCHANGES, honoring the name filter."
  (let* ((shown (sort (cl-remove-if-not
                       (lambda (x) (rabbitmq--match-p (alist-get 'name x)))
                       exchanges)
                      (lambda (a b) (string< (alist-get 'name a)
                                             (alist-get 'name b)))))
         (user (cl-remove-if #'rabbitmq--system-exchange-p shown))
         (system (cl-remove-if-not #'rabbitmq--system-exchange-p shown)))
    (if rabbitmq-hide-system-exchanges
        (progn (rabbitmq--insert-exchange-list "Exchanges" user)
               (rabbitmq--insert-exchange-list "Built-in exchanges" system t))
      (rabbitmq--insert-exchange-list "Exchanges" shown))))

(defun rabbitmq--connection-line (c)
  "Return the one-line summary of connection C."
  (let ((state (alist-get 'state c)))
    (concat "  " (rabbitmq--icon 'connection)
            (propertize (rabbitmq--pad (alist-get 'name c) 44) 'face 'rabbitmq-name)
            " " (propertize (rabbitmq--pad (or state "-") 9)
                            'face (rabbitmq--state-face state))
            " " (rabbitmq--pad (or (alist-get 'user c) "-") 12)
            " " (rabbitmq--pad (format "%s ch" (or (alist-get 'channels c) 0)) 6 t)
            " " (rabbitmq--label (alist-get 'vhost c)))))

(defun rabbitmq--insert-connections (connections)
  "Insert the section listing CONNECTIONS, collapsed by default."
  (let ((shown (cl-remove-if-not (lambda (c) (rabbitmq--match-p
                                              (alist-get 'name c)))
                                 connections)))
    (magit-insert-section (rabbitmq-connections nil t)
      (magit-insert-heading
        (rabbitmq--heading "Connections" (length shown) 'connection))
      (dolist (c shown)
        (magit-insert-section (rabbitmq-connection (alist-get 'name c))
          (magit-insert-heading (rabbitmq--connection-line c))))
      (insert "\n"))))

(defun rabbitmq--insert-status (profile data)
  "Draw the full status buffer for PROFILE from DATA."
  (magit-insert-section (rabbitmq-status)
    (rabbitmq--insert-overview profile data rabbitmq--vhost-filter)
    (rabbitmq--insert-nodes (plist-get data :nodes))
    (rabbitmq--insert-queues (plist-get data :queues))
    (rabbitmq--insert-exchanges (plist-get data :exchanges))
    (rabbitmq--insert-connections
     (let ((v rabbitmq--vhost-filter))
       (if v
           (cl-remove-if-not (lambda (c) (equal (alist-get 'vhost c) v))
                             (plist-get data :connections))
         (plist-get data :connections))))))

(define-derived-mode rabbitmq-status-mode rabbitmq-mode "RabbitMQ"
  "Major mode for the rabbitmq.el status buffer.")

(defun rabbitmq--status-refresh ()
  "Refetch and redraw the status buffer."
  (let ((profile rabbitmq--profile) (vhost rabbitmq--vhost-filter))
    (rabbitmq--redraw
     (lambda () (rabbitmq--fetch-status profile vhost))
     (lambda (data) (rabbitmq--insert-status profile data)))))

;;;; Entry point

;;;###autoload
(defun rabbitmq (&optional profile)
  "Open the status buffer for PROFILE, asking when several are configured.
PROFILE is a profile name or a (NAME . PLIST) cell."
  (interactive)
  (let* ((profile (cond ((stringp profile) (rabbitmq-api-profile profile))
                        (profile profile)
                        (t (rabbitmq--read-profile))))
         (buffer (rabbitmq--make-buffer
                  (format "*rabbitmq: %s*" (car profile))
                  'rabbitmq-status-mode profile #'rabbitmq--status-refresh)))
    (with-current-buffer buffer
      (when-let ((v (rabbitmq-api--prop profile :vhost)))
        (unless rabbitmq--vhost-filter (setq rabbitmq--vhost-filter v)))
      (condition-case err
          (rabbitmq-refresh)
        (rabbitmq-api-error
         (message "RabbitMQ: %s" (cadr err)))))
    (rabbitmq--display buffer)))

;;;; Status buffer commands

(defun rabbitmq--require-status ()
  "Signal a `user-error' unless the current buffer is a status buffer."
  (unless (derived-mode-p 'rabbitmq-status-mode)
    (user-error "This command works in the status buffer only")))

(defun rabbitmq-filter (regexp)
  "Show only objects whose name matches REGEXP; empty input clears it."
  (interactive
   (progn (rabbitmq--require-status)
          (list (read-regexp "Filter names (empty clears): "
                             nil nil))))
  (rabbitmq--require-status)
  (setq rabbitmq--name-filter (and (not (string-empty-p regexp)) regexp))
  (rabbitmq-refresh))

(defun rabbitmq-sort (order)
  "Sort queues by ORDER, one of `rabbitmq--queue-sorts'."
  (interactive
   (progn (rabbitmq--require-status)
          (list (intern (completing-read
                         "Sort queues by: "
                         (mapcar #'symbol-name rabbitmq--queue-sorts)
                         nil t)))))
  (rabbitmq--require-status)
  (setq rabbitmq--queue-sort order)
  (rabbitmq-refresh))

(defun rabbitmq-set-vhost ()
  "Restrict the status buffer to one vhost, or choose all."
  (interactive)
  (rabbitmq--require-status)
  (let* ((names (mapcar (lambda (v) (alist-get 'name v))
                        (rabbitmq-api-vhosts rabbitmq--profile)))
         (choice (completing-read "Vhost: " (cons "(all)" names) nil t)))
    (setq rabbitmq--vhost-filter (and (not (equal choice "(all)")) choice))
    (rabbitmq-refresh)))

(defun rabbitmq-switch-profile ()
  "Open the status buffer of another broker profile."
  (interactive)
  (rabbitmq (rabbitmq--read-profile)))

;;;; Menus

(transient-define-prefix rabbitmq-create-dispatch ()
  "Create RabbitMQ objects."
  [["Messaging"
    ("q" "Queue" rabbitmq-create-queue)
    ("e" "Exchange" rabbitmq-create-exchange)
    ("b" "Binding" rabbitmq-create-binding)]
   ["Administration"
    ("p" "Policy" rabbitmq-create-policy)
    ("u" "User" rabbitmq-create-user)
    ("g" "Grant permissions (user at point)" rabbitmq-grant-permissions)]])

;;;###autoload (autoload 'rabbitmq-views-dispatch "rabbitmq" nil t)
(transient-define-prefix rabbitmq-views-dispatch ()
  "Switch between the views of the current broker."
  ["Views"
   ("s" "Status" (lambda () (interactive) (rabbitmq rabbitmq--profile)))
   ("p" "Policies" rabbitmq-policies)
   ("u" "Users and permissions" rabbitmq-users)
   ("l" "Shovels and federation" rabbitmq-links)])

;;;###autoload (autoload 'rabbitmq-dispatch "rabbitmq" nil t)
(transient-define-prefix rabbitmq-dispatch ()
  "Command menu for rabbitmq.el buffers."
  [["Inspect"
    ("RET" "Visit" rabbitmq-visit)
    ("m" "Peek messages" rabbitmq-queue-peek)
    ("g" "Refresh" rabbitmq-refresh)
    ("G" "Auto refresh" rabbitmq-auto-refresh-mode)]
   ["Change"
    ("P" "Publish message" rabbitmq-publish)
    ("c" "Create..." rabbitmq-create-dispatch)
    ("e" "Edit policy / user / permissions" rabbitmq-edit)
    ("X" "Purge queue" rabbitmq-purge)
    ("k" "Delete / revoke / close" rabbitmq-delete)]
   ["Users and links"
    ("W" "Set user password" rabbitmq-user-set-password)
    ("R" "Restart shovel" rabbitmq-restart-shovel)]
   ["View"
    ("v" "Other views..." rabbitmq-views-dispatch)
    ("/" "Filter by name" rabbitmq-filter)
    ("s" "Sort queues" rabbitmq-sort)
    ("V" "Vhost" rabbitmq-set-vhost)
    ("C" "Switch broker" rabbitmq-switch-profile)]])

(provide 'rabbitmq)

;; Evil users get their key bindings without extra configuration.
(with-eval-after-load 'evil
  (when rabbitmq-evil-auto-setup
    (require 'rabbitmq-evil)))

;;; rabbitmq.el ends here
