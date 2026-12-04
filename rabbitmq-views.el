;;; rabbitmq-views.el --- Detail views and actions for rabbitmq.el  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (magit-section "4.0"))
;; Keywords: tools comm
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of rabbitmq.el.

;;; Commentary:

;; Queue and exchange detail buffers, message peeking, the publish
;; compose buffer, and the commands that create, delete, purge and bind.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'magit-section)
(require 'rabbitmq-api)
(require 'rabbitmq-ui)

(defvar rabbitmq--vhost-filter)

(declare-function rabbitmq--delete-policy "rabbitmq-admin")
(declare-function rabbitmq--delete-user "rabbitmq-admin")
(declare-function rabbitmq--revoke-permissions "rabbitmq-admin")

(define-derived-mode rabbitmq-queue-mode rabbitmq-mode "RabbitMQ:Queue"
  "Major mode for a single queue's detail buffer.")

(define-derived-mode rabbitmq-exchange-mode rabbitmq-mode "RabbitMQ:Exchange"
  "Major mode for a single exchange's detail buffer.")

(define-derived-mode rabbitmq-messages-mode rabbitmq-mode "RabbitMQ:Messages"
  "Major mode for peeked messages of a queue.")

;;;; Shared rendering

(defun rabbitmq--exchange-display (name)
  "Display name for exchange NAME, which is empty for the default exchange."
  (if (string-empty-p name) "(AMQP default)" name))

(defun rabbitmq--flags (obj)
  "Describe durable, auto-delete, exclusive and internal flags of OBJ."
  (let ((flags (delq nil
                     (list (and (alist-get 'durable obj) "durable")
                           (and (alist-get 'auto_delete obj) "auto-delete")
                           (and (alist-get 'exclusive obj) "exclusive")
                           (and (alist-get 'internal obj) "internal")))))
    (if flags (string-join flags ", ") "-")))

(defun rabbitmq--binding-ident (b)
  "Return the identity list of binding B used as a section value."
  (list (alist-get 'vhost b)
        (alist-get 'source b)
        (intern (or (alist-get 'destination_type b) "queue"))
        (alist-get 'destination b)
        (alist-get 'properties_key b)))

(defun rabbitmq--binding-line (b)
  "Return the one-line description of binding B."
  (let ((args (alist-get 'arguments b)))
    (concat (propertize (rabbitmq--exchange-display (alist-get 'source b))
                        'face 'rabbitmq-name)
            " → "
            (rabbitmq--label (format "%s " (or (alist-get 'destination_type b)
                                                "queue")))
            (propertize (alist-get 'destination b) 'face 'rabbitmq-name)
            (rabbitmq--label "   key: ")
            (let ((key (alist-get 'routing_key b)))
              (if (string-empty-p (or key "")) "(none)" key))
            (if args (rabbitmq--label (format "   args: %s"
                                              (rabbitmq--format-args args)))
              ""))))

(defun rabbitmq--insert-bindings (title bindings)
  "Insert a collapsible section TITLE listing BINDINGS."
  (magit-insert-section (rabbitmq-bindings title)
    (magit-insert-heading (rabbitmq--heading title (length bindings) 'binding))
    (dolist (b bindings)
      (if (string-empty-p (alist-get 'source b))
          (insert "  " (rabbitmq--icon 'binding) (rabbitmq--binding-line b)
                  (rabbitmq--label "  (implicit)") "\n")
        (magit-insert-section (rabbitmq-binding (rabbitmq--binding-ident b))
          (magit-insert-heading "  " (rabbitmq--icon 'binding)
                                (rabbitmq--binding-line b)))))
    (insert "\n")))

;;;; Queue view

(defun rabbitmq--fetch-queue (profile ident)
  "Fetch the queue IDENT = (VHOST . NAME) and its bindings from PROFILE."
  (list :queue (rabbitmq-api-queue profile (car ident) (cdr ident) t)
        :bindings (rabbitmq-api-queue-bindings profile (car ident) (cdr ident))))

(defun rabbitmq--insert-queue-view (ident data)
  "Draw the queue IDENT using DATA from `rabbitmq--fetch-queue'."
  (let* ((q (plist-get data :queue))
         (ready (alist-get 'messages_ready q))
         (unacked (alist-get 'messages_unacknowledged q))
         (consumers (alist-get 'consumers q))
         (state (alist-get 'state q))
         (details (alist-get 'consumer_details q)))
    (magit-insert-section (rabbitmq-queue ident)
      (magit-insert-heading
        (rabbitmq--queue-icon (alist-get 'type q))
        (propertize "Queue " 'face 'magit-section-heading)
        (propertize (cdr ident) 'face 'rabbitmq-name)
        (rabbitmq--label (format "   vhost %s" (car ident))))
      (rabbitmq--kv "State" (or state "-") (rabbitmq--state-face state))
      (rabbitmq--kv "Type" (or (alist-get 'type q) "classic")
                    (rabbitmq--queue-type-face (alist-get 'type q)))
      (rabbitmq--kv "Node" (or (alist-get 'node q) "-"))
      (rabbitmq--kv "Flags" (rabbitmq--flags q))
      (rabbitmq--kv "Policy" (or (alist-get 'policy q) "-"))
      (rabbitmq--kv "Messages"
                    (format "%s ready, %s unacked, %s total"
                            (rabbitmq--count-str ready)
                            (rabbitmq--count-str unacked)
                            (rabbitmq--count-str (alist-get 'messages q))))
      (if (and (eql consumers 0) (numberp ready) (> ready 0))
          (rabbitmq--kv "Consumers" "0 (backlog without consumers)"
                        'rabbitmq-warn)
        (rabbitmq--kv "Consumers" (rabbitmq--count consumers)))
      (rabbitmq--kv "Memory" (rabbitmq--bytes (alist-get 'memory q)))
      (rabbitmq--kv "Rates"
                    (format "in %s   out %s   ack %s"
                            (rabbitmq--rate (rabbitmq--get q 'message_stats
                                                           'publish_details 'rate))
                            (rabbitmq--rate (rabbitmq--get q 'message_stats
                                                           'deliver_get_details 'rate))
                            (rabbitmq--rate (rabbitmq--get q 'message_stats
                                                           'ack_details 'rate))))
      (rabbitmq--spark-kv "Ready depth"
                          (rabbitmq--gauge-series
                           (alist-get 'messages_ready_details q))
                          #'rabbitmq--count)
      (rabbitmq--spark-kv "Unacked depth"
                          (rabbitmq--gauge-series
                           (alist-get 'messages_unacknowledged_details q))
                          #'rabbitmq--count)
      (when (alist-get 'leader q)
        (rabbitmq--kv "Leader" (alist-get 'leader q))
        (rabbitmq--kv "Members" (string-join (alist-get 'members q) ", ")))
      (rabbitmq--kv "Arguments"
                    (rabbitmq--format-args (alist-get 'arguments q)))
      (insert "\n")
      (rabbitmq--insert-bindings "Bindings" (plist-get data :bindings))
      (magit-insert-section (rabbitmq-consumers)
        (magit-insert-heading
          (rabbitmq--heading "Consumers" (length details) 'consumer))
        (dolist (c details)
          (insert "  " (rabbitmq--icon 'consumer)
                  (propertize (or (alist-get 'consumer_tag c) "?")
                              'face 'rabbitmq-name)
                  (rabbitmq--label "   channel ")
                  (or (rabbitmq--get c 'channel_details 'name) "-")
                  (rabbitmq--label "   prefetch ")
                  (format "%s" (or (alist-get 'prefetch_count c) "-"))
                  (if (alist-get 'ack_required c) "" (rabbitmq--label "   no-ack"))
                  "\n"))
        (insert "\n")))))

;;;###autoload
(defun rabbitmq-queue-view (ident &optional profile)
  "Show details of the queue IDENT, a cons (VHOST . NAME), on PROFILE."
  (let* ((profile (or profile rabbitmq--profile))
         (buffer (rabbitmq--make-buffer
                  (format "*rabbitmq-queue: %s %s %s*"
                          (car profile) (car ident) (cdr ident))
                  'rabbitmq-queue-mode profile
                  (lambda ()
                    (rabbitmq--redraw
                     (lambda () (rabbitmq--fetch-queue profile ident))
                     (lambda (data) (rabbitmq--insert-queue-view ident data)))))))
    (with-current-buffer buffer (rabbitmq-refresh))
    (rabbitmq--display buffer)))

;;;; Exchange view

(defun rabbitmq--fetch-exchange (profile ident)
  "Fetch the exchange IDENT = (VHOST . NAME) and its bindings."
  (let ((vhost (car ident)) (name (cdr ident)))
    (list :exchange (rabbitmq-api-exchange profile vhost name)
          :incoming (rabbitmq-api-exchange-bindings profile vhost name
                                                    'destination)
          :outgoing (rabbitmq-api-exchange-bindings profile vhost name
                                                    'source))))

(defun rabbitmq--insert-exchange-view (ident data)
  "Draw the exchange IDENT using DATA from `rabbitmq--fetch-exchange'."
  (let ((x (plist-get data :exchange)))
    (magit-insert-section (rabbitmq-exchange ident)
      (magit-insert-heading
        (rabbitmq--exchange-icon (alist-get 'type x) (cdr ident))
        (propertize "Exchange " 'face 'magit-section-heading)
        (propertize (rabbitmq--exchange-display (cdr ident))
                    'face 'rabbitmq-name)
        (rabbitmq--label (format "   vhost %s" (car ident))))
      (rabbitmq--kv "Type" (or (alist-get 'type x) "-")
                    (rabbitmq--exchange-type-face (alist-get 'type x)))
      (rabbitmq--kv "Flags" (rabbitmq--flags x))
      (rabbitmq--kv "Policy" (or (alist-get 'policy x) "-"))
      (rabbitmq--kv "Rates"
                    (format "in %s   out %s"
                            (rabbitmq--rate (rabbitmq--get x 'message_stats
                                                           'publish_in_details 'rate))
                            (rabbitmq--rate (rabbitmq--get x 'message_stats
                                                           'publish_out_details 'rate))))
      (rabbitmq--kv "Arguments"
                    (rabbitmq--format-args (alist-get 'arguments x)))
      (insert "\n")
      (rabbitmq--insert-bindings "Incoming bindings" (plist-get data :incoming))
      (rabbitmq--insert-bindings "Outgoing bindings" (plist-get data :outgoing)))))

;;;###autoload
(defun rabbitmq-exchange-view (ident &optional profile)
  "Show details of the exchange IDENT, a cons (VHOST . NAME), on PROFILE."
  (let* ((profile (or profile rabbitmq--profile))
         (buffer (rabbitmq--make-buffer
                  (format "*rabbitmq-exchange: %s %s %s*"
                          (car profile) (car ident)
                          (rabbitmq--exchange-display (cdr ident)))
                  'rabbitmq-exchange-mode profile
                  (lambda ()
                    (rabbitmq--redraw
                     (lambda () (rabbitmq--fetch-exchange profile ident))
                     (lambda (data) (rabbitmq--insert-exchange-view ident data)))))))
    (with-current-buffer buffer (rabbitmq-refresh))
    (rabbitmq--display buffer)))

;;;; Peeking at messages

(defun rabbitmq--pretty-json (string)
  "Return STRING pretty-printed if it is a JSON object or array, else nil."
  (when (string-match-p "\\`[ \t\n]*[{[]" string)
    (condition-case nil
        (with-temp-buffer
          (insert string)
          (json-pretty-print-buffer)
          (string-trim-right (buffer-string)))
      (error nil))))

(defun rabbitmq--insert-message (index msg)
  "Insert message MSG, the INDEX-th one, as a section."
  (let* ((props (alist-get 'properties msg))
         (encoding (alist-get 'payload_encoding msg))
         (payload (or (alist-get 'payload msg) "")))
    (magit-insert-section (rabbitmq-message index)
      (magit-insert-heading
        (rabbitmq--icon 'message)
        (propertize (format "#%d" (1+ index)) 'face 'magit-section-heading)
        "  "
        (rabbitmq--label "exchange ")
        (rabbitmq--exchange-display (or (alist-get 'exchange msg) ""))
        (rabbitmq--label "  key ")
        (or (alist-get 'routing_key msg) "")
        (rabbitmq--label "  size ")
        (rabbitmq--bytes (alist-get 'payload_bytes msg))
        (if (alist-get 'redelivered msg)
            (propertize "  redelivered" 'face 'rabbitmq-warn)
          ""))
      (dolist (p props)
        (when (cdr p)
          (rabbitmq--kv (symbol-name (car p))
                        (if (consp (cdr p))
                            (rabbitmq--format-args (cdr p))
                          (cdr p)))))
      (insert "\n")
      (insert (if (equal encoding "base64")
                  (concat (rabbitmq--label "(binary payload, base64)\n") payload)
                (let ((pretty (rabbitmq--pretty-json payload)))
                  (if pretty (rabbitmq--fontify-json pretty) payload)))
              "\n\n"))))

(defun rabbitmq--insert-messages (ident messages)
  "Draw MESSAGES peeked from the queue IDENT."
  (magit-insert-section (rabbitmq-queue ident)
    (magit-insert-heading
      (rabbitmq--icon 'queue)
      (propertize "Messages in " 'face 'magit-section-heading)
      (propertize (cdr ident) 'face 'rabbitmq-name)
      (rabbitmq--label (format "   %d shown, not consumed" (length messages))))
    (if (null messages)
        (insert "  (queue is empty)\n")
      (let ((i 0))
        (dolist (m messages)
          (rabbitmq--insert-message i m)
          (cl-incf i))))))

;;;###autoload
(defun rabbitmq-queue-peek (&optional count)
  "Show up to COUNT messages of the queue at point without consuming them.
COUNT defaults to `rabbitmq-peek-count'; a numeric prefix overrides it.
The management API requeues the messages, so they are flagged as
redelivered afterwards."
  (interactive "P")
  (let* ((ident (rabbitmq--require-thing 'rabbitmq-queue "queue"))
         (profile rabbitmq--profile)
         (n (if count (prefix-numeric-value count) rabbitmq-peek-count))
         (buffer (rabbitmq--make-buffer
                  (format "*rabbitmq-messages: %s %s %s*"
                          (car profile) (car ident) (cdr ident))
                  'rabbitmq-messages-mode profile
                  (lambda ()
                    (rabbitmq--redraw
                     (lambda () (rabbitmq-api-peek profile (car ident)
                                                   (cdr ident) n))
                     (lambda (msgs) (rabbitmq--insert-messages ident msgs)))))))
    (with-current-buffer buffer (rabbitmq-refresh))
    (rabbitmq--display buffer)))

;;;; Publishing

(defconst rabbitmq--compose-separator "--- message body below ---"
  "Line separating headers from the payload in the compose buffer.")

(defvar-local rabbitmq--compose-profile nil)
(defvar-local rabbitmq--compose-vhost nil)

(defvar-keymap rabbitmq-compose-mode-map
  "C-c C-c" #'rabbitmq-compose-send
  "C-c C-k" #'rabbitmq-compose-cancel)

(define-derived-mode rabbitmq-compose-mode text-mode "RabbitMQ:Compose"
  "Major mode for composing a message to publish.

\\{rabbitmq-compose-mode-map}")

(defconst rabbitmq--compose-property-fields
  '(("content-type" . content_type) ("content-encoding" . content_encoding)
    ("delivery-mode" . delivery_mode) ("priority" . priority)
    ("correlation-id" . correlation_id) ("message-id" . message_id)
    ("reply-to" . reply_to) ("expiration" . expiration) ("type" . type)
    ("app-id" . app_id))
  "Compose header names and the AMQP property each one sets.")

(defun rabbitmq--compose-parse (text)
  "Parse compose buffer TEXT into a plist.
Keys: :exchange, :routing-key, :properties (alist) and :payload."
  (unless (string-match (concat "^" (regexp-quote rabbitmq--compose-separator)
                                "\n?")
                        text)
    (user-error "Separator line `%s' is missing" rabbitmq--compose-separator))
  (let ((head (substring text 0 (match-beginning 0)))
        (body (string-remove-suffix "\n" (substring text (match-end 0))))
        exchange key props headers)
    (dolist (line (split-string head "\n" t))
      (when (string-match "\\`\\([^:]+\\):[ \t]*\\(.*?\\)[ \t]*\\'" line)
        (let ((name (downcase (string-trim (match-string 1 line))))
              (value (match-string 2 line)))
          (unless (string-empty-p value)
            (cond
             ((equal name "exchange") (setq exchange value))
             ((equal name "routing-key") (setq key value))
             ((string-prefix-p "header-" name)
              (push (cons (intern (substring name 7)) value) headers))
             ((assoc name rabbitmq--compose-property-fields)
              (let ((prop (cdr (assoc name rabbitmq--compose-property-fields))))
                (push (cons prop (if (memq prop '(delivery_mode priority))
                                     (string-to-number value)
                                   value))
                      props))))))))
    (when headers
      (push (cons 'headers (nreverse headers)) props))
    (list :exchange (or exchange "") :routing-key (or key "")
          :properties (nreverse props) :payload body)))

;;;###autoload
(defun rabbitmq-publish ()
  "Compose and publish a message to the queue or exchange at point.
On a queue the message goes through the default exchange with the
queue name as routing key.  Finish with \\<rabbitmq-compose-mode-map>\
\\[rabbitmq-compose-send], abort with \\[rabbitmq-compose-cancel]."
  (interactive)
  (let* ((thing (or (rabbitmq--thing-at-point)
                    (user-error "Put point on a queue or exchange")))
         (value (cdr thing))
         (profile rabbitmq--profile)
         (vhost (and (consp value) (stringp (car value)) (car value)))
         exchange key)
    (pcase (car thing)
      ('rabbitmq-queue (setq exchange "" key (cdr value)))
      ('rabbitmq-exchange (setq exchange (cdr value) key ""))
      (_ (user-error "Put point on a queue or exchange")))
    (let ((buffer (get-buffer-create
                   (format "*rabbitmq-publish: %s %s*" (car profile) vhost))))
      (with-current-buffer buffer
        (erase-buffer)
        (rabbitmq-compose-mode)
        (setq rabbitmq--compose-profile profile
              rabbitmq--compose-vhost vhost)
        (insert "Exchange: " exchange "\n"
                "Routing-Key: " key "\n"
                "Content-Type: application/json\n"
                "Delivery-Mode: 2\n"
                rabbitmq--compose-separator "\n")
        (setq header-line-format
              (format " Publish to vhost %s   C-c C-c send   C-c C-k cancel"
                      vhost)))
      (pop-to-buffer buffer)
      (goto-char (point-max)))))

(defun rabbitmq-compose-send ()
  "Publish the message in the compose buffer."
  (interactive)
  (let* ((msg (rabbitmq--compose-parse (buffer-string)))
         (exchange (plist-get msg :exchange))
         (routed (condition-case err
                     (rabbitmq-api-publish
                      rabbitmq--compose-profile rabbitmq--compose-vhost
                      exchange (plist-get msg :routing-key)
                      (plist-get msg :payload) (plist-get msg :properties))
                   (rabbitmq-api-error
                    (user-error "Publish failed: %s" (cadr err))))))
    (if routed
        (message "Published to %s and routed to at least one queue"
                 (rabbitmq--exchange-display exchange))
      (message "Published, but NOT routed to any queue: no matching binding"))
    (quit-window t)))

(defun rabbitmq-compose-cancel ()
  "Discard the compose buffer."
  (interactive)
  (quit-window t))

;;;; Visiting

(defun rabbitmq--visit-binding (ident)
  "Open the other end of the binding IDENT.
IDENT is (VHOST SOURCE DEST-TYPE DEST PROPERTIES-KEY)."
  (pcase-let ((`(,vhost ,source ,dest-type ,dest ,_) ident))
    (if (and (eq (oref magit-root-section type) 'rabbitmq-exchange)
             (equal (oref magit-root-section value) (cons vhost source)))
        (if (eq dest-type 'queue)
            (rabbitmq-queue-view (cons vhost dest))
          (rabbitmq-exchange-view (cons vhost dest)))
      (rabbitmq-exchange-view (cons vhost source)))))

(defun rabbitmq-visit ()
  "Visit the object at point, or toggle the section if there is none."
  (interactive)
  (pcase (rabbitmq--thing-at-point)
    (`(rabbitmq-queue . ,ident) (rabbitmq-queue-view ident))
    (`(rabbitmq-exchange . ,ident) (rabbitmq-exchange-view ident))
    (`(rabbitmq-binding . ,ident) (rabbitmq--visit-binding ident))
    (_ (when-let ((s (magit-current-section)))
         (magit-section-toggle s)))))

;;;; Destructive commands

(defun rabbitmq--queue-depth-text (profile ident)
  "Return \"N messages\" for queue IDENT on PROFILE, or nil if unknown."
  (condition-case nil
      (let ((n (alist-get 'messages (rabbitmq-api-queue profile (car ident)
                                                        (cdr ident)))))
        (and n (format "%s messages" n)))
    (rabbitmq-api-error nil)))

(defun rabbitmq--after-change ()
  "Refresh after a mutation, leaving a detail buffer whose object is gone."
  (rabbitmq-refresh))

;;;###autoload
(defun rabbitmq-purge ()
  "Remove all ready messages from the queue at point."
  (interactive)
  (let* ((ident (rabbitmq--require-thing 'rabbitmq-queue "queue"))
         (profile rabbitmq--profile))
    (when (rabbitmq--confirm "Purge" "queue" (cdr ident)
                             (rabbitmq--queue-depth-text profile ident))
      (rabbitmq-api-purge-queue profile (car ident) (cdr ident))
      (message "Purged queue %s" (cdr ident))
      (rabbitmq--after-change))))

(defun rabbitmq--delete-queue (profile ident)
  "Delete queue IDENT on PROFILE after confirmation."
  (when (rabbitmq--confirm "Delete" "queue" (cdr ident)
                           (rabbitmq--queue-depth-text profile ident))
    (rabbitmq-api-delete-queue profile (car ident) (cdr ident))
    (message "Deleted queue %s" (cdr ident))
    (if (derived-mode-p 'rabbitmq-queue-mode 'rabbitmq-messages-mode)
        (quit-window t)
      (rabbitmq--after-change))))

(defun rabbitmq--delete-exchange (profile ident)
  "Delete exchange IDENT on PROFILE after confirmation."
  (let ((name (cdr ident)))
    (when (or (string-empty-p name) (string-prefix-p "amq." name))
      (user-error "Built-in exchange %s cannot be deleted"
                  (rabbitmq--exchange-display name)))
    (when (rabbitmq--confirm "Delete" "exchange" name)
      (rabbitmq-api-delete-exchange profile (car ident) name)
      (message "Deleted exchange %s" name)
      (if (derived-mode-p 'rabbitmq-exchange-mode)
          (quit-window t)
        (rabbitmq--after-change)))))

(defun rabbitmq--delete-binding (profile ident)
  "Remove binding IDENT on PROFILE after confirmation."
  (pcase-let ((`(,vhost ,source ,dest-type ,dest ,props-key) ident))
    (when (rabbitmq--confirm "Remove" "binding"
                             (format "%s → %s" source dest))
      (rabbitmq-api-unbind profile vhost source dest-type dest props-key)
      (message "Removed binding %s → %s" source dest)
      (rabbitmq--after-change))))

(defun rabbitmq--close-connection (profile name)
  "Forcefully close connection NAME on PROFILE after confirmation."
  (when (rabbitmq--confirm "Close" "connection" name)
    (rabbitmq-api-close-connection profile name)
    (message "Closed connection %s" name)
    (rabbitmq--after-change)))

;;;###autoload
(defun rabbitmq-delete ()
  "Delete the object at point.
Works on queues, exchanges, bindings, policies and users; on a
connection it closes it, and on a permission it revokes it."
  (interactive)
  (let ((thing (or (rabbitmq--thing-at-point)
                   (user-error "Nothing deletable at point")))
        (profile rabbitmq--profile))
    (condition-case err
        (pcase (car thing)
          ('rabbitmq-queue (rabbitmq--delete-queue profile (cdr thing)))
          ('rabbitmq-exchange (rabbitmq--delete-exchange profile (cdr thing)))
          ('rabbitmq-binding (rabbitmq--delete-binding profile (cdr thing)))
          ('rabbitmq-connection (rabbitmq--close-connection profile (cdr thing)))
          ('rabbitmq-policy (rabbitmq--delete-policy profile (cdr thing)))
          ('rabbitmq-user (rabbitmq--delete-user profile (cdr thing)))
          ('rabbitmq-permission (rabbitmq--revoke-permissions profile (cdr thing)))
          (_ (user-error "Shovels and federation links are managed elsewhere")))
      (rabbitmq-api-error (user-error "Failed: %s" (cadr err))))))

;;;; Creating

(defun rabbitmq--current-vhost ()
  "Return a sensible default vhost for the command at point."
  (let ((v (cdr (rabbitmq--thing-at-point))))
    (cond ((and (consp v) (stringp (car v))) (car v))
          ((bound-and-true-p rabbitmq--vhost-filter) rabbitmq--vhost-filter)
          (t "/"))))

(defun rabbitmq--names (profile vhost kind)
  "Return names of KIND (`queues' or `exchanges') in VHOST on PROFILE."
  (delq nil
        (mapcar (lambda (o)
                  (let ((n (alist-get 'name o)))
                    (and (stringp n) (not (string-empty-p n)) n)))
                (if (eq kind 'queues)
                    (rabbitmq-api-queues profile vhost)
                  (rabbitmq-api-exchanges profile vhost)))))

;;;###autoload
(defun rabbitmq-create-queue ()
  "Declare a new queue."
  (interactive)
  (let* ((profile rabbitmq--profile)
         (vhost (read-string "Vhost: " (rabbitmq--current-vhost)))
         (name (read-string "Queue name: "))
         (type (completing-read "Queue type: "
                                '("classic" "quorum" "stream") nil t nil nil
                                "quorum"))
         (durable (or (equal type "quorum") (equal type "stream")
                      (y-or-n-p "Durable? "))))
    (when (string-empty-p name) (user-error "A queue needs a name"))
    (condition-case err
        (progn (rabbitmq-api-create-queue profile vhost name type durable)
               (message "Created %s queue %s" type name)
               (rabbitmq-refresh))
      (rabbitmq-api-error (user-error "Failed: %s" (cadr err))))))

;;;###autoload
(defun rabbitmq-create-exchange ()
  "Declare a new exchange."
  (interactive)
  (let* ((profile rabbitmq--profile)
         (vhost (read-string "Vhost: " (rabbitmq--current-vhost)))
         (name (read-string "Exchange name: "))
         (type (completing-read "Exchange type: "
                                '("direct" "topic" "fanout" "headers")
                                nil nil nil nil "topic"))
         (durable (y-or-n-p "Durable? ")))
    (when (string-empty-p name) (user-error "An exchange needs a name"))
    (condition-case err
        (progn (rabbitmq-api-create-exchange profile vhost name type durable)
               (message "Created %s exchange %s" type name)
               (rabbitmq-refresh))
      (rabbitmq-api-error (user-error "Failed: %s" (cadr err))))))

;;;###autoload
(defun rabbitmq-create-binding ()
  "Bind an exchange to a queue.
With point on a queue, ask for the source exchange; with point on an
exchange, ask for the destination queue."
  (interactive)
  (let* ((profile rabbitmq--profile)
         (thing (or (rabbitmq--thing-at-point)
                    (user-error "Put point on a queue or exchange")))
         (value (cdr thing))
         (vhost (car-safe value))
         source dest)
    (condition-case err
        (progn
          (pcase (car thing)
            ('rabbitmq-queue
             (setq dest (cdr value)
                   source (completing-read "Bind from exchange: "
                                           (rabbitmq--names profile vhost
                                                            'exchanges)
                                           nil t)))
            ('rabbitmq-exchange
             (setq source (cdr value)
                   dest (completing-read "Bind to queue: "
                                         (rabbitmq--names profile vhost 'queues)
                                         nil t)))
            (_ (user-error "Put point on a queue or exchange")))
          (let ((key (read-string "Routing key: ")))
            (rabbitmq-api-bind profile vhost source 'queue dest key)
            (message "Bound %s → %s with key `%s'" source dest key)
            (rabbitmq-refresh)))
      (rabbitmq-api-error (user-error "Failed: %s" (cadr err))))))

(provide 'rabbitmq-views)
;;; rabbitmq-views.el ends here
