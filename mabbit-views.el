;;; mabbit-views.el --- Detail views and actions for mabbit.el  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (magit-section "4.0"))
;; Keywords: tools comm
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of mabbit.el.

;;; Commentary:

;; Queue and exchange detail buffers, message peeking, the publish
;; compose buffer, and the commands that create, delete, purge and bind.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'magit-section)
(require 'mabbit-api)
(require 'mabbit-ui)

(defvar mabbit--vhost-filter)

(declare-function mabbit--delete-policy "mabbit-admin")
(declare-function mabbit--delete-user "mabbit-admin")
(declare-function mabbit--revoke-permissions "mabbit-admin")

(define-derived-mode mabbit-queue-mode mabbit-mode "RabbitMQ:Queue"
  "Major mode for a single queue's detail buffer.")

(define-derived-mode mabbit-exchange-mode mabbit-mode "RabbitMQ:Exchange"
  "Major mode for a single exchange's detail buffer.")

(define-derived-mode mabbit-messages-mode mabbit-mode "RabbitMQ:Messages"
  "Major mode for peeked messages of a queue.")

;;;; Shared rendering

(defun mabbit--exchange-display (name)
  "Display name for exchange NAME, which is empty for the default exchange."
  (if (string-empty-p name) "(AMQP default)" name))

(defun mabbit--flags (obj)
  "Describe durable, auto-delete, exclusive and internal flags of OBJ."
  (let ((flags (delq nil
                     (list (and (alist-get 'durable obj) "durable")
                           (and (alist-get 'auto_delete obj) "auto-delete")
                           (and (alist-get 'exclusive obj) "exclusive")
                           (and (alist-get 'internal obj) "internal")))))
    (if flags (string-join flags ", ") "-")))

(defun mabbit--binding-ident (b)
  "Return the identity list of binding B used as a section value."
  (list (alist-get 'vhost b)
        (alist-get 'source b)
        (intern (or (alist-get 'destination_type b) "queue"))
        (alist-get 'destination b)
        (alist-get 'properties_key b)))

(defun mabbit--binding-line (b)
  "Return the one-line description of binding B."
  (let ((args (alist-get 'arguments b)))
    (concat (propertize (mabbit--exchange-display (alist-get 'source b))
                        'face 'mabbit-name)
            " → "
            (mabbit--label (format "%s " (or (alist-get 'destination_type b)
                                               "queue")))
            (propertize (alist-get 'destination b) 'face 'mabbit-name)
            (mabbit--label "   key: ")
            (let ((key (alist-get 'routing_key b)))
              (if (string-empty-p (or key "")) "(none)" key))
            (if args (mabbit--label (format "   args: %s"
                                              (mabbit--format-args args)))
              ""))))

(defun mabbit--insert-bindings (title bindings)
  "Insert a collapsible section TITLE listing BINDINGS."
  (magit-insert-section (mabbit-bindings title)
    (magit-insert-heading (mabbit--heading title (length bindings) 'binding))
    (dolist (b bindings)
      (if (string-empty-p (alist-get 'source b))
          (insert "  " (mabbit--icon 'binding) (mabbit--binding-line b)
                  (mabbit--label "  (implicit)") "\n")
        (magit-insert-section (mabbit-binding (mabbit--binding-ident b))
          (magit-insert-heading "  " (mabbit--icon 'binding)
            (mabbit--binding-line b)))))
    (insert "\n")))

;;;; Queue view

(defun mabbit--fetch-queue (profile ident)
  "Fetch the queue IDENT = (VHOST . NAME) and its bindings from PROFILE."
  (list :queue (mabbit-api-queue profile (car ident) (cdr ident) t)
        :bindings (mabbit-api-queue-bindings profile (car ident) (cdr ident))))

(defun mabbit--insert-queue-view (ident data)
  "Draw the queue IDENT using DATA from `mabbit--fetch-queue'."
  (let* ((q (plist-get data :queue))
         (ready (alist-get 'messages_ready q))
         (unacked (alist-get 'messages_unacknowledged q))
         (consumers (alist-get 'consumers q))
         (state (alist-get 'state q))
         (details (alist-get 'consumer_details q)))
    (magit-insert-section (mabbit-queue ident)
      (magit-insert-heading
        (mabbit--queue-icon (alist-get 'type q))
        (propertize "Queue " 'face 'magit-section-heading)
        (propertize (cdr ident) 'face 'mabbit-name)
        (mabbit--label (format "   vhost %s" (car ident))))
      (mabbit--kv "State" (or state "-") (mabbit--state-face state))
      (mabbit--kv "Type" (or (alist-get 'type q) "classic")
                    (mabbit--queue-type-face (alist-get 'type q)))
      (mabbit--kv "Node" (or (alist-get 'node q) "-"))
      (mabbit--kv "Flags" (mabbit--flags q))
      (mabbit--kv "Policy" (or (alist-get 'policy q) "-"))
      (mabbit--kv "Messages"
                    (format "%s ready, %s unacked, %s total"
                            (mabbit--count-str ready)
                            (mabbit--count-str unacked)
                            (mabbit--count-str (alist-get 'messages q))))
      (if (and (eql consumers 0) (numberp ready) (> ready 0))
          (mabbit--kv "Consumers" "0 (backlog without consumers)"
                        'mabbit-warn)
        (mabbit--kv "Consumers" (mabbit--count consumers)))
      (mabbit--kv "Memory" (mabbit--bytes (alist-get 'memory q)))
      (mabbit--kv "Rates"
                    (format "in %s   out %s   ack %s"
                            (mabbit--rate (mabbit--get q 'message_stats
                                                           'publish_details 'rate))
                            (mabbit--rate (mabbit--get q 'message_stats
                                                           'deliver_get_details 'rate))
                            (mabbit--rate (mabbit--get q 'message_stats
                                                           'ack_details 'rate))))
      (mabbit--spark-kv "Ready depth"
                          (mabbit--gauge-series
                           (alist-get 'messages_ready_details q))
                          #'mabbit--count)
      (mabbit--spark-kv "Unacked depth"
                          (mabbit--gauge-series
                           (alist-get 'messages_unacknowledged_details q))
                          #'mabbit--count)
      (when (alist-get 'leader q)
        (mabbit--kv "Leader" (alist-get 'leader q))
        (mabbit--kv "Members" (string-join (alist-get 'members q) ", ")))
      (mabbit--kv "Arguments"
                    (mabbit--format-args (alist-get 'arguments q)))
      (insert "\n")
      (mabbit--insert-bindings "Bindings" (plist-get data :bindings))
      (magit-insert-section (mabbit-consumers)
        (magit-insert-heading
          (mabbit--heading "Consumers" (length details) 'consumer))
        (dolist (c details)
          (insert "  " (mabbit--icon 'consumer)
                  (propertize (or (alist-get 'consumer_tag c) "?")
                              'face 'mabbit-name)
                  (mabbit--label "   channel ")
                  (or (mabbit--get c 'channel_details 'name) "-")
                  (mabbit--label "   prefetch ")
                  (format "%s" (or (alist-get 'prefetch_count c) "-"))
                  (if (alist-get 'ack_required c) "" (mabbit--label "   no-ack"))
                  "\n"))
        (insert "\n")))))

;;;###autoload
(defun mabbit-queue-view (ident &optional profile)
  "Show details of the queue IDENT, a cons (VHOST . NAME), on PROFILE."
  (let* ((profile (or profile mabbit--profile))
         (buffer (mabbit--make-buffer
                  (format "*mabbit-queue: %s %s %s*"
                          (car profile) (car ident) (cdr ident))
                  'mabbit-queue-mode profile
                  (lambda ()
                    (mabbit--redraw
                     (lambda () (mabbit--fetch-queue profile ident))
                     (lambda (data) (mabbit--insert-queue-view ident data)))))))
    (with-current-buffer buffer (mabbit-refresh))
    (mabbit--display buffer)))

;;;; Exchange view

(defun mabbit--fetch-exchange (profile ident)
  "Fetch the exchange IDENT = (VHOST . NAME) and its bindings."
  (let ((vhost (car ident)) (name (cdr ident)))
    (list :exchange (mabbit-api-exchange profile vhost name)
          :incoming (mabbit-api-exchange-bindings profile vhost name
                                                    'destination)
          :outgoing (mabbit-api-exchange-bindings profile vhost name
                                                    'source))))

(defun mabbit--insert-exchange-view (ident data)
  "Draw the exchange IDENT using DATA from `mabbit--fetch-exchange'."
  (let ((x (plist-get data :exchange)))
    (magit-insert-section (mabbit-exchange ident)
      (magit-insert-heading
        (mabbit--exchange-icon (alist-get 'type x) (cdr ident))
        (propertize "Exchange " 'face 'magit-section-heading)
        (propertize (mabbit--exchange-display (cdr ident))
                    'face 'mabbit-name)
        (mabbit--label (format "   vhost %s" (car ident))))
      (mabbit--kv "Type" (or (alist-get 'type x) "-")
                    (mabbit--exchange-type-face (alist-get 'type x)))
      (mabbit--kv "Flags" (mabbit--flags x))
      (mabbit--kv "Policy" (or (alist-get 'policy x) "-"))
      (mabbit--kv "Rates"
                    (format "in %s   out %s"
                            (mabbit--rate (mabbit--get x 'message_stats
                                                           'publish_in_details 'rate))
                            (mabbit--rate (mabbit--get x 'message_stats
                                                           'publish_out_details 'rate))))
      (mabbit--kv "Arguments"
                    (mabbit--format-args (alist-get 'arguments x)))
      (insert "\n")
      (mabbit--insert-bindings "Incoming bindings" (plist-get data :incoming))
      (mabbit--insert-bindings "Outgoing bindings" (plist-get data :outgoing)))))

;;;###autoload
(defun mabbit-exchange-view (ident &optional profile)
  "Show details of the exchange IDENT, a cons (VHOST . NAME), on PROFILE."
  (let* ((profile (or profile mabbit--profile))
         (buffer (mabbit--make-buffer
                  (format "*mabbit-exchange: %s %s %s*"
                          (car profile) (car ident)
                          (mabbit--exchange-display (cdr ident)))
                  'mabbit-exchange-mode profile
                  (lambda ()
                    (mabbit--redraw
                     (lambda () (mabbit--fetch-exchange profile ident))
                     (lambda (data) (mabbit--insert-exchange-view ident data)))))))
    (with-current-buffer buffer (mabbit-refresh))
    (mabbit--display buffer)))

;;;; Peeking at messages

(defun mabbit--pretty-json (string)
  "Return STRING pretty-printed if it is a JSON object or array, else nil."
  (when (string-match-p "\\`[ \t\n]*[{[]" string)
    (condition-case nil
        (with-temp-buffer
          (insert string)
          (json-pretty-print-buffer)
          (string-trim-right (buffer-string)))
      (error nil))))

(defun mabbit--insert-message (index msg)
  "Insert message MSG, the INDEX-th one, as a section."
  (let* ((props (alist-get 'properties msg))
         (encoding (alist-get 'payload_encoding msg))
         (payload (or (alist-get 'payload msg) "")))
    (magit-insert-section (mabbit-message index)
      (magit-insert-heading
        (mabbit--icon 'message)
        (propertize (format "#%d" (1+ index)) 'face 'magit-section-heading)
        "  "
        (mabbit--label "exchange ")
        (mabbit--exchange-display (or (alist-get 'exchange msg) ""))
        (mabbit--label "  key ")
        (or (alist-get 'routing_key msg) "")
        (mabbit--label "  size ")
        (mabbit--bytes (alist-get 'payload_bytes msg))
        (if (alist-get 'redelivered msg)
            (propertize "  redelivered" 'face 'mabbit-warn)
          ""))
      (dolist (p props)
        (when (cdr p)
          (mabbit--kv (symbol-name (car p))
                        (if (consp (cdr p))
                            (mabbit--format-args (cdr p))
                          (cdr p)))))
      (insert "\n")
      (insert (if (equal encoding "base64")
                  (concat (mabbit--label "(binary payload, base64)\n") payload)
                (let ((pretty (mabbit--pretty-json payload)))
                  (if pretty (mabbit--fontify-json pretty) payload)))
              "\n\n"))))

(defun mabbit--insert-messages (ident messages)
  "Draw MESSAGES peeked from the queue IDENT."
  (magit-insert-section (mabbit-queue ident)
    (magit-insert-heading
      (mabbit--icon 'queue)
      (propertize "Messages in " 'face 'magit-section-heading)
      (propertize (cdr ident) 'face 'mabbit-name)
      (mabbit--label (format "   %d shown, not consumed" (length messages))))
    (if (null messages)
        (insert "  (queue is empty)\n")
      (let ((i 0))
        (dolist (m messages)
          (mabbit--insert-message i m)
          (cl-incf i))))))

;;;###autoload
(defun mabbit-queue-peek (&optional count)
  "Show up to COUNT messages of the queue at point without consuming them.
COUNT defaults to `mabbit-peek-count'; a numeric prefix overrides it.
The management API requeues the messages, so they are flagged as
redelivered afterwards."
  (interactive "P")
  (let* ((ident (mabbit--require-thing 'mabbit-queue "queue"))
         (profile mabbit--profile)
         (n (if count (prefix-numeric-value count) mabbit-peek-count))
         (buffer (mabbit--make-buffer
                  (format "*mabbit-messages: %s %s %s*"
                          (car profile) (car ident) (cdr ident))
                  'mabbit-messages-mode profile
                  (lambda ()
                    (mabbit--redraw
                     (lambda () (mabbit-api-peek profile (car ident)
                                                   (cdr ident) n))
                     (lambda (msgs) (mabbit--insert-messages ident msgs)))))))
    (with-current-buffer buffer (mabbit-refresh))
    (mabbit--display buffer)))

;;;; Publishing

(defconst mabbit--compose-separator "--- message body below ---"
  "Line separating headers from the payload in the compose buffer.")

(defvar-local mabbit--compose-profile nil)
(defvar-local mabbit--compose-vhost nil)

(defvar-keymap mabbit-compose-mode-map
  "C-c C-c" #'mabbit-compose-send
  "C-c C-k" #'mabbit-compose-cancel)

(define-derived-mode mabbit-compose-mode text-mode "RabbitMQ:Compose"
  "Major mode for composing a message to publish.

\\{mabbit-compose-mode-map}")

(defconst mabbit--compose-property-fields
  '(("content-type" . content_type) ("content-encoding" . content_encoding)
    ("delivery-mode" . delivery_mode) ("priority" . priority)
    ("correlation-id" . correlation_id) ("message-id" . message_id)
    ("reply-to" . reply_to) ("expiration" . expiration) ("type" . type)
    ("app-id" . app_id))
  "Compose header names and the AMQP property each one sets.")

(defun mabbit--compose-parse (text)
  "Parse compose buffer TEXT into a plist.
Keys: :exchange, :routing-key, :properties (alist) and :payload."
  (unless (string-match (concat "^" (regexp-quote mabbit--compose-separator)
                                "\n?")
                        text)
    (user-error "Separator line `%s' is missing" mabbit--compose-separator))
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
             ((assoc name mabbit--compose-property-fields)
              (let ((prop (cdr (assoc name mabbit--compose-property-fields))))
                (push (cons prop (if (memq prop '(delivery_mode priority))
                                     (string-to-number value)
                                   value))
                      props))))))))
    (when headers
      (push (cons 'headers (nreverse headers)) props))
    (list :exchange (or exchange "") :routing-key (or key "")
          :properties (nreverse props) :payload body)))

;;;###autoload
(defun mabbit-publish ()
  "Compose and publish a message to the queue or exchange at point.
On a queue the message goes through the default exchange with the
queue name as routing key.  Finish with \\<mabbit-compose-mode-map>\
\\[mabbit-compose-send], abort with \\[mabbit-compose-cancel]."
  (interactive)
  (let* ((thing (or (mabbit--thing-at-point)
                    (user-error "Put point on a queue or exchange")))
         (value (cdr thing))
         (profile mabbit--profile)
         (vhost (and (consp value) (stringp (car value)) (car value)))
         exchange key)
    (pcase (car thing)
      ('mabbit-queue (setq exchange "" key (cdr value)))
      ('mabbit-exchange (setq exchange (cdr value) key ""))
      (_ (user-error "Put point on a queue or exchange")))
    (let ((buffer (get-buffer-create
                   (format "*mabbit-publish: %s %s*" (car profile) vhost))))
      (with-current-buffer buffer
        (erase-buffer)
        (mabbit-compose-mode)
        (setq mabbit--compose-profile profile
              mabbit--compose-vhost vhost)
        (insert "Exchange: " exchange "\n"
                "Routing-Key: " key "\n"
                "Content-Type: application/json\n"
                "Delivery-Mode: 2\n"
                mabbit--compose-separator "\n")
        (setq header-line-format
              (format " Publish to vhost %s   C-c C-c send   C-c C-k cancel"
                      vhost)))
      (pop-to-buffer buffer)
      (goto-char (point-max)))))

(defun mabbit-compose-send ()
  "Publish the message in the compose buffer."
  (interactive)
  (let* ((msg (mabbit--compose-parse (buffer-string)))
         (exchange (plist-get msg :exchange))
         (routed (condition-case err
                     (mabbit-api-publish
                      mabbit--compose-profile mabbit--compose-vhost
                      exchange (plist-get msg :routing-key)
                      (plist-get msg :payload) (plist-get msg :properties))
                   (mabbit-api-error
                    (user-error "Publish failed: %s" (cadr err))))))
    (if routed
        (message "Published to %s and routed to at least one queue"
                 (mabbit--exchange-display exchange))
      (message "Published, but NOT routed to any queue: no matching binding"))
    (quit-window t)))

(defun mabbit-compose-cancel ()
  "Discard the compose buffer."
  (interactive)
  (quit-window t))

;;;; Visiting

(defun mabbit--visit-binding (ident)
  "Open the other end of the binding IDENT.
IDENT is (VHOST SOURCE DEST-TYPE DEST PROPERTIES-KEY)."
  (pcase-let ((`(,vhost ,source ,dest-type ,dest ,_) ident))
    (if (and (eq (oref magit-root-section type) 'mabbit-exchange)
             (equal (oref magit-root-section value) (cons vhost source)))
        (if (eq dest-type 'queue)
            (mabbit-queue-view (cons vhost dest))
          (mabbit-exchange-view (cons vhost dest)))
      (mabbit-exchange-view (cons vhost source)))))

(defun mabbit-visit ()
  "Visit the object at point, or toggle the section if there is none."
  (interactive)
  (pcase (mabbit--thing-at-point)
    (`(mabbit-queue . ,ident) (mabbit-queue-view ident))
    (`(mabbit-exchange . ,ident) (mabbit-exchange-view ident))
    (`(mabbit-binding . ,ident) (mabbit--visit-binding ident))
    (_ (when-let ((s (magit-current-section)))
         (magit-section-toggle s)))))

;;;; Destructive commands

(defun mabbit--queue-depth-text (profile ident)
  "Return \"N messages\" for queue IDENT on PROFILE, or nil if unknown."
  (condition-case nil
      (let ((n (alist-get 'messages (mabbit-api-queue profile (car ident)
                                                        (cdr ident)))))
        (and n (format "%s messages" n)))
    (mabbit-api-error nil)))

(defun mabbit--after-change ()
  "Refresh after a mutation, leaving a detail buffer whose object is gone."
  (mabbit-refresh))

;;;###autoload
(defun mabbit-purge ()
  "Remove all ready messages from the queue at point."
  (interactive)
  (let* ((ident (mabbit--require-thing 'mabbit-queue "queue"))
         (profile mabbit--profile))
    (when (mabbit--confirm "Purge" "queue" (cdr ident)
                             (mabbit--queue-depth-text profile ident))
      (condition-case err
          (progn (mabbit-api-purge-queue profile (car ident) (cdr ident))
                 (message "Purged queue %s" (cdr ident))
                 (mabbit--after-change))
        (mabbit-api-error (user-error "Failed: %s" (cadr err)))))))

(defun mabbit--delete-queue (profile ident)
  "Delete queue IDENT on PROFILE after confirmation."
  (when (mabbit--confirm "Delete" "queue" (cdr ident)
                           (mabbit--queue-depth-text profile ident))
    (mabbit-api-delete-queue profile (car ident) (cdr ident))
    (message "Deleted queue %s" (cdr ident))
    (if (derived-mode-p 'mabbit-queue-mode 'mabbit-messages-mode)
        (quit-window t)
      (mabbit--after-change))))

(defun mabbit--delete-exchange (profile ident)
  "Delete exchange IDENT on PROFILE after confirmation."
  (let ((name (cdr ident)))
    (when (or (string-empty-p name) (string-prefix-p "amq." name))
      (user-error "Built-in exchange %s cannot be deleted"
                  (mabbit--exchange-display name)))
    (when (mabbit--confirm "Delete" "exchange" name)
      (mabbit-api-delete-exchange profile (car ident) name)
      (message "Deleted exchange %s" name)
      (if (derived-mode-p 'mabbit-exchange-mode)
          (quit-window t)
        (mabbit--after-change)))))

(defun mabbit--delete-binding (profile ident)
  "Remove binding IDENT on PROFILE after confirmation."
  (pcase-let ((`(,vhost ,source ,dest-type ,dest ,props-key) ident))
    (when (mabbit--confirm "Remove" "binding"
                             (format "%s → %s" source dest))
      (mabbit-api-unbind profile vhost source dest-type dest props-key)
      (message "Removed binding %s → %s" source dest)
      (mabbit--after-change))))

(defun mabbit--close-connection (profile name)
  "Forcefully close connection NAME on PROFILE after confirmation."
  (when (mabbit--confirm "Close" "connection" name)
    (mabbit-api-close-connection profile name)
    (message "Closed connection %s" name)
    (mabbit--after-change)))

;;;###autoload
(defun mabbit-delete ()
  "Delete the object at point.
Works on queues, exchanges, bindings, policies and users; on a
connection it closes it, and on a permission it revokes it."
  (interactive)
  (let ((thing (or (mabbit--thing-at-point)
                   (user-error "Nothing deletable at point")))
        (profile mabbit--profile))
    (condition-case err
        (pcase (car thing)
          ('mabbit-queue (mabbit--delete-queue profile (cdr thing)))
          ('mabbit-exchange (mabbit--delete-exchange profile (cdr thing)))
          ('mabbit-binding (mabbit--delete-binding profile (cdr thing)))
          ('mabbit-connection (mabbit--close-connection profile (cdr thing)))
          ('mabbit-policy (mabbit--delete-policy profile (cdr thing)))
          ('mabbit-user (mabbit--delete-user profile (cdr thing)))
          ('mabbit-permission (mabbit--revoke-permissions profile (cdr thing)))
          (_ (user-error "Shovels and federation links are managed elsewhere")))
      (mabbit-api-error (user-error "Failed: %s" (cadr err))))))

;;;; Creating

(defun mabbit--current-vhost ()
  "Return a sensible default vhost for the command at point."
  (let ((v (cdr (mabbit--thing-at-point))))
    (cond ((and (consp v) (stringp (car v))) (car v))
          ((bound-and-true-p mabbit--vhost-filter) mabbit--vhost-filter)
          (t "/"))))

(defun mabbit--names (profile vhost kind)
  "Return names of KIND (`queues' or `exchanges') in VHOST on PROFILE."
  (delq nil
        (mapcar (lambda (o)
                  (let ((n (alist-get 'name o)))
                    (and (stringp n) (not (string-empty-p n)) n)))
                (if (eq kind 'queues)
                    (mabbit-api-queues profile vhost)
                  (mabbit-api-exchanges profile vhost)))))

;;;###autoload
(defun mabbit-create-queue ()
  "Declare a new queue."
  (interactive)
  (let* ((profile mabbit--profile)
         (vhost (read-string "Vhost: " (mabbit--current-vhost)))
         (name (read-string "Queue name: "))
         (type (completing-read "Queue type: "
                                '("classic" "quorum" "stream") nil t nil nil
                                "quorum"))
         (durable (or (equal type "quorum") (equal type "stream")
                      (y-or-n-p "Durable? "))))
    (when (string-empty-p name) (user-error "A queue needs a name"))
    (condition-case err
        (progn (mabbit-api-create-queue profile vhost name type durable)
               (message "Created %s queue %s" type name)
               (mabbit-refresh))
      (mabbit-api-error (user-error "Failed: %s" (cadr err))))))

;;;###autoload
(defun mabbit-create-exchange ()
  "Declare a new exchange."
  (interactive)
  (let* ((profile mabbit--profile)
         (vhost (read-string "Vhost: " (mabbit--current-vhost)))
         (name (read-string "Exchange name: "))
         (type (completing-read "Exchange type: "
                                '("direct" "topic" "fanout" "headers")
                                nil nil nil nil "topic"))
         (durable (y-or-n-p "Durable? ")))
    (when (string-empty-p name) (user-error "An exchange needs a name"))
    (condition-case err
        (progn (mabbit-api-create-exchange profile vhost name type durable)
               (message "Created %s exchange %s" type name)
               (mabbit-refresh))
      (mabbit-api-error (user-error "Failed: %s" (cadr err))))))

;;;###autoload
(defun mabbit-create-binding ()
  "Bind an exchange to a queue.
With point on a queue, ask for the source exchange; with point on an
exchange, ask for the destination queue."
  (interactive)
  (let* ((profile mabbit--profile)
         (thing (or (mabbit--thing-at-point)
                    (user-error "Put point on a queue or exchange")))
         (value (cdr thing))
         (vhost (car-safe value))
         source dest)
    (condition-case err
        (progn
          (pcase (car thing)
            ('mabbit-queue
             (setq dest (cdr value)
                   source (completing-read "Bind from exchange: "
                                           (mabbit--names profile vhost
                                                            'exchanges)
                                           nil t)))
            ('mabbit-exchange
             (setq source (cdr value)
                   dest (completing-read "Bind to queue: "
                                         (mabbit--names profile vhost 'queues)
                                         nil t)))
            (_ (user-error "Put point on a queue or exchange")))
          (let ((key (read-string "Routing key: ")))
            (mabbit-api-bind profile vhost source 'queue dest key)
            (message "Bound %s → %s with key `%s'" source dest key)
            (mabbit-refresh)))
      (mabbit-api-error (user-error "Failed: %s" (cadr err))))))

(provide 'mabbit-views)
;;; mabbit-views.el ends here
