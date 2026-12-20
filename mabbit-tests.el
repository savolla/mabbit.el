;;; mabbit-tests.el --- Tests for mabbit.el  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   emacs -Q --batch -L . -l mabbit-tests.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'mabbit)

;; Row text is asserted exactly, so icons are off except in the visual tests.
(setq mabbit-icons nil)

(defvar rt--profile '("test" :url "http://mq.test:15672" :user "u" :password "p"))

(defvar rt--calls nil "List of (METHOD PATH BODY) made through the stub.")

(defconst rt--queues
  '(((name . "orders") (vhost . "/") (type . "quorum") (state . "running")
     (messages_ready . 120) (messages_unacknowledged . 3) (messages . 123)
     (consumers . 2) (memory . 20480))
    ((name . "dead-letters") (vhost . "/") (type . "classic") (state . "running")
     (messages_ready . 900) (messages_unacknowledged . 0) (messages . 900)
     (consumers . 0) (memory . 4096))
    ((name . "audit") (vhost . "staging") (type . "classic") (state . "idle")
     (messages_ready . 0) (messages_unacknowledged . 0) (messages . 0)
     (consumers . 1) (memory . 1024))))

(defconst rt--exchanges
  '(((name . "") (vhost . "/") (type . "direct") (durable . t))
    ((name . "amq.topic") (vhost . "/") (type . "topic") (durable . t))
    ((name . "events") (vhost . "/") (type . "topic") (durable . t))))

(defun rt--stub (_profile method path &rest args)
  "Stand-in for `mabbit-api-request' recording calls and returning fixtures."
  (push (list method path (plist-get args :body)) rt--calls)
  (cond
   ((equal path "/api/overview")
    '((rabbitmq_version . "4.0.5") (erlang_version . "27") (cluster_name . "rmq@a")
      (object_totals (queues . 3) (exchanges . 3) (connections . 1)
                     (channels . 2) (consumers . 3))
      (queue_totals (messages_ready . 1020) (messages_unacknowledged . 3))
      (message_stats (publish_details (rate . 12.5)))))
   ((equal path "/api/nodes")
    '(((name . "rmq@a") (running . t) (uptime . 90061000) (mem_used . 100000000)
       (mem_limit . 800000000) (disk_free . 5000000000) (mem_alarm . t))))
   ((string-match "\\`/api/queues\\(?:/\\([^/]+\\)\\)?\\'" path)
    (let ((v (match-string 1 path)))
      (if v (cl-remove-if-not (lambda (q) (equal (alist-get 'vhost q)
                                                 (url-unhex-string v)))
                              rt--queues)
        rt--queues)))
   ((string-match "\\`/api/exchanges\\(?:/\\([^/]+\\)\\)?\\'" path)
    (let ((v (match-string 1 path)))
      (if v (cl-remove-if-not (lambda (x) (equal (alist-get 'vhost x)
                                                 (url-unhex-string v)))
                              rt--exchanges)
        rt--exchanges)))
   ((equal path "/api/connections")
    '(((name . "10.0.0.5:5555 -> 10.0.0.1:5672") (state . "running")
       (user . "app") (channels . 2) (vhost . "/"))))
   ((string-match-p "/api/queues/%2F/orders/bindings\\'" path)
    '(((source . "") (vhost . "/") (destination . "orders")
       (destination_type . "queue") (routing_key . "orders") (properties_key . "orders"))
      ((source . "events") (vhost . "/") (destination . "orders")
       (destination_type . "queue") (routing_key . "order.*")
       (properties_key . "order.*"))))
   ((string-match-p "/api/queues/%2F/orders\\'" path)
    '((name . "orders") (vhost . "/") (state . "running") (type . "quorum")
      (durable . t) (messages_ready . 120) (messages_unacknowledged . 3)
      (messages . 123) (consumers . 2) (node . "rmq@a")
      (arguments (x-queue-type . "quorum"))))
   ((string-match-p "/get\\'" path)
    '(((payload . "{\"id\":1,\"item\":\"book\"}") (payload_encoding . "string")
       (payload_bytes . 22) (redelivered . nil) (exchange . "events")
       (routing_key . "order.new") (properties (content_type . "application/json")))))
   ((string-match-p "/publish\\'" path) '((routed . t)))
   ((string-match-p "\\`/api/policies\\(/[^/]+\\)?\\'" path)
    '(((vhost . "/") (name . "ttl") (pattern . "^q") (apply-to . "queues")
       (definition (message-ttl . 1000)) (priority . 1))))
   ((equal path "/api/users")
    '(((name . "alice") (tags . ("administrator")) (password_hash . "H1"))
      ((name . "guest") (tags . "monitoring,management") (password_hash . "H2"))
      ((name . "nopw") (tags . nil) (password_hash . ""))))
   ((string-match "\\`/api/users/\\(alice\\|nopw\\)\\'" path)
    (if (equal method "GET")
        `((name . ,(match-string 1 path)) (tags . ("monitoring"))
          (password_hash . ,(if (equal (match-string 1 path) "alice") "H1" ""))
          (hashing_algorithm . "sha256"))
      t))
   ((equal path "/api/permissions")
    '(((user . "alice") (vhost . "/") (configure . "^a") (write . ".*") (read . ".*"))
      ((user . "alice") (vhost . "stg") (configure . "") (write . "") (read . ".*"))))
   ((equal path "/api/shovels")
    (if rt--plugins-on
        '(((name . "sh1") (vhost . "/") (type . "dynamic") (state . "running")
           (src_uri . "amqp://u:secret@a:5672") (src_protocol . "amqp091")
           (src_queue . "in") (dest_uri . "amqp://b") (dest_protocol . "amqp091")
           (dest_exchange . "out") (node . "rabbit@a") (timestamp . "t0"))
          ((name . "sh2") (vhost . "/") (type . "static") (state . "terminated")
           (reason . "boom")))
      (signal 'mabbit-api-error '("HTTP 404: Not Found"))))
   ((equal path "/api/federation-links")
    (if rt--plugins-on
        '(((vhost . "/") (id . "f1") (type . "queue") (queue . "jobs")
           (upstream . "up1") (upstream_queue . "jobs") (status . "error")
           (error . "econnrefused") (uri . "amqp://x:pw@far:5672")))
      (signal 'mabbit-api-error '("HTTP 404: Not Found"))))
   (t t)))

(defvar rt--plugins-on t "Whether the stub pretends the link plugins are enabled.")

(defmacro rt--with-stub (&rest body)
  "Run BODY with the API stubbed and `rt--calls' reset."
  `(let ((rt--calls nil)
         (mabbit-confirm-destructive nil))
     (cl-letf (((symbol-function 'mabbit-api-request) #'rt--stub))
       ,@body)))

(defun rt--status-buffer ()
  "Return a freshly drawn status buffer for the test profile."
  (when (get-buffer "*rt-status*") (kill-buffer "*rt-status*"))
  (let ((buf (mabbit--make-buffer "*rt-status*" 'mabbit-status-mode
                                    rt--profile #'mabbit--status-refresh)))
    (with-current-buffer buf (mabbit-refresh))
    buf))

;;;; Pure helpers

(ert-deftest rt-count-and-bytes ()
  (should (equal (mabbit--count 7) "7"))
  (should (equal (mabbit--count 150000) "150k"))
  (should (equal (mabbit--count nil) "-"))
  (should (equal (mabbit--duration 90061000) "1d 1h")))

(ert-deftest rt-url-encoding ()
  (should (equal (mabbit-api--enc "/") "%2F"))
  (should (equal (mabbit-api--enc "a b/c") "a%20b%2Fc"))
  (should (equal (mabbit-api--query-string '((columns . "a,b"))) "?columns=a%2Cb"))
  (should (equal (mabbit-api--query-string nil) "")))

(ert-deftest rt-auth-header ()
  (should (equal (mabbit-api--auth-header rt--profile)
                 (concat "Basic " (base64-encode-string "u:p")))))

;;;; Status buffer

(ert-deftest rt-status-renders-sections ()
  (rt--with-stub
   (with-current-buffer (rt--status-buffer)
     (let ((text (buffer-string)))
       (should (string-match-p "RabbitMQ 4.0.5" text))
       (should (string-match-p "ALARM: memory" text))
       (should (string-match-p "orders" text))
       (should (string-match-p "Queues, by name (3)" text))
       (should (string-match-p "Exchanges (1)" text))
       (should (string-match-p "Built-in exchanges (2)" text))
       (should (string-match-p "(AMQP default)" text))))))

(ert-deftest rt-queue-backlog-highlighted ()
  (rt--with-stub
   (with-current-buffer (rt--status-buffer)
     (goto-char (point-min))
     (re-search-forward "dead-letters")
     (should (eq (get-text-property (match-beginning 0) 'face) 'mabbit-warn))
     (goto-char (point-min))
     (re-search-forward "orders")
     (should (eq (get-text-property (match-beginning 0) 'face) 'mabbit-name)))))

(ert-deftest rt-filter-and-sort ()
  (rt--with-stub
   (with-current-buffer (rt--status-buffer)
     (setq mabbit--name-filter "^aud")
     (mabbit-refresh)
     (should (string-match-p "Queues, by name (1)" (buffer-string)))
     (should-not (string-match-p "dead-letters" (buffer-string)))
     (setq mabbit--name-filter nil mabbit--queue-sort 'ready)
     (mabbit-refresh)
     (goto-char (point-min))
     (re-search-forward "dead-letters")
     (let ((dead (point)))
       (goto-char (point-min))
       (re-search-forward "^  orders")
       (should (< dead (point)))))))

(ert-deftest rt-vhost-filter-passes-vhost-to-api ()
  (rt--with-stub
   (with-current-buffer (rt--status-buffer)
     (setq mabbit--vhost-filter "staging")
     (mabbit-refresh)
     (should (cl-find-if (lambda (c) (string-prefix-p "/api/queues/staging" (nth 1 c)))
                         rt--calls)))))

(ert-deftest rt-section-values-and-visit ()
  (rt--with-stub
   (with-current-buffer (rt--status-buffer)
     (goto-char (point-min))
     (re-search-forward "^  orders")
     (should (equal (mabbit--require-thing 'mabbit-queue "queue")
                    '("/" . "orders")))
     (goto-char (point-min))
     (should-error (mabbit--require-thing 'mabbit-queue "queue")
                   :type 'user-error))))

(ert-deftest rt-refresh-keeps-point-on-same-queue ()
  (rt--with-stub
   (with-current-buffer (rt--status-buffer)
     (goto-char (point-min))
     (re-search-forward "^  dead-letters")
     (mabbit-refresh)
     (should (equal (mabbit--require-thing 'mabbit-queue "queue")
                    '("/" . "dead-letters"))))))

(ert-deftest rt-api-error-keeps-old-contents ()
  (rt--with-stub
   (with-current-buffer (rt--status-buffer)
     (let ((before (buffer-string)))
       (cl-letf (((symbol-function 'mabbit-api-request)
                  (lambda (&rest _) (signal 'mabbit-api-error '("HTTP 500")))))
         (mabbit-refresh))
       (should (equal before (buffer-string)))))))

;;;; Detail views

(ert-deftest rt-queue-view ()
  (rt--with-stub
   (with-current-buffer (save-window-excursion
                          (mabbit-queue-view '("/" . "orders") rt--profile)
                          (current-buffer))
     (let ((text (buffer-string)))
       (should (string-match-p "Queue orders" text))
       (should (string-match-p "120 ready, 3 unacked" text))
       (should (string-match-p "Bindings (2)" text))
       (should (string-match-p "events → queue orders" text))
       (should (string-match-p "(implicit)" text))))))

;;;; Peek

(ert-deftest rt-peek-sends-requeue-mode-and-pretty-prints ()
  (rt--with-stub
   (with-current-buffer (rt--status-buffer)
     (goto-char (point-min))
     (re-search-forward "^  orders")
     (save-window-excursion
       (mabbit-queue-peek 5)
       (let ((text (buffer-string)))
         (should (string-match-p "Messages in orders" text))
         (should (string-match-p "\"item\": \"book\"" text))))
     (let ((call (cl-find-if (lambda (c) (string-suffix-p "/get" (nth 1 c)))
                             rt--calls)))
       (should (equal (alist-get 'ackmode (nth 2 call)) "ack_requeue_true"))
       (should (= (alist-get 'count (nth 2 call)) 5))))))

;;;; Publish

(ert-deftest rt-compose-parse ()
  (let ((msg (mabbit--compose-parse
              (concat "Exchange: events\nRouting-Key: order.new\n"
                      "Content-Type: application/json\nDelivery-Mode: 2\n"
                      "Header-tenant: acme\n"
                      mabbit--compose-separator "\n{\"a\": 1}\n"))))
    (should (equal (plist-get msg :exchange) "events"))
    (should (equal (plist-get msg :routing-key) "order.new"))
    (should (equal (plist-get msg :payload) "{\"a\": 1}"))
    (should (equal (alist-get 'content_type (plist-get msg :properties))
                   "application/json"))
    (should (= (alist-get 'delivery_mode (plist-get msg :properties)) 2))
    (should (equal (alist-get 'tenant (alist-get 'headers (plist-get msg :properties)))
                   "acme"))))

(ert-deftest rt-compose-needs-separator ()
  (should-error (mabbit--compose-parse "Exchange: x\n") :type 'user-error))

(ert-deftest rt-publish-roundtrip-from-queue ()
  (rt--with-stub
   (with-current-buffer (rt--status-buffer)
     (goto-char (point-min))
     (re-search-forward "^  orders")
     (save-window-excursion
       (mabbit-publish)
       (should (derived-mode-p 'mabbit-compose-mode))
       (goto-char (point-max))
       (insert "{\"hello\":true}")
       (mabbit-compose-send))
     (let ((call (cl-find-if (lambda (c) (string-suffix-p "/publish" (nth 1 c)))
                             rt--calls)))
       (should call)
       (should (string-match-p "/api/exchanges/%2F/amq.default/publish" (nth 1 call)))
       (should (equal (alist-get 'routing_key (nth 2 call)) "orders"))
       (should (equal (alist-get 'payload (nth 2 call)) "{\"hello\":true}"))))))

;;;; Mutations

(ert-deftest rt-purge-and-delete-use-right-endpoints ()
  (rt--with-stub
   (with-current-buffer (rt--status-buffer)
     (goto-char (point-min))
     (re-search-forward "^  orders")
     (mabbit-purge)
     (mabbit-delete)
     (should (member '("DELETE" "/api/queues/%2F/orders/contents" nil) rt--calls))
     (should (member '("DELETE" "/api/queues/%2F/orders" nil) rt--calls)))))

(ert-deftest rt-confirmation-modes ()
  (let ((mabbit-confirm-destructive 'name))
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "orders")))
      (should (mabbit--confirm "Delete" "queue" "orders")))
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "nope")))
      (should-not (mabbit--confirm "Delete" "queue" "orders"))))
  (let ((mabbit-confirm-destructive nil))
    (should (mabbit--confirm "Delete" "queue" "orders"))))

(ert-deftest rt-builtin-exchange-cannot-be-deleted ()
  (rt--with-stub
   (should-error (mabbit--delete-exchange rt--profile '("/" . "amq.topic"))
                 :type 'user-error)
   (should-error (mabbit--delete-exchange rt--profile '("/" . ""))
                 :type 'user-error)))

(ert-deftest rt-unbind-endpoint ()
  (rt--with-stub
   (mabbit-api-unbind rt--profile "/" "events" 'queue "orders" "order.*")
   (should (member '("DELETE" "/api/bindings/%2F/e/events/q/orders/order.%2A" nil)
                   rt--calls))))

;;;; Sparklines

(ert-deftest rt-sparkline-scaling ()
  (should (equal (mabbit--sparkline '(0 0 0)) "▁▁▁"))
  (should (equal (mabbit--sparkline '(5 5 5)) "███"))
  (should (equal (mabbit--sparkline nil) ""))
  (let ((s (mabbit--sparkline '(0 1 50 100))))
    (should (equal (aref s 0) ?▁))
    (should (equal (aref s 3) ?█))
    ;; a tiny non-zero value stays visibly above zero
    (should-not (equal (aref s 1) (aref s 0)))))

(ert-deftest rt-series-from-samples ()
  ;; The API lists samples newest first.
  (should (equal (mabbit--gauge-series
                  '((samples ((sample . 9) (timestamp . 3000))
                             ((sample . 4) (timestamp . 2000))
                             ((sample . 0) (timestamp . 1000)))))
                 '(0 4 9)))
  ;; Counters are running totals: 0 -> 30 -> 90 over 30 s steps.
  (should (equal (mabbit--rate-series
                  '((samples ((sample . 90) (timestamp . 61000))
                             ((sample . 30) (timestamp . 31000))
                             ((sample . 0) (timestamp . 1000)))))
                 '(1.0 2.0)))
  ;; A counter reset must not produce a negative rate.
  (should (equal (mabbit--rate-series
                  '((samples ((sample . 2) (timestamp . 31000))
                             ((sample . 50) (timestamp . 1000)))))
                 '(0))))

;;;; Policies

(defmacro rt--with-answers (answers &rest body)
  "Run BODY with every interactive prompt answered from the list ANSWERS."
  `(let ((rt--answers (copy-sequence ,answers)))
     (cl-letf (((symbol-function 'read-string) #'rt--ask)
               ((symbol-function 'completing-read) #'rt--ask)
               ((symbol-function 'read-number) #'rt--ask)
               ((symbol-function 'read-passwd) #'rt--ask)
               ((symbol-function 'completing-read-multiple) #'rt--ask)
               ((symbol-function 'y-or-n-p) #'rt--ask)
               ((symbol-function 'yes-or-no-p) #'rt--ask))
       ,@body)
     (should-not rt--answers)))

(defvar rt--answers nil)
(defun rt--ask (&rest _)
  (if rt--answers (pop rt--answers) (ert-fail "prompt without a scripted answer")))

(defun rt--view-buffer (opener name)
  "Call OPENER with the test profile and return the buffer called NAME."
  (when (get-buffer name) (kill-buffer name))
  (save-window-excursion (funcall opener rt--profile))
  (get-buffer name))

(defun rt--goto (regexp)
  (goto-char (point-min)) (re-search-forward regexp) (beginning-of-line))

(defun rt--last-call (method path-regexp)
  (cl-find-if (lambda (c) (and (equal (car c) method)
                               (string-match-p path-regexp (nth 1 c))))
              rt--calls))

(ert-deftest rt-policies-view-and-definition-parsing ()
  (rt--with-stub
   (with-current-buffer (rt--view-buffer #'mabbit-policies "*mabbit-policies: test*")
     (should (string-match-p "Policies (1)" (buffer-string)))
     (should (string-match-p "\"message-ttl\": 1000" (buffer-string)))
     (rt--goto "^  ttl")
     (should (equal (mabbit--require-thing 'mabbit-policy "policy")
                    '("/" . "ttl")))))
  (should (equal (mabbit--parse-definition "{\"a\": false, \"b\": [1]}")
                 '((a . :false) (b . [1]))))
  (should-error (mabbit--parse-definition "[1]") :type 'user-error)
  (should-error (mabbit--parse-definition "{oops") :type 'user-error))

(ert-deftest rt-policy-create-edit-delete ()
  (rt--with-stub
   (cl-letf (((symbol-function 'mabbit-api-vhosts)
              (lambda (_) '(((name . "/"))))))
     (with-current-buffer (rt--view-buffer #'mabbit-policies "*mabbit-policies: test*")
       (rt--with-answers '("/" "mine" "^m\\." "queues" 2 "{\"max-length\": 9}")
                         (mabbit-create-policy))
       (let ((body (nth 2 (rt--last-call "PUT" "/api/policies/%2F/mine"))))
         (should (equal (alist-get 'pattern body) "^m\\."))
         (should (equal (alist-get 'priority body) 2))
         (should (equal (alist-get 'apply-to body) "queues"))
         (should (equal (alist-get 'max-length (alist-get 'definition body)) 9)))
       (rt--goto "^  ttl")
       (rt--with-answers '("^q" "queues" 1 "{\"message-ttl\": 5}") (mabbit-edit))
       (should (rt--last-call "PUT" "/api/policies/%2F/ttl"))
       (rt--goto "^  ttl")
       (mabbit-delete)
       (should (rt--last-call "DELETE" "/api/policies/%2F/ttl"))))))

;;;; Users and permissions

(ert-deftest rt-set-tags-never-wipes-the-password ()
  "A bare tags update erases the password on the broker, so the hash goes along."
  (rt--with-stub
   (mabbit-api-set-user-tags rt--profile "alice" "management")
   (let ((body (nth 2 (rt--last-call "PUT" "/api/users/alice"))))
     (should (equal (alist-get 'password_hash body) "H1"))
     (should (equal (alist-get 'hashing_algorithm body) "sha256"))
     (should (equal (alist-get 'tags body) "management")))
   ;; A user that has no password stays without one; no hash is invented.
   (mabbit-api-set-user-tags rt--profile "nopw" "monitoring")
   (let ((body (nth 2 (rt--last-call "PUT" "/api/users/nopw"))))
     (should-not (assq 'password_hash body))
     (should (equal (alist-get 'tags body) "monitoring")))))

(ert-deftest rt-set-password-keeps-tags ()
  (rt--with-stub
   (mabbit-api-set-password rt--profile "alice" "n3w")
   (let ((body (nth 2 (rt--last-call "PUT" "/api/users/alice"))))
     (should (equal (alist-get 'password body) "n3w"))
     (should (equal (alist-get 'tags body) "monitoring")))))

(ert-deftest rt-users-view ()
  (rt--with-stub
   (with-current-buffer (rt--view-buffer #'mabbit-users "*mabbit-users: test*")
     (let ((text (buffer-string)))
       (should (string-match-p "Users (3)" text))
       (should (string-match-p "no password" text))
       (should (string-match-p "default account" text))
       (should (string-match-p "(no vhost permissions)" text))
       (should-not (string-match-p "H1\\|H2" text)))   ; hashes never shown
     (rt--goto "^  alice")
     (should (equal (mabbit--user-at-point) "alice"))
     ;; a permission row resolves to its user too
     (rt--goto "vhost stg")
     (should (equal (mabbit--user-at-point) "alice")))))

(ert-deftest rt-revoke-and-delete-user ()
  (rt--with-stub
   (with-current-buffer (rt--view-buffer #'mabbit-users "*mabbit-users: test*")
     (rt--goto "vhost stg")
     (mabbit-delete)
     (should (rt--last-call "DELETE" "/api/permissions/stg/alice"))
     (rt--goto "^  nopw")
     (mabbit-delete)
     (should (rt--last-call "DELETE" "/api/users/nopw"))
     ;; the account this profile signs in with is protected
     (let ((rt--profile* (list "test" :url "http://mq.test:15672" :user "alice"
                               :password "p")))
       (should-error (mabbit--delete-user rt--profile* "alice")
                     :type 'user-error)))))

(ert-deftest rt-create-user-and-grant ()
  (rt--with-stub
   (cl-letf (((symbol-function 'mabbit-api-vhosts)
              (lambda (_) '(((name . "/")) ((name . "stg"))))))
     (with-current-buffer (rt--view-buffer #'mabbit-users "*mabbit-users: test*")
       (rt--with-answers '("zed" "s3cret" ("monitoring" "management"))
                         (mabbit-create-user))
       (let ((body (nth 2 (rt--last-call "PUT" "/api/users/zed"))))
         (should (equal (alist-get 'tags body) "monitoring,management"))
         (should (equal (alist-get 'password body) "s3cret")))
       (rt--goto "^  alice")
       (rt--with-answers '("stg" "^c" "^w" "^r") (mabbit-grant-permissions))
       (let ((body (nth 2 (rt--last-call "PUT" "/api/permissions/stg/alice"))))
         (should (equal (alist-get 'configure body) "^c"))
         (should (equal (alist-get 'write body) "^w"))
         (should (equal (alist-get 'read body) "^r")))
       ;; an empty password is refused before anything is sent
       (rt--goto "^  alice")
       (let ((before (length rt--calls)))
         (rt--with-answers '("")
                           (should-error (mabbit-user-set-password) :type 'user-error))
         (should (= before (length rt--calls))))))))

;;;; Error surfacing

(ert-deftest rt-read-errors-surface-as-user-errors ()
  "Broker errors while reading before a mutation become `user-error's."
  (rt--with-stub
   (cl-letf (((symbol-function 'mabbit-api-vhosts)
              (lambda (_) (signal 'mabbit-api-error '("HTTP 500: boom")))))
     ;; mabbit-set-vhost fetches the vhost list before prompting
     (with-current-buffer (rt--status-buffer)
       (let ((errs (should-error (mabbit-set-vhost) :type 'user-error)))
         (should (string-match-p "Failed: HTTP 500" (cadr errs))))
       ;; mabbit-create-policy reads a vhost before anything else
       (should-error (mabbit-create-policy) :type 'user-error)))
   (with-current-buffer (rt--view-buffer #'mabbit-users "*mabbit-users: test*")
     (rt--goto "^  alice")
     ;; mabbit-user-set-tags fetches the current tags before prompting
     (cl-letf (((symbol-function 'mabbit-api-user)
                (lambda (_ _) (signal 'mabbit-api-error '("HTTP 500: boom")))))
       (should-error (mabbit-user-set-tags) :type 'user-error))
     ;; mabbit-grant-permissions refetches the vhost's permissions
     (cl-letf (((symbol-function 'mabbit-api-vhosts)
                (lambda (_) '(((name . "/")))))
               ((symbol-function 'mabbit-api-permissions)
                (lambda (_) (signal 'mabbit-api-error '("HTTP 500: boom")))))
       (rt--with-answers '("/")
         (should-error (mabbit-grant-permissions) :type 'user-error))))))

(ert-deftest rt-purge-error-surfaces-as-user-error ()
  (rt--with-stub
   (with-current-buffer (rt--status-buffer)
     (rt--goto "^  orders")
     (cl-letf (((symbol-function 'mabbit-api-purge-queue)
                (lambda (&rest _)
                  (signal 'mabbit-api-error '("HTTP 500: boom")))))
       (should-error (mabbit-purge) :type 'user-error)))))

;;;; Shovels and federation

(ert-deftest rt-redact-uri ()
  (should (equal (mabbit--redact-uri "amqp://u:secret@host:5672/v")
                 "amqp://u:***@host:5672/v"))
  (should (equal (mabbit--redact-uri "amqp://host") "amqp://host"))
  (should (equal (mabbit--redact-uri nil) "-")))

(ert-deftest rt-links-view-redacts-and-shows-errors ()
  (rt--with-stub
   (let ((rt--plugins-on t))
     (with-current-buffer (rt--view-buffer #'mabbit-links "*mabbit-links: test*")
       (let ((text (buffer-string)))
         (should (string-match-p "Shovels (2)" text))
         (should (string-match-p "queue in  →  exchange out" text))
         (should (string-match-p "terminated" text))
         (should (string-match-p "Reason +boom" text))
         (should (string-match-p "econnrefused" text))
         (should (string-match-p "amqp://u:\\*\\*\\*@a:5672" text))
         (should-not (string-match-p "secret\\|pw@" text)))))))

(ert-deftest rt-links-view-without-plugins ()
  (rt--with-stub
   (let ((rt--plugins-on nil))
     (with-current-buffer (rt--view-buffer #'mabbit-links "*mabbit-links: test*")
       (should (string-match-p "rabbitmq_shovel_management is not enabled" (buffer-string)))
       (should (string-match-p "rabbitmq_federation_management is not enabled"
                               (buffer-string)))))))

(ert-deftest rt-restart-shovel ()
  (rt--with-stub
   (let ((rt--plugins-on t))
     (with-current-buffer (rt--view-buffer #'mabbit-links "*mabbit-links: test*")
       (rt--goto "● sh1")
       (rt--with-answers '(t) (mabbit-restart-shovel))
       (should (rt--last-call "DELETE" "/api/shovels/vhost/%2F/sh1/restart"))
       ;; static shovels cannot be restarted through the API
       (rt--goto "● sh2")
       (should-error (mabbit-restart-shovel) :type 'user-error)))))

;;;; Visuals

(ert-deftest rt-icons-modes ()
  (let ((mabbit-icons nil))
    (should (equal (mabbit--icon 'queue) ""))
    (should (equal (mabbit--icon-pad) "")))
  (let ((mabbit-icons 'unicode))
    (should (equal (substring-no-properties (mabbit--icon 'queue)) "≡ "))
    (should (equal (mabbit--icon-pad) "  "))
    ;; an unknown kind draws nothing instead of failing
    (should (equal (mabbit--icon 'no-such-kind) ""))
    ;; quorum queues and exchange types get their own glyphs
    (should-not (equal (mabbit--queue-icon "quorum") (mabbit--queue-icon "classic")))
    (should-not (equal (mabbit--exchange-icon "topic" "x")
                       (mabbit--exchange-icon "fanout" "x"))))
  ;; nerd-icons requested but not installed: degrade to Unicode, never error
  (let ((mabbit-icons 'nerd-icons))
    (cl-letf (((symbol-function 'require) (lambda (&rest _) nil)))
      (should (string-match-p "≡" (mabbit--icon 'queue))))))

(ert-deftest rt-count-faces-and-bars ()
  (let ((mabbit-count-high 1000) (mabbit-count-critical 100000))
    (should (eq (mabbit--count-face 0) 'mabbit-count-zero))
    (should (eq (mabbit--count-face 5) 'default))
    (should (eq (mabbit--count-face 1000) 'mabbit-count-high))
    (should (eq (mabbit--count-face 100000) 'mabbit-count-critical))
    (should (eq (mabbit--count-face nil) 'mabbit-label)))
  (should (eq (mabbit--level-face 0.5) 'mabbit-ok))
  (should (eq (mabbit--level-face 0.75) 'mabbit-warn))
  (should (eq (mabbit--level-face 0.95) 'mabbit-bad))
  (let ((bar (mabbit--bar 0.5 8 'mabbit-ok)))
    (should (equal (substring-no-properties bar) "━━━━────"))
    (should (eq (get-text-property 0 'face bar) 'mabbit-ok))
    (should (eq (get-text-property 7 'face bar) 'mabbit-bar-empty)))
  ;; out-of-range input is clamped
  (should (equal (substring-no-properties (mabbit--bar 7 4 'mabbit-ok)) "━━━━"))
  (should (equal (substring-no-properties (mabbit--bar -1 4 'mabbit-ok)) "────"))
  ;; a tiny but non-zero value still shows one cell; exactly zero shows none
  (should (equal (substring-no-properties (mabbit--bar 0.01 8 'mabbit-ok)) "━───────"))
  (should (equal (substring-no-properties (mabbit--bar 0 8 'mabbit-ok)) "────────")))

(ert-deftest rt-sparkline-faces ()
  (let ((s (mabbit--sparkline '(0 0 4 8))))
    (should (eq (get-text-property 0 'face s) 'mabbit-bar-empty))
    (should (eq (get-text-property 2 'face s) 'mabbit-spark))
    (should (eq (get-text-property 3 'face s) 'mabbit-spark))))

(ert-deftest rt-fontify-json ()
  (let ((s (mabbit--fontify-json "{\n  \"ttl\": 5,\n  \"mode\": \"true story\",\n  \"on\": true\n}")))
    (let ((face-at (lambda (re) (string-match re s) (get-text-property (match-beginning 0) 'face s))))
      (should (eq (funcall face-at "\"ttl\"") 'font-lock-variable-name-face))
      (should (eq (funcall face-at "\"true story\"") 'font-lock-string-face))
      (should (eq (funcall face-at "5") 'font-lock-constant-face))
      (should (eq (funcall face-at "true,?\n}") 'font-lock-constant-face)))
    ;; the word `true' inside a string must stay a string
    (string-match "true story" s)
    (should (eq (get-text-property (match-beginning 0) 'face s) 'font-lock-string-face))))

(ert-deftest rt-permission-cells ()
  (should (equal (substring-no-properties (mabbit--perm-cell ".*" 5)) "all  "))
  (should (equal (substring-no-properties (mabbit--perm-cell "" 5)) "none "))
  (should (eq (get-text-property 0 'face (mabbit--perm-cell "^q" 5))
              'font-lock-string-face)))

(ert-deftest rt-status-with-icons-and-bars ()
  (rt--with-stub
   (let ((mabbit-icons 'unicode) (mabbit-show-bars t))
     (with-current-buffer (rt--status-buffer)
       (let ((text (buffer-string)))
         (should (string-match-p "◆ Broker" text))
         (should (string-match-p "≣ orders" text))        ; quorum icon
         (should (string-match-p "≡ dead-letters" text))  ; classic icon
         (should (string-match-p "load" text))
         (should (string-match-p "━" text))
         (should (string-match-p "─" text)))
       ;; the biggest backlog gets the fullest bar
       (goto-char (point-min)) (re-search-forward "dead-letters.*")
       (should (string-match-p "━━━━━━" (match-string 0))))
     (let ((mabbit-show-bars nil))
       (with-current-buffer (rt--status-buffer)
         (should-not (string-match-p "load" (buffer-string))))))))

(ert-deftest rt-header-line ()
  (rt--with-stub
   (with-current-buffer (rt--status-buffer)
     (setq mabbit--vhost-filter "stg" mabbit--name-filter "^o")
     (mabbit-refresh)
     (let ((h (substring-no-properties (mabbit--header-line))))
       (should (string-match-p "test" h))
       (should (string-match-p "mq.test:15672" h))
       (should (string-match-p "vhost stg" h))
       (should (string-match-p "filter \\^o" h))
       (should (string-match-p "updated [0-9:]+" h))
       (should-not (string-match-p "auto" h)))
     (mabbit-auto-refresh-mode 1)
     (should (string-match-p "auto 5s" (mabbit--header-line)))
     (mabbit-auto-refresh-mode -1))))

;;;; Evil

(defmacro rt--with-evil (&rest body)
  "Run BODY with evil-mode on and `mabbit-evil' installed; skip without evil."
  `(progn
     (skip-unless (require 'evil nil t))
     (require 'mabbit-evil)
     (evil-mode 1)
     (unwind-protect (progn ,@body) (evil-mode -1))))

(defun rt--key (keys) (key-binding (kbd keys)))

(ert-deftest rt-evil-initial-states ()
  (rt--with-evil
   (rt--with-stub
    (let ((rt--plugins-on t))
      (dolist (spec `((,#'rt--status-buffer)
                      (,(lambda () (rt--view-buffer #'mabbit-policies "*mabbit-policies: test*")))
                      (,(lambda () (rt--view-buffer #'mabbit-users "*mabbit-users: test*")))
                      (,(lambda () (rt--view-buffer #'mabbit-links "*mabbit-links: test*")))))
        (with-current-buffer (funcall (car spec))
          (should (eq evil-state 'motion)))))
    ;; the publish compose buffer is for typing
    (with-current-buffer (rt--status-buffer)
      (rt--goto "^  orders")
      (save-window-excursion (mabbit-publish))
      (with-current-buffer "*mabbit-publish: test /*"
        (should (eq evil-state 'insert)))))))

(ert-deftest rt-evil-keys-resolve-in-motion-and-normal-state ()
  (rt--with-evil
   (rt--with-stub
    (with-current-buffer (rt--status-buffer)
      (dolist (state '(motion normal))
        (evil-change-state state)
        (dolist (b mabbit-evil-bindings)
          (should (equal (list state (car b) (rt--key (car b)))
                         (list state (car b) (cdr b))))))))))

(ert-deftest rt-evil-leaves-movement-and-search-alone ()
  "Only what the views need is rebound; everything else stays evil's."
  (rt--with-evil
   (rt--with-stub
    (with-current-buffer (rt--status-buffer)
      (should (eq (rt--key "j") 'evil-next-line))
      (should (eq (rt--key "k") 'evil-previous-line))
      (should (eq (rt--key "gg") 'evil-goto-first-line))
      (should (eq (rt--key "G") 'evil-goto-line))
      (should (eq (rt--key "/") 'evil-search-forward))
      (should (eq (rt--key "n") 'evil-search-next))
      (should (eq (rt--key "w") 'evil-forward-word-begin))
      (should (eq (rt--key "C-d") 'evil-scroll-down))))))

(ert-deftest rt-evil-keys-run-the-commands ()
  (rt--with-evil
   (rt--with-stub
    (with-current-buffer (rt--status-buffer)
      (rt--goto "^  orders")
      ;; gr refreshes: one more round of API reads
      (let ((before (length rt--calls)))
        (call-interactively (rt--key "gr"))
        (should (> (length rt--calls) before)))
      ;; RET visits the queue, gp peeks (a count becomes the message count)
      (rt--goto "^  orders")
      (save-window-excursion (call-interactively (rt--key "RET")))
      (should (rt--last-call "GET" "/api/queues/%2F/orders\\'"))
      (rt--goto "^  orders")
      (let ((current-prefix-arg 3))
        (save-window-excursion (call-interactively (rt--key "gp"))))
      (should (= (alist-get 'count (nth 2 (rt--last-call "POST" "/get\\'"))) 3))
      ;; x deletes, X purges
      (rt--goto "^  orders")
      (call-interactively (rt--key "X"))
      (should (rt--last-call "DELETE" "/api/queues/%2F/orders/contents"))
      (rt--goto "^  orders")
      (call-interactively (rt--key "x"))
      (should (rt--last-call "DELETE" "/api/queues/%2F/orders\\'"))))))

(ert-deftest rt-evil-bindings-reach-every-view ()
  (rt--with-evil
   (rt--with-stub
    (let ((rt--plugins-on t))
      (dolist (buf (list (rt--view-buffer #'mabbit-policies "*mabbit-policies: test*")
                         (rt--view-buffer #'mabbit-users "*mabbit-users: test*")
                         (rt--view-buffer #'mabbit-links "*mabbit-links: test*")))
        (with-current-buffer buf
          (should (eq (rt--key "gr") 'mabbit-refresh))
          (should (eq (rt--key "x") 'mabbit-delete))
          (should (eq (rt--key "e") 'mabbit-edit))
          (should (eq (rt--key "j") 'evil-next-line))))
      ;; queue detail and message buffers too
      (with-current-buffer (rt--status-buffer)
        (rt--goto "^  orders")
        (save-window-excursion (mabbit-queue-view '("/" . "orders") rt--profile))
        (with-current-buffer "*mabbit-queue: test / orders*"
          (should (eq (rt--key "gr") 'mabbit-refresh))))))))

(ert-deftest rt-evil-initial-state-is-configurable ()
  (rt--with-evil
   (rt--with-stub
    (unwind-protect
        (progn
          (let ((mabbit-evil-initial-state 'emacs))
            (mabbit-evil-setup)
            (with-current-buffer (rt--status-buffer)
              (should (eq evil-state 'emacs))
              ;; in Emacs state the plain Emacs bindings apply
              (should (eq (rt--key "g") 'mabbit-refresh)))))
      (mabbit-evil-setup)))))

(provide 'mabbit-tests)
;;; mabbit-tests.el ends here

(ert-deftest rt-first-tab-folds-default-hidden-sections ()
  "Connections is collapsed by default; the flag must match the display."
  (rt--with-stub
   (with-current-buffer (rt--status-buffer)
     (magit-map-sections
      (lambda (s)
        (when (and (oref s hidden) (oref s content)
                   (not (eq s magit-root-section)))
          (should (cl-some (lambda (o) (overlay-get o 'invisible))
                           (overlays-at (oref s content))))))))))
