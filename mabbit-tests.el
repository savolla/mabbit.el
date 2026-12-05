;;; mabbit-tests.el --- Tests for rabbitmq.el  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   emacs -Q --batch -L . -l mabbit-tests.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'rabbitmq)

;; Row text is asserted exactly, so icons are off except in the visual tests.
(setq rabbitmq-icons nil)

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
  "Stand-in for `rabbitmq-api-request' recording calls and returning fixtures."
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
      (signal 'rabbitmq-api-error '("HTTP 404: Not Found"))))
   ((equal path "/api/federation-links")
    (if rt--plugins-on
        '(((vhost . "/") (id . "f1") (type . "queue") (queue . "jobs")
           (upstream . "up1") (upstream_queue . "jobs") (status . "error")
           (error . "econnrefused") (uri . "amqp://x:pw@far:5672")))
      (signal 'rabbitmq-api-error '("HTTP 404: Not Found"))))
   (t t)))

(defvar rt--plugins-on t "Whether the stub pretends the link plugins are enabled.")

(defmacro rt--with-stub (&rest body)
  "Run BODY with the API stubbed and `rt--calls' reset."
  `(let ((rt--calls nil)
         (rabbitmq-confirm-destructive nil))
     (cl-letf (((symbol-function 'rabbitmq-api-request) #'rt--stub))
       ,@body)))

(defun rt--status-buffer ()
  "Return a freshly drawn status buffer for the test profile."
  (when (get-buffer "*rt-status*") (kill-buffer "*rt-status*"))
  (let ((buf (rabbitmq--make-buffer "*rt-status*" 'rabbitmq-status-mode
                                    rt--profile #'rabbitmq--status-refresh)))
    (with-current-buffer buf (rabbitmq-refresh))
    buf))

;;;; Pure helpers

(ert-deftest rt-count-and-bytes ()
  (should (equal (rabbitmq--count 7) "7"))
  (should (equal (rabbitmq--count 150000) "150k"))
  (should (equal (rabbitmq--count nil) "-"))
  (should (equal (rabbitmq--duration 90061000) "1d 1h")))

(ert-deftest rt-url-encoding ()
  (should (equal (rabbitmq-api--enc "/") "%2F"))
  (should (equal (rabbitmq-api--enc "a b/c") "a%20b%2Fc"))
  (should (equal (rabbitmq-api--query-string '((columns . "a,b"))) "?columns=a%2Cb"))
  (should (equal (rabbitmq-api--query-string nil) "")))

(ert-deftest rt-auth-header ()
  (should (equal (rabbitmq-api--auth-header rt--profile)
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
     (should (eq (get-text-property (match-beginning 0) 'face) 'rabbitmq-warn))
     (goto-char (point-min))
     (re-search-forward "orders")
     (should (eq (get-text-property (match-beginning 0) 'face) 'rabbitmq-name)))))

(ert-deftest rt-filter-and-sort ()
  (rt--with-stub
   (with-current-buffer (rt--status-buffer)
     (setq rabbitmq--name-filter "^aud")
     (rabbitmq-refresh)
     (should (string-match-p "Queues, by name (1)" (buffer-string)))
     (should-not (string-match-p "dead-letters" (buffer-string)))
     (setq rabbitmq--name-filter nil rabbitmq--queue-sort 'ready)
     (rabbitmq-refresh)
     (goto-char (point-min))
     (re-search-forward "dead-letters")
     (let ((dead (point)))
       (goto-char (point-min))
       (re-search-forward "^  orders")
       (should (< dead (point)))))))

(ert-deftest rt-vhost-filter-passes-vhost-to-api ()
  (rt--with-stub
   (with-current-buffer (rt--status-buffer)
     (setq rabbitmq--vhost-filter "staging")
     (rabbitmq-refresh)
     (should (cl-find-if (lambda (c) (string-prefix-p "/api/queues/staging" (nth 1 c)))
                         rt--calls)))))

(ert-deftest rt-section-values-and-visit ()
  (rt--with-stub
   (with-current-buffer (rt--status-buffer)
     (goto-char (point-min))
     (re-search-forward "^  orders")
     (should (equal (rabbitmq--require-thing 'rabbitmq-queue "queue")
                    '("/" . "orders")))
     (goto-char (point-min))
     (should-error (rabbitmq--require-thing 'rabbitmq-queue "queue")
                   :type 'user-error))))

(ert-deftest rt-refresh-keeps-point-on-same-queue ()
  (rt--with-stub
   (with-current-buffer (rt--status-buffer)
     (goto-char (point-min))
     (re-search-forward "^  dead-letters")
     (rabbitmq-refresh)
     (should (equal (rabbitmq--require-thing 'rabbitmq-queue "queue")
                    '("/" . "dead-letters"))))))

(ert-deftest rt-api-error-keeps-old-contents ()
  (rt--with-stub
   (with-current-buffer (rt--status-buffer)
     (let ((before (buffer-string)))
       (cl-letf (((symbol-function 'rabbitmq-api-request)
                  (lambda (&rest _) (signal 'rabbitmq-api-error '("HTTP 500")))))
         (rabbitmq-refresh))
       (should (equal before (buffer-string)))))))

;;;; Detail views

(ert-deftest rt-queue-view ()
  (rt--with-stub
   (with-current-buffer (save-window-excursion
                          (rabbitmq-queue-view '("/" . "orders") rt--profile)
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
       (rabbitmq-queue-peek 5)
       (let ((text (buffer-string)))
         (should (string-match-p "Messages in orders" text))
         (should (string-match-p "\"item\": \"book\"" text))))
     (let ((call (cl-find-if (lambda (c) (string-suffix-p "/get" (nth 1 c)))
                             rt--calls)))
       (should (equal (alist-get 'ackmode (nth 2 call)) "ack_requeue_true"))
       (should (= (alist-get 'count (nth 2 call)) 5))))))

;;;; Publish

(ert-deftest rt-compose-parse ()
  (let ((msg (rabbitmq--compose-parse
              (concat "Exchange: events\nRouting-Key: order.new\n"
                      "Content-Type: application/json\nDelivery-Mode: 2\n"
                      "Header-tenant: acme\n"
                      rabbitmq--compose-separator "\n{\"a\": 1}\n"))))
    (should (equal (plist-get msg :exchange) "events"))
    (should (equal (plist-get msg :routing-key) "order.new"))
    (should (equal (plist-get msg :payload) "{\"a\": 1}"))
    (should (equal (alist-get 'content_type (plist-get msg :properties))
                   "application/json"))
    (should (= (alist-get 'delivery_mode (plist-get msg :properties)) 2))
    (should (equal (alist-get 'tenant (alist-get 'headers (plist-get msg :properties)))
                   "acme"))))

(ert-deftest rt-compose-needs-separator ()
  (should-error (rabbitmq--compose-parse "Exchange: x\n") :type 'user-error))

(ert-deftest rt-publish-roundtrip-from-queue ()
  (rt--with-stub
   (with-current-buffer (rt--status-buffer)
     (goto-char (point-min))
     (re-search-forward "^  orders")
     (save-window-excursion
       (rabbitmq-publish)
       (should (derived-mode-p 'rabbitmq-compose-mode))
       (goto-char (point-max))
       (insert "{\"hello\":true}")
       (rabbitmq-compose-send))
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
     (rabbitmq-purge)
     (rabbitmq-delete)
     (should (member '("DELETE" "/api/queues/%2F/orders/contents" nil) rt--calls))
     (should (member '("DELETE" "/api/queues/%2F/orders" nil) rt--calls)))))

(ert-deftest rt-confirmation-modes ()
  (let ((rabbitmq-confirm-destructive 'name))
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "orders")))
      (should (rabbitmq--confirm "Delete" "queue" "orders")))
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "nope")))
      (should-not (rabbitmq--confirm "Delete" "queue" "orders"))))
  (let ((rabbitmq-confirm-destructive nil))
    (should (rabbitmq--confirm "Delete" "queue" "orders"))))

(ert-deftest rt-builtin-exchange-cannot-be-deleted ()
  (rt--with-stub
   (should-error (rabbitmq--delete-exchange rt--profile '("/" . "amq.topic"))
                 :type 'user-error)
   (should-error (rabbitmq--delete-exchange rt--profile '("/" . ""))
                 :type 'user-error)))

(ert-deftest rt-unbind-endpoint ()
  (rt--with-stub
   (rabbitmq-api-unbind rt--profile "/" "events" 'queue "orders" "order.*")
   (should (member '("DELETE" "/api/bindings/%2F/e/events/q/orders/order.%2A" nil)
                   rt--calls))))

;;;; Sparklines

(ert-deftest rt-sparkline-scaling ()
  (should (equal (rabbitmq--sparkline '(0 0 0)) "▁▁▁"))
  (should (equal (rabbitmq--sparkline '(5 5 5)) "███"))
  (should (equal (rabbitmq--sparkline nil) ""))
  (let ((s (rabbitmq--sparkline '(0 1 50 100))))
    (should (equal (aref s 0) ?▁))
    (should (equal (aref s 3) ?█))
    ;; a tiny non-zero value stays visibly above zero
    (should-not (equal (aref s 1) (aref s 0)))))

(ert-deftest rt-series-from-samples ()
  ;; The API lists samples newest first.
  (should (equal (rabbitmq--gauge-series
                  '((samples ((sample . 9) (timestamp . 3000))
                             ((sample . 4) (timestamp . 2000))
                             ((sample . 0) (timestamp . 1000)))))
                 '(0 4 9)))
  ;; Counters are running totals: 0 -> 30 -> 90 over 30 s steps.
  (should (equal (rabbitmq--rate-series
                  '((samples ((sample . 90) (timestamp . 61000))
                             ((sample . 30) (timestamp . 31000))
                             ((sample . 0) (timestamp . 1000)))))
                 '(1.0 2.0)))
  ;; A counter reset must not produce a negative rate.
  (should (equal (rabbitmq--rate-series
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
   (with-current-buffer (rt--view-buffer #'rabbitmq-policies "*rabbitmq-policies: test*")
     (should (string-match-p "Policies (1)" (buffer-string)))
     (should (string-match-p "\"message-ttl\": 1000" (buffer-string)))
     (rt--goto "^  ttl")
     (should (equal (rabbitmq--require-thing 'rabbitmq-policy "policy")
                    '("/" . "ttl")))))
  (should (equal (rabbitmq--parse-definition "{\"a\": false, \"b\": [1]}")
                 '((a . :false) (b . [1]))))
  (should-error (rabbitmq--parse-definition "[1]") :type 'user-error)
  (should-error (rabbitmq--parse-definition "{oops") :type 'user-error))

(ert-deftest rt-policy-create-edit-delete ()
  (rt--with-stub
   (cl-letf (((symbol-function 'rabbitmq-api-vhosts)
              (lambda (_) '(((name . "/"))))))
     (with-current-buffer (rt--view-buffer #'rabbitmq-policies "*rabbitmq-policies: test*")
       (rt--with-answers '("/" "mine" "^m\\." "queues" 2 "{\"max-length\": 9}")
                         (rabbitmq-create-policy))
       (let ((body (nth 2 (rt--last-call "PUT" "/api/policies/%2F/mine"))))
         (should (equal (alist-get 'pattern body) "^m\\."))
         (should (equal (alist-get 'priority body) 2))
         (should (equal (alist-get 'apply-to body) "queues"))
         (should (equal (alist-get 'max-length (alist-get 'definition body)) 9)))
       (rt--goto "^  ttl")
       (rt--with-answers '("^q" "queues" 1 "{\"message-ttl\": 5}") (rabbitmq-edit))
       (should (rt--last-call "PUT" "/api/policies/%2F/ttl"))
       (rt--goto "^  ttl")
       (rabbitmq-delete)
       (should (rt--last-call "DELETE" "/api/policies/%2F/ttl"))))))

;;;; Users and permissions

(ert-deftest rt-set-tags-never-wipes-the-password ()
  "A bare tags update erases the password on the broker, so the hash goes along."
  (rt--with-stub
   (rabbitmq-api-set-user-tags rt--profile "alice" "management")
   (let ((body (nth 2 (rt--last-call "PUT" "/api/users/alice"))))
     (should (equal (alist-get 'password_hash body) "H1"))
     (should (equal (alist-get 'hashing_algorithm body) "sha256"))
     (should (equal (alist-get 'tags body) "management")))
   ;; A user that has no password stays without one; no hash is invented.
   (rabbitmq-api-set-user-tags rt--profile "nopw" "monitoring")
   (let ((body (nth 2 (rt--last-call "PUT" "/api/users/nopw"))))
     (should-not (assq 'password_hash body))
     (should (equal (alist-get 'tags body) "monitoring")))))

(ert-deftest rt-set-password-keeps-tags ()
  (rt--with-stub
   (rabbitmq-api-set-password rt--profile "alice" "n3w")
   (let ((body (nth 2 (rt--last-call "PUT" "/api/users/alice"))))
     (should (equal (alist-get 'password body) "n3w"))
     (should (equal (alist-get 'tags body) "monitoring")))))

(ert-deftest rt-users-view ()
  (rt--with-stub
   (with-current-buffer (rt--view-buffer #'rabbitmq-users "*rabbitmq-users: test*")
     (let ((text (buffer-string)))
       (should (string-match-p "Users (3)" text))
       (should (string-match-p "no password" text))
       (should (string-match-p "default account" text))
       (should (string-match-p "(no vhost permissions)" text))
       (should-not (string-match-p "H1\\|H2" text)))   ; hashes never shown
     (rt--goto "^  alice")
     (should (equal (rabbitmq--user-at-point) "alice"))
     ;; a permission row resolves to its user too
     (rt--goto "vhost stg")
     (should (equal (rabbitmq--user-at-point) "alice")))))

(ert-deftest rt-revoke-and-delete-user ()
  (rt--with-stub
   (with-current-buffer (rt--view-buffer #'rabbitmq-users "*rabbitmq-users: test*")
     (rt--goto "vhost stg")
     (rabbitmq-delete)
     (should (rt--last-call "DELETE" "/api/permissions/stg/alice"))
     (rt--goto "^  nopw")
     (rabbitmq-delete)
     (should (rt--last-call "DELETE" "/api/users/nopw"))
     ;; the account this profile signs in with is protected
     (let ((rt--profile* (list "test" :url "http://mq.test:15672" :user "alice"
                               :password "p")))
       (should-error (rabbitmq--delete-user rt--profile* "alice")
                     :type 'user-error)))))

(ert-deftest rt-create-user-and-grant ()
  (rt--with-stub
   (cl-letf (((symbol-function 'rabbitmq-api-vhosts)
              (lambda (_) '(((name . "/")) ((name . "stg"))))))
     (with-current-buffer (rt--view-buffer #'rabbitmq-users "*rabbitmq-users: test*")
       (rt--with-answers '("zed" "s3cret" ("monitoring" "management"))
                         (rabbitmq-create-user))
       (let ((body (nth 2 (rt--last-call "PUT" "/api/users/zed"))))
         (should (equal (alist-get 'tags body) "monitoring,management"))
         (should (equal (alist-get 'password body) "s3cret")))
       (rt--goto "^  alice")
       (rt--with-answers '("stg" "^c" "^w" "^r") (rabbitmq-grant-permissions))
       (let ((body (nth 2 (rt--last-call "PUT" "/api/permissions/stg/alice"))))
         (should (equal (alist-get 'configure body) "^c"))
         (should (equal (alist-get 'write body) "^w"))
         (should (equal (alist-get 'read body) "^r")))
       ;; an empty password is refused before anything is sent
       (rt--goto "^  alice")
       (let ((before (length rt--calls)))
         (rt--with-answers '("")
                           (should-error (rabbitmq-user-set-password) :type 'user-error))
         (should (= before (length rt--calls))))))))

;;;; Shovels and federation

(ert-deftest rt-redact-uri ()
  (should (equal (rabbitmq--redact-uri "amqp://u:secret@host:5672/v")
                 "amqp://u:***@host:5672/v"))
  (should (equal (rabbitmq--redact-uri "amqp://host") "amqp://host"))
  (should (equal (rabbitmq--redact-uri nil) "-")))

(ert-deftest rt-links-view-redacts-and-shows-errors ()
  (rt--with-stub
   (let ((rt--plugins-on t))
     (with-current-buffer (rt--view-buffer #'rabbitmq-links "*rabbitmq-links: test*")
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
     (with-current-buffer (rt--view-buffer #'rabbitmq-links "*rabbitmq-links: test*")
       (should (string-match-p "rabbitmq_shovel_management is not enabled" (buffer-string)))
       (should (string-match-p "rabbitmq_federation_management is not enabled"
                               (buffer-string)))))))

(ert-deftest rt-restart-shovel ()
  (rt--with-stub
   (let ((rt--plugins-on t))
     (with-current-buffer (rt--view-buffer #'rabbitmq-links "*rabbitmq-links: test*")
       (rt--goto "● sh1")
       (rt--with-answers '(t) (rabbitmq-restart-shovel))
       (should (rt--last-call "DELETE" "/api/shovels/vhost/%2F/sh1/restart"))
       ;; static shovels cannot be restarted through the API
       (rt--goto "● sh2")
       (should-error (rabbitmq-restart-shovel) :type 'user-error)))))

;;;; Visuals

(ert-deftest rt-icons-modes ()
  (let ((rabbitmq-icons nil))
    (should (equal (rabbitmq--icon 'queue) ""))
    (should (equal (rabbitmq--icon-pad) "")))
  (let ((rabbitmq-icons 'unicode))
    (should (equal (substring-no-properties (rabbitmq--icon 'queue)) "≡ "))
    (should (equal (rabbitmq--icon-pad) "  "))
    ;; an unknown kind draws nothing instead of failing
    (should (equal (rabbitmq--icon 'no-such-kind) ""))
    ;; quorum queues and exchange types get their own glyphs
    (should-not (equal (rabbitmq--queue-icon "quorum") (rabbitmq--queue-icon "classic")))
    (should-not (equal (rabbitmq--exchange-icon "topic" "x")
                       (rabbitmq--exchange-icon "fanout" "x"))))
  ;; nerd-icons requested but not installed: degrade to Unicode, never error
  (let ((rabbitmq-icons 'nerd-icons))
    (cl-letf (((symbol-function 'require) (lambda (&rest _) nil)))
      (should (string-match-p "≡" (rabbitmq--icon 'queue))))))

(ert-deftest rt-count-faces-and-bars ()
  (let ((rabbitmq-count-high 1000) (rabbitmq-count-critical 100000))
    (should (eq (rabbitmq--count-face 0) 'rabbitmq-count-zero))
    (should (eq (rabbitmq--count-face 5) 'default))
    (should (eq (rabbitmq--count-face 1000) 'rabbitmq-count-high))
    (should (eq (rabbitmq--count-face 100000) 'rabbitmq-count-critical))
    (should (eq (rabbitmq--count-face nil) 'rabbitmq-label)))
  (should (eq (rabbitmq--level-face 0.5) 'rabbitmq-ok))
  (should (eq (rabbitmq--level-face 0.75) 'rabbitmq-warn))
  (should (eq (rabbitmq--level-face 0.95) 'rabbitmq-bad))
  (let ((bar (rabbitmq--bar 0.5 8 'rabbitmq-ok)))
    (should (equal (substring-no-properties bar) "━━━━────"))
    (should (eq (get-text-property 0 'face bar) 'rabbitmq-ok))
    (should (eq (get-text-property 7 'face bar) 'rabbitmq-bar-empty)))
  ;; out-of-range input is clamped
  (should (equal (substring-no-properties (rabbitmq--bar 7 4 'rabbitmq-ok)) "━━━━"))
  (should (equal (substring-no-properties (rabbitmq--bar -1 4 'rabbitmq-ok)) "────"))
  ;; a tiny but non-zero value still shows one cell; exactly zero shows none
  (should (equal (substring-no-properties (rabbitmq--bar 0.01 8 'rabbitmq-ok)) "━───────"))
  (should (equal (substring-no-properties (rabbitmq--bar 0 8 'rabbitmq-ok)) "────────")))

(ert-deftest rt-sparkline-faces ()
  (let ((s (rabbitmq--sparkline '(0 0 4 8))))
    (should (eq (get-text-property 0 'face s) 'rabbitmq-bar-empty))
    (should (eq (get-text-property 2 'face s) 'rabbitmq-spark))
    (should (eq (get-text-property 3 'face s) 'rabbitmq-spark))))

(ert-deftest rt-fontify-json ()
  (let ((s (rabbitmq--fontify-json "{\n  \"ttl\": 5,\n  \"mode\": \"true story\",\n  \"on\": true\n}")))
    (let ((face-at (lambda (re) (string-match re s) (get-text-property (match-beginning 0) 'face s))))
      (should (eq (funcall face-at "\"ttl\"") 'font-lock-variable-name-face))
      (should (eq (funcall face-at "\"true story\"") 'font-lock-string-face))
      (should (eq (funcall face-at "5") 'font-lock-constant-face))
      (should (eq (funcall face-at "true,?\n}") 'font-lock-constant-face)))
    ;; the word `true' inside a string must stay a string
    (string-match "true story" s)
    (should (eq (get-text-property (match-beginning 0) 'face s) 'font-lock-string-face))))

(ert-deftest rt-permission-cells ()
  (should (equal (substring-no-properties (rabbitmq--perm-cell ".*" 5)) "all  "))
  (should (equal (substring-no-properties (rabbitmq--perm-cell "" 5)) "none "))
  (should (eq (get-text-property 0 'face (rabbitmq--perm-cell "^q" 5))
              'font-lock-string-face)))

(ert-deftest rt-status-with-icons-and-bars ()
  (rt--with-stub
   (let ((rabbitmq-icons 'unicode) (rabbitmq-show-bars t))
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
     (let ((rabbitmq-show-bars nil))
       (with-current-buffer (rt--status-buffer)
         (should-not (string-match-p "load" (buffer-string))))))))

(ert-deftest rt-header-line ()
  (rt--with-stub
   (with-current-buffer (rt--status-buffer)
     (setq rabbitmq--vhost-filter "stg" rabbitmq--name-filter "^o")
     (rabbitmq-refresh)
     (let ((h (substring-no-properties (rabbitmq--header-line))))
       (should (string-match-p "test" h))
       (should (string-match-p "mq.test:15672" h))
       (should (string-match-p "vhost stg" h))
       (should (string-match-p "filter \\^o" h))
       (should (string-match-p "updated [0-9:]+" h))
       (should-not (string-match-p "auto" h)))
     (rabbitmq-auto-refresh-mode 1)
     (should (string-match-p "auto 5s" (rabbitmq--header-line)))
     (rabbitmq-auto-refresh-mode -1))))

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
                      (,(lambda () (rt--view-buffer #'rabbitmq-policies "*rabbitmq-policies: test*")))
                      (,(lambda () (rt--view-buffer #'rabbitmq-users "*rabbitmq-users: test*")))
                      (,(lambda () (rt--view-buffer #'rabbitmq-links "*rabbitmq-links: test*")))))
        (with-current-buffer (funcall (car spec))
          (should (eq evil-state 'motion)))))
    ;; the publish compose buffer is for typing
    (with-current-buffer (rt--status-buffer)
      (rt--goto "^  orders")
      (save-window-excursion (rabbitmq-publish))
      (with-current-buffer "*rabbitmq-publish: test /*"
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
      (dolist (buf (list (rt--view-buffer #'rabbitmq-policies "*rabbitmq-policies: test*")
                         (rt--view-buffer #'rabbitmq-users "*rabbitmq-users: test*")
                         (rt--view-buffer #'rabbitmq-links "*rabbitmq-links: test*")))
        (with-current-buffer buf
          (should (eq (rt--key "gr") 'rabbitmq-refresh))
          (should (eq (rt--key "x") 'rabbitmq-delete))
          (should (eq (rt--key "e") 'rabbitmq-edit))
          (should (eq (rt--key "j") 'evil-next-line))))
      ;; queue detail and message buffers too
      (with-current-buffer (rt--status-buffer)
        (rt--goto "^  orders")
        (save-window-excursion (rabbitmq-queue-view '("/" . "orders") rt--profile))
        (with-current-buffer "*rabbitmq-queue: test / orders*"
          (should (eq (rt--key "gr") 'rabbitmq-refresh))))))))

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
              (should (eq (rt--key "g") 'rabbitmq-refresh)))))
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
