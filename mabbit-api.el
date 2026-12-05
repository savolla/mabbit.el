;;; mabbit-api.el --- RabbitMQ management HTTP API client  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools comm
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of mabbit.el.

;;; Commentary:

;; A thin, synchronous client for the RabbitMQ management plugin's HTTP
;; API (https://www.mabbit.com/docs/management#http-api).
;;
;; Every function takes a PROFILE as its first argument.  A profile is
;; a cons cell (NAME . PLIST) as found in `mabbit-profiles'.  Decoded
;; JSON is returned as alists with symbol keys, JSON arrays as lists,
;; and JSON `null' / `false' both as nil.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url)
(require 'url-http)
(require 'url-util)
(require 'auth-source)

(defvar url-http-response-status)

(defgroup mabbit nil
  "Manage RabbitMQ from Emacs."
  :group 'tools
  :prefix "mabbit-")

(defcustom mabbit-profiles
  '(("local" :url "http://localhost:15672" :user "guest"))
  "Known RabbitMQ brokers.

Each element is (NAME . PLIST) where PLIST understands:

  :url       Base URL of the management listener (required).
  :user      User name (required).
  :password  A string, or a function returning one.  When omitted the
             password is looked up with `auth-source' using the host,
             port and user from :url, and as a last resort prompted for.
  :vhost     Optional default virtual host to show.

Example:

  (setq mabbit-profiles
        \\='((\"prod\" :url \"https://mq.example.com:15671\" :user \"ops\")
          (\"local\" :url \"http://localhost:15672\" :user \"guest\"
           :password \"guest\")))"
  :type '(alist :key-type (string :tag "Name")
                :value-type (plist :key-type symbol :value-type sexp))
  :group 'mabbit)

(defcustom mabbit-api-timeout 15
  "Seconds to wait for the management API before giving up."
  :type 'integer
  :group 'mabbit)

(define-error 'mabbit-api-error "RabbitMQ API error")

(defvar mabbit-api--password-cache (make-hash-table :test 'equal)
  "Passwords obtained this session, keyed by profile name.")

(defun mabbit-api-forget-passwords ()
  "Forget every password cached in this Emacs session."
  (interactive)
  (clrhash mabbit-api--password-cache))

;;;; Profiles

(defun mabbit-api-profile (name)
  "Return the profile called NAME from `mabbit-profiles'."
  (or (assoc name mabbit-profiles)
      (user-error "No RabbitMQ profile named %s" name)))

(defun mabbit-api--prop (profile key)
  "Return KEY from PROFILE's plist."
  (plist-get (cdr profile) key))

(defun mabbit-api--password (profile)
  "Return the password for PROFILE."
  (let ((name (car profile))
        (pw (mabbit-api--prop profile :password)))
    (cond
     ((functionp pw) (funcall pw))
     ((stringp pw) pw)
     ((gethash name mabbit-api--password-cache))
     (t
      (let* ((url (url-generic-parse-url (mabbit-api--prop profile :url)))
             (port (or (url-portspec url)
                       (if (equal (url-type url) "https") 443 80)))
             (found (car (auth-source-search
                          :host (url-host url)
                          :port (number-to-string port)
                          :user (mabbit-api--prop profile :user)
                          :max 1 :require '(:secret))))
             (secret (plist-get found :secret))
             (value (cond ((functionp secret) (funcall secret))
                          (secret secret)
                          (t (read-passwd
                              (format "RabbitMQ password for %s@%s: "
                                      (mabbit-api--prop profile :user)
                                      name))))))
        (puthash name value mabbit-api--password-cache)
        value)))))

(defun mabbit-api--auth-header (profile)
  "Return the Basic authorization header value for PROFILE."
  (concat "Basic "
          (base64-encode-string
           (encode-coding-string
            (concat (mabbit-api--prop profile :user) ":"
                    (mabbit-api--password profile))
            'utf-8)
           t)))

;;;; Transport

(defun mabbit-api--enc (string)
  "Percent-encode STRING for use as one URL path segment.
A slash becomes %2F, which is how the default vhost \"/\" is addressed."
  (url-hexify-string string))

(defun mabbit-api--query-string (query)
  "Turn the alist QUERY into a \"?k=v&...\" string, or \"\"."
  (if (null query)
      ""
    (concat "?" (mapconcat
                 (lambda (kv)
                   (concat (url-hexify-string (format "%s" (car kv)))
                           "="
                           (url-hexify-string (format "%s" (cdr kv)))))
                 query "&"))))

(defun mabbit-api--error-message (status raw)
  "Build an error message from HTTP STATUS and response body RAW."
  (let* ((json (ignore-errors
                 (json-parse-string raw :object-type 'alist
                                    :null-object nil :false-object nil)))
         (detail (and (listp json)
                      (or (alist-get 'reason json) (alist-get 'error json)))))
    (format "HTTP %s%s" status
            (if detail (format ": %s" (mabbit-api--unescape detail)) ""))))

(defun mabbit-api--unescape (text)
  "Undo the HTML escaping the management API applies to error TEXT."
  (if (not (stringp text))
      text
    (string-trim
     (let ((s text))
       (dolist (pair '(("&lt;" . "<") ("&gt;" . ">") ("&quot;" . "\"")
                       ("&#39;" . "'") ("&amp;" . "&")))
         (setq s (string-replace (car pair) (cdr pair) s)))
       s))))

(cl-defun mabbit-api-request (profile method path &key body query strict)
  "Send METHOD (a string such as \"GET\") to PATH on PROFILE's broker.
BODY, if non-nil, is serialized as JSON; use vectors for JSON arrays.
QUERY is an alist of URL parameters.  Return the decoded JSON response,
or t when the response is empty.  Signal `mabbit-api-error' on HTTP
errors and when the broker cannot be reached.

When STRICT is non-nil the response is decoded losslessly: JSON arrays
become vectors, `null' becomes :null and `false' becomes :false, so
the result can be passed back to `json-serialize' unchanged."
  (let* ((base (string-remove-suffix "/" (mabbit-api--prop profile :url)))
         (url (concat base path (mabbit-api--query-string query)))
         (url-request-method method)
         (url-request-extra-headers
          `(("Authorization" . ,(mabbit-api--auth-header profile))
            ("Accept" . "application/json")
            ,@(and body '(("Content-Type" . "application/json")))))
         (url-request-data
          (and body (encode-coding-string (json-serialize body) 'utf-8)))
         (buffer (condition-case err
                     (url-retrieve-synchronously
                      url t t mabbit-api-timeout)
                   (error
                    (signal 'mabbit-api-error
                            (list (format "Cannot connect to %s: %s" base
                                          (if (and (eq (car err) 'file-error)
                                                   (stringp (nth 2 err)))
                                              (nth 2 err)
                                            (error-message-string err)))))))))
    (unless buffer
      (signal 'mabbit-api-error
              (list (format "No response from %s" base))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((status (or url-http-response-status 0))
                (raw ""))
            (goto-char (point-min))
            (when (re-search-forward "\r?\n\r?\n" nil t)
              (setq raw (decode-coding-string
                         (buffer-substring-no-properties (point) (point-max))
                         'utf-8)))
            (cond
             ((>= status 400)
              (signal 'mabbit-api-error
                      (list (mabbit-api--error-message status raw))))
             ((< status 200)
              (signal 'mabbit-api-error
                      (list (format "Unexpected response from %s" base))))
             ((string-empty-p (string-trim raw)) t)
             (strict (json-parse-string raw :object-type 'alist
                                        :array-type 'array
                                        :null-object :null
                                        :false-object :false))
             (t (json-parse-string raw :object-type 'alist :array-type 'list
                                   :null-object nil :false-object nil)))))
      (kill-buffer buffer))))

(defun mabbit-api-get (profile path &optional query)
  "GET PATH from PROFILE with optional QUERY alist."
  (mabbit-api-request profile "GET" path :query query))

;;;; Read endpoints

(defconst mabbit-api--queue-columns
  (concat "name,vhost,state,type,durable,auto_delete,exclusive,consumers,"
          "messages,messages_ready,messages_unacknowledged,node,policy,"
          "memory,arguments,leader,members")
  "Queue fields requested for list views; keeps responses small.")

(defconst mabbit-api--history-query
  '((lengths_age . 600) (lengths_incr . 30)
    (msg_rates_age . 600) (msg_rates_incr . 30))
  "Query parameters asking for ten minutes of history in 30 s steps.
The broker only honors ages listed in its `sample_retention_policies'.")

(defun mabbit-api-overview (profile &optional history)
  "Return cluster overview for PROFILE, with sample HISTORY when non-nil."
  (mabbit-api-get profile "/api/overview"
                    (and history mabbit-api--history-query)))

(defun mabbit-api-nodes (profile)
  "Return the nodes of PROFILE's cluster."
  (mabbit-api-get profile "/api/nodes"))

(defun mabbit-api-vhosts (profile)
  "Return the virtual hosts of PROFILE."
  (mabbit-api-get profile "/api/vhosts"))

(defun mabbit-api-queues (profile &optional vhost)
  "Return queues of PROFILE, optionally restricted to VHOST."
  (mabbit-api-get profile
                    (if vhost
                        (format "/api/queues/%s" (mabbit-api--enc vhost))
                      "/api/queues")
                    `((columns . ,mabbit-api--queue-columns))))

(defun mabbit-api-queue (profile vhost name &optional history)
  "Return the full description of queue NAME in VHOST.
With HISTORY non-nil, include ten minutes of depth samples."
  (mabbit-api-get profile (format "/api/queues/%s/%s"
                                    (mabbit-api--enc vhost)
                                    (mabbit-api--enc name))
                    (and history mabbit-api--history-query)))

(defun mabbit-api-queue-bindings (profile vhost name)
  "Return the bindings whose destination is queue NAME in VHOST."
  (mabbit-api-get profile (format "/api/queues/%s/%s/bindings"
                                    (mabbit-api--enc vhost)
                                    (mabbit-api--enc name))))

(defun mabbit-api-exchanges (profile &optional vhost)
  "Return exchanges of PROFILE, optionally restricted to VHOST."
  (mabbit-api-get profile
                    (if vhost
                        (format "/api/exchanges/%s" (mabbit-api--enc vhost))
                      "/api/exchanges")))

(defun mabbit-api-exchange (profile vhost name)
  "Return exchange NAME in VHOST.  The default exchange is \"amq.default\"."
  (mabbit-api-get profile (format "/api/exchanges/%s/%s"
                                    (mabbit-api--enc vhost)
                                    (mabbit-api--enc
                                     (mabbit-api--exchange-name name)))))

(defun mabbit-api--exchange-name (name)
  "Map the empty default exchange NAME to its API name."
  (if (string-empty-p name) "amq.default" name))

(defun mabbit-api-exchange-bindings (profile vhost name direction)
  "Return bindings of exchange NAME in VHOST.
DIRECTION is the symbol `source' (bindings leaving the exchange) or
`destination' (bindings into it)."
  (mabbit-api-get profile (format "/api/exchanges/%s/%s/bindings/%s"
                                    (mabbit-api--enc vhost)
                                    (mabbit-api--enc
                                     (mabbit-api--exchange-name name))
                                    direction)))

(defun mabbit-api-connections (profile)
  "Return the client connections of PROFILE."
  (mabbit-api-get profile "/api/connections"))

(defun mabbit-api-policies (profile &optional vhost)
  "Return policies of PROFILE as a list, optionally restricted to VHOST.
Definitions are decoded losslessly (see `mabbit-api-request' STRICT)
so they can be shown and edited without changing their meaning."
  (append (mabbit-api-request
           profile "GET"
           (if vhost
               (format "/api/policies/%s" (mabbit-api--enc vhost))
             "/api/policies")
           :strict t)
          nil))

;;;; Messages

(defun mabbit-api-peek (profile vhost queue count)
  "Return up to COUNT messages from QUEUE in VHOST without consuming them.
The management API fetches and requeues them, which marks them as
redelivered and moves them to the back of the queue's retry order."
  (mabbit-api-request
   profile "POST"
   (format "/api/queues/%s/%s/get" (mabbit-api--enc vhost)
           (mabbit-api--enc queue))
   :body `((count . ,count)
           (ackmode . "ack_requeue_true")
           (encoding . "auto")
           (truncate . 100000))))

(defun mabbit-api-publish (profile vhost exchange routing-key payload
                                     &optional properties)
  "Publish PAYLOAD to EXCHANGE in VHOST with ROUTING-KEY.
PROPERTIES is an alist of AMQP properties.  Return non-nil when the
message was routed to at least one queue."
  (let ((res (mabbit-api-request
              profile "POST"
              (format "/api/exchanges/%s/%s/publish"
                      (mabbit-api--enc vhost)
                      (mabbit-api--enc (mabbit-api--exchange-name exchange)))
              :body `((properties . ,(or properties (make-hash-table)))
                      (routing_key . ,routing-key)
                      (payload . ,payload)
                      (payload_encoding . "string")))))
    (and (listp res) (alist-get 'routed res))))

;;;; Mutations

(defun mabbit-api-purge-queue (profile vhost name)
  "Remove every ready message from queue NAME in VHOST."
  (mabbit-api-request profile "DELETE"
                        (format "/api/queues/%s/%s/contents"
                                (mabbit-api--enc vhost)
                                (mabbit-api--enc name))))

(defun mabbit-api-delete-queue (profile vhost name)
  "Delete queue NAME in VHOST."
  (mabbit-api-request profile "DELETE"
                        (format "/api/queues/%s/%s"
                                (mabbit-api--enc vhost)
                                (mabbit-api--enc name))))

(defun mabbit-api-create-queue (profile vhost name type durable)
  "Declare queue NAME of TYPE (a string) in VHOST; DURABLE is boolean."
  (mabbit-api-request
   profile "PUT"
   (format "/api/queues/%s/%s" (mabbit-api--enc vhost)
           (mabbit-api--enc name))
   :body `((durable . ,(if durable t :false))
           (auto_delete . :false)
           (arguments . ((x-queue-type . ,type))))))

(defun mabbit-api-create-exchange (profile vhost name type durable)
  "Declare exchange NAME of TYPE (a string) in VHOST; DURABLE is boolean."
  (mabbit-api-request
   profile "PUT"
   (format "/api/exchanges/%s/%s" (mabbit-api--enc vhost)
           (mabbit-api--enc name))
   :body `((type . ,type)
           (durable . ,(if durable t :false))
           (auto_delete . :false)
           (internal . :false)
           (arguments . ,(make-hash-table)))))

(defun mabbit-api-delete-exchange (profile vhost name)
  "Delete exchange NAME in VHOST."
  (mabbit-api-request profile "DELETE"
                        (format "/api/exchanges/%s/%s"
                                (mabbit-api--enc vhost)
                                (mabbit-api--enc name))))

(defun mabbit-api-bind (profile vhost source dest-type dest routing-key)
  "Bind SOURCE exchange to DEST in VHOST with ROUTING-KEY.
DEST-TYPE is the symbol `queue' or `exchange'."
  (mabbit-api-request
   profile "POST"
   (format "/api/bindings/%s/e/%s/%s/%s"
           (mabbit-api--enc vhost)
           (mabbit-api--enc (mabbit-api--exchange-name source))
           (if (eq dest-type 'queue) "q" "e")
           (mabbit-api--enc dest))
   :body `((routing_key . ,routing-key)
           (arguments . ,(make-hash-table)))))

(defun mabbit-api-unbind (profile vhost source dest-type dest properties-key)
  "Remove the binding identified by its coordinates.
PROPERTIES-KEY is the binding's `properties_key' as reported by the API."
  (mabbit-api-request
   profile "DELETE"
   (format "/api/bindings/%s/e/%s/%s/%s/%s"
           (mabbit-api--enc vhost)
           (mabbit-api--enc (mabbit-api--exchange-name source))
           (if (eq dest-type 'queue) "q" "e")
           (mabbit-api--enc dest)
           (mabbit-api--enc properties-key))))

(defun mabbit-api-close-connection (profile name)
  "Forcefully close the client connection called NAME."
  (mabbit-api-request profile "DELETE"
                        (format "/api/connections/%s" (mabbit-api--enc name))))

;;;; Policies

(defun mabbit-api-put-policy (profile vhost name pattern definition
                                        priority apply-to)
  "Create or replace policy NAME in VHOST.
PATTERN is a regexp, DEFINITION an alist as returned by
`mabbit-api-policies', PRIORITY an integer and APPLY-TO one of
\"queues\", \"classic_queues\", \"quorum_queues\", \"streams\",
\"exchanges\" or \"all\"."
  (mabbit-api-request
   profile "PUT"
   (format "/api/policies/%s/%s" (mabbit-api--enc vhost)
           (mabbit-api--enc name))
   :body `((pattern . ,pattern)
           (definition . ,(or definition (make-hash-table)))
           (priority . ,priority)
           (apply-to . ,apply-to))))

(defun mabbit-api-delete-policy (profile vhost name)
  "Delete policy NAME in VHOST."
  (mabbit-api-request profile "DELETE"
                        (format "/api/policies/%s/%s" (mabbit-api--enc vhost)
                                (mabbit-api--enc name))))

;;;; Users and permissions

(defun mabbit-api-users (profile)
  "Return the users of PROFILE's broker."
  (mabbit-api-get profile "/api/users"))

(defun mabbit-api-user (profile name)
  "Return user NAME, including its password hash."
  (mabbit-api-get profile (format "/api/users/%s" (mabbit-api--enc name))))

(defun mabbit-api-create-user (profile name password tags)
  "Create user NAME with PASSWORD and TAGS, a comma-separated string.
An existing user of that name is overwritten."
  (mabbit-api-request
   profile "PUT" (format "/api/users/%s" (mabbit-api--enc name))
   :body `((password . ,password) (tags . ,tags))))

(defun mabbit-api-set-user-tags (profile name tags)
  "Replace the tags of user NAME with TAGS, a comma-separated string.
A bare tags update would erase the stored password, so the existing
password hash is sent back along with the new tags."
  (let* ((user (mabbit-api-user profile name))
         (hash (alist-get 'password_hash user))
         (algo (alist-get 'hashing_algorithm user)))
    (mabbit-api-request
     profile "PUT" (format "/api/users/%s" (mabbit-api--enc name))
     :body (if (and (stringp hash) (not (string-empty-p hash)))
               `((password_hash . ,hash) (hashing_algorithm . ,algo)
                 (tags . ,tags))
             `((tags . ,tags))))))

(defun mabbit-api-set-password (profile name password)
  "Set the PASSWORD of user NAME, keeping its tags."
  (let* ((tags (mabbit-api--tags-string
                (alist-get 'tags (mabbit-api-user profile name)))))
    (mabbit-api-create-user profile name password tags)))

(defun mabbit-api--tags-string (tags)
  "Normalize TAGS, a list or comma-separated string, to a string."
  (if (listp tags) (string-join tags ",") (or tags "")))

(defun mabbit-api-delete-user (profile name)
  "Delete user NAME."
  (mabbit-api-request profile "DELETE"
                        (format "/api/users/%s" (mabbit-api--enc name))))

(defun mabbit-api-permissions (profile)
  "Return every user's permissions on PROFILE's broker."
  (mabbit-api-get profile "/api/permissions"))

(defun mabbit-api-set-permissions (profile vhost user configure write read)
  "Grant USER permissions on VHOST: regexps CONFIGURE, WRITE and READ."
  (mabbit-api-request
   profile "PUT"
   (format "/api/permissions/%s/%s" (mabbit-api--enc vhost)
           (mabbit-api--enc user))
   :body `((configure . ,configure) (write . ,write) (read . ,read))))

(defun mabbit-api-delete-permissions (profile vhost user)
  "Revoke every permission USER has on VHOST."
  (mabbit-api-request profile "DELETE"
                        (format "/api/permissions/%s/%s"
                                (mabbit-api--enc vhost)
                                (mabbit-api--enc user))))

;;;; Shovels and federation

(defun mabbit-api-shovels (profile)
  "Return the shovel statuses of PROFILE.
Needs the `rabbitmq_shovel_management' plugin."
  (mabbit-api-get profile "/api/shovels"))

(defun mabbit-api-federation-links (profile)
  "Return the federation link statuses of PROFILE.
Needs the `rabbitmq_federation_management' plugin."
  (mabbit-api-get profile "/api/federation-links"))

(defun mabbit-api-restart-shovel (profile vhost name)
  "Restart the dynamic shovel NAME in VHOST."
  (mabbit-api-request profile "DELETE"
                        (format "/api/shovels/vhost/%s/%s/restart"
                                (mabbit-api--enc vhost)
                                (mabbit-api--enc name))))

(defun mabbit-api-not-found-p (err)
  "Non-nil when the `mabbit-api-error' ERR data reports HTTP 404.
Management plugins that are not enabled answer this way."
  (and (stringp (cadr err)) (string-prefix-p "HTTP 404" (cadr err))))

(provide 'mabbit-api)
;;; mabbit-api.el ends here
