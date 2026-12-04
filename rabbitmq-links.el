;;; rabbitmq-links.el --- Shovel and federation status for rabbitmq.el  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1") (magit-section "4.0"))
;; Keywords: tools comm
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of rabbitmq.el.

;;; Commentary:

;; A read-mostly view of the shovels and federation links of a broker,
;; with their state and last error, plus a command to restart a shovel.
;; It needs the `rabbitmq_shovel_management' and
;; `rabbitmq_federation_management' plugins; sections for a missing
;; plugin say so instead of failing.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'magit-section)
(require 'rabbitmq-api)
(require 'rabbitmq-ui)
(require 'rabbitmq-views)
(require 'rabbitmq-admin)

(define-derived-mode rabbitmq-links-mode rabbitmq-mode "RabbitMQ:Links"
  "Major mode for the shovel and federation status buffer.")

(defun rabbitmq--redact-uri (uri)
  "Return URI with any password in its user information hidden."
  (if (stringp uri)
      (replace-regexp-in-string "\\(://[^:/@]*\\):[^@/]*@" "\\1:***@" uri)
    "-"))

(defun rabbitmq--optional (thunk)
  "Call THUNK; return :unavailable when the broker answers HTTP 404.
That is how the management API reports a plugin that is not enabled."
  (condition-case err
      (funcall thunk)
    (rabbitmq-api-error
     (if (rabbitmq-api-not-found-p err)
         :unavailable
       (signal (car err) (cdr err))))))

(defun rabbitmq--link-face (state)
  "Return the face for a shovel or federation link STATE string."
  (pcase state
    ((or "running" "Running") 'rabbitmq-ok)
    ((or "starting" "Starting") 'rabbitmq-warn)
    ((pred null) 'rabbitmq-label)
    (_ 'rabbitmq-bad)))

(defun rabbitmq--state-mark (kind state)
  "Return the marker for a KIND link in STATE: a colored icon, or a dot."
  (let ((icon (rabbitmq--icon kind (rabbitmq--link-face state))))
    (if (string-empty-p icon)
        (concat (propertize "●" 'face (rabbitmq--link-face state)) " ")
      icon)))

(defun rabbitmq--endpoint (s prefix)
  "Describe one end of shovel S: PREFIX is \"src\" or \"dest\"."
  (let* ((get (lambda (suffix)
                (alist-get (intern (format "%s_%s" prefix suffix)) s)))
         (target (cond ((funcall get "queue")
                        (format "queue %s" (funcall get "queue")))
                       ((funcall get "exchange")
                        (format "exchange %s%s" (funcall get "exchange")
                                (if-let ((k (funcall get "exchange_key")))
                                    (format " (key %s)" k) "")))
                       ((funcall get "address")
                        (format "address %s" (funcall get "address")))
                       (t "?"))))
    (format "%s" target)))

(defun rabbitmq--insert-shovel (s)
  "Insert shovel S as a section."
  (let ((state (alist-get 'state s)))
    (magit-insert-section (rabbitmq-shovel (list (alist-get 'vhost s)
                                                 (alist-get 'name s)
                                                 (alist-get 'type s)))
      (magit-insert-heading
        "  " (rabbitmq--state-mark 'shovel state)
        (propertize (rabbitmq--pad (alist-get 'name s) 22) 'face 'rabbitmq-name)
        " " (propertize (rabbitmq--pad (or state "-") 12)
                        'face (rabbitmq--link-face state))
        " " (rabbitmq--endpoint s "src")
        (rabbitmq--label "  →  ") (rabbitmq--endpoint s "dest")
        (rabbitmq--label (format "   %s" (alist-get 'vhost s))))
      (let ((rabbitmq--kv-indent (concat "    " (rabbitmq--icon-pad))))
        (rabbitmq--kv "Type" (or (alist-get 'type s) "-"))
        (rabbitmq--kv "Source" (format "%s  %s" (or (alist-get 'src_protocol s) "")
                                       (rabbitmq--redact-uri (alist-get 'src_uri s))))
        (rabbitmq--kv "Destination"
                      (format "%s  %s" (or (alist-get 'dest_protocol s) "")
                              (rabbitmq--redact-uri (alist-get 'dest_uri s))))
        (rabbitmq--kv "Node" (or (alist-get 'node s) "-"))
        (rabbitmq--kv "Since" (or (alist-get 'timestamp s) "-"))
        (when (alist-get 'reason s)
          (rabbitmq--kv "Reason" (alist-get 'reason s) 'rabbitmq-bad))))))

(defun rabbitmq--insert-fedlink (l)
  "Insert federation link L as a section."
  (let* ((status (alist-get 'status l))
         (queue-p (equal (alist-get 'type l) "queue"))
         (local (if queue-p (alist-get 'queue l) (alist-get 'exchange l)))
         (remote (if queue-p (alist-get 'upstream_queue l)
                   (alist-get 'upstream_exchange l))))
    (magit-insert-section (rabbitmq-fedlink (list (alist-get 'vhost l)
                                                  (alist-get 'id l)))
      (magit-insert-heading
        "  " (rabbitmq--state-mark 'federation status)
        (propertize (rabbitmq--pad (or local "?") 22) 'face 'rabbitmq-name)
        " " (propertize (rabbitmq--pad (or status "-") 12)
                        'face (rabbitmq--link-face status))
        (format "%s ← %s" (alist-get 'type l) (or (alist-get 'upstream l) "?"))
        (rabbitmq--label (format "   %s" (alist-get 'vhost l))))
      (let ((rabbitmq--kv-indent (concat "    " (rabbitmq--icon-pad))))
        (rabbitmq--kv "Upstream" (format "%s %s" (alist-get 'upstream l)
                                         (or remote "")))
        (rabbitmq--kv "URI" (rabbitmq--redact-uri (alist-get 'uri l)))
        (rabbitmq--kv "Node" (or (alist-get 'node l) "-"))
        (rabbitmq--kv "Since" (or (alist-get 'timestamp l) "-"))
        (when (alist-get 'error l)
          (rabbitmq--kv "Error" (alist-get 'error l) 'rabbitmq-bad))))))

(defun rabbitmq--insert-link-group (title items missing-plugin inserter icon)
  "Insert a section TITLE with ICON listing ITEMS with INSERTER.
ITEMS is :unavailable when MISSING-PLUGIN is not enabled."
  (magit-insert-section (rabbitmq-links title)
    (if (eq items :unavailable)
        (progn (magit-insert-heading (rabbitmq--icon icon)
                                     (propertize title 'face 'magit-section-heading))
               (insert (rabbitmq--label
                        (format "  (plugin %s is not enabled)\n" missing-plugin))))
      (magit-insert-heading (rabbitmq--heading title (length items) icon))
      (if (null items)
          (insert (rabbitmq--label "  (none)\n"))
        (dolist (i items) (funcall inserter i))))
    (insert "\n")))

(defun rabbitmq--insert-links (data)
  "Draw shovels and federation links from DATA."
  (magit-insert-section (rabbitmq-link-status)
    (rabbitmq--insert-link-group "Shovels" (plist-get data :shovels)
                                 "rabbitmq_shovel_management"
                                 #'rabbitmq--insert-shovel 'shovel)
    (rabbitmq--insert-link-group "Federation links" (plist-get data :federation)
                                 "rabbitmq_federation_management"
                                 #'rabbitmq--insert-fedlink 'federation)))

;;;###autoload
(defun rabbitmq-links (&optional profile)
  "Show shovels and federation links of PROFILE, or of this buffer's broker."
  (interactive)
  (let* ((profile (or profile rabbitmq--profile (rabbitmq--read-profile)))
         (buffer (rabbitmq--view-buffer
                  "links" profile 'rabbitmq-links-mode
                  (lambda ()
                    (rabbitmq--redraw
                     (lambda ()
                       (list :shovels (rabbitmq--optional
                                       (lambda () (rabbitmq-api-shovels profile)))
                             :federation
                             (rabbitmq--optional
                              (lambda () (rabbitmq-api-federation-links profile)))))
                     #'rabbitmq--insert-links)))))
    (rabbitmq--open-view buffer)))

;;;###autoload
(defun rabbitmq-restart-shovel ()
  "Restart the dynamic shovel at point."
  (interactive)
  (pcase (rabbitmq--thing-at-point)
    (`(rabbitmq-shovel . ,(and `(,vhost ,name ,type) _))
     (unless (equal type "dynamic")
       (user-error "Only dynamic shovels can be restarted from here"))
     (when (y-or-n-p (format "Restart shovel `%s'? " name))
       (rabbitmq--api-guard
         (rabbitmq-api-restart-shovel rabbitmq--profile vhost name)
         (message "Restarted shovel %s" name)
         (rabbitmq-refresh))))
    (_ (user-error "No shovel at point"))))

(provide 'rabbitmq-links)
;;; rabbitmq-links.el ends here
