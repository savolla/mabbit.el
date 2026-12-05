;;; mabbit-links.el --- Shovel and federation status for mabbit.el  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1") (magit-section "4.0"))
;; Keywords: tools comm
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of mabbit.el.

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
(require 'mabbit-api)
(require 'mabbit-ui)
(require 'mabbit-views)
(require 'mabbit-admin)

(define-derived-mode mabbit-links-mode mabbit-mode "RabbitMQ:Links"
  "Major mode for the shovel and federation status buffer.")

(defun mabbit--redact-uri (uri)
  "Return URI with any password in its user information hidden."
  (if (stringp uri)
      (replace-regexp-in-string "\\(://[^:/@]*\\):[^@/]*@" "\\1:***@" uri)
    "-"))

(defun mabbit--optional (thunk)
  "Call THUNK; return :unavailable when the broker answers HTTP 404.
That is how the management API reports a plugin that is not enabled."
  (condition-case err
      (funcall thunk)
    (mabbit-api-error
     (if (mabbit-api-not-found-p err)
         :unavailable
       (signal (car err) (cdr err))))))

(defun mabbit--link-face (state)
  "Return the face for a shovel or federation link STATE string."
  (pcase state
    ((or "running" "Running") 'mabbit-ok)
    ((or "starting" "Starting") 'mabbit-warn)
    ((pred null) 'mabbit-label)
    (_ 'mabbit-bad)))

(defun mabbit--state-mark (kind state)
  "Return the marker for a KIND link in STATE: a colored icon, or a dot."
  (let ((icon (mabbit--icon kind (mabbit--link-face state))))
    (if (string-empty-p icon)
        (concat (propertize "●" 'face (mabbit--link-face state)) " ")
      icon)))

(defun mabbit--endpoint (s prefix)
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

(defun mabbit--insert-shovel (s)
  "Insert shovel S as a section."
  (let ((state (alist-get 'state s)))
    (magit-insert-section (mabbit-shovel (list (alist-get 'vhost s)
                                                 (alist-get 'name s)
                                                 (alist-get 'type s)))
      (magit-insert-heading
        "  " (mabbit--state-mark 'shovel state)
        (propertize (mabbit--pad (alist-get 'name s) 22) 'face 'mabbit-name)
        " " (propertize (mabbit--pad (or state "-") 12)
                        'face (mabbit--link-face state))
        " " (mabbit--endpoint s "src")
        (mabbit--label "  →  ") (mabbit--endpoint s "dest")
        (mabbit--label (format "   %s" (alist-get 'vhost s))))
      (let ((mabbit--kv-indent (concat "    " (mabbit--icon-pad))))
        (mabbit--kv "Type" (or (alist-get 'type s) "-"))
        (mabbit--kv "Source" (format "%s  %s" (or (alist-get 'src_protocol s) "")
                                       (mabbit--redact-uri (alist-get 'src_uri s))))
        (mabbit--kv "Destination"
                      (format "%s  %s" (or (alist-get 'dest_protocol s) "")
                              (mabbit--redact-uri (alist-get 'dest_uri s))))
        (mabbit--kv "Node" (or (alist-get 'node s) "-"))
        (mabbit--kv "Since" (or (alist-get 'timestamp s) "-"))
        (when (alist-get 'reason s)
          (mabbit--kv "Reason" (alist-get 'reason s) 'mabbit-bad))))))

(defun mabbit--insert-fedlink (l)
  "Insert federation link L as a section."
  (let* ((status (alist-get 'status l))
         (queue-p (equal (alist-get 'type l) "queue"))
         (local (if queue-p (alist-get 'queue l) (alist-get 'exchange l)))
         (remote (if queue-p (alist-get 'upstream_queue l)
                   (alist-get 'upstream_exchange l))))
    (magit-insert-section (mabbit-fedlink (list (alist-get 'vhost l)
                                                  (alist-get 'id l)))
      (magit-insert-heading
        "  " (mabbit--state-mark 'federation status)
        (propertize (mabbit--pad (or local "?") 22) 'face 'mabbit-name)
        " " (propertize (mabbit--pad (or status "-") 12)
                        'face (mabbit--link-face status))
        (format "%s ← %s" (alist-get 'type l) (or (alist-get 'upstream l) "?"))
        (mabbit--label (format "   %s" (alist-get 'vhost l))))
      (let ((mabbit--kv-indent (concat "    " (mabbit--icon-pad))))
        (mabbit--kv "Upstream" (format "%s %s" (alist-get 'upstream l)
                                         (or remote "")))
        (mabbit--kv "URI" (mabbit--redact-uri (alist-get 'uri l)))
        (mabbit--kv "Node" (or (alist-get 'node l) "-"))
        (mabbit--kv "Since" (or (alist-get 'timestamp l) "-"))
        (when (alist-get 'error l)
          (mabbit--kv "Error" (alist-get 'error l) 'mabbit-bad))))))

(defun mabbit--insert-link-group (title items missing-plugin inserter icon)
  "Insert a section TITLE with ICON listing ITEMS with INSERTER.
ITEMS is :unavailable when MISSING-PLUGIN is not enabled."
  (magit-insert-section (mabbit-links title)
    (if (eq items :unavailable)
        (progn (magit-insert-heading (mabbit--icon icon)
                 (propertize title 'face 'magit-section-heading))
               (insert (mabbit--label
                        (format "  (plugin %s is not enabled)\n" missing-plugin))))
      (magit-insert-heading (mabbit--heading title (length items) icon))
      (if (null items)
          (insert (mabbit--label "  (none)\n"))
        (dolist (i items) (funcall inserter i))))
    (insert "\n")))

(defun mabbit--insert-links (data)
  "Draw shovels and federation links from DATA."
  (magit-insert-section (mabbit-link-status)
    (mabbit--insert-link-group "Shovels" (plist-get data :shovels)
                                 "rabbitmq_shovel_management"
                                 #'mabbit--insert-shovel 'shovel)
    (mabbit--insert-link-group "Federation links" (plist-get data :federation)
                                 "rabbitmq_federation_management"
                                 #'mabbit--insert-fedlink 'federation)))

;;;###autoload
(defun mabbit-links (&optional profile)
  "Show shovels and federation links of PROFILE, or of this buffer's broker."
  (interactive)
  (let* ((profile (or profile mabbit--profile (mabbit--read-profile)))
         (buffer (mabbit--view-buffer
                  "links" profile 'mabbit-links-mode
                  (lambda ()
                    (mabbit--redraw
                     (lambda ()
                       (list :shovels (mabbit--optional
                                       (lambda () (mabbit-api-shovels profile)))
                             :federation
                             (mabbit--optional
                              (lambda () (mabbit-api-federation-links profile)))))
                     #'mabbit--insert-links)))))
    (mabbit--open-view buffer)))

;;;###autoload
(defun mabbit-restart-shovel ()
  "Restart the dynamic shovel at point."
  (interactive)
  (pcase (mabbit--thing-at-point)
    (`(mabbit-shovel . ,(and `(,vhost ,name ,type) _))
     (unless (equal type "dynamic")
       (user-error "Only dynamic shovels can be restarted from here"))
     (when (y-or-n-p (format "Restart shovel `%s'? " name))
       (mabbit--api-guard
        (mabbit-api-restart-shovel mabbit--profile vhost name)
        (message "Restarted shovel %s" name)
        (mabbit-refresh))))
    (_ (user-error "No shovel at point"))))

(provide 'mabbit-links)
;;; mabbit-links.el ends here
