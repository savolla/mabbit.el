;;; rabbitmq-admin.el --- Policies, users and permissions for rabbitmq.el  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1") (magit-section "4.0"))
;; Keywords: tools comm
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of rabbitmq.el.

;;; Commentary:

;; Buffers and commands for administering policies, users and their
;; per-vhost permissions.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'magit-section)
(require 'rabbitmq-api)
(require 'rabbitmq-ui)
(require 'rabbitmq-views)

(define-derived-mode rabbitmq-policies-mode rabbitmq-mode "RabbitMQ:Policies"
  "Major mode for the policies buffer.")

(define-derived-mode rabbitmq-users-mode rabbitmq-mode "RabbitMQ:Users"
  "Major mode for the users and permissions buffer.")

(defconst rabbitmq--policy-targets
  '("queues" "classic_queues" "quorum_queues" "streams" "exchanges" "all")
  "Values accepted for a policy's `apply-to'.")

(defun rabbitmq--vhost-names (profile)
  "Return the names of the vhosts on PROFILE."
  (mapcar (lambda (v) (alist-get 'name v)) (rabbitmq-api-vhosts profile)))

(defun rabbitmq--read-vhost (profile &optional default)
  "Read a vhost of PROFILE, offering completion; DEFAULT is preselected."
  (let ((names (rabbitmq--vhost-names profile)))
    (completing-read (format-prompt "Vhost" default) names nil t nil nil
                     (or default (car names)))))

(defun rabbitmq--view-buffer (kind profile mode refresh)
  "Return the buffer showing KIND (a string) for PROFILE in MODE.
REFRESH redraws it."
  (rabbitmq--make-buffer (format "*rabbitmq-%s: %s*" kind (car profile))
                         mode profile refresh))

(defun rabbitmq--open-view (buffer)
  "Refresh BUFFER, then show it."
  (with-current-buffer buffer (rabbitmq-refresh))
  (rabbitmq--display buffer))

;;;; Policies

(defun rabbitmq--parse-definition (text)
  "Parse the policy definition TEXT, a JSON object, losslessly.
Signal a `user-error' when TEXT is not valid JSON or not an object."
  (unless (string-match-p "\\`[ \t\n]*{" text)
    (user-error "A policy definition must be a JSON object, e.g. {\"max-length\": 1000}"))
  (condition-case err
      (json-parse-string text :object-type 'alist :array-type 'array
                         :null-object :null :false-object :false)
    (error (user-error "Invalid JSON: %s" (error-message-string err)))))

(defun rabbitmq--policy-sort (a b)
  "Order policies A and B by vhost, then priority (high first), then name."
  (let ((va (alist-get 'vhost a)) (vb (alist-get 'vhost b))
        (pa (or (alist-get 'priority a) 0)) (pb (or (alist-get 'priority b) 0)))
    (cond ((not (equal va vb)) (string< va vb))
          ((/= pa pb) (> pa pb))
          (t (string< (alist-get 'name a) (alist-get 'name b))))))

(defun rabbitmq--insert-policy (p)
  "Insert policy P as a section."
  (let ((def (alist-get 'definition p)))
    (magit-insert-section (rabbitmq-policy (cons (alist-get 'vhost p)
                                                 (alist-get 'name p)))
      (magit-insert-heading
        "  " (rabbitmq--icon 'policy)
        (propertize (rabbitmq--pad (alist-get 'name p) 28) 'face 'rabbitmq-name)
        " " (rabbitmq--pad (alist-get 'apply-to p) 14)
        " " (rabbitmq--label "prio ")
        (rabbitmq--pad (format "%s" (or (alist-get 'priority p) 0)) 4)
        " " (rabbitmq--label (rabbitmq--pad (alist-get 'vhost p) 12))
        " " (rabbitmq--label "pattern ")
        (propertize (alist-get 'pattern p) 'face 'font-lock-string-face))
      (dolist (line (split-string
                     (rabbitmq--fontify-json
                      (or (rabbitmq--pretty-json (json-serialize (or def '())))
                          "{}"))
                     "\n"))
        (insert "      " line "\n")))))

(defun rabbitmq--insert-policies (policies)
  "Draw POLICIES."
  (magit-insert-section (rabbitmq-policies)
    (magit-insert-heading (rabbitmq--heading "Policies" (length policies) 'policy))
    (if (null policies)
        (insert (rabbitmq--label "  (none; c p creates one)\n"))
      (dolist (p (sort (copy-sequence policies) #'rabbitmq--policy-sort))
        (rabbitmq--insert-policy p)))
    (insert "\n")))

;;;###autoload
(defun rabbitmq-policies (&optional profile)
  "Show the policies of PROFILE, or of the current buffer's broker."
  (interactive)
  (let* ((profile (or profile rabbitmq--profile (rabbitmq--read-profile)))
         (buffer (rabbitmq--view-buffer
                  "policies" profile 'rabbitmq-policies-mode
                  (lambda ()
                    (rabbitmq--redraw
                     (lambda () (rabbitmq-api-policies profile))
                     #'rabbitmq--insert-policies)))))
    (rabbitmq--open-view buffer)))

(defun rabbitmq--find-policy (profile vhost name)
  "Return the policy NAME of VHOST on PROFILE, or nil."
  (cl-find name (rabbitmq-api-policies profile vhost)
           :key (lambda (p) (alist-get 'name p)) :test #'equal))

(defun rabbitmq--policy-prompt (profile vhost name existing)
  "Ask for the settings of policy NAME in VHOST on PROFILE and save them.
EXISTING is the current policy alist when editing, else nil."
  (let* ((pattern (read-string "Pattern (regexp matching names): "
                               (alist-get 'pattern existing)))
         (target (completing-read "Apply to: " rabbitmq--policy-targets nil t
                                  nil nil
                                  (or (alist-get 'apply-to existing) "queues")))
         (priority (read-number "Priority: "
                                (or (alist-get 'priority existing) 0)))
         (definition (rabbitmq--parse-definition
                      (read-string
                       "Definition (JSON): "
                       (if existing
                           (json-serialize (or (alist-get 'definition existing) '()))
                         "{}")))))
    (when (string-empty-p pattern) (user-error "A policy needs a pattern"))
    (condition-case err
        (progn (rabbitmq-api-put-policy profile vhost name pattern definition
                                        priority target)
               (message "Saved policy %s" name)
               (rabbitmq-refresh))
      (rabbitmq-api-error (user-error "Failed: %s" (cadr err))))))

;;;###autoload
(defun rabbitmq-create-policy ()
  "Create a policy."
  (interactive)
  (let* ((profile rabbitmq--profile)
         (vhost (rabbitmq--read-vhost profile (rabbitmq--current-vhost)))
         (name (read-string "Policy name: ")))
    (when (string-empty-p name) (user-error "A policy needs a name"))
    (when (and (rabbitmq--find-policy profile vhost name)
               (not (yes-or-no-p (format "Policy `%s' exists; overwrite? " name))))
      (user-error "Cancelled"))
    (rabbitmq--policy-prompt profile vhost name nil)))

(defun rabbitmq--edit-policy (profile ident)
  "Edit the policy IDENT = (VHOST . NAME) on PROFILE."
  (let ((existing (or (rabbitmq--find-policy profile (car ident) (cdr ident))
                      (user-error "Policy %s no longer exists" (cdr ident)))))
    (rabbitmq--policy-prompt profile (car ident) (cdr ident) existing)))

(defun rabbitmq--delete-policy (profile ident)
  "Delete policy IDENT = (VHOST . NAME) on PROFILE after confirmation."
  (when (rabbitmq--confirm "Delete" "policy" (cdr ident)
                           "queues and exchanges matching it lose its settings")
    (rabbitmq-api-delete-policy profile (car ident) (cdr ident))
    (message "Deleted policy %s" (cdr ident))
    (rabbitmq-refresh)))

;;;; Users and permissions

(defconst rabbitmq--known-tags
  '("administrator" "monitoring" "management" "policymaker" "impersonator")
  "User tags offered for completion.")

(defmacro rabbitmq--api-guard (&rest body)
  "Run BODY, turning `rabbitmq-api-error' into a `user-error'."
  (declare (indent 0))
  `(condition-case err
       (progn ,@body)
     (rabbitmq-api-error (user-error "Failed: %s" (cadr err)))))

(defun rabbitmq--user-tags (user)
  "Return the tags of USER, an API alist, as a list of strings."
  (let ((tags (alist-get 'tags user)))
    (if (stringp tags) (split-string tags "[ ,]+" t) tags)))

(defun rabbitmq--insert-permission (perm)
  "Insert the permission PERM of one user on one vhost."
  (magit-insert-section (rabbitmq-permission (cons (alist-get 'user perm)
                                                   (alist-get 'vhost perm)))
    (magit-insert-heading
      "    " (rabbitmq--icon 'permission) (rabbitmq--label "vhost ")
      (propertize (rabbitmq--pad (alist-get 'vhost perm) 14)
                  'face 'rabbitmq-name)
      (rabbitmq--label " configure ") (rabbitmq--perm-cell (alist-get 'configure perm) 14)
      (rabbitmq--label " write ") (rabbitmq--perm-cell (alist-get 'write perm) 14)
      (rabbitmq--label " read ") (rabbitmq--perm-cell (alist-get 'read perm) 14))))

(defun rabbitmq--insert-user (user perms)
  "Insert USER, an API alist, with its PERMS."
  (let* ((name (alist-get 'name user))
         (tags (rabbitmq--user-tags user))
         (mine (cl-remove-if-not (lambda (p) (equal (alist-get 'user p) name))
                                 perms)))
    (magit-insert-section (rabbitmq-user name)
      (magit-insert-heading
        "  " (rabbitmq--icon (if (member "administrator" tags) 'admin 'user))
        (propertize (rabbitmq--pad name 24) 'face 'rabbitmq-name)
        " " (propertize (rabbitmq--pad (if tags (string-join tags ",") "-") 36)
                        'face (if (member "administrator" tags)
                                  'rabbitmq-warn 'rabbitmq-label))
        (if (string-empty-p (or (alist-get 'password_hash user) ""))
            (propertize "  no password" 'face 'rabbitmq-label) "")
        (if (equal name "guest")
            (propertize "  default account" 'face 'rabbitmq-warn) ""))
      (if mine
          (dolist (p (sort (copy-sequence mine)
                           (lambda (a b) (string< (alist-get 'vhost a)
                                                  (alist-get 'vhost b)))))
            (rabbitmq--insert-permission p))
        (insert (rabbitmq--label
                 (concat "    " (rabbitmq--icon-pad) "(no vhost permissions)\n")))))))

(defun rabbitmq--insert-users (data)
  "Draw the users and permissions in DATA."
  (let ((users (sort (copy-sequence (plist-get data :users))
                     (lambda (a b) (string< (alist-get 'name a)
                                            (alist-get 'name b))))))
    (magit-insert-section (rabbitmq-users)
      (magit-insert-heading (rabbitmq--heading "Users" (length users) 'user))
      (dolist (u users)
        (rabbitmq--insert-user u (plist-get data :permissions)))
      (insert "\n"))))

;;;###autoload
(defun rabbitmq-users (&optional profile)
  "Show users and permissions of PROFILE, or of the current buffer's broker."
  (interactive)
  (let* ((profile (or profile rabbitmq--profile (rabbitmq--read-profile)))
         (buffer (rabbitmq--view-buffer
                  "users" profile 'rabbitmq-users-mode
                  (lambda ()
                    (rabbitmq--redraw
                     (lambda () (list :users (rabbitmq-api-users profile)
                                      :permissions
                                      (rabbitmq-api-permissions profile)))
                     #'rabbitmq--insert-users)))))
    (rabbitmq--open-view buffer)))

(defun rabbitmq--user-at-point ()
  "Return the user name at point, also from one of the user's permissions."
  (pcase (rabbitmq--thing-at-point)
    (`(rabbitmq-user . ,name) name)
    (`(rabbitmq-permission . ,(and `(,user . ,_) _)) user)
    (_ (user-error "No user at point"))))

(defun rabbitmq--read-new-password (name)
  "Read and confirm a non-empty password for user NAME."
  (let ((pw (read-passwd (format "New password for %s: " name) t)))
    (when (string-empty-p pw) (user-error "Empty passwords are refused"))
    pw))

;;;###autoload
(defun rabbitmq-create-user ()
  "Create a user, or overwrite an existing one."
  (interactive)
  (let* ((profile rabbitmq--profile)
         (name (read-string "User name: ")))
    (when (string-empty-p name) (user-error "A user needs a name"))
    (let* ((password (rabbitmq--read-new-password name))
           (tags (string-join
                  (completing-read-multiple
                   "Tags (comma separated, empty for none): "
                   rabbitmq--known-tags)
                  ",")))
      (rabbitmq--api-guard
        (rabbitmq-api-create-user profile name password tags)
        (message "Created user %s" name)
        (rabbitmq-refresh)))))

;;;###autoload
(defun rabbitmq-user-set-password ()
  "Change the password of the user at point; tags and permissions stay."
  (interactive)
  (let* ((profile rabbitmq--profile)
         (name (rabbitmq--user-at-point))
         (password (rabbitmq--read-new-password name)))
    (rabbitmq--api-guard
      (rabbitmq-api-set-password profile name password)
      (message "Changed the password of %s" name))))

;;;###autoload
(defun rabbitmq-user-set-tags ()
  "Change the tags of the user at point; the password is kept."
  (interactive)
  (let* ((profile rabbitmq--profile)
         (name (rabbitmq--user-at-point))
         (current (rabbitmq--user-tags (rabbitmq-api-user profile name)))
         (tags (string-join
                (completing-read-multiple
                 (format "Tags for %s: " name) rabbitmq--known-tags nil nil
                 (string-join current ","))
                ",")))
    (rabbitmq--api-guard
      (rabbitmq-api-set-user-tags profile name tags)
      (message "Tags of %s are now: %s" name (if (string-empty-p tags) "-" tags))
      (rabbitmq-refresh))))

(defun rabbitmq--existing-permission (profile vhost user)
  "Return USER's permission alist on VHOST, or nil."
  (cl-find-if (lambda (p) (and (equal (alist-get 'user p) user)
                               (equal (alist-get 'vhost p) vhost)))
              (rabbitmq-api-permissions profile)))

;;;###autoload
(defun rabbitmq-grant-permissions ()
  "Set the configure, write and read permissions of the user at point.
Point on one of the user's existing permissions edits that one."
  (interactive)
  (let* ((profile rabbitmq--profile)
         (user (rabbitmq--user-at-point))
         (default-vhost (pcase (rabbitmq--thing-at-point)
                          (`(rabbitmq-permission . ,(and `(,_ . ,v) _)) v)))
         (vhost (rabbitmq--read-vhost profile default-vhost))
         (old (rabbitmq--existing-permission profile vhost user))
         (configure (read-string "Configure regexp: "
                                 (or (alist-get 'configure old) ".*")))
         (write (read-string "Write regexp: " (or (alist-get 'write old) ".*")))
         (read (read-string "Read regexp: " (or (alist-get 'read old) ".*"))))
    (rabbitmq--api-guard
      (rabbitmq-api-set-permissions profile vhost user configure write read)
      (message "%s can now configure %s, write %s, read %s on %s"
               user configure write read vhost)
      (rabbitmq-refresh))))

(defun rabbitmq--delete-user (profile name)
  "Delete user NAME on PROFILE after confirmation.
Refuses to delete the account this profile signs in with."
  (when (equal name (rabbitmq-api--prop profile :user))
    (user-error "Refusing to delete `%s': this profile signs in as that user"
                name))
  (when (rabbitmq--confirm "Delete" "user" name
                           "open connections of this user are closed")
    (rabbitmq-api-delete-user profile name)
    (message "Deleted user %s" name)
    (rabbitmq-refresh)))

(defun rabbitmq--revoke-permissions (profile ident)
  "Revoke permission IDENT = (USER . VHOST) on PROFILE after confirmation."
  (when (rabbitmq--confirm "Revoke" "permissions"
                           (format "%s on %s" (car ident) (cdr ident)))
    (rabbitmq-api-delete-permissions profile (cdr ident) (car ident))
    (message "Revoked %s's permissions on %s" (car ident) (cdr ident))
    (rabbitmq-refresh)))

;;;; Generic edit

;;;###autoload
(defun rabbitmq-edit ()
  "Edit the policy, user (its tags) or permission at point."
  (interactive)
  (let ((profile rabbitmq--profile))
    (rabbitmq--api-guard
      (pcase (rabbitmq--thing-at-point)
        (`(rabbitmq-policy . ,ident) (rabbitmq--edit-policy profile ident))
        (`(rabbitmq-user . ,_) (rabbitmq-user-set-tags))
        (`(rabbitmq-permission . ,_) (rabbitmq-grant-permissions))
        (_ (user-error "Nothing editable at point"))))))

(provide 'rabbitmq-admin)
;;; rabbitmq-admin.el ends here
