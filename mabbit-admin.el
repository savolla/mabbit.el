;;; mabbit-admin.el --- Policies, users and permissions for mabbit.el  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1") (magit-section "4.0"))
;; Keywords: tools comm
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of mabbit.el.

;;; Commentary:

;; Buffers and commands for administering policies, users and their
;; per-vhost permissions.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'magit-section)
(require 'mabbit-api)
(require 'mabbit-ui)
(require 'mabbit-views)

(defmacro mabbit--api-guard (&rest body)
  "Run BODY, turning `mabbit-api-error' into a `user-error'."
  (declare (indent 0))
  `(condition-case err
       (progn ,@body)
     (mabbit-api-error (user-error "Failed: %s" (cadr err)))))

(define-derived-mode mabbit-policies-mode mabbit-mode "RabbitMQ:Policies"
  "Major mode for the policies buffer.")

(define-derived-mode mabbit-users-mode mabbit-mode "RabbitMQ:Users"
  "Major mode for the users and permissions buffer.")

(defconst mabbit--policy-targets
  '("queues" "classic_queues" "quorum_queues" "streams" "exchanges" "all")
  "Values accepted for a policy's `apply-to'.")

(defun mabbit--vhost-names (profile)
  "Return the names of the vhosts on PROFILE."
  (mapcar (lambda (v) (alist-get 'name v))
          (mabbit--api-guard (mabbit-api-vhosts profile))))

(defun mabbit--read-vhost (profile &optional default)
  "Read a vhost of PROFILE, offering completion; DEFAULT is preselected."
  (let ((names (mabbit--vhost-names profile)))
    (completing-read (format-prompt "Vhost" default) names nil t nil nil
                     (or default (car names)))))

(defun mabbit--view-buffer (kind profile mode refresh)
  "Return the buffer showing KIND (a string) for PROFILE in MODE.
REFRESH redraws it."
  (mabbit--make-buffer (format "*mabbit-%s: %s*" kind (car profile))
                         mode profile refresh))

(defun mabbit--open-view (buffer)
  "Refresh BUFFER, then show it."
  (with-current-buffer buffer (mabbit-refresh))
  (mabbit--display buffer))

;;;; Policies

(defun mabbit--parse-definition (text)
  "Parse the policy definition TEXT, a JSON object, losslessly.
Signal a `user-error' when TEXT is not valid JSON or not an object."
  (unless (string-match-p "\\`[ \t\n]*{" text)
    (user-error "A policy definition must be a JSON object, e.g. {\"max-length\": 1000}"))
  (condition-case err
      (json-parse-string text :object-type 'alist :array-type 'array
                         :null-object :null :false-object :false)
    (error (user-error "Invalid JSON: %s" (error-message-string err)))))

(defun mabbit--policy-sort (a b)
  "Order policies A and B by vhost, then priority (high first), then name."
  (let ((va (alist-get 'vhost a)) (vb (alist-get 'vhost b))
        (pa (or (alist-get 'priority a) 0)) (pb (or (alist-get 'priority b) 0)))
    (cond ((not (equal va vb)) (string< va vb))
          ((/= pa pb) (> pa pb))
          (t (string< (alist-get 'name a) (alist-get 'name b))))))

(defun mabbit--insert-policy (p)
  "Insert policy P as a section."
  (let ((def (alist-get 'definition p)))
    (magit-insert-section (mabbit-policy (cons (alist-get 'vhost p)
                                                 (alist-get 'name p)))
      (magit-insert-heading
        "  " (mabbit--icon 'policy)
        (propertize (mabbit--pad (alist-get 'name p) 28) 'face 'mabbit-name)
        " " (mabbit--pad (alist-get 'apply-to p) 14)
        " " (mabbit--label "prio ")
        (mabbit--pad (format "%s" (or (alist-get 'priority p) 0)) 4)
        " " (mabbit--label (mabbit--pad (alist-get 'vhost p) 12))
        " " (mabbit--label "pattern ")
        (propertize (alist-get 'pattern p) 'face 'font-lock-string-face))
      (dolist (line (split-string
                     (mabbit--fontify-json
                      (or (mabbit--pretty-json (json-serialize (or def '())))
                          "{}"))
                     "\n"))
        (insert "      " line "\n")))))

(defun mabbit--insert-policies (policies)
  "Draw POLICIES."
  (magit-insert-section (mabbit-policies)
    (magit-insert-heading (mabbit--heading "Policies" (length policies) 'policy))
    (if (null policies)
        (insert (mabbit--label "  (none; c p creates one)\n"))
      (dolist (p (sort (copy-sequence policies) #'mabbit--policy-sort))
        (mabbit--insert-policy p)))
    (insert "\n")))

;;;###autoload
(defun mabbit-policies (&optional profile)
  "Show the policies of PROFILE, or of the current buffer's broker."
  (interactive)
  (let* ((profile (or profile mabbit--profile (mabbit--read-profile)))
         (buffer (mabbit--view-buffer
                  "policies" profile 'mabbit-policies-mode
                  (lambda ()
                    (mabbit--redraw
                     (lambda () (mabbit-api-policies profile))
                     #'mabbit--insert-policies)))))
    (mabbit--open-view buffer)))

(defun mabbit--find-policy (profile vhost name)
  "Return the policy NAME of VHOST on PROFILE, or nil."
  (cl-find name (mabbit--api-guard (mabbit-api-policies profile vhost))
           :key (lambda (p) (alist-get 'name p)) :test #'equal))

(defun mabbit--policy-prompt (profile vhost name existing)
  "Ask for the settings of policy NAME in VHOST on PROFILE and save them.
EXISTING is the current policy alist when editing, else nil."
  (let* ((pattern (read-string "Pattern (regexp matching names): "
                               (alist-get 'pattern existing)))
         (target (completing-read "Apply to: " mabbit--policy-targets nil t
                                  nil nil
                                  (or (alist-get 'apply-to existing) "queues")))
         (priority (read-number "Priority: "
                                (or (alist-get 'priority existing) 0)))
         (definition (mabbit--parse-definition
                      (read-string
                       "Definition (JSON): "
                       (if existing
                           (json-serialize (or (alist-get 'definition existing) '()))
                         "{}")))))
    (when (string-empty-p pattern) (user-error "A policy needs a pattern"))
    (condition-case err
        (progn (mabbit-api-put-policy profile vhost name pattern definition
                                        priority target)
               (message "Saved policy %s" name)
               (mabbit-refresh))
      (mabbit-api-error (user-error "Failed: %s" (cadr err))))))

;;;###autoload
(defun mabbit-create-policy ()
  "Create a policy."
  (interactive)
  (let* ((profile mabbit--profile)
         (vhost (mabbit--read-vhost profile (mabbit--current-vhost)))
         (name (read-string "Policy name: ")))
    (when (string-empty-p name) (user-error "A policy needs a name"))
    (when (and (mabbit--find-policy profile vhost name)
               (not (yes-or-no-p (format "Policy `%s' exists; overwrite? " name))))
      (user-error "Cancelled"))
    (mabbit--policy-prompt profile vhost name nil)))

(defun mabbit--edit-policy (profile ident)
  "Edit the policy IDENT = (VHOST . NAME) on PROFILE."
  (let ((existing (or (mabbit--find-policy profile (car ident) (cdr ident))
                      (user-error "Policy %s no longer exists" (cdr ident)))))
    (mabbit--policy-prompt profile (car ident) (cdr ident) existing)))

(defun mabbit--delete-policy (profile ident)
  "Delete policy IDENT = (VHOST . NAME) on PROFILE after confirmation."
  (when (mabbit--confirm "Delete" "policy" (cdr ident)
                           "queues and exchanges matching it lose its settings")
    (mabbit-api-delete-policy profile (car ident) (cdr ident))
    (message "Deleted policy %s" (cdr ident))
    (mabbit-refresh)))

;;;; Users and permissions

(defconst mabbit--known-tags
  '("administrator" "monitoring" "management" "policymaker" "impersonator")
  "User tags offered for completion.")

(defun mabbit--user-tags (user)
  "Return the tags of USER, an API alist, as a list of strings."
  (let ((tags (alist-get 'tags user)))
    (if (stringp tags) (split-string tags "[ ,]+" t) tags)))

(defun mabbit--insert-permission (perm)
  "Insert the permission PERM of one user on one vhost."
  (magit-insert-section (mabbit-permission (cons (alist-get 'user perm)
                                                   (alist-get 'vhost perm)))
    (magit-insert-heading
      "    " (mabbit--icon 'permission) (mabbit--label "vhost ")
      (propertize (mabbit--pad (alist-get 'vhost perm) 14)
                  'face 'mabbit-name)
      (mabbit--label " configure ") (mabbit--perm-cell (alist-get 'configure perm) 14)
      (mabbit--label " write ") (mabbit--perm-cell (alist-get 'write perm) 14)
      (mabbit--label " read ") (mabbit--perm-cell (alist-get 'read perm) 14))))

(defun mabbit--insert-user (user perms)
  "Insert USER, an API alist, with its PERMS."
  (let* ((name (alist-get 'name user))
         (tags (mabbit--user-tags user))
         (mine (cl-remove-if-not (lambda (p) (equal (alist-get 'user p) name))
                                 perms)))
    (magit-insert-section (mabbit-user name)
      (magit-insert-heading
        "  " (mabbit--icon (if (member "administrator" tags) 'admin 'user))
        (propertize (mabbit--pad name 24) 'face 'mabbit-name)
        " " (propertize (mabbit--pad (if tags (string-join tags ",") "-") 36)
                        'face (if (member "administrator" tags)
                                  'mabbit-warn 'mabbit-label))
        (if (string-empty-p (or (alist-get 'password_hash user) ""))
            (propertize "  no password" 'face 'mabbit-label) "")
        (if (equal name "guest")
            (propertize "  default account" 'face 'mabbit-warn) ""))
      (if mine
          (dolist (p (sort (copy-sequence mine)
                           (lambda (a b) (string< (alist-get 'vhost a)
                                                  (alist-get 'vhost b)))))
            (mabbit--insert-permission p))
        (insert (mabbit--label
                 (concat "    " (mabbit--icon-pad) "(no vhost permissions)\n")))))))

(defun mabbit--insert-users (data)
  "Draw the users and permissions in DATA."
  (let ((users (sort (copy-sequence (plist-get data :users))
                     (lambda (a b) (string< (alist-get 'name a)
                                            (alist-get 'name b))))))
    (magit-insert-section (mabbit-users)
      (magit-insert-heading (mabbit--heading "Users" (length users) 'user))
      (dolist (u users)
        (mabbit--insert-user u (plist-get data :permissions)))
      (insert "\n"))))

;;;###autoload
(defun mabbit-users (&optional profile)
  "Show users and permissions of PROFILE, or of the current buffer's broker."
  (interactive)
  (let* ((profile (or profile mabbit--profile (mabbit--read-profile)))
         (buffer (mabbit--view-buffer
                  "users" profile 'mabbit-users-mode
                  (lambda ()
                    (mabbit--redraw
                     (lambda () (list :users (mabbit-api-users profile)
                                      :permissions
                                      (mabbit-api-permissions profile)))
                     #'mabbit--insert-users)))))
    (mabbit--open-view buffer)))

(defun mabbit--user-at-point ()
  "Return the user name at point, also from one of the user's permissions."
  (pcase (mabbit--thing-at-point)
    (`(mabbit-user . ,name) name)
    (`(mabbit-permission . ,(and `(,user . ,_) _)) user)
    (_ (user-error "No user at point"))))

(defun mabbit--read-new-password (name)
  "Read and confirm a non-empty password for user NAME."
  (let ((pw (read-passwd (format "New password for %s: " name) t)))
    (when (string-empty-p pw) (user-error "Empty passwords are refused"))
    pw))

;;;###autoload
(defun mabbit-create-user ()
  "Create a user, or overwrite an existing one."
  (interactive)
  (let* ((profile mabbit--profile)
         (name (read-string "User name: ")))
    (when (string-empty-p name) (user-error "A user needs a name"))
    (let* ((password (mabbit--read-new-password name))
           (tags (string-join
                  (completing-read-multiple
                   "Tags (comma separated, empty for none): "
                   mabbit--known-tags)
                  ",")))
      (mabbit--api-guard
       (mabbit-api-create-user profile name password tags)
       (message "Created user %s" name)
       (mabbit-refresh)))))

;;;###autoload
(defun mabbit-user-set-password ()
  "Change the password of the user at point; tags and permissions stay."
  (interactive)
  (let* ((profile mabbit--profile)
         (name (mabbit--user-at-point))
         (password (mabbit--read-new-password name)))
    (mabbit--api-guard
     (mabbit-api-set-password profile name password)
     (message "Changed the password of %s" name))))

;;;###autoload
(defun mabbit-user-set-tags ()
  "Change the tags of the user at point; the password is kept."
  (interactive)
  (let* ((profile mabbit--profile)
         (name (mabbit--user-at-point))
         (current (mabbit--user-tags
                  (mabbit--api-guard (mabbit-api-user profile name))))
         (tags (string-join
                (completing-read-multiple
                 (format "Tags for %s: " name) mabbit--known-tags nil nil
                 (string-join current ","))
                ",")))
    (mabbit--api-guard
     (mabbit-api-set-user-tags profile name tags)
     (message "Tags of %s are now: %s" name (if (string-empty-p tags) "-" tags))
     (mabbit-refresh))))

(defun mabbit--existing-permission (profile vhost user)
  "Return USER's permission alist on VHOST, or nil."
  (cl-find-if (lambda (p) (and (equal (alist-get 'user p) user)
                               (equal (alist-get 'vhost p) vhost)))
              (mabbit--api-guard (mabbit-api-permissions profile))))

;;;###autoload
(defun mabbit-grant-permissions ()
  "Set the configure, write and read permissions of the user at point.
Point on one of the user's existing permissions edits that one."
  (interactive)
  (let* ((profile mabbit--profile)
         (user (mabbit--user-at-point))
         (default-vhost (pcase (mabbit--thing-at-point)
                          (`(mabbit-permission . ,(and `(,_ . ,v) _)) v)))
         (vhost (mabbit--read-vhost profile default-vhost))
         (old (mabbit--existing-permission profile vhost user))
         (configure (read-string "Configure regexp: "
                                 (or (alist-get 'configure old) ".*")))
         (write (read-string "Write regexp: " (or (alist-get 'write old) ".*")))
         (read (read-string "Read regexp: " (or (alist-get 'read old) ".*"))))
    (mabbit--api-guard
     (mabbit-api-set-permissions profile vhost user configure write read)
     (message "%s can now configure %s, write %s, read %s on %s"
              user configure write read vhost)
     (mabbit-refresh))))

(defun mabbit--delete-user (profile name)
  "Delete user NAME on PROFILE after confirmation.
Refuses to delete the account this profile signs in with."
  (when (equal name (mabbit-api--prop profile :user))
    (user-error "Refusing to delete `%s': this profile signs in as that user"
                name))
  (when (mabbit--confirm "Delete" "user" name
                           "open connections of this user are closed")
    (mabbit-api-delete-user profile name)
    (message "Deleted user %s" name)
    (mabbit-refresh)))

(defun mabbit--revoke-permissions (profile ident)
  "Revoke permission IDENT = (USER . VHOST) on PROFILE after confirmation."
  (when (mabbit--confirm "Revoke" "permissions"
                           (format "%s on %s" (car ident) (cdr ident)))
    (mabbit-api-delete-permissions profile (cdr ident) (car ident))
    (message "Revoked %s's permissions on %s" (car ident) (cdr ident))
    (mabbit-refresh)))

;;;; Generic edit

;;;###autoload
(defun mabbit-edit ()
  "Edit the policy, user (its tags) or permission at point."
  (interactive)
  (let ((profile mabbit--profile))
    (mabbit--api-guard
     (pcase (mabbit--thing-at-point)
       (`(mabbit-policy . ,ident) (mabbit--edit-policy profile ident))
       (`(mabbit-user . ,_) (mabbit-user-set-tags))
       (`(mabbit-permission . ,_) (mabbit-grant-permissions))
       (_ (user-error "Nothing editable at point"))))))

(provide 'mabbit-admin)
;;; mabbit-admin.el ends here
