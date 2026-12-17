;;; xjira.el --- Description -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2021 Aleksandar Dimitrov
;;
;;  Redistribution and use in source and binary forms, with or without
;;  modification, are permitted provided that the following conditions
;;  are met:
;;
;;  1. Redistributions of source code must retain the above copyright
;;  notice, this list of conditions and the following disclaimer.
;;
;;  2. Redistributions in binary form must reproduce the above
;;  copyright notice, this list of conditions and the following
;;  disclaimer in the documentation and/or other materials provided
;;  with the distribution.
;;
;;  3. Neither the name of the copyright holder nor the names of its
;;  contributors may be used to endorse or promote products derived
;;  from this software without specific prior written permission.
;;
;;  THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND
;;  CONTRIBUTORS "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES,
;;  INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF
;;  MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
;;  DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS
;;  BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL,
;;  EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED
;;  TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
;;  DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON
;;  ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR
;;  TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF
;;  THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF
;;  SUCH DAMAGE.
;;
;; Author: Aleksandar Dimitrov <code@aleks.bg>
;; Maintainer: Aleksandar Dimitrov <code@aleks.bg>
;; Created: Juli 23, 2021
;; Modified: Juli 23, 2021
;; Version: 0.1.0
;; Keywords: tools, comm
;; Homepage: https://github.com/adimit/xjira
;; Package-Requires: ((emacs "27.1") let-alist auth-source)
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;  Capture Jira-issues as org-mode items.
;;
;;; Description:
;;
;;  First, set `xjira-host' and `xjira-user'. If they're unset, you will be prompted
;;  for their values as soon as you try to use any function.
;;
;;  Use `xjira-org-capture-issue' in your capture templates to capture an org mode
;;  headline from a Jira issue. Using `xjira-get', you can query items from the alist stored in
;;  `xjira--org-capture-latest-issue-result'
;;
;;  Here's an example capture template:
;;
;;     ("j" "Add Jira ticket" entry
;;      (file+headline my-org-work-file "Tasks")
;;      ,(join-lines
;;        '("* TODO %(xjira-org-capture-issue \"MYPROJ\") %(xjira-get 'issue) %(xjira-get 'title)"
;;          "SCHEDULED: %t"
;;          ":PROPERTIES:"
;;          ":REFERENCE: %(eval xjira-host)/browse/%(xjira-get 'issue)"
;;          ":Reporter: %(xjira-get 'reporter)"
;;          ":Parent: [[%(eval xjira-host)/browse/%(xjira-get 'parent)][%(xjira-get 'parent-title)]]"
;;          ":END:"
;;          ""
;;          "%(xjira-get 'description)")))
;;
;;  You can also use `xjira--get-issue' to download issue information from a Jira instance.
;;
;;; Authentication:
;;
;;  Jira supports basic auth using the username:password scheme. Jira Cloud allows you to use the
;;  same basic auth, but you need to use a token instead of your password.
;;  Token based auth will work with SAML and 2FA enabled. Create a Jira Cloud token here:
;;
;;  https://id.atlassian.com/manage-profile/security/api-tokens
;;
;;  Use auth-source to store your secret with your username and password. For example, you can use
;;  pass with an entry like this:
;;
;;    my-super-secret-key
;;    url: https://my-company.atlassian.net
;;    login: my-address@my-company.com
;;
;;; Dependencies:
;;
;;  This library requires Emacs be built with libjansson support.  Use
;;
;;    (functionp 'json-parse-buffer)
;;
;;  to check if yours is.
;;
;;  We also require auth-source.

;;; Code:

(require 'auth-source)
(require 'org)

                                        ; Configuration:

(defvar xjira--org-capture-latest-issue-result nil
  "Stores the latest result of an org capture process.")

(defvar xjira--account-ids (make-hash-table :test #'equal)
  "Cache of Jira account IDs, keyed by a hash of host and credentials.")

(defvar xjira-host nil
  "The protocol and host of your Jira instance, without a final slash, e.g. `http://my-jira'.")

(defvar xjira-user nil
  "Your username on xjira-host, usually your Email, or maybe a nickname.")

(defvar xjira-project nil
  "The short project name for your default project.")

                                        ; Private:

(defun xjira--obj-or-null (obj)
  "Return OBJ as is unless it is :null, in which case return the empty string."
  (if (eq :null obj) "" obj))

(defun xjira--atlassian-markup-to-org (string)
  "Use pandoc to transform STRING from atlassian markup to org mode markup."
  (if (eq string :null)
      string
    (with-temp-buffer
      (call-process-region string nil "pandoc" nil t nil "--from=jira" "--to=org")
      (buffer-string))))

(defun xjira--strip-cr (obj)
  "Strip carriage-returns (^M) from OBJ."
  (if (stringp obj)
      (replace-regexp-in-string "\r" "" obj)
    obj))

(defun xjira--get-url (path host auth)
  "Retrieve PATH using AUTH from HOST."
  (defvar url-request-extra-headers) ; dynamic binding
  (let* ((jira-url (concat host "/rest/api/3/" path))
         (jira-auth (concat "Basic " auth))
         (url-request-extra-headers `(("Content-Type" . "application/json")
                                      ("Authorization" . ,jira-auth))))
    (with-temp-buffer
      (url-insert-file-contents jira-url)
      (json-parse-buffer :object-type 'alist))))

(defun xjira--process-description (str)
  "Process STR to remove unwanted characters."
  (let ((stripped (xjira--strip-cr str)))
    (if (executable-find "pandoc")
        (xjira--atlassian-markup-to-org stripped)
      stripped)))

(defun xjira--get-assignee (assignee)
  "Get name from ASSIGNEE."
  (if (eq :null assignee)
      "Unassigned"
    (let-alist assignee .displayName)))

(defun xjira--parse-issue (issue-data)
  "Parse ISSUE-DATA.
Creates an alist with issue, issue-type, title, reporter, status, and
description fileds.  Also includes a raw field that contains ISSUE-DATA."
  (let-alist issue-data
    `((issue . ,.key)
      (issue-type . ,.fields.issuetype.name)
      (title . ,.fields.summary)
      (reporter . ,.fields.reporter.displayName)
      (description . ,.fields.description)
      (parent . ,.fields.parent.key)
      (parent-title . ,.fields.parent.fields.summary)
      (status . ,.fields.status.name)
      (assignee . ,(xjira--get-assignee .fields.assignee))
      (raw . ,issue-data))))

(defun xjira--get-issue (issue host auth)
  "Fetch ISSUE from HOST using AUTH.
The result is an alist with issue, issue-type, title, reporter and
description assocs."
  (xjira--parse-issue (xjira--get-url (concat "issue/" issue) host auth)))

(defun xjira--get-secret (user host)
  "Get secret on Jira HOST for USER from auth-source.

This will look through auth-source for a match of USER and HOST where
HOST is what's recorded in `xjira-host', but with the protocol stripped,
i.e. just the host name."
  (let* ((secret (plist-get (nth 0 (auth-source-search
                                    :user user
                                    :host (replace-regexp-in-string "^https?://" "" host)))
                            :secret))
         (token (if (functionp secret)
                    (funcall secret)
                  secret)))
    (base64-encode-string (format "%s:%s" user token) 'no-line-break)))                                        ; Public:

(defun xjira--get-project (&optional project)
  "Either return PROJECT or the value of `xjira-project' or prompt for a project."
  (if project project
    (if xjira-project xjira-project
      (read-string "Jira project: "))))

(defun xjira-org-capture-issue (&optional project)
  "Prompt for an issue number and retrieve it from Jira PROJECT.

Will save the issue's details for later use with `xjira-get*' functions.
Will return nil as to allow for calling it at the start of a capture template
without inserting any text."
  (interactive)
  (xjira--with-auth
   (lambda (host auth)
     (let* ((project (xjira--get-project project))
            (issue-number (xjira--prompt-for-issue project))
            (jira-issue (xjira--get-issue issue-number host auth))
            (parent-key (alist-get 'parent jira-issue))
            (parent-issue (xjira--get-issue parent-key host auth))
            (parsed-description "no description for now, sorry"))
       (progn
         (push `(epic . ,(let-alist parent-issue .parent)) jira-issue)
         (push `(epic-title . ,(let-alist parent-issue .parent-title)) jira-issue)
         (push `(description . ,parsed-description) jira-issue))
       (setq xjira--org-capture-latest-issue-result jira-issue))))
  nil)

(defun xjira-make-org-link (issue title)
  "Make an org link for a jira ticket with ISSUE key & TITLE.

Relies on `xjira-host' being defined."
  (concat "[[" xjira-host "/browse/" issue "][" issue ": " title "]]"))

(defun xjira-get (symbol)
  "Get SYMBOL from the last captured Jira ticket."
  (xjira--obj-or-null (alist-get symbol xjira--org-capture-latest-issue-result)))

(defun xjira--prompt-for-issue (project)
  "Prompt for an issue number in PROJECT."
  (let ((prefix (concat project "-")))
    (concat prefix (read-string prefix))))

(defun xjira--with-auth (body)
  "Execute BODY passing variables auth and host to it."
  (let* ((host (if xjira-host xjira-host (read-string "Jira host URL (e.g. http://my-jira): ")))
         (user (if xjira-user xjira-user (read-string "Jira user (e.g. jane@example.com): ")))
         (auth (xjira--get-secret user host)))
    (if auth
        (funcall body host auth)
      (error "Could not find secret in auth-source"))))

(defun xjira--get-issue-key-at-point ()
  "Return the issue key at point in the current org buffer or NIL."
  (let ((link (org-entry-get (point) "REFERENCE" 't)))
    (and
     link
     (string-match (concat xjira-host "/browse/\\([^]]*\\)") link)
     (match-string 1 link))))

(defun xjira-org-insert-link-to-issue (&optional project)
  "Insert an org HTTP link to ISSUE in PROJECT."
  (interactive)
  (xjira--with-auth
   (lambda (host auth)
     (let* ((project (xjira--get-project project))
            (issue-number (xjira--prompt-for-issue project))
            (jira-issue (xjira--get-issue issue-number host auth)))
       (insert (xjira-make-org-link issue-number (alist-get 'title jira-issue)))))))

(defun xjira--get-my-account-id (host auth)
  "Return the account ID of the user authenticated with AUTH on HOST.
Results are cached in `xjira--account-ids'."
  (let ((key (secure-hash 'sha256 (concat host "\0" auth))))
    (or (gethash key xjira--account-ids)
        (puthash key
                 (alist-get 'accountId (xjira--get-url "myself" host auth))
                 xjira--account-ids))))

(defun xjira--assign-issue-to-me (issue host auth)
  "Assign ISSUE to the user authenticated with AUTH on HOST."
  (xjira--send-url "PUT" (concat "issue/" issue "/assignee")
                   `((accountId . ,(xjira--get-my-account-id host auth)))
                   host auth))

(defun xjira--transition-issue (issue host auth)
  "Prompt transition of ISSUE to a new status using HOST & AUTH.
Afterwards, assign ISSUE to the authenticated user."
  (let* ((transitions-url (concat "issue/" issue "/transitions"))
         (completions
          (let-alist (xjira--get-url transitions-url host auth)
            (seq-map (lambda (transition) (let-alist transition `(,.name ,.id))) .transitions)))
         (transition
          (assoc (completing-read "Choose a status: " completions nil 't) completions))
         (post-document `((transition (id . ,(cadr transition))))))
    ;; Assign after transitioning.
    (and (xjira--send-url "POST" transitions-url post-document host auth)
         (xjira--assign-issue-to-me issue host auth)
         (car transition))))

(defun xjira--transition-issue-at-point ()
  "Transition the Jira issue associate with the current subtree."
  (xjira--with-auth
   (lambda (host auth)
     (let ((issue-key (xjira--get-issue-key-at-point)))
       (org-entry-put (point) "Status"
                      (xjira--transition-issue issue-key host auth))
       (org-entry-put (point) "Assignee"
                      (let-alist
                          (xjira--get-issue issue-key host auth)
                        (xjira--get-assignee .raw.fields.assignee)))))))

(defun xjira--transition-issue-in-agenda-line ()
  "Transition the Jira issue associated with the entry on the current agenda line."
  (let ((marker (org-get-at-bol 'org-hd-marker)))
    (unless marker
      (user-error "No Org entry on this agenda line"))
    (org-with-point-at marker
      (unless (xjira--get-issue-key-at-point)
        (user-error "No Jira issue associated with this entry"))
      (xjira--transition-issue-at-point))))

(defun xjira-transition-issue-dwim ()
  "Transition the Jira issue for the current org entry or agenda line."
  (interactive)
  (cond ((derived-mode-p 'org-agenda-mode) (xjira--transition-issue-in-agenda-line))
        ((derived-mode-p 'org-mode) (xjira--transition-issue-at-point))
        (t (user-error "Not in an Org or Org agenda buffer"))))

(defun xjira--send-url (method path body host auth)
  "Send BODY to PATH with HTTP METHOD using AUTH on HOST."
  (defvar url-request-extra-headers) ; dynamic binding
  (defvar url-request-method)
  (defvar url-request-data)
  (let* ((jira-url (concat host "/rest/api/3/" path))
         (jira-auth (concat "Basic " auth))
         (url-request-method method)
         (url-request-data (json-encode body))
         (url-request-extra-headers `(("Content-Type" . "application/json")
                                      ("Authorization" . ,jira-auth))))
    (with-temp-buffer
      (url-insert-file-contents jira-url)
      (buffer-string))))

(provide 'xjira)
;;; xjira.el ends here
