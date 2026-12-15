;;; gtasks-import.el --- Import Google Tasks into the Denote inbox -*- lexical-binding: t; -*-
;; Tangled from config.org, section "Google Tasks: captura pelo celular"; edit there.
;; Ticket: Doom #18 (20261209T155615).

(require 'org)
(require 'iso8601)
(require 'seq)
(require 'subr-x)

(defvar my/gtasks-directory (expand-file-name "~/Org/gtasks/")
  "org-gtasks account directory, holding .refresh_token (Insync, outside git).")
(defvar my/gtasks-login "petrini@unicamp.br")
(defvar my/gtasks-pass-entry "google/org-gtasks"
  "pass entry: client secret on the first line, `client-id: ...' below.")
(defconst my/gtasks-api "https://tasks.googleapis.com/tasks/v1/lists/@default/tasks")
(defvar my/gtasks--running nil "Non-nil while an import is in flight.")

(declare-function my/capture-inbox-file "config")
(declare-function org-gtasks-find-account-by-name "org-gtasks")
(declare-function org-gtasks-register-account "org-gtasks")
(declare-function org-gtasks-need-auth "org-gtasks")
(declare-function org-gtasks-check-token "org-gtasks")
(declare-function org-gtasks-get-access-token "org-gtasks")
(declare-function org-gtasks-access-token "org-gtasks")
(declare-function org-gtasks-request-auth "org-gtasks")
(declare-function auth-source-pass-get "auth-source-pass")
(declare-function request "request")
(declare-function request-response-status-code "request")
(defvar request-timeout)

;;;; Pure part (tested in ~/Org/tests/gtasks-import/)

(defun my/gtasks--org-date (due)
  "Org date stamp for DUE, an RFC 3339 string.
Google keeps only the date, at 00:00 UTC; read the date part, not the instant,
so that a local zone behind UTC does not move it to the previous day."
  (pcase-let ((`(,y ,m ,d) (mapcar #'string-to-number
                                   (split-string (substring due 0 10) "-"))))
    (format-time-string "<%Y-%m-%d %a>" (encode-time (list 0 0 12 d m y)))))

(defun my/gtasks--entry (task)
  "Org entry for TASK, a plist from the Tasks API, shaped as capture template i."
  (let ((title (string-trim (replace-regexp-in-string
                             "[\n\r]+" " " (or (plist-get task :title) ""))))
        (due (plist-get task :due))
        (updated (plist-get task :updated))
        (notes (string-trim-right (or (plist-get task :notes) ""))))
    (concat "* " (if (string-empty-p title) "(sem título)" title) "\n"
            (when due (concat "DEADLINE: " (my/gtasks--org-date due) "\n"))
            ":PROPERTIES:\n"
            ":CREATED: " (format-time-string
                          "[%Y-%m-%d %a %H:%M]"
                          (if updated (encode-time (iso8601-parse updated)) (current-time)))
            "\n:GTASKS_ID: " (plist-get task :id) "\n"
            ":END:\n"
            ;; A note line starting with * would become a heading.
            (unless (string-empty-p notes)
              (concat (replace-regexp-in-string "^\\*" " *" notes) "\n")))))

(defun my/gtasks--ids-in-file (file)
  "GTASKS_ID values in FILE as saved on disk."
  (with-temp-buffer
    (insert-file-contents file)
    (let (ids)
      (while (re-search-forward "^[ \t]*:GTASKS_ID:[ \t]+\\(\\S-+\\)" nil t)
        (push (match-string 1) ids))
      ids)))

(defun my/gtasks--append (tasks file)
  "Append to FILE the TASKS whose id is not in it yet, save it, return how many.
Refuse when FILE's buffer has unsaved changes."
  (let ((buf (find-file-noselect file)))
    (with-current-buffer buf
      (when (buffer-modified-p)
        (error "%s has unsaved changes; save it and import again"
               (file-name-nondirectory file)))
      (unless (verify-visited-file-modtime buf)
        (revert-buffer t t t))
      (let* ((known (my/gtasks--ids-in-file file))
             (new (seq-remove (lambda (tk) (member (plist-get tk :id) known)) tasks)))
        (when new
          (save-excursion
            (goto-char (point-max))
            (unless (bolp) (insert "\n"))
            (dolist (tk new) (insert (my/gtasks--entry tk))))
          (let ((save-silently t)) (save-buffer)))
        (length new)))))

(defun my/gtasks--on-disk (tasks file)
  "Ids of TASKS present in FILE on disk: the only ones that may be deleted."
  (let ((ids (my/gtasks--ids-in-file file)))
    (seq-filter (lambda (id) (member id ids))
                (mapcar (lambda (tk) (plist-get tk :id)) tasks))))

;;;; Network part

(defun my/gtasks-account ()
  "The org-gtasks account, registered on first use with credentials from pass."
  (require 'org-gtasks)
  (require 'auth-source-pass)
  (or (org-gtasks-find-account-by-name "Unicamp")
      (let ((id (auth-source-pass-get "client-id" my/gtasks-pass-entry))
            (secret (auth-source-pass-get 'secret my/gtasks-pass-entry)))
        (unless (and id secret)
          (user-error "pass entry %s lacks the secret or `client-id:'" my/gtasks-pass-entry))
        (org-gtasks-register-account :name "Unicamp" :directory my/gtasks-directory
                                     :login my/gtasks-login
                                     :client-id id :client-secret secret)
        (org-gtasks-find-account-by-name "Unicamp"))))

(defun my/gtasks-authorize ()
  "Open the browser for the one-time Google login.
The refresh token lands in `my/gtasks-directory'."
  (interactive)
  ;; Bind first: the interpreter looks up the function before evaluating
  ;; arguments, and `my/gtasks-account' is what loads org-gtasks.
  (let ((account (my/gtasks-account)))
    (org-gtasks-request-auth account)))

(defun my/gtasks--request (method url params on-success on-error &optional retried)
  "Call the Tasks API; on 401 refresh the access token once and retry.
A DELETE answered 404/410 counts as done (deleting a parent takes its
subtasks)."
  (let ((account (my/gtasks-account)))
    (request url
      :type method :params params :timeout 20
      :headers `(("Authorization"
                  . ,(concat "Bearer " (or (org-gtasks-access-token account) ""))))
      :parser (lambda ()
                (unless (eobp)
                  (json-parse-buffer :object-type 'plist :array-type 'list
                                     :null-object nil :false-object nil)))
      :success (cl-function
                (lambda (&key data &allow-other-keys) (funcall on-success data)))
      :error (cl-function
              (lambda (&key response error-thrown &allow-other-keys)
                (let ((status (request-response-status-code response)))
                  (cond
                   ((and (equal method "DELETE") (memq status '(404 410)))
                    (funcall on-success nil))
                   ((and (eql status 401) (not retried))
                    (aset account (cl-struct-slot-offset 'org-gtasks 'access-token)
                          (org-gtasks-get-access-token account))
                    (my/gtasks--request method url params on-success on-error t))
                   (t (funcall on-error (format "HTTP %s %S" status error-thrown))))))))))

(defun my/gtasks--fetch (on-done on-error &optional page acc)
  "Pass ON-DONE every open task of the default list, following nextPageToken."
  (my/gtasks--request
   "GET" my/gtasks-api
   `(("showCompleted" . "false") ("maxResults" . "100")
     ,@(when page `(("pageToken" . ,page))))
   (lambda (data)
     (let ((acc (append acc (plist-get data :items)))
           (next (plist-get data :nextPageToken)))
       (if next
           (my/gtasks--fetch on-done on-error next acc)
         (funcall on-done acc))))
   on-error))

(defun my/gtasks--delete (ids on-done on-error &optional n)
  "Delete IDS one after another, then call ON-DONE with how many."
  (let ((n (or n 0)))
    (if (null ids)
        (funcall on-done n)
      (my/gtasks--request
       "DELETE" (concat my/gtasks-api "/" (url-hexify-string (car ids))) nil
       (lambda (_) (my/gtasks--delete (cdr ids) on-done on-error (1+ n)))
       on-error))))

(defun my/gtasks--fail (msg)
  (setq my/gtasks--running nil)
  (message "Google Tasks: falhou (%s); nada foi apagado depois do erro" msg))

(defun my/gtasks-import (&optional verbose)
  "Import the default Google Tasks list into the inbox, then delete it there.
Only open tasks are fetched.  Nothing is deleted on Google unless its id
is in the inbox file on disk.
VERBOSE (interactive) reports also when there was nothing to import."
  (interactive (list t))
  (if my/gtasks--running
      (message "Google Tasks: import já em andamento")
    (condition-case err
        (let ((account (my/gtasks-account))
              (file (my/capture-inbox-file)))
          (if (org-gtasks-need-auth account)
              (message "Google Tasks: sem token; rode M-x my/gtasks-authorize")
            (let ((request-timeout 20)) (org-gtasks-check-token account))
            (setq my/gtasks--running t)
            (my/gtasks--fetch
             (lambda (tasks)
               (condition-case err
                   (let ((added (my/gtasks--append tasks file)))
                     (my/gtasks--delete
                      (my/gtasks--on-disk tasks file)
                      (lambda (n)
                        (setq my/gtasks--running nil)
                        (when (or verbose (> added 0) (> n 0))
                          (message "Google Tasks: %d importadas para o inbox, %d apagadas no Google"
                                   added n)))
                      #'my/gtasks--fail))
                 (error (my/gtasks--fail (error-message-string err)))))
             #'my/gtasks--fail)))
      (error (setq my/gtasks--running nil)
             (message "Google Tasks: %s" (error-message-string err))))))

(provide 'gtasks-import)
;;; gtasks-import.el ends here
