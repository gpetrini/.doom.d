;;; gtd-archive.el --- Archiving of Denote GTD files and headings -*- lexical-binding: t; -*-

;; MyOrg#26 Implementar comandos e dblocks de arquivamento.
;; Design: MyOrg#17 Esquema de arquivamento.
;;
;; Commands: `my/denote-archive', `my/denote-unarchive',
;; `my/archive-closed-headings'.
;; Dynamic block views (handled by `org-dblock-write:my-gtd'):
;;   :view archive          review list (closed not archived, archived with open root)
;;   :view archive-warning  overview warning (closed > 14 days, archived with open root)

(require 'cl-lib)
(require 'subr-x)

(defvar my/gtd-archive-warn-days 14
  "A closed project or ticket not archived after this many days triggers the overview warning.")

(defvar my/gtd-archive-heading-days 7
  "Closed headings older than this go to the archive sibling.")

(defconst my/gtd--archive-types '("project" "ticket")
  "Denote file types archived whole into archive/.")

;;;; Files

(defun my/gtd--archive-dir ()
  (expand-file-name "archive/" (denote-directory)))

(defun my/gtd--archived-files ()
  "Project and ticket files inside archive/."
  (seq-filter (lambda (f) (string-match-p "/archive/" f))
              (denote-directory-files
               (format "__\\(?:[[:alnum:]]+_\\)*%s[_.]" (regexp-opt my/gtd--archive-types))
               nil t)))

(defun my/gtd--root-closure (file)
  "Return (STATE . CLOSED-DAYS) of the root heading of FILE.
CLOSED-DAYS is the age in days of the CLOSED timestamp, or nil."
  (with-current-buffer (find-file-noselect file)
    (org-with-wide-buffer
     (goto-char (point-min))
     (unless (org-at-heading-p) (outline-next-heading))
     (when (org-at-heading-p)
       (let ((closed (org-entry-get nil "CLOSED")))
         (cons (org-get-todo-state)
               (and closed (- (org-time-stamp-to-now closed)))))))))

(defun my/gtd--closed-p (state) (member state '("DONE" "KILL")))

(defun my/gtd--archive-check-type (file)
  (unless (seq-intersection (denote-extract-keywords-from-path file) my/gtd--archive-types)
    (user-error "Only project and ticket files are archived: %s" (file-name-nondirectory file))))

(defun my/gtd--move-file (file dir)
  "Move FILE into DIR, keeping its name; update a visiting buffer."
  (let ((new (expand-file-name (file-name-nondirectory file) dir))
        (buf (find-buffer-visiting file)))
    (make-directory dir t)
    (when buf (with-current-buffer buf (save-buffer)))
    (rename-file file new)
    (when buf
      (with-current-buffer buf (set-visited-file-name new t t)))
    (message "Moved to %s" (abbreviate-file-name new))
    new))

(defun my/denote-archive (&optional file)
  "Move the project or ticket FILE (default: current buffer) to archive/."
  (interactive)
  (let ((file (or file (buffer-file-name) (user-error "Buffer is not visiting a file"))))
    (my/gtd--archive-check-type file)
    (when (string-match-p "/archive/" file) (user-error "Already archived"))
    (unless (or (my/gtd--closed-p (car (my/gtd--root-closure file)))
                (yes-or-no-p "Root heading is not DONE/KILL; archive anyway? "))
      (user-error "Aborted"))
    (my/gtd--move-file file (my/gtd--archive-dir))))

(defun my/denote-unarchive (&optional file)
  "Move the archived FILE (default: current buffer) back to the Denote root."
  (interactive)
  (let ((file (or file (buffer-file-name) (user-error "Buffer is not visiting a file"))))
    (unless (string-match-p "/archive/" file) (user-error "Not in archive/"))
    (when (and (my/gtd--closed-p (car (my/gtd--root-closure file)))
               (not (yes-or-no-p "Root heading is still DONE/KILL; unarchive anyway? ")))
      (user-error "Aborted"))
    (my/gtd--move-file file (denote-directory))))

;;;; Headings

(defun my/archive-closed-headings ()
  "Move DONE/KILL headings closed at least `my/gtd-archive-heading-days' ago
to the archive sibling, in area and project files outside archive/.
Root headings are left alone (project files are archived whole)."
  (interactive)
  (require 'org-archive)
  (let ((count 0))
    (dolist (file (my/denote-files-of-type "area" "project"))
      (with-current-buffer (find-file-noselect file)
        (let (points)
          (org-with-wide-buffer
           (org-map-entries
            (lambda ()
              (let ((closed (org-entry-get nil "CLOSED")))
                (when (and (> (org-current-level) 1)
                           (my/gtd--closed-p (org-get-todo-state))
                           closed
                           (<= (org-time-stamp-to-now closed) (- my/gtd-archive-heading-days))
                           (not (org-in-archived-heading-p)))
                  (push (point) points))))
            nil 'file))
          ;; `points' is in reverse buffer order: archive bottom-up so
          ;; earlier positions stay valid.  Skip children of archived parents.
          (let (done)
            (dolist (pos points)
              (goto-char pos)
              (unless (org-in-archived-heading-p)
                (org-archive-to-archive-sibling)
                (cl-incf count)
                (setq done t)))
            (when done (save-buffer))))))
    (message "Archived %d heading(s)" count)
    count))

;;;; Dynamic block views

(defun my/gtd--closed-unarchived ()
  "((FILE STATE DAYS) ...) for closed project/ticket files outside archive/."
  (cl-loop for f in (apply #'my/denote-files-of-type my/gtd--archive-types)
           for (state . days) = (my/gtd--root-closure f)
           when (my/gtd--closed-p state) collect (list f state days)))

(defun my/gtd--archived-open ()
  "((FILE STATE) ...) for archived files whose root is not DONE/KILL."
  (cl-loop for f in (my/gtd--archived-files)
           for state = (car (my/gtd--root-closure f))
           unless (my/gtd--closed-p state) collect (list f (or state "-"))))

(defun my/gtd--view-archive ()
  "Review view: closed not archived, archived with open root."
  (insert "*Fechados não arquivados*\n")
  (my/gtd--table '("Arquivo" "Estado" "Dias desde o fechamento")
                 (mapcar (lambda (r) (list (my/gtd--file-link (nth 0 r)) (nth 1 r)
                                           (if (nth 2 r) (number-to-string (nth 2 r)) "?")))
                         (my/gtd--closed-unarchived)))
  (insert "\n*Arquivados com raiz aberta*\n")
  (my/gtd--table '("Arquivo" "Estado")
                 (mapcar (lambda (r) (list (my/gtd--file-link (nth 0 r)) (nth 1 r)))
                         (my/gtd--archived-open))))

(defun my/gtd--view-archive-warning ()
  "Overview warning; empty when there is nothing to report."
  (let ((old (seq-filter (lambda (r) (and (nth 2 r) (> (nth 2 r) my/gtd-archive-warn-days)))
                         (my/gtd--closed-unarchived)))
        (open (my/gtd--archived-open)))
    (when old
      (insert (format "*Aviso:* fechados há mais de %d dias, não arquivados: %s\n"
                      my/gtd-archive-warn-days
                      (mapconcat (lambda (r) (my/gtd--file-link (car r))) old ", "))))
    (when open
      (insert "*Aviso:* arquivados com raiz aberta: "
              (mapconcat (lambda (r) (my/gtd--file-link (car r))) open ", ") "\n"))))

(provide 'gtd-archive)
;;; gtd-archive.el ends here
