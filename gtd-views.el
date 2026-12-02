;;; gtd-views.el --- GTD views over Denote files as dynamic blocks -*- lexical-binding: t; -*-

;; MyOrg#25 Implementar dblock e arquivo de overview.
;; Design: MyOrg#15 Desenho do overview; engine: MyOrg#14 Motor das visões.
;;
;; Usage: #+BEGIN: my-gtd :view VIEW [:not-regexp RE]
;; VIEW is one of commitments, overdue, upcoming, areas, blocked, next-by-context
;; or project (open items of the project file holding the block).
;; archive and archive-warning are defined in gtd-archive.el (MyOrg#26);
;; inbox stalled waiting tickler stale someday broken in gtd-review.el (MyOrg#31).

(require 'cl-lib)
(require 'subr-x)

(defvar my/gtd-horizon-days 2
  "Days ahead shown by the commitments and upcoming views.")

(defvar my/gtd-stale-days 21
  "A NEXT item whose last switch to NEXT is older than this is stagnant.")

;;;; Collection

(defun my/gtd--link-file (link)
  "Return (FILE . CUSTOM-ID) for the first denote: link in LINK, or nil."
  (when (and link (string-match "denote:\\([0-9T]+\\)\\(?:::#\\([^]]+\\)\\)?" link))
    (let* ((cid (match-string 2 link))
           (file (denote-get-path-by-id (match-string 1 link))))
      (when file (cons file cid)))))

(defun my/gtd--file-link (file)
  "denote: link to FILE described by its title."
  (format "[[denote:%s][%s]]" (denote-retrieve-filename-identifier file)
          (denote-retrieve-title-or-filename file 'org)))

(defun my/gtd--root-prop (file prop)
  "Value of PROP in the root heading of FILE."
  (with-current-buffer (find-file-noselect file)
    (org-with-wide-buffer
     (goto-char (point-min))
     (unless (org-at-heading-p) (outline-next-heading))
     (and (org-at-heading-p) (org-entry-get nil prop)))))

(defun my/gtd--heading-state (file cid)
  "TODO state of the heading with CUSTOM_ID CID in FILE (root if CID is nil).
Return the symbol `missing' when the heading is not found."
  (with-current-buffer (find-file-noselect file)
    (org-with-wide-buffer
     (let ((pos (if cid (org-find-property "CUSTOM_ID" cid)
                  (goto-char (point-min))
                  (unless (org-at-heading-p) (outline-next-heading))
                  (and (org-at-heading-p) (point)))))
       (if pos (progn (goto-char pos) (org-get-todo-state)) 'missing)))))

(defun my/gtd--hidden-p ()
  "Non-nil if the heading at point or an ancestor is someday or a future tickler."
  (or (member "someday" (org-get-tags))
      (save-excursion
        (cl-loop
         when (and (equal (org-entry-get nil "TICKLER") "t")
                   (let ((s (org-entry-get nil "SCHEDULED")))
                     (and s (> (org-time-stamp-to-now s) 0))))
         return t
         while (org-up-heading-safe)))))

(defun my/gtd--blockers (value)
  "Open or broken blockers in a :BLOCKED_BY: VALUE, as (DESCRIPTION . STATE)."
  (let ((start 0) out)
    (while (and value (string-match org-link-bracket-re value start))
      (let* ((link (match-string 1 value))
             (desc (or (match-string 2 value) link))
             (_ (setq start (match-end 0)))
             (target (my/gtd--link-file link))
             (state (if target (my/gtd--heading-state (car target) (cdr target)) 'missing)))
        (cond ((eq state 'missing) (push (cons desc "quebrado") out))
              ((not (member state org-done-keywords)) (push (cons desc (or state "-")) out)))))
    (nreverse out)))

(defun my/gtd--stale-p ()
  "Non-nil if the NEXT item at point is NEXT for over `my/gtd-stale-days'."
  (let* ((end (save-excursion (outline-next-heading) (point)))
         (last (save-excursion
                 (let (ts)
                   (while (re-search-forward
                           "State \"NEXT\".*?\\(\\[[^]]+\\]\\)" end t)
                     (push (match-string 1) ts))
                   (car (sort ts (lambda (a b) (> (org-time-stamp-to-now a)
                                                  (org-time-stamp-to-now b))))))))
         (ref (or last (org-entry-get nil "CREATED"))))
    (and ref (< (org-time-stamp-to-now ref) (- my/gtd-stale-days)))))

(defun my/gtd--item ()
  "Plist describing the open heading at point (action of `org-ql-select')."
  (let* ((file (buffer-file-name))
         (kw (denote-extract-keywords-from-path file))
         (sched (org-entry-get nil "SCHEDULED"))
         (dl (org-entry-get nil "DEADLINE"))
         (tickler (equal (org-entry-get nil "TICKLER") "t"))
         (date (or dl (unless tickler sched)))
         (project (cond ((member "project" kw) file)
                        ((car (my/gtd--link-file (org-entry-get nil "PROJECT" t))))))
         (area (cond ((member "area" kw) file)
                     ((car (my/gtd--link-file (org-entry-get nil "AREA" t))))
                     (project (car (my/gtd--link-file (my/gtd--root-prop project "AREA"))))))
         (cid (org-entry-get nil "CUSTOM_ID"))
         (state (org-get-todo-state)))
    (list :file file :state state
          :heading (replace-regexp-in-string
                    "|" "\\\\vert{}" (org-get-heading t t t t))
          :link (format "denote:%s%s" (denote-retrieve-filename-identifier file)
                        (if cid (concat "::#" cid) ""))
          :root (= (org-current-level) 1)
          :date date
          :days (and date (org-time-stamp-to-now date))
          :timed (and sched (string-match-p "[0-9]:[0-9]" sched)
                      (equal state "TODO"))
          :sched sched :tickler tickler
          :project project :area area
          :tags (seq-filter (lambda (tag) (string-prefix-p "@" tag)) (org-get-tags))
          :blockers (my/gtd--blockers (org-entry-get nil "BLOCKED_BY"))
          :delegated (org-entry-get nil "DELEGATED_TO")
          :stale (and (equal state "NEXT") (my/gtd--stale-p))
          :hidden (my/gtd--hidden-p))))

(defun my/gtd--select (files query action)
  "`org-ql-select' over FILES; nil when FILES is empty.
\(`org-ql-select' on nil would search the current buffer.)"
  (require 'org-ql)
  (when files (org-ql-select files query :action action)))

(defun my/gtd--items (&optional not-regexp keep-hidden)
  "Open items of area, project and ticket files.
File names matching NOT-REGEXP are excluded; someday and future tickler
items are dropped unless KEEP-HIDDEN."
  (let ((files (seq-remove (lambda (f) (and not-regexp (string-match-p not-regexp f)))
                           (my/denote-files-of-type "area" "project" "ticket"))))
    (seq-remove (lambda (it) (and (not keep-hidden) (plist-get it :hidden)))
                (my/gtd--select files '(todo) #'my/gtd--item))))

;;;; Rendering

(defun my/gtd--date-string (ts)
  "YYYY-MM-DD (and HH:MM if present) of timestamp TS, or empty."
  (if (and ts (string-match "\\([0-9-]\\{10\\}\\)[^]>0-9]*\\([0-9]+:[0-9]+\\)?" ts))
      (string-trim (concat (match-string 1 ts) " " (or (match-string 2 ts) "")))
    ""))

(defun my/gtd--name (file) (if file (my/gtd--file-link file) "-"))

(defun my/gtd--table (header rows)
  "Insert an aligned Org table with HEADER and ROWS (lists of strings)."
  (if (null rows)
      (insert "(nenhum)\n")
    (let ((start (point)))
      (insert "| " (string-join header " | ") " |\n|-\n")
      (dolist (row rows) (insert "| " (string-join row " | ") " |\n"))
      (save-excursion (goto-char start) (org-table-align)))))

(defun my/gtd--sort (items)
  "Sort ITEMS by date (undated last), then heading."
  (sort (copy-sequence items)
        (lambda (a b)
          (let ((da (or (plist-get a :days) most-positive-fixnum))
                (db (or (plist-get b :days) most-positive-fixnum)))
            (if (/= da db) (< da db)
              (string< (plist-get a :heading) (plist-get b :heading)))))))

(defun my/gtd--item-row (it)
  (list (plist-get it :state)
        (my/gtd--date-string (plist-get it :date))
        (my/gtd--name (plist-get it :area))
        (format "[[%s][%s]]" (plist-get it :link) (plist-get it :heading))
        (my/gtd--name (plist-get it :project))
        (mapconcat #'car (plist-get it :blockers) ", ")
        (or (plist-get it :delegated) "")))

(defconst my/gtd--item-header
  '("Estado" "Prazo" "Área" "Item" "Projeto" "Bloqueado por" "Delegado a"))

(defun my/gtd--items-table (items)
  (my/gtd--table my/gtd--item-header (mapcar #'my/gtd--item-row (my/gtd--sort items))))

(defun my/gtd--view-areas (items)
  "One table per area file: one row per open project."
  (dolist (area (sort (my/denote-files-of-type "area")
                      (lambda (a b) (string< (denote-retrieve-title-or-filename a 'org)
                                             (denote-retrieve-title-or-filename b 'org)))))
    (insert "*" (denote-retrieve-title-or-filename area 'org) "*\n")
    (my/gtd--table
     '("Projeto" "Estado" "Próximo prazo" "NEXT abertos" "Bloqueados" "Estagnado")
     (cl-loop
      for root in items
      for project = (plist-get root :project)
      when (and (plist-get root :root) (equal (plist-get root :file) project)
                (equal (plist-get root :area) area))
      collect
      (let* ((own (seq-filter (lambda (it) (equal (plist-get it :project) project)) items))
             (dated (seq-filter (lambda (it) (plist-get it :days)) own))
             (next (car (my/gtd--sort dated))))
        (list (my/gtd--name project)
              (plist-get root :state)
              (if next (my/gtd--date-string (plist-get next :date)) "-")
              (number-to-string (seq-count (lambda (it) (equal (plist-get it :state) "NEXT")) own))
              (number-to-string (seq-count (lambda (it) (plist-get it :blockers)) own))
              (if (seq-some (lambda (it) (plist-get it :stale)) own) ">3 sem" "")))))
    (insert "\n")))

(defun my/gtd--view-next-by-context (items)
  "Undated NEXT items, one table per context tag."
  (let* ((next (seq-filter (lambda (it) (and (equal (plist-get it :state) "NEXT")
                                             (null (plist-get it :date))))
                           items))
         (contexts (sort (delete-dups (mapcan (lambda (it) (copy-sequence (plist-get it :tags))) next))
                         #'string<)))
    (dolist (ctx (append contexts '(nil)))
      (let ((group (seq-filter (lambda (it) (if ctx (member ctx (plist-get it :tags))
                                              (null (plist-get it :tags))))
                               next)))
        (when group
          (insert "*" (or ctx "sem contexto") "*\n")
          (my/gtd--table '("Item" "Projeto" "Área")
                         (mapcar (lambda (it)
                                   (list (format "[[%s][%s]]" (plist-get it :link) (plist-get it :heading))
                                         (my/gtd--name (plist-get it :project))
                                         (my/gtd--name (plist-get it :area))))
                                 (my/gtd--sort group)))
          (insert "\n"))))
    (unless next (insert "(nenhum)\n"))))

(defun org-dblock-write:my-gtd (params)
  "Dynamic block for the GTD views; see the commentary of gtd-views.el."
  (let* ((start (point))
         (view (plist-get params :view))
         (items (unless (memq view '(archive archive-warning inbox someday))
                  (my/gtd--items (plist-get params :not-regexp) (eq view 'tickler))))
         (horizon (lambda (it) (let ((d (plist-get it :days))) (and d (<= 0 d my/gtd-horizon-days))))))
    (pcase view
      ('commitments
       (my/gtd--table
        '("Data/hora" "Área" "Item")
        (mapcar (lambda (it) (list (my/gtd--date-string (plist-get it :sched))
                                   (my/gtd--name (plist-get it :area))
                                   (format "[[%s][%s]]" (plist-get it :link) (plist-get it :heading))))
                (my/gtd--sort (seq-filter (lambda (it) (and (plist-get it :timed) (funcall horizon it)))
                                          items)))))
      ('overdue
       (my/gtd--items-table (seq-filter (lambda (it) (let ((d (plist-get it :days))) (and d (< d 0))))
                                        items)))
      ('upcoming
       (my/gtd--items-table (seq-filter (lambda (it) (and (funcall horizon it) (not (plist-get it :timed))))
                                        items)))
      ('areas (my/gtd--view-areas items))
      ('blocked
       (my/gtd--table
        '("Item bloqueado" "Bloqueado por" "Estado do bloqueador" "Prazo do bloqueado")
        (cl-loop for it in (my/gtd--sort items)
                 append (mapcar (lambda (b)
                                  (list (format "[[%s][%s]]" (plist-get it :link) (plist-get it :heading))
                                        (car b) (cdr b)
                                        (my/gtd--date-string (plist-get it :date))))
                                (plist-get it :blockers)))))
      ('next-by-context (my/gtd--view-next-by-context items))
      ('archive (my/gtd--view-archive))
      ('inbox (my/gtd--view-inbox))
      ('stalled (my/gtd--view-stalled items))
      ('waiting (my/gtd--view-waiting items))
      ('tickler (my/gtd--view-tickler items))
      ('stale (my/gtd--view-stale items))
      ('someday (my/gtd--view-someday))
      ('broken (my/gtd--view-broken items))
      ('archive-warning (my/gtd--view-archive-warning))
      ('project
       (let ((self (buffer-file-name)))
         (my/gtd--items-table (seq-filter (lambda (it) (and (equal (plist-get it :project) self)
                                                            (not (and (plist-get it :root)
                                                                      (equal (plist-get it :file) self)))))
                                          items))))
      (_ (user-error "my-gtd: unknown :view %S" view)))
    (while (and (> (point) start) (eq (char-before) ?\n)) (delete-char -1))))

;;;; Export: denote: links as plain text (MyOrg#15, decision 5)

(defun my/gtd-export-denote-links-as-text (_backend)
  "In buffers with my-gtd blocks, replace denote: links by their description."
  (when (save-excursion (goto-char (point-min))
                        (re-search-forward "^[ \t]*#\\+BEGIN: my-gtd" nil t))
    (goto-char (point-min))
    (while (re-search-forward org-link-bracket-re nil t)
      (when (string-prefix-p "denote:" (match-string 1))
        (replace-match (or (match-string 2) (match-string 1)) t t)))))

(add-hook 'org-export-before-parsing-functions #'my/gtd-export-denote-links-as-text)

(provide 'gtd-views)
;;; gtd-views.el ends here
