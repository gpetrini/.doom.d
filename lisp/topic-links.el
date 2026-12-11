;;; topic-links.el --- See also links between Denote topic notes -*- lexical-binding: t; -*-
;; Tangled from config.org, section "Topic notes: See also links"; edit there.
;; Ticket: Workflow #3 (20261210T113357).

(require 'org)

(defvar my/topic-links-directory (expand-file-name "~/Org/")
  "Directory whose top level holds the topic notes.")

(defconst my/topic-links-labels
  '(("amplo" "Narrower" "Broader")
    ("relacionado" "Related" "Related"))
  "Proposal :RELACAO: value, label in the :DE: note, label in the :PARA: note.
\"amplo\" means the :DE: note is broader than the :PARA: note.")

(defconst my/topic-links-cited-by
  (concat "* Cited by\n#+BEGIN: denote-backlinks :not-regexp \"_\\\\("
          (mapconcat #'identity
                     '("ticket" "project" "area" "overview" "review" "help" "inbox"
                       "proposal" "placeholder" "definition" "schoolofthought" "country")
                     "\\\\|")
          "\\\\)\"\n#+END:\n")
  "Backlinks block of a new See also section: no GTD files and no topic types,
which See also already lists.")

(defun my/topic-links--file (id)
  "Return the only file of ID at the top level of `my/topic-links-directory'."
  (let ((hits (directory-files my/topic-links-directory t
                               (concat "\\`" (regexp-quote id) "\\(?:==\\|--\\|__\\).*\\.org\\'"))))
    (unless (= (length hits) 1)
      (user-error "topic-links: %s: %d files in %s" id (length hits) my/topic-links-directory))
    (car hits)))

(defun my/topic-links--title (file)
  "Return the #+title of FILE, or its base name."
  (with-temp-buffer
    (insert-file-contents file)
    (if (re-search-forward "^#\\+title:[ \t]*\\(.+?\\)[ \t]*$" nil t)
        (match-string 1)
      (file-name-base file))))

(defun my/topic-links--id (link)
  "Return the identifier of the first denote: LINK in a string."
  (and link (string-match "denote:\\([0-9]\\{8\\}T[0-9]\\{6\\}\\)" link)
       (match-string 1 link)))

(defun my/topic-links--insert (label target)
  "Insert \"- LABEL: [[denote:TARGET][title]]\" in the See also section.
Work in the current buffer.  When the section is missing, create it at
the end with `my/topic-links-cited-by' and fill that block with
`org-update-dblock' only (never all blocks).
Return non-nil when the buffer changed."
  (let ((line (format "- %s: [[denote:%s][%s]]\n" label target
                      (my/topic-links--title (my/topic-links--file target)))))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (if (not (re-search-forward "^\\* See also[ \t]*$" nil t))
            (progn
              (goto-char (point-max))
              (unless (bolp) (insert "\n"))
              (insert "\n* See also\n" line "\n" my/topic-links-cited-by)
              (when (fboundp 'org-dblock-write:denote-backlinks)
                (re-search-backward "^#\\+BEGIN: denote-backlinks")
                (org-update-dblock))
              t)
          (let* ((beg (line-beginning-position 2))
                 (end (save-excursion
                        (if (re-search-forward "^\\* " nil t) (match-beginning 0) (point-max))))
                 (body (buffer-substring-no-properties beg end)))
            (unless (string-search (format "[[denote:%s]" target) body)
              (let ((kept (string-trim-right body "\n+")))
                (delete-region beg end)
                (goto-char beg)
                (insert kept (if (string-blank-p kept) "" "\n") line "\n"))
              t)))))))

(defun my/topic-links--add-line (file label target)
  "Add the LABEL line for TARGET to FILE and save it.
See `my/topic-links--insert'.
Use the buffer already visiting FILE, if any.  Return non-nil when FILE changed."
  (let* ((open (find-buffer-visiting file))
         (buf (or open (find-file-noselect file))))
    (unwind-protect
        (with-current-buffer buf
          (when (my/topic-links--insert label target)
            (let ((save-silently t)) (save-buffer))
            t))
      (unless open (kill-buffer buf)))))

(defun my/topic-links-apply-pair (a b rel)
  "Link notes A and B (identifiers) in both See also sections.
REL is a key of `my/topic-links-labels'.  Return the number of files changed."
  (let ((labels (or (cdr (assoc rel my/topic-links-labels))
                    (user-error "topic-links: unknown relation %S" rel))))
    (+ (if (my/topic-links--add-line (my/topic-links--file a) (nth 0 labels) b) 1 0)
       (if (my/topic-links--add-line (my/topic-links--file b) (nth 1 labels) a) 1 0))))

(defun my/topic-links-apply-proposals (&optional file dry-run)
  "Apply the DONE level-2 proposals of FILE (default: the current buffer).
A proposal has :DE:, :PARA: and :RELACAO: properties; applied ones get
:APLICADA: with the date and are skipped afterwards.  With DRY-RUN (prefix
argument), only count them.  Return the number of proposals."
  (interactive (list nil current-prefix-arg))
  (with-current-buffer (if file (find-file-noselect file) (current-buffer))
    (save-restriction
      (widen)
      (let ((stamp (format-time-string "[%Y-%m-%d %a %H:%M]"))
            (n 0))
        (org-map-entries
         (lambda ()
           (let ((a (my/topic-links--id (org-entry-get nil "DE")))
                 (b (my/topic-links--id (org-entry-get nil "PARA")))
                 (rel (org-entry-get nil "RELACAO")))
             (when (and a b rel (not (org-entry-get nil "APLICADA")))
               (unless (assoc rel my/topic-links-labels)
                 (user-error "topic-links: :RELACAO: %S at %s" rel (org-get-heading t t t t)))
               (unless dry-run
                 (my/topic-links-apply-pair a b rel)
                 (org-entry-put nil "APLICADA" stamp))
               (setq n (1+ n)))))
         "LEVEL=2+TODO=\"DONE\"")
        (when (and (> n 0) (not dry-run))
          (let ((save-silently t)) (save-buffer)))
        (message "%d proposal(s) %s" n (if dry-run "to apply" "applied"))
        n))))

(provide 'topic-links)
;;; topic-links.el ends here
