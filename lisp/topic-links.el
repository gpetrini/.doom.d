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
                       "proposal" "placeholder" "definition" "schoolofthought" "country" "meeting")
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

;;;; Candidates: signals and exclusions

(require 'cl-lib)
(require 'subr-x)

(defvar my/topic-links-topic-types '("placeholder" "definition")
  "Keywords of the topic notes that receive See also links.")

(defvar my/topic-links-metanote-types '("schoolofthought" "country")
  "Keywords of metanotes by type: no See also, never suggested.")

(defvar my/topic-links-skip-types
  '("ticket" "project" "area" "overview" "review" "help" "inbox" "meeting" "proposal")
  "Keywords of notes that give no evidence (GTD files and proposals).")

(defvar my/topic-links-metanotes
  '("20250204T172907"   ; Empirical
    "20250202T120251"   ; Policy Oriented
    "20250203T184210"   ; Survey Data
    "20240708T155703"   ; Stylized Facts
    "20250202T120026"   ; Review of Literature
    "20250203T181801"   ; Monte Carlo Simulations
    "20250204T190112"   ; Seminal Work
    "20250202T115328"   ; Canonical Models
    "20250202T120807"   ; Innovation bubble ABM (hub)
    "20230216T235156"   ; Panel Data
    "20250202T121415"   ; CATS ABM family
    "20250207T095038"   ; CANVAS (model family)
    "20230216T235216"   ; Conferences and Workshops
    "20250206T151908"   ; Summer Schools
    "20250206T170658"   ; Teaching and Lectures
    "20250205T110047"   ; Historical Events
    "20250202T121337"   ; Econometric
    "20250203T182723"   ; Plotting and Data Visualization
    "20250205T155855"   ; Firm-level
    "20250202T115312"   ; Calibration
    "20250206T192732"   ; Hands-On
    "20250202T120130"   ; Randomized Control Trials
    "20250205T155832"   ; Quantile Regression
    "20250205T175758")  ; Markov-switching
  "Metanotes: topic notes that classify rather than name a subject (method,
data, kind of work, model family, event type) and the hub.  They take no
See also and are never suggested; their backlinks already relate them.
Schools of thought and countries are metanotes by type
(`my/topic-links-metanote-types').")

(defvar my/topic-links-stopwords
  '("and" "the" "for" "with" "from" "into" "model" "theory" "effect"
    "economic" "economics" "economy" "analysi" "approach" "hypothesi")
  "Title words that do not count as shared content.
Compared after `my/topic-links--tokens' (lower case, final s dropped).")

(cl-defstruct (my/topic-links-note (:constructor my/topic-links--make-note)
                                   (:copier nil))
  id file title kws text links mentions up)

(defun my/topic-links--kws (file)
  "Keywords in the Denote name of FILE."
  (let ((name (file-name-nondirectory file)))
    (and (string-match "__\\([^.]+\\)\\.org\\'" name)
         (split-string (match-string 1 name) "_" t))))

(defun my/topic-links--type-p (note types)
  "Non-nil when NOTE has one of the keywords TYPES."
  (cl-intersection (my/topic-links-note-kws note) types :test #'equal))

(defun my/topic-links--topic-p (note)
  "Non-nil when NOTE is a topic note that takes See also links."
  (and (my/topic-links--type-p note my/topic-links-topic-types)
       (not (my/topic-links--type-p note my/topic-links-metanote-types))
       (not (member (my/topic-links-note-id note) my/topic-links-metanotes))))

(defun my/topic-links--pair (a b)
  "Unordered pair of identifiers A and B."
  (if (string< a b) (cons a b) (cons b a)))

(defun my/topic-links--plain-text ()
  "Current buffer text without keyword lines and links, gaps as one space."
  (goto-char (point-min))
  (while (re-search-forward "^#\\+.*$" nil t) (replace-match ""))
  (goto-char (point-min))
  (while (re-search-forward "\\[\\[[^]]*\\]\\(?:\\[[^]]*\\]\\)?\\]" nil t)
    (replace-match " "))
  (string-trim (replace-regexp-in-string "[ \t\n]+" " " (buffer-string))))

(defun my/topic-links--read-note (file)
  "Read FILE into a `my/topic-links-note' without mentions."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((id (substring (file-name-nondirectory file) 0 15))
          (title (progn (goto-char (point-min))
                        (and (re-search-forward "^#\\+title:[ \t]*\\(.+?\\)[ \t]*$" nil t)
                             (match-string 1))))
          links up)
      (goto-char (point-min))
      (while (re-search-forward "denote:\\([0-9]\\{8\\}T[0-9]\\{6\\}\\)" nil t)
        (cl-pushnew (match-string 1) links :test #'equal))
      ;; See also edges of this note, as (BROADER . NARROWER).
      (goto-char (point-min))
      (when (re-search-forward "^\\* See also[ \t]*$" nil t)
        (let ((end (save-excursion
                     (if (re-search-forward "^\\* " nil t) (point) (point-max)))))
          (while (re-search-forward
                  "^- \\(Broader\\|Narrower\\): \\[\\[denote:\\([0-9]\\{8\\}T[0-9]\\{6\\}\\)\\]"
                  end t)
            (push (if (equal (match-string 1) "Broader")
                      (cons (match-string 2) id)
                    (cons id (match-string 2)))
                  up))))
      (my/topic-links--make-note
       :id id :file file :title (or title (file-name-base file))
       :kws (my/topic-links--kws file) :links (delete id links) :up up
       :text (my/topic-links--plain-text)))))

(defun my/topic-links--proposed-pairs (notes)
  "Pairs (see `my/topic-links--pair') in any proposal heading of NOTES."
  (let (pairs)
    (dolist (n notes pairs)
      (when (member "proposal" (my/topic-links-note-kws n))
        (with-temp-buffer
          (insert-file-contents (my/topic-links-note-file n))
          (goto-char (point-min))
          (while (re-search-forward "^:DE:.*?denote:\\([0-9T]\\{15\\}\\)" nil t)
            (let ((a (match-string 1))
                  (end (save-excursion (re-search-forward "^:END:" nil t))))
              (when (re-search-forward "^:PARA:.*?denote:\\([0-9T]\\{15\\}\\)" end t)
                (push (my/topic-links--pair a (match-string 1)) pairs)))))))))

(defun my/topic-links-corpus ()
  "Read the top level of `my/topic-links-directory' into a table id -> note.
Each note also records the topic notes whose titles (of two or more content
words) it mentions without a link; key :proposed holds the pairs of all
proposal files."
  (let ((table (make-hash-table :test #'equal))
        (titles (make-hash-table :test #'equal))
        notes)
    (dolist (f (directory-files my/topic-links-directory t
                                "\\`[0-9]\\{8\\}T[0-9]\\{6\\}.*\\.org\\'"))
      (let ((n (my/topic-links--read-note f)))
        (push n notes)
        (puthash (my/topic-links-note-id n) n table)
        ;; Only titles of two or more content words are searched in prose:
        ;; one-word titles (Inflation, Forecast) match ordinary text.
        (when (and (my/topic-links--type-p n my/topic-links-topic-types)
                   (>= (length (my/topic-links--tokens (my/topic-links-note-title n))) 2))
          (push (my/topic-links-note-id n)
                (gethash (downcase (my/topic-links-note-title n)) titles)))))
    (let ((re (regexp-opt (hash-table-keys titles) 'words))
          (case-fold-search t))
      (dolist (n notes)
        (let ((text (my/topic-links-note-text n)) (i 0) found)
          (while (string-match re text i)
            (dolist (id (gethash (downcase (match-string 0 text)) titles))
              (unless (or (equal id (my/topic-links-note-id n))
                          (member id (my/topic-links-note-links n)))
                (cl-pushnew id found :test #'equal)))
            (setq i (match-end 0)))
          (setf (my/topic-links-note-mentions n) found))))
    (puthash :proposed (my/topic-links--proposed-pairs notes) table)
    table))

(defun my/topic-links--tokens (title)
  "Content words of TITLE: lower case, final s dropped, no stopwords."
  (cl-remove-duplicates
   (cl-remove-if (lambda (w) (or (< (length w) 3) (member w my/topic-links-stopwords)))
                 (mapcar (lambda (w) (if (string-suffix-p "s" w) (substring w 0 -1) w))
                         (split-string (downcase title) "[^[:alnum:]]+" t)))
   :test #'equal))

(defun my/topic-links--edges (corpus)
  "All (BROADER . NARROWER) See also edges of CORPUS."
  (let (edges)
    (maphash (lambda (k n)
               (unless (keywordp k)
                 (dolist (e (my/topic-links-note-up n))
                   (cl-pushnew e edges :test #'equal))))
             corpus)
    edges))

(defun my/topic-links--far (id edges up)
  "Notes two or more steps from ID along EDGES, upwards (Broader) when UP."
  (let ((frontier (list id)) (seen (list id)) (depth 0) far)
    (while frontier
      (setq depth (1+ depth))
      (let (next)
        (dolist (x frontier)
          (dolist (e edges)
            (let ((y (if up (and (equal (cdr e) x) (car e))
                       (and (equal (car e) x) (cdr e)))))
              (when (and y (not (member y seen)))
                (push y seen)
                (push y next)
                (when (>= depth 2) (push y far))))))
        (setq frontier next)))
    far))

(defun my/topic-links--rank (c)
  "Sort key of candidate C: co-citation, co-occurrence, mention, title words."
  (list (plist-get c :co) (plist-get c :cooc) (plist-get c :mention)
        (length (plist-get c :shared))))

(defun my/topic-links--stronger-p (a b)
  "Non-nil when candidate A ranks before B (ties by title)."
  (let ((ka (my/topic-links--rank a)) (kb (my/topic-links--rank b)))
    (while (and ka (= (car ka) (car kb)))
      (setq ka (cdr ka) kb (cdr kb)))
    (if ka (> (car ka) (car kb))
      (string< (plist-get a :title) (plist-get b :title)))))

(defun my/topic-links-candidates (id &optional corpus all)
  "Candidate See also links for topic note ID, strongest first.
CORPUS comes from `my/topic-links-corpus' (read when nil).  A candidate is a
plist: :id :title; :nco, bib notes linking both; :ncooc, other notes that
link or mention both; :co and :cooc, the same with fractional counting (a note
referring to k linkable topics weighs 1/(k-1)); :mention, each title found in
the other note (0 to 2);
:shared, common title words; :rel, :de, :para, proposal fields (\"amplo\"
when the words of one title contain those of the other, the shorter being
broader); :dup, same title words (merge, do not link).
With ALL, also the linkable topic notes without evidence (sorted by title).
Never candidates: metanotes (schools, countries and the hub included),
linked pairs, pairs in any proposal file (rejected or pending) and
Broader/Narrower shortcuts."
  (let* ((corpus (or corpus (my/topic-links-corpus)))
         (x (or (gethash id corpus) (user-error "topic-links: %s not found" id)))
         (proposed (gethash :proposed corpus))
         (edges (my/topic-links--edges corpus))
         (far (append (my/topic-links--far id edges t) (my/topic-links--far id edges nil)))
         (xtok (my/topic-links--tokens (my/topic-links-note-title x)))
         evidence out)
    (unless (my/topic-links--topic-p x)
      (user-error "topic-links: %s is not a topic note, or is a metanote"
                  (my/topic-links-note-title x)))
    ;; Evidence notes as (NOTE LINK-WEIGHT REFER-WEIGHT): fractional counting,
    ;; so a note citing many topics adds little to each of its pairs.
    (maphash (lambda (k n)
               (unless (or (keywordp k)
                           (my/topic-links--type-p
                            n (append my/topic-links-skip-types my/topic-links-topic-types
                                      my/topic-links-metanote-types)))
                 (let* ((topic (lambda (i) (let ((z (gethash i corpus)))
                                             (and z (my/topic-links--topic-p z)))))
                        (kl (cl-count-if topic (my/topic-links-note-links n)))
                        (km (+ kl (cl-count-if topic (my/topic-links-note-mentions n)))))
                   (when (>= km 2)
                     (push (list n (if (>= kl 2) (/ 1.0 (1- kl)) 0) (/ 1.0 (1- km)))
                           evidence)))))
             corpus)
    (maphash
     (lambda (k y)
       (let ((yid (and (not (keywordp k)) (my/topic-links-note-id y))))
         (when (and yid (not (equal yid id))
                    (my/topic-links--topic-p y)
                    (not (member yid (my/topic-links-note-links x)))
                    (not (member id (my/topic-links-note-links y)))
                    (not (member (my/topic-links--pair id yid) proposed))
                    (not (member yid far)))
           (let* ((co 0) (cooc 0) (nco 0) (ncooc 0)
                  (ytok (my/topic-links--tokens (my/topic-links-note-title y)))
                  (shared (cl-intersection xtok ytok :test #'equal))
                  (mention (+ (if (member yid (my/topic-links-note-mentions x)) 1 0)
                              (if (member id (my/topic-links-note-mentions y)) 1 0))))
             (pcase-dolist (`(,z ,wl ,wm) evidence)
               (let ((l (my/topic-links-note-links z)) (m (my/topic-links-note-mentions z)))
                 (cond ((and (member "bib" (my/topic-links-note-kws z))
                             (member id l) (member yid l))
                        (setq nco (1+ nco) co (+ co wl)))
                       ((and (or (member id l) (member id m))
                             (or (member yid l) (member yid m)))
                        (setq ncooc (1+ ncooc) cooc (+ cooc wm))))))
             (when (or all (> co 0) (> cooc 0) (> mention 0) shared)
               (let* ((xin (and shared (null (cl-set-difference xtok ytok :test #'equal))))
                      (yin (and shared (null (cl-set-difference ytok xtok :test #'equal))))
                      (de (if (and yin (not xin)) yid id)))
                 (push (list :id yid :title (my/topic-links-note-title y)
                             :co co :cooc cooc :nco nco :ncooc ncooc
                             :mention mention :shared shared
                             :dup (and xin yin)
                             :rel (if (eq xin yin) "relacionado" "amplo")
                             :de de :para (if (equal de id) yid id))
                       out)))))))
     corpus)
    (sort out #'my/topic-links--stronger-p)))

;;;; Command: suggest links for the topic note in the current buffer

(defvar my/topic-links-decisions "20261211T193037"
  "Identifier of the proposal file where `my/denote-suggest-links' logs decisions.")

(defun my/topic-links--log (state de para rel)
  "Append a STATE (\"DONE\" or \"KILL\") proposal DE, PARA, REL to the decisions file.
DONE entries carry :APLICADA:, since the command writes them at once."
  (let* ((file (my/topic-links--file my/topic-links-decisions))
         (open (find-buffer-visiting file))
         (buf (or open (find-file-noselect file)))
         (stamp (format-time-string "[%Y-%m-%d %a %H:%M]"))
         (td (my/topic-links--title (my/topic-links--file de)))
         (tp (my/topic-links--title (my/topic-links--file para))))
    (unwind-protect
        (with-current-buffer buf
          (save-excursion
            (save-restriction
              (widen)
              (goto-char (point-max))
              (unless (bolp) (insert "\n"))
              (insert (format "** %s %s %s %s\nCLOSED: %s\n:PROPERTIES:\n" state td
                              (if (equal rel "amplo") "é mais amplo que" "é relacionado a")
                              tp stamp)
                      (format ":DE:       [[denote:%s][%s]]\n:PARA:     [[denote:%s][%s]]\n"
                              de td para tp)
                      (format ":RELACAO:  %s\n" rel)
                      (if (equal state "DONE") (format ":APLICADA: %s\n" stamp) "")
                      ":END:\n")))
          (let ((save-silently t)) (save-buffer)))
      (unless open (kill-buffer buf)))))

(defun my/topic-links--annotation (c)
  "Evidence of candidate C as a short string, empty when it has none."
  (let ((parts (delq nil
                     (list (and (> (plist-get c :nco) 0)
                                (format "co %.2f (%d)" (plist-get c :co) (plist-get c :nco)))
                           (and (> (plist-get c :ncooc) 0)
                                (format "cooc %.2f (%d)" (plist-get c :cooc) (plist-get c :ncooc)))
                           (and (> (plist-get c :mention) 0)
                                (format "mention %d" (plist-get c :mention)))
                           (and (plist-get c :shared)
                                (format "title: %s" (string-join (plist-get c :shared) " ")))
                           (and (plist-get c :dup) "merge?")))))
    (if parts (concat "  " (string-join parts " · ")) "")))

(defun my/topic-links--suggested-label (id c)
  "Label, seen from note ID, suggested for candidate C."
  (cond ((equal (plist-get c :rel) "relacionado") "Related")
        ((equal (plist-get c :de) id) "Narrower")
        (t "Broader")))

(defun my/denote-suggest-links ()
  "Suggest See also links for the topic note of the current buffer.
Candidates come strongest first, with their evidence, followed by the other
topic notes that may be linked; type to filter.  The chosen note is linked
on both sides as Related, Broader or Narrower, or rejected; each decision is
logged in the file `my/topic-links-decisions', so rejected pairs do not come
back.  Repeat until an empty answer or \\[keyboard-quit]."
  (interactive)
  (let* ((file (or buffer-file-name (user-error "topic-links: buffer has no file")))
         (id (substring (file-name-nondirectory file) 0
                        (min 15 (length (file-name-nondirectory file))))))
    (unless (and (string-match-p "\\`[0-9]\\{8\\}T[0-9]\\{6\\}\\'" id)
                 (file-equal-p (file-name-directory file) my/topic-links-directory))
      (user-error "topic-links: not a note at the top level of %s" my/topic-links-directory))
    (when (buffer-modified-p) (save-buffer))
    (catch 'done
      (while t
        (let* ((corpus (my/topic-links-corpus))
               (title (my/topic-links-note-title (gethash id corpus)))
               (cands (my/topic-links-candidates id corpus t))
               (counts (make-hash-table :test #'equal))
               table pick c label)
          (dolist (c cands) (cl-incf (gethash (plist-get c :title) counts 0)))
          (setq table (mapcar (lambda (c)
                                (cons (if (> (gethash (plist-get c :title) counts) 1)
                                          (format "%s <%s>" (plist-get c :title) (plist-get c :id))
                                        (plist-get c :title))
                                      c))
                              cands))
          (setq pick (completing-read
                      (format "Link %s to (empty to finish): " title)
                      (lambda (str pred action)
                        (if (eq action 'metadata)
                            `(metadata (display-sort-function . identity)
                                       (cycle-sort-function . identity)
                                       (annotation-function
                                        . ,(lambda (s) (my/topic-links--annotation
                                                        (cdr (assoc s table))))))
                          (complete-with-action action table str pred)))
                      nil t))
          (when (string-empty-p pick) (throw 'done nil))
          (setq c (cdr (assoc pick table))
                label (my/topic-links--suggested-label id c))
          (let* ((y (plist-get c :id))
                 (choice (completing-read
                          (format "%s is, for %s: " pick title)
                          (cons label (remove label '("Related" "Broader" "Narrower" "Reject")))
                          nil t nil nil label)))
            (pcase choice
              ("Reject" (my/topic-links--log "KILL" (plist-get c :de) (plist-get c :para)
                                             (plist-get c :rel)))
              (_ (let ((args (pcase choice
                               ("Related" (list id y "relacionado"))
                               ("Narrower" (list id y "amplo"))
                               ("Broader" (list y id "amplo")))))
                   (apply #'my/topic-links-apply-pair args)
                   (my/topic-links--log "DONE" (nth 0 args) (nth 1 args) (nth 2 args)))))
            (message "%s: %s" pick choice)))))))

;;;; Batch: a proposal file for many notes

(defun my/topic-links-cited (corpus counts)
  "Topic notes of CORPUS cited by a number of bib notes in COUNTS."
  (let ((cites (make-hash-table :test #'equal)) ids)
    (maphash (lambda (k n)
               (when (and (not (keywordp k)) (member "bib" (my/topic-links-note-kws n)))
                 (dolist (l (my/topic-links-note-links n))
                   (puthash l (1+ (gethash l cites 0)) cites))))
             corpus)
    (maphash (lambda (k n)
               (when (and (not (keywordp k)) (my/topic-links--topic-p n)
                          (memq (gethash k cites 0) counts))
                 (push k ids)))
             corpus)
    (sort ids #'string<)))

(defun my/topic-links--slug (title)
  "Denote-style slug of TITLE: lower case, accents kept, words joined by -."
  (string-trim (replace-regexp-in-string "[^[:alnum:]]+" "-" (downcase title)) "-" "-"))

(defun my/topic-links-batch (ids title &optional limit)
  "Write proposal file TITLE with the strongest candidates of each note of IDS.
At most LIMIT (default 10) per note; candidates without evidence are left
out; a pair appears once.  Headings are TODO, grouped by note, with the
evidence as properties; review with DONE or KILL and apply with
`my/topic-links-apply-proposals'.  Return the file."
  (let* ((corpus (my/topic-links-corpus))
         (limit (or limit 10))
         (id (format-time-string "%Y%m%dT%H%M%S"))
         (file (expand-file-name (format "%s--%s__proposal.org" id (my/topic-links--slug title))
                                 my/topic-links-directory))
         (seen nil) (n 0) (notes 0))
    (with-temp-buffer
      (insert (format "#+title:      %s\n#+date:       %s\n#+filetags:   :proposal:\n#+identifier: %s\n\n"
                      title (format-time-string "[%Y-%m-%d %a %H:%M]") id)
              "Gerado por =my/topic-links-batch= (Workflow #3).\n"
              "Revisão: =DONE= aceita, =KILL= rejeita; trocar a relação editando =:RELACAO:= (=amplo=: =:DE:= é mais amplo que =:PARA:=; =relacionado=).\n"
              "Aplicação: =M-x my/topic-links-apply-proposals= neste buffer.\n"
              "Evidência: =:CO:= e =:COOC:= em contagem fracionária (nota que refere k tópicos pesa 1/(k-1)); =:NCO:= e =:NCOOC:= contam as notas; =:MENCAO:= títulos mencionados sem link (0 a 2); =:TITULO:= palavras do título em comum; =:FUNDIR: t= quando os títulos têm as mesmas palavras (fundir, não ligar).\n")
      (dolist (x ids)
        (let ((cands (seq-take (my/topic-links-candidates x corpus) limit))
              (xt (my/topic-links-note-title (gethash x corpus)))
              body)
          (dolist (c cands)
            (let ((pair (my/topic-links--pair x (plist-get c :id))))
              (unless (member pair seen)
                (push pair seen)
                (setq n (1+ n))
                (let ((de (plist-get c :de)) (para (plist-get c :para)))
                  (push (concat
                         (format "** TODO %s %s %s\n:PROPERTIES:\n"
                                 (my/topic-links-note-title (gethash de corpus))
                                 (if (equal (plist-get c :rel) "amplo") "é mais amplo que" "é relacionado a")
                                 (my/topic-links-note-title (gethash para corpus)))
                         (format ":DE:       [[denote:%s][%s]]\n:PARA:     [[denote:%s][%s]]\n"
                                 de (my/topic-links-note-title (gethash de corpus))
                                 para (my/topic-links-note-title (gethash para corpus)))
                         (format ":RELACAO:  %s\n:CO:       %.3f\n:NCO:      %d\n:COOC:     %.3f\n:NCOOC:    %d\n:MENCAO:   %d\n:TITULO:   %s\n"
                                 (plist-get c :rel) (plist-get c :co) (plist-get c :nco)
                                 (plist-get c :cooc) (plist-get c :ncooc) (plist-get c :mention)
                                 (string-join (plist-get c :shared) " "))
                         (if (plist-get c :dup) ":FUNDIR:   t\n" "")
                         ":END:\n")
                        body)))))
          (when body
            (setq notes (1+ notes))
            (insert (format "\n* %s\n" xt) (apply #'concat (nreverse body))))))
      (write-region (point-min) (point-max) file))
    (message "%s: %d proposals for %d of %d notes" (file-name-nondirectory file) n notes (length ids))
    file))

(defun my/topic-links-batch-by-citations (counts title)
  "Write the batch proposal file TITLE for topic notes cited COUNTS times.
COUNTS is read as numbers separated by spaces, e.g. \"0 2\"."
  (interactive (list (mapcar #'string-to-number
                             (split-string (read-string "Citation counts (e.g. 0 2): ")))
                     (read-string "Title: " "Hipernotebook: propostas de ligação do lote ")))
  (find-file (my/topic-links-batch (my/topic-links-cited (my/topic-links-corpus) counts) title)))

;;;; Unlinked mentions in the current note (Doom #29)

(defun my/topic-links-titles ()
  "Alist of (DOWNCASED-TITLE . IDS) of the topic notes that can be searched in prose.
As in `my/topic-links-corpus', only titles of two or more content words."
  (let (titles)
    (dolist (f (directory-files my/topic-links-directory t
                                "\\`[0-9]\\{8\\}T[0-9]\\{6\\}.*\\.org\\'") titles)
      (when (cl-intersection (my/topic-links--kws f) my/topic-links-topic-types :test #'equal)
        (let ((title (downcase (my/topic-links--title f)))
              (id (substring (file-name-nondirectory f) 0 15)))
          (when (>= (length (my/topic-links--tokens title)) 2)
            (push id (alist-get title titles nil nil #'equal))))))))

(defun my/topic-links--prose-p ()
  "Non-nil when the text at point may take a link: paragraph or table, outside
links, code and citations."
  (save-match-data
    (and (memq (org-element-type (org-element-at-point)) '(paragraph table-row))
         (not (memq (org-element-type (org-element-context))
                    '(link code verbatim citation citation-reference))))))

(defun my/topic-links-unlinked-mentions (titles self)
  "First mention of each note of TITLES that the current buffer does not link to.
TITLES is as returned by `my/topic-links-titles'; SELF is the identifier of the
current note.  Return a list of (BEG END IDS), in buffer order."
  (let ((case-fold-search t) seen found)
    (when titles
      (save-excursion
        (goto-char (point-min))
        (while (re-search-forward "denote:\\([0-9]\\{8\\}T[0-9]\\{6\\}\\)" nil t)
          (push (match-string-no-properties 1) seen))
        (goto-char (point-min))
        (let ((re (regexp-opt (mapcar #'car titles) 'words)))
          (while (re-search-forward re nil t)
            (let ((beg (match-beginning 0)) (end (match-end 0))
                  (ids (alist-get (downcase (match-string-no-properties 0)) titles
                                  nil nil #'equal)))
              (when (and (not (member self ids))
                         (not (cl-intersection ids seen :test #'equal))
                         (save-excursion (goto-char beg) (my/topic-links--prose-p)))
                (setq seen (append ids seen))
                (push (list beg end ids) found)))))))
    (nreverse found)))

(defun my/denote-link-mentions ()
  "Offer a denote: link for each topic note mentioned without a link in this buffer.
Only the first mention of each note is offered, and the text stays as the link
description.  The buffer is not saved."
  (interactive)
  (unless (derived-mode-p 'org-mode) (user-error "topic-links: not an Org buffer"))
  (let* ((name (file-name-nondirectory (or buffer-file-name "")))
         (self (and (string-match "\\`[0-9]\\{8\\}T[0-9]\\{6\\}" name) (match-string 0 name)))
         (hits (mapcar (lambda (h) (list (copy-marker (nth 0 h)) (copy-marker (nth 1 h)) (nth 2 h)))
                       (my/topic-links-unlinked-mentions (my/topic-links-titles) self)))
         (ov (make-overlay (point) (point)))
         (linked 0))
    (overlay-put ov 'face 'highlight)
    (unwind-protect
        (save-excursion
          (catch 'quit
            (pcase-dolist (`(,beg ,end ,ids) hits)
              (goto-char beg)
              (org-fold-show-context)
              (move-overlay ov beg end)
              (let ((text (buffer-substring-no-properties beg end)))
                (pcase (read-char-choice (format "Link \"%s\"? (y, n, q) " text) '(?y ?n ?q))
                  (?q (throw 'quit nil))
                  (?y (let ((id (if (cdr ids)
                                    (completing-read (format "Note for \"%s\": " text) ids nil t)
                                  (car ids))))
                        (delete-region beg end)
                        (insert (format "[[denote:%s][%s]]" id text))
                        (cl-incf linked))))))))
      (delete-overlay ov))
    (message "topic-links: %d of %d mentions linked" linked (length hits))))

(provide 'topic-links)
;;; topic-links.el ends here
