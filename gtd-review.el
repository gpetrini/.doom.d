;;; gtd-review.el --- Weekly review views over Denote GTD files -*- lexical-binding: t; -*-

;; MyOrg#31 Implementar dblocks da revisão semanal.
;; Design: MyOrg#12 Correspondência dos conceitos GTD (arquivo review, sete dblocks).
;;
;; Views (handled by `org-dblock-write:my-gtd'):
;;   :view inbox     headings of the inbox file
;;   :view stalled   open projects without NEXT/STRT/WAIT (own headings or tickets)
;;   :view waiting   WAIT whose follow-up date is past or within a week
;;   :view tickler   ticklers revealed within the next week
;;   :view stale     NEXT stagnant for over `my/gtd-stale-days'
;;   :view someday   headings tagged someday (keyword or not)
;;   :view broken    :BLOCKED_BY: links without target

(require 'cl-lib)
(require 'subr-x)

(defvar my/gtd-review-days 7
  "Look-ahead window, in days, of the waiting and tickler views.")

(defun my/gtd--item-link (it)
  (format "[[%s][%s]]" (plist-get it :link) (plist-get it :heading)))

(defun my/gtd--view-inbox ()
  (my/gtd--table
   '("Item" "Criado")
   (my/gtd--select (my/denote-files-of-type "inbox") '(level 1)
                   (lambda ()
                     (list (replace-regexp-in-string "|" "\\\\vert{}" (org-get-heading t t t t))
                           (my/gtd--date-string (org-entry-get nil "CREATED")))))))

(defun my/gtd--view-stalled (items)
  "Open, visible project roots with no NEXT/STRT/WAIT item pointing to them."
  (my/gtd--table
   '("Projeto" "Estado" "Área")
   (cl-loop for root in items
            for project = (plist-get root :project)
            when (and (plist-get root :root) (equal (plist-get root :file) project)
                      (not (seq-some (lambda (it)
                                       (and (equal (plist-get it :project) project)
                                            (not (and (plist-get it :root)
                                                      (equal (plist-get it :file) project)))
                                            (member (plist-get it :state) '("NEXT" "STRT" "WAIT"))))
                                     items)))
            collect (list (my/gtd--name project) (plist-get root :state)
                          (my/gtd--name (plist-get root :area))))))

(defun my/gtd--view-waiting (items)
  (my/gtd--table
   '("Cobrança" "Item" "Delegado a" "Projeto")
   (mapcar (lambda (it) (list (my/gtd--date-string (plist-get it :date)) (my/gtd--item-link it)
                              (or (plist-get it :delegated) "") (my/gtd--name (plist-get it :project))))
           (my/gtd--sort (seq-filter (lambda (it) (and (equal (plist-get it :state) "WAIT")
                                                       (plist-get it :days)
                                                       (<= (plist-get it :days) my/gtd-review-days)))
                                     items)))))

(defun my/gtd--view-tickler (items)
  "ITEMS must include hidden ones: future ticklers are hidden elsewhere."
  (my/gtd--table
   '("Revela em" "Item" "Projeto" "Área")
   (cl-loop for item in items
            for s = (plist-get item :sched)
            for d = (and s (org-time-stamp-to-now s))
            when (and (plist-get item :tickler)
                      d (< 0 d) (<= d my/gtd-review-days))
            collect (list (my/gtd--date-string s) (my/gtd--item-link item)
                          (my/gtd--name (plist-get item :project)) (my/gtd--name (plist-get item :area))))))

(defun my/gtd--view-stale (items)
  (my/gtd--table
   '("Item" "Projeto" "Área")
   (mapcar (lambda (it) (list (my/gtd--item-link it) (my/gtd--name (plist-get it :project))
                              (my/gtd--name (plist-get it :area))))
           (my/gtd--sort (seq-filter (lambda (it) (plist-get it :stale)) items)))))

(defun my/gtd--view-someday ()
  "Headings with a local someday tag, with or without TODO keyword."
  (my/gtd--table
   '("Item" "Projeto" "Área")
   (mapcar (lambda (it) (list (my/gtd--item-link it) (my/gtd--name (plist-get it :project))
                              (my/gtd--name (plist-get it :area))))
           (my/gtd--select (my/denote-files-of-type "area" "project" "ticket")
                           '(and (tags-local "someday") (not (done)))
                           #'my/gtd--item))))

(defun my/gtd--view-broken (items)
  (my/gtd--table
   '("Item" "Link sem alvo" "Projeto")
   (cl-loop for item in items
            append (cl-loop for b in (plist-get item :blockers)
                            when (equal (cdr b) "quebrado")
                            collect (list (my/gtd--item-link item) (car b)
                                          (my/gtd--name (plist-get item :project)))))))

(provide 'gtd-review)
;;; gtd-review.el ends here
