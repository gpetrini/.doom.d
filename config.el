;;; config.el -*- lexical-binding: t; -*-
(setq user-full-name "Gabriel Petrini"
      user-mail-address "gpetrinidasilveira@gmail.com")

(setq evil-want-fine-undo t             ; By default while in insert all changes are one big blob. Be more granular
      auto-save-default t               ; Nobody likes to loose work, I certainly don't
      inhibit-compacting-font-caches t  ; When there are lots of glyphs, keep them in memory
                                        ;                                               ; undo-limit 80000000                          ; Raise undo-limit to 80Mb
      truncate-string-ellipsis "…")     ; Unicode ellispis are nicer than "...", and also save /precious/ space

(delete-selection-mode 1)               ; Replace selection when inserting text
(display-time-mode 1)                   ; Enable time in the mode-line
(global-subword-mode 1)                 ; Iterate through CamelCase words

;; Use POSIX shell internally for Emacs subprocesses, while keeping Fish for interactive terminals
(setq shell-file-name (executable-find "bash"))
(setq-default vterm-shell "/usr/bin/fish"
              explicit-shell-file-name "/usr/bin/fish")

(setq
 org-directory "~/Org/"
 org-log-done 'time
 org-export-with-sub-superscripts '{}
 org-export-allow-bind-keywords t
 org-use-sub-superscripts nil
 org-pretty-entities-include-sub-superscripts nil
 )

(map! "C-c C-SPC" #'dabbrev-completion)

;; (setq doom-font (font-spec :family "Yanone Kaffeesatz" :size 16))
(setq  doom-font (font-spec :family "FiraCode Nerd Font" :size 24))
;; (setq  doom-font (font-spec :family "Roboto Mono" :size 25))
;; (setq doom-theme 'doom-material-dark)
;; (setq doom-theme 'doom-dracula)
(setq doom-theme 'doom-vibrant)
;; (setq doom-theme 'doom-challenger-deep)
;; Line numbers are pretty slow all around. The performance boost of
;; disabling them outweighs the utility of always keeping them on.
(setq org-support-shift-select t)
(after! org
  (use-package! ox-extra
    :config
    (ox-extras-activate '(latex-header-blocks ignore-headlines)))
  (setq org-indirect-buffer-display 'dedicated-frame)

  (setq org-todo-keywords
        '((sequence
           "TODO(t)"  ; A task that needs doing & is ready to do
           "NEXT(n)"  ; Next actinable task
           "LOOP(r)"  ; A recurring task
           "STRT(s)"  ; A task that is in progress
           "WAIT(w)"  ; Something external is holding up this task
           "HOLD(h)"  ; This task is paused/on hold because of me
           "IDEA(i)"  ; An unconfirmed and unapproved task or notion
           "|"
           "DONE(d)"  ; Task successfully completed
           "KILL(k)") ; Task was cancelled, aborted, or is no longer applicable
          (sequence
           "[ ](T)"   ; A task that needs doing
           "[-](S)"   ; Task is in progress
           "[?](W)"   ; Task is being held up or paused
           "|"
           "[X](D)")  ; Task was completed
          (sequence
           "TODO(t)"
           "NEXT(n)"
           "WAIT(w)"  ; Something external is holding up this task
           "|"
           "DONE(D)"
           "KILL(k)")
          )) ;; GTD
  )
;; (after! org
;;   (setq org-highlight-latex-and-related nil)
;;   )

(setq
 delete-by-moving-to-trash t)
(setq evil-normal-state-cursor '(box "orange")
      evil-insert-state-cursor '(bar "orange")
      evil-visual-state-cursor '(hollow "orange"))
(setq org-export-headline-levels 5) ; I like nesting

(set-face-foreground 'vertical-border (doom-color 'red))
(setq window-divider-default-bottom-width 4  ; default is 1
      window-divider-default-right-width 4)  ; default is 1

(setq org-src-window-setup 'other-frame)

(custom-set-faces! '(window-divider :foreground "grey"))
;; (use-package! org-modern :after org)
;; (after! org (global-org-modern-mode))

(after! dired-rsync
  (setq dired-rsync-options "-azhuv --info=progress2")
  )


(after! centaur-tabs
(centaur-tabs-mode -1)
 (setq centaur-tabs-height 36
       centaur-tabs-set-icons t
       centaur-tabs-modified-marker "o"
       centaur-tabs-close-button "×"
       centaur-tabs-set-bar 'above
       centaur-tabs-gray-out-icons 'buffer)
 (centaur-tabs-group-by-projectile-project)
)

(add-to-list 'initial-frame-alist '(fullscreen . maximized))

(use-package! graphviz-dot-mode
  :defer t
  :commands graphviz-dot-mode
  :mode ("\\.dot\\'" "\\.gz\\'"))

(setq org-reveal-root "http://cdn.jsdelivr.net/reveal.js/3.0.0/")
(setq org-reveal-mathjax t)

;; (setq ispell-program-name (executable-find "aspell")
;;       ispell-dictionary "en_US")
;; (setq ispell-extra-args '("--sug-mode=ultra" "--lang=en_US"))

;; (setq flyspell-correct-popup t)
;; (after! langtool
;;   (setq langtool-disabled-rules '("WHITESPACE_RULE")
;;         langtool-language-tool-jar "/opt/LanguageTool-5.5/languagetool.jar"
;;         langtool-language-tool-server-jar "/opt/LanguageTool-5.5/languagetool-server.jar"
;;         )
;;   :hook ((text-mode       . flymake-languagetool-load)
;;          (latex-mode      . flymake-languagetool-load)
;;          (org-mode        . flymake-languagetool-load)
;;          (markdown-mode   . flymake-languagetool-load))
;;   )

;; (use-package! eglot-ltex
;;   :defer t
;;   :hook (text-mode . (lambda ()
;;                        (require 'eglot-ltex)
;;                        (eglot-ensure)))
;;   :init
;;   (setq eglot-ltex-server-path "/opt/ltex-ls-16.0.0/bin/ltex-ls"
;;         eglot-ltex-communication-channel 'stdio))         ; 'stdio or 'tcp

(use-package! jinx
  :defer t
  :init
  (add-hook 'doom-init-ui-hook #'global-jinx-mode)
  :config
  ;; Use my custom dictionary
  (setq jinx-languages "en_US")

;; Ignore Org faces
  (dolist (face '(org-quote
                  org-block
                  org-block-begin-line
                  org-block-end-line
                  org-code
                  org-verbatim
                  org-meta-line
                  org-document-info-keyword
                  org-inline-src-block))
    (push face
          (alist-get 'org-mode jinx-exclude-faces)))

  ;; Take over the relevant bindings.
  (after! ispell
    (global-set-key [remap ispell-word] #'jinx-correct))
  (after! evil-commands
    (global-set-key [remap evil-next-flyspell-error] #'jinx-next)
    (global-set-key [remap evil-prev-flyspell-error] #'jinx-previous))
  ;; I prefer for `point' to end up at the start of the word,
  ;; not just after the end.
  (advice-add 'jinx-next :after (lambda (_) (left-word))))

;; (use-package! eglot-grammarly
;;   :defer t  ; defer package loading
;;   :hook ((text-mode org-mode). (lambda ()
;;                                       (require 'eglot-grammarly)
;;                                       (eglot-ensure))))

;; (after! flyspell
;;   (setq flyspell-lazy-idle-seconds 2))

(after! ispell
  ;; Configure `LANG`, otherwise ispell.el cannot find a 'default
  ;; dictionary' even though multiple dictionaries will be configured
  ;; in next line.
  (setenv "LANG" "en_US.UTF-8")
  (setq ispell-program-name "hunspell")
  ;; Configure German, Swiss German, and two variants of English.
  (setq ispell-dictionary "en_US,pt_BR")
  ;; ispell-set-spellchecker-params has to be called
  ;; before ispell-hunspell-add-multi-dic will work
  (ispell-set-spellchecker-params)
  (ispell-hunspell-add-multi-dic "en_US,pt_BR")
  (setq ispell-personal-dictionary "~/.hunspell_personal"))

;; (unless (file-exists-p ispell-personal-dictionary)
;;   (write-region "" nil ispell-personal-dictionary nil 0))

(setq! tree-sitter-load-path '( "/home/gpetrini/.config/emacs/tree-sitter/" "/home/gpetrini/.config/emacs/.local/straight/build-29.3/tree-sitter-langs/bin/" "/home/gpetrini/.tree-sitter/bin/")
       )

(after! python
  (set-eglot-client! '(python-mode python-ts-mode) '("ty" "server")))

(load! "dynare")

(after! magit
  ;; (magit-wip-mode)
  (setq magit-save-repository-buffers nil
        ;; Don't restore the wconf after quitting magit
        magit-inhibit-save-previous-winconf t
        magit-log-arguments '("--graph" "--decorate" "--color")
        magit-delete-by-moving-to-trash t
        git-commit-summary-max-length 120
        magit-diff-refine-hunk 'all
        ))

(add-to-list 'auto-mode-alist '("\\.m$" . matlab-mode))

(setq matlab-shell-command "matlab")
(setq matlab-shell-command-switches (list "-nodesktop"))

;; (setq-hook! 'c-mode-hook +format-inhibit t)
;; (setq-hook! 'c++-mode-hook +format-inhibit t)
(after! cc-mode
  (setq c-basic-offset 4)
  ;; (set-eglot-client! 'cc-mode '("clangd" "-j=3" "--clang-tidy" "--query-driver"))
  (set-eglot-client! '(c-mode c++-mode c++-ts-mode)
                     '("clangd"
                       "-j=8"
                       "--clang-tidy"
                       "--background-index"
                       "--completion-style=detailed"
                       "--suggest-missing-includes"
                       ;; "--compile-commands-dir=."
                       "--query-driver=/usr/bin/g++"))
  )

(setq flymake-cc-command
      '("g++"
        "-fsyntax-only"
        "-ffp-contract=off"
        "-fsanitize=address,undefined"
        "-Wall"
        "-Wextra"
        "-Wuninitialized"
        "-Wshadow"
        "-Wno-unused-parameter"
        "-Wno-unused-variable"
        "-Wno-unused-but-set-variable"
        "-fno-omit-frame-pointer"
        "-D_NW_"
        "-O0"
        "-ggdb3"
        "-Isrc"
        "-I."
        "-"))


(add-to-list 'auto-mode-alist '("\\.h\\'"   . c++-mode))
(add-to-list 'auto-mode-alist '("\\.hpp\\'" . c++-mode))
(add-to-list 'auto-mode-alist '("\\.hxx\\'" . c++-mode))

(after! apheleia-formatters
  (add-to-list 'apheleia-formatters '(ess-r "R" "-s" "--no-save" "--no-restore" "-e" "styler::style_text(readLines(file('stdin')))"))
  (add-to-list 'apheleia-mode-alist '(ess-r-mode . ess-r)))
(after! ess
  (setq ess-use-tracebug nil)
  (setq ess-set-style 'RStudio)
  )

(setq +format-on-save-disabled-modes
      '(emacs-lisp-mode  ; elisp's mechanisms are good enough
        sql-mode         ; sqlformat is currently broken
        tex-mode         ; latexindent is broken
        c-mode
        cc-mode
        c++-mode
        latex-mode))

(after! org
  ;; (setq org-highlight-latex-and-related '(native script entities))
  (setq org-highlight-latex-and-related '(native entities))
  )


(setq org-latex-pdf-process '("LC_ALL=en_US.UTF-8 latexmk -f -pdf -%latex -shell-escape  -interaction=nonstopmode -output-directory=%o %f"))

;; (setq org-latex-pdf-process '("LC_ALL=en_US.UTF-8 latexmk -pdf -%latex -shell-escape -output-directory=%o %f"))
;; (setq org-latex-pdf-process
;;       '("LC_ALL=en_US.UTF-8 latexmk -f -pdf -%latex -shell-escape -interaction=nonstopmode -output-directory=%o %f"
;;         "LC_ALL=en_US.UTF-8 latexmk -f -pdf -%latex -shell-escape -interaction=nonstopmode -output-directory=%o %f"))


(setq reftex-default-bibliography '("~/Org/zotero_refs.bib"))
(setq +latex-viewers '(pdf-tools evince))



;; This would favor yasnippet’s expansion and cursor movement over cdlatex’s expansion and movement, but that shouldn’t matter if you’re not using yasnippet in latex buffers.
(map! :map cdlatex-mode-map
      :i "TAB" #'cdlatex-tab)

;; Backend de codigo-fonte: engraved (engrave-faces). Voltou a ser o backend em
;; 2026-08-31, depois de uma passagem por 'minted -- ver Lectures/docs/adr/0004.
;;
;; O engrave-faces nao analisa codigo: ele carrega o texto num buffer, ativa o
;; modo maior da linguagem, roda o font-lock e le as faces. Duas consequencias,
;; ambas tratadas pelos dois blocos abaixo:
;;
;;   1. Colorir R exige ess-r-mode CARREGADO no Emacs que exporta. O Doom o
;;      carrega sob demanda, entao sem o require explicito o bloco sai
;;      monocromatico -- em lote sempre, e interativamente sempre que nenhum
;;      buffer de R tenha sido aberto na sessao.
;;   2. O ESS desliga por padrao seis grupos de font-lock, entre eles chamadas de
;;      funcao, operadores e delimitadores. Sem religa-los, so o "<-" e o
;;      comentario recebem cor.
;;
;; Vantagem sobre o minted: nada roda fora do Emacs, logo nao ha dependencia de
;; pygmentize, de -shell-escape para o codigo, nem cache _minted-*/ em disco.
(setq org-latex-listings 'engraved
      org-latex-engraved-theme 'doom-one-light)

;; (1) Garante o modo do R na exportacao. Preso ao ox-latex, que so carrega na
;; primeira exportacao -- nao custa nada no arranque do Emacs.
(after! ox-latex
  (require 'ess-r-mode nil t))

;; (2) Religa os grupos de font-lock que o ESS desliga por padrao. Sem isto o
;; engrave-faces colore o R muito menos que o Pygments; com isto, a cobertura
;; fica equivalente (nome de funcao, numeros, operadores, delimitadores, "=").
;; F&T fica de fora de proposito: colorir T e F como constantes ensina o atalho
;; que a boa pratica manda evitar.
(after! ess-r-mode
  (dolist (grupo '(ess-fl-keyword:fun-calls
                   ess-fl-keyword:numbers
                   ess-fl-keyword:operators
                   ess-fl-keyword:delimiters
                   ess-fl-keyword:=))
    (setf (alist-get grupo ess-R-font-lock-keywords) t)))

(setq org-latex-default-packages-alist
      '(
        ("utf8" "inputenc" t)

        ;; ("" "lmodern" nil)
        ("" "mathptmx" nil)
        ("T1" "fontenc" t)

        ("top=3cm, bottom=2cm, left=3cm, right=2cm" "geometry" nil)
        ("" "graphicx" t)
        ("" "longtable" t)
        ("" "float" nil)
        ("" "wrapfig" nil)    ;makes it possible to wrap text around figures
        ("" "rotating" nil)
        ("normalem" "ulem" t)

        ("" "amsmath" t)
        ("" "textcomp" t)
        ("" "marvosym" t)
        ("" "wasysym" t)
        ("" "amssymb" t)
        ("" "amsmath" t)
        ;; ("theorems, skins" "tcolorbox" t)

        ;; Abnt related configuration
        ;; ("style=authoryear,extrayear,uniquename=init,giveninits,justify,repeattitles,doi=false,isbn=false,url=true,minnames=2,maxcitenames=2,natbib=true,backend=biber" "biblatex" t)
        ;; ("style=authoryear,uniquename=init,giveninits,doi=false,isbn=false,url=true,minnames=2,maxcitenames=2,natbib=true,backend=biber" "biblatex" t)
        ;; ("style=abnt,noslsn,extrayear,uniquename=init,giveninits,justify,sccite,
        ;; scbib,repeattitles,doi=false,isbn=false,url=false,maxcitenames=2,
        ;; natbib=true,backend=biber" "biblatex" t)

        ("" "url" nil)
        ;; this is used for syntax highlighting of code
        ;; Desligado: com org-latex-listings em 'engraved o proprio Org injeta o
        ;; preambulo do engrave-faces, e carregar o minted junto so acrescentaria
        ;; a exigencia de -shell-escape e do pygmentize. Descomentar apenas se o
        ;; backend voltar a 'minted, caso em que o pacote passa a ser obrigatorio
        ;; -- o Org nao o injeta sozinho.
        ;; ("" "minted" nil)
        ;; this allows you to use underscores in places like filenames. I still
        ;; wouldn't do it.
        ;; ("strings" "underscore" nil)
        ("linktocpage,pdfstartview=FitH,colorlinks,
linkcolor=blue,anchorcolor=blue,
citecolor=blue,filecolor=blue,menucolor=blue,urlcolor=blue"
         "hyperref" nil)

        ("" "attachfile" nil)

        ("" "xcolor" t)

        ("" "setspace" nil)

        ("" "tikz" t)

        ))

(require 'ox-latex)
;; This is for when you don't want any default packages, and you want
;; to declare them all yourself.
(add-to-list 'org-latex-classes
             '("tese"      ;class-name
               "\\documentclass{gpsabntex}
 [NO-DEFAULT-PACKAGES]
 [PACKAGES]
 [EXTRA]" ;;header-string
               ("\\chapter{%s}" . "\\chapter*{%s}")
               ("\\section{%s}" . "\\section*{%s}")
               ("\\subsection{%s}" . "\\subsection*{%s}")
               ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
               ("\\paragraph{%s}" . "\\paragraph*{%s}")
               ("\\subparagraph{%s}" . "\\subparagraph*{%s}")))

(add-to-list 'org-latex-classes
             '("beamer"
               "\\documentclass[presentation]{beamer}
 [NO-DEFAULT-PACKAGES]
 [PACKAGES]
 [EXTRA]"
               ("\\section{%s}" . "\\section*{%s}")
               ("\\subsection{%s}" . "\\subsection*{%s}")
               ("\\subsubsection{%s}" . "\\subsubsection*{%s}")))


(add-to-list 'org-latex-classes
             '("memorial"
               "\\documentclass[12pt,a4paper,oneside]{memoir}
 [NO-DEFAULT-PACKAGES]
 [PACKAGES]
\\usepackage[T1]{fontenc}
\\usepackage[utf8]{inputenc}
\\usepackage{ebgaramond}
\\usepackage[protrusion=true, expansion=true, final]{microtype}
\\usepackage[scaled]{beramono}
\\usepackage[scaled]{helvet}
\\usepackage[brazilian]{babel}
\\usepackage{url}
\\usepackage{ifthen}
\\usepackage{etaremune}
\\usepackage{csquotes}
\\usepackage{caption}
\\usepackage{float}
\\usepackage{xcolor}
\\usepackage{soul}
\\setlrmarginsandblock{2.5cm}{2.5cm}{*}
\\setulmarginsandblock{2.5cm}{2.5cm}{*}
\\checkandfixthelayout
\\setlength{\\parindent}{1.2em}
\\setlength{\\parskip}{0.5em}
\\linespread{1.12}
\\sethlcolor{yellow!20}
\\aliaspagestyle{chapter}{plain}
\\usepackage[colorlinks=true,linkcolor=black,urlcolor=blue,citecolor=blue,bookmarks=true,bookmarksopen=true,bookmarksnumbered=true]{hyperref}
\\usepackage{bookmark}
\\renewcommand*{\\clearforchapter}{}"
               ("\\chapter{%s}" . "\\chapter*{%s}")
               ("\\section{%s}" . "\\section*{%s}")
               ("\\subsection{%s}" . "\\subsection*{%s}")
               ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
               ("\\paragraph{%s}" . "\\paragraph*{%s}")
               ("\\subparagraph{%s}" . "\\subparagraph*{%s}")))



(add-to-list 'org-latex-classes
             '("memorial-section"
               "\\documentclass[12pt,a4paper,oneside]{memoir}
 [NO-DEFAULT-PACKAGES]
 [PACKAGES]
\\usepackage[T1]{fontenc}
\\usepackage[utf8]{inputenc}
\\usepackage{ebgaramond}
\\usepackage[protrusion=true, expansion=true, final]{microtype}
\\usepackage[scaled]{beramono}
\\usepackage[scaled]{helvet}
\\usepackage[brazilian]{babel}
\\usepackage{url}
\\usepackage{ifthen}
\\usepackage{etaremune}
\\usepackage{csquotes}
\\usepackage{caption}
\\usepackage{float}
\\usepackage{xcolor}
\\usepackage{soul}
\\setlrmarginsandblock{2.5cm}{2.5cm}{*}
\\setulmarginsandblock{2.5cm}{2.5cm}{*}
\\checkandfixthelayout
\\setlength{\\parindent}{1.2em}
\\setlength{\\parskip}{0.5em}
\\linespread{1.12}
\\sethlcolor{yellow!20}
\\aliaspagestyle{chapter}{plain}
\\usepackage[colorlinks=true,linkcolor=black,urlcolor=blue,citecolor=blue,bookmarks=true,bookmarksopen=true,bookmarksnumbered=true]{hyperref}
\\usepackage{bookmark}
\\renewcommand*{\\clearforchapter}{}"
               ("\\section{%s}" . "\\section*{%s}")
               ("\\subsection{%s}" . "\\subsection*{%s}")
               ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
               ("\\paragraph{%s}" . "\\paragraph*{%s}")
               ("\\subparagraph{%s}" . "\\subparagraph*{%s}")))

(setq pdf-annot-activate-created-annotations nil
      pdf-view-display-size 'fit-width
      pdf-view-resize-factor 1.1)


(map!
 :after pdf-tools
 :map pdf-view-mode-map
 :localleader
 "b" #'pdf-history-backward
 "f" #'pdf-history-forward)

(setq! org-cite-csl-styles-dir "~/Zotero/styles")

(setq! ;; FIXME Generalize
 citar-bibliography '("~/Org/zotero_refs.bib")
 citar-library-paths '("/HDD/PDFs/")
 citar-notes-paths '("~/Org")
 )

(setq citar-templates
      '((main . "${author editor:30}     ${date year issued:4}     ${title:48}")
        (preview . "${author editor:30}     ${date year issued:4}     ${title:48}")
        (suffix . "          ${=key= id:15}    ${=type=:12}    ${tags keywords:*}")
        (note . "
#+OPTIONS: num:nil ^:{} toc:nil
#+TITLE: ${author}: (${date year}, ${shortjournal})
#+SUBTITLE: ${author editor}: ${title} - (${date year issued:4}, ${journal shortjournal})
#+BIBLIOGRAPHY: ~/Org/zotero_refs.bib
#+SIGNATURE: ~/Org/zotero_refs.bib
#+cite_export: csl apa.csl


\n* FISH-5SS

\n** 5SS

\n** Background and motivation

\n** Supporting Ideas and hypothesis

\n** Purpose, Relevance, and Contribution

\n** Methodology

\n** Results

\n** Interesting findings and not categorized stuff

\n** Critics

\n** Abstract

#+BEGIN_ABSTRACT
${abstract}
#+END_ABSTRACT

\n* Specific notes
\n* Annotations (zotero)
\n* Additional Backlinks
\n* References"

              )))

(setq enable-remote-dir-locals t)

(use-package! denote
  :defer t
  :config
  (setq
   denote-save-buffers nil
   denote-sort-keywords t
   denote-prompts '(title keywords template)
   denote-date-prompt-use-org-read-date t
   denote-known-keywords '("area" "project" "ticket" "contact" "inbox" "review"
                           "organization" "legacy")
   )
  )

(use-package! denote-sequence
  :after denote
  )

(setq! denote-directory (expand-file-name "~/Org/"))


(use-package! citar-denote
  :defer t
  :init
  (citar-denote-mode)
  )
(defun my-denote-find-journal-file (name)
  "Return denote journal file matching NAME slug, or nil."
  (let ((slug (downcase (replace-regexp-in-string "[^a-z0-9]+" "-" name))))
    (car (denote-directory-files-matching-regexp
          (concat "--" slug ".*__.*journal")))))

(defun my-denote-journal-link-for-template ()
  "For use in denote templates: prompt, find or create journal note, return link line."
  (let* ((name (read-string "Journal: "))
         (file (or (my-denote-find-journal-file name)
                   (let ((f (denote name '("journal") 'org)))
                     (with-current-buffer (find-file-noselect f)
                       (goto-char (point-max))
                       (insert "\n#+BEGIN: denote-backlinks :excluded-dirs-regexp nil :sort-by-component nil :reverse-sort nil :id-only nil :this-heading-only nil :include-date nil :not-regexp \"_toread\"\n#+END:\n")
                       (save-buffer)
                       (kill-buffer))
                     f))))
    (format "- Journal: [[denote:%s][%s]]"
            (denote-retrieve-filename-identifier file)
            name)))

(setq! denote-templates
       '((biblio . "

* Metadata
%(my-denote-journal-link-for-template)
- Abstract: %^{abstract}

* Takeaway

* Related Notes

* FISH-5SS

** Background

** Arguments

** Contribution

** Theoretical

** Empirical

** Model

** Data

** Methodology

** Results

** Observations

** Limitations

** Critique

** Policy

** Future Work

** Related Work

** Literature

** Debate

** Questions

** Definition

** Example

* References")
         (plain . ""))
       citar-denote-template 'biblio)

(setq citar-denote-use-bib-keywords nil)
(setq citar-denote-open-attachment nil)

(use-package! denote-org
  :defer t
  :after org
  )

;; Contacts are headings of the files in ~/Org/contacts/ (MyOrg#29).
(use-package! org-contacts
  :defer t
  :config
  (setq org-contacts-files (my/contact-files)))

;; -------------------------------------------------------------------------
;; Refile e Organização de Notas Cornell no Denote
;; -------------------------------------------------------------------------
(defun my/denote-cornell-extract-pdf-metadata (pdf-path)
  "Extrai metadados do formulário AcroForm de PDF-PATH se disponível.
Retorna uma plist com (:title ... :date ... :dest ... :keywords ...)."
  (let ((py-script
         (concat
          "import pikepdf, sys, json\n"
          "try:\n"
          "    pdf = pikepdf.open(sys.argv[1])\n"
          "    res = {'dest': 'notes', 'title': '', 'date': '', 'keywords': []}\n"
          "    if hasattr(pdf.Root, 'AcroForm') and hasattr(pdf.Root.AcroForm, 'Fields'):\n"
          "        for f in pdf.Root.AcroForm.Fields:\n"
          "            name = str(f.get('/T', ''))\n"
          "            val = f.get('/V', '')\n"
          "            if val is not None:\n"
          "                v_str = str(val).lstrip('/')\n"
          "                if v_str.lower() not in ['off', 'none', 'false', '']:\n"
          "                    if name == 'meeting_topic': res['title'] = str(val)\n"
          "                    elif name == 'meeting_date': res['date'] = str(val)\n"
          "                    elif name.startswith('dest_'): res['dest'] = name[5:]\n"
          "                    elif name.startswith('type_'): res['keywords'].append(name[5:])\n"
          "                    elif name.startswith('tag_'): res['keywords'].append(name[4:])\n"
          "    print(json.dumps(res))\n"
          "except Exception:\n"
          "    print('{}')\n")))
    (condition-case nil
        (let ((output (shell-command-to-string
                       (format "python3 -c %s %s"
                               (shell-quote-argument py-script)
                               (shell-quote-argument (expand-file-name pdf-path))))))
          (when (and output (not (string-empty-p output)))
            (let ((json-data (json-read-from-string output)))
              (list :title (alist-get 'title json-data)
                    :date (alist-get 'date json-data)
                    :dest (alist-get 'dest json-data)
                    :keywords (append (alist-get 'keywords json-data) nil)))))
      (error nil))))

(defun my/denote-cornell-refile (&optional file)
  "Renomeia e move (refile) uma nota PDF para subpastas em `~/Org/`.
Identifica automaticamente campos preenchidos no PDF (se houver) e utiliza o Denote
para gerar o nome padronizado (IDENTIFIER--TITLE__KEYWORDS.pdf).
Pode ser chamado no Dired sobre um arquivo, ou num buffer PDF, ou a partir de `~/Org/inbox/`."
  (interactive
   (list
    (cond
     ((derived-mode-p 'dired-mode)
      (dired-get-filename nil t))
     ((and buffer-file-name (string-equal (file-name-extension buffer-file-name) "pdf"))
      buffer-file-name)
     (t
      (let ((inbox-dir (expand-file-name "inbox/" denote-directory)))
        (read-file-name "Selecione a nota PDF para Refile: "
                        (if (file-directory-p inbox-dir) inbox-dir denote-directory)
                        nil t))))))
  (unless (and file (file-exists-p file))
    (user-error "Nenhum arquivo PDF válido fornecido"))
  (let* ((meta (my/denote-cornell-extract-pdf-metadata file))
         (dest-choices '("notes" "lectures" "reviews" "dossie" "supervisions" "other"))
         (raw-dest (plist-get meta :dest))
         (default-dest (if (and raw-dest (member raw-dest dest-choices)) raw-dest "notes"))
         (dest (completing-read
                (format "Destino do refile (padrão: %s): " default-dest)
                dest-choices nil t nil nil default-dest))
         (default-title (or (plist-get meta :title) ""))
         (title (read-string "Título / Tema da nota: " default-title))
         (raw-keywords (plist-get meta :keywords))
         (default-keywords (if raw-keywords (string-join raw-keywords ",") "meeting"))
         (keywords (denote-keywords-prompt "Palavras-chave: " default-keywords))
         (target-dir (file-name-as-directory (expand-file-name dest denote-directory)))
         (date-val (let ((raw-date (plist-get meta :date)))
                     (if (and raw-date (not (string-empty-p raw-date)))
                         raw-date
                       (format-time-string "%Y-%m-%d" (file-attribute-modification-time (file-attributes file))))))
         (id (denote-get-identifier (denote-valid-date-p date-val)))
         (new-name (denote-format-file-name target-dir id keywords title ".pdf" nil)))
    (unless (file-directory-p target-dir)
      (make-directory target-dir t))
    (rename-file file new-name 1)
    (when (derived-mode-p 'dired-mode)
      (revert-buffer))
    (message "[Denote] Nota movida com sucesso para: %s" new-name)
    (when (y-or-n-p "Criar nota .org correspondente com link para esta anotação?")
      (let* ((org-file (denote title keywords 'org target-dir date-val nil)))
        (with-current-buffer (find-file-noselect org-file)
          (goto-char (point-max))
          (insert (format "\n* Anotação Manuscrita / Ata Original\n- Documento PDF: [[file:%s][%s]]\n"
                          (file-relative-name new-name (file-name-directory org-file))
                          (file-name-nondirectory new-name)))
          (save-buffer))
        (pop-to-buffer (find-file-noselect org-file))))))

(map! :leader
      :desc "Refile Cornell PDF note" "n c" #'my/denote-cornell-refile)

(setq org-agenda-time-grid
      '((daily today require-timed)
        (630 700 730 800 830 900 930 1000 1030 1100 1130
             1200 1230 1300 1330 1400 1430 1500 1530
             1600 1630 1700 1730 1800 1830 1900 1930 2000
             2030 2100 2130 2200 2230
             )
        "......" "----------------"))

(setq org-tag-alist
      '(("@deep"    . ?d)
        ("@email"   . ?e)
        ("@reading" . ?r)
        ("@agenda"  . ?a)
        ("@home"    . ?H)
        ("@office"  . ?o)
        ("@free"    . ?f)))

;;;; Captures and typed Denote files (MyOrg#16 Catálogo de captures)

(defun my/denote-files-of-type (&rest types)
  "Return Denote files outside archive/ whose keywords include one of TYPES."
  (denote-directory-files
   (format "__\\(?:[[:alnum:]]+_\\)*%s[_.]" (regexp-opt types))
   nil t "/archive/"))

(defun my/denote-pick (prompt &rest types)
  "Prompt with PROMPT for a Denote file of one of TYPES; return its path."
  (let ((cands (mapcar (lambda (f) (cons (denote-retrieve-title-or-filename f 'org) f))
                       (apply #'my/denote-files-of-type types))))
    (unless cands
      (user-error "No Denote file with keyword %s" (string-join types " or ")))
    (cdr (assoc (completing-read prompt cands nil t) cands))))

(defun my/denote-link-string (file)
  "Return a denote: link to FILE described by its title."
  (format "[[denote:%s][%s]]"
          (denote-retrieve-filename-identifier file)
          (denote-retrieve-title-or-filename file 'org)))

(defun my/contact-files ()
  "Org files in the contacts/ folder of the Denote directory (MyOrg#29)."
  (directory-files (expand-file-name "contacts/" (denote-directory)) t "\\.org\\'"))

(defun my/contact-links ()
  "Alist of (NAME . LINK) for the level-1 headings with CUSTOM_ID in contacts/.
LINK is a denote: link to the heading, described by NAME (MyOrg#29)."
  (let (links)
    (dolist (file (my/contact-files) (nreverse links))
      (with-current-buffer (find-file-noselect file)
        (org-map-entries
         (lambda ()
           (let ((name (substring-no-properties (org-get-heading t t t t)))
                 (id (org-entry-get nil "CUSTOM_ID")))
             (when id
               (push (cons name (format "[[denote:%s::#%s][%s]]"
                                        (denote-retrieve-filename-identifier file) id name))
                     links))))
         "LEVEL=1")))))

(defun my/contact-pick (prompt)
  "Prompt with PROMPT for a contact; return a denote: link to its heading."
  (let ((cands (my/contact-links)))
    (unless cands (user-error "No contact heading with CUSTOM_ID in contacts/"))
    (cdr (assoc (completing-read prompt cands nil t) cands))))

(defun my/gtd-property-links (property)
  "denote: links offered as values of PROPERTY (MyOrg#27, MyOrg#29).
AREA: area files; PROJECT: project files outside archive/; DELEGATED_TO:
contact headings.  Nil otherwise, so other properties keep their default
completion."
  (if (equal property "DELEGATED_TO")
      (mapcar #'cdr (my/contact-links))
    (let ((type (pcase property ("AREA" "area") ("PROJECT" "project"))))
      (when type
        (mapcar #'my/denote-link-string (my/denote-files-of-type type))))))

(after! org
  (add-hook 'org-property-allowed-value-functions #'my/gtd-property-links))

(defun my/capture-inbox-file ()
  "Return the single Denote inbox file."
  (or (car (my/denote-files-of-type "inbox"))
      (user-error "No Denote file with keyword inbox")))

(defun my/capture-target-file ()
  "Prompt for the area or project file that receives a direct capture."
  (my/denote-pick "Area or project: " "area" "project"))

(defun my/capture-goto-root ()
  "Move to the root heading, so the capture becomes its child."
  (goto-char (point-min))
  (unless (org-at-heading-p) (outline-next-heading))
  (unless (org-at-heading-p) (user-error "No root heading in %s" (buffer-name))))

(defun my/capture--action (keyword head &optional tags planning props)
  "Template for a KEYWORD action with HEAD text, TAGS, PLANNING line and PROPS lines.
Priority and effort are prompted and omitted when left empty."
  (let ((prio (completing-read "Priority (RET = none): " '("A" "B" "C") nil t))
        (effort (read-string "Effort (RET = none): ")))
    (concat "* " keyword " "
            (if (string-empty-p prio) "" (format "[#%s] " prio))
            head (or tags "") "\n"
            (or planning "")
            ":PROPERTIES:\n:CREATED: %U\n"
            (if (string-empty-p effort) "" (format ":EFFORT: %s\n" effort))
            (or props "")
            ":END:\n%i")))

(defun my/capture-next-template ()
  (let ((tags (completing-read-multiple "Contexts (RET = none): "
                                        (mapcar #'car org-tag-alist))))
    (my/capture--action "NEXT" "%?"
                        (when tags (format " :%s:" (string-join tags ":"))))))

(defun my/capture-email-template ()
  (my/capture--action "NEXT" "Email %^{To}: %?" " :@email:"))

(defun my/capture-wait-template ()
  (my/capture--action
   "WAIT" "%?" nil "SCHEDULED: %^{Follow up}t\n"
   (format ":DELEGATED_TO: %s\n"
           (my/contact-pick "Delegated to: "))))

(defun my/capture-contact-file ()
  (or (car (my/contact-files)) (user-error "No Org file in contacts/")))

(defun my/capture-contact-template ()
  "Contact heading whose CUSTOM_ID is the slug of its name (MyOrg#29)."
  (let ((name (read-string "Name (sem acentos): ")))
    (format (concat "* %s\n:PROPERTIES:\n:CUSTOM_ID: %s\n:CREATED: %%U\n"
                    ":NICKNAME: %%^{Nickname}\n:EMAIL: %%^{Email}\n:END:\n%%?")
            name (denote-sluggify-title name))))

(after! org
  (setq org-capture-templates
        '(("i" "Inbox" entry (file my/capture-inbox-file)
           "* %?\n:PROPERTIES:\n:CREATED: %U\n:END:\n%i" :kill-buffer t)
          ("l" "Inbox with link" entry (file my/capture-inbox-file)
           "* %?\n:PROPERTIES:\n:CREATED: %U\n:END:\n%a\n%i" :kill-buffer t)
          ("n" "NEXT action" entry
           (file+function my/capture-target-file my/capture-goto-root)
           (function my/capture-next-template) :kill-buffer t)
          ("e" "Email to write" entry
           (file+function my/capture-target-file my/capture-goto-root)
           (function my/capture-email-template) :kill-buffer t)
          ("w" "WAIT (delegated)" entry
           (file+function my/capture-target-file my/capture-goto-root)
           (function my/capture-wait-template) :kill-buffer t)
          ("t" "Tickler" entry
           (file+function my/capture-target-file my/capture-goto-root)
           "* TODO %?\nSCHEDULED: %^{Tickle on}t\n:PROPERTIES:\n:CREATED: %U\n:TICKLER: t\n:END:\n%i"
           :kill-buffer t)
          ("d" "Commitment (timed)" entry
           (file+function my/capture-target-file my/capture-goto-root)
           "* TODO %?\nSCHEDULED: %^{When}T\n:PROPERTIES:\n:CREATED: %U\n:END:\n%i"
           :kill-buffer t)
          ("c" "Contact" entry (file my/capture-contact-file)
           (function my/capture-contact-template) :kill-buffer t))))

(defun my/denote-new (type)
  "Create a Denote file of TYPE with its root heading.
TYPE is one of area, project, ticket or meeting; further keywords are
prompted.  Contacts are headings in contacts/, captured with key c."
  (interactive
   (list (completing-read "Type: " '("area" "project" "ticket" "meeting") nil t)))
  (let* ((title (denote-title-prompt))
         (keywords (delete-dups (cons type (denote-keywords-prompt))))
         (created (format ":CREATED: %s\n" (format-time-string (org-time-stamp-format t t))))
         (root
          (pcase type
            ("area" (format "* %s\n:PROPERTIES:\n%s:END:\n" title created))
            ("project"
             (format "* TODO %s\n:PROPERTIES:\n%s:AREA: %s\n:END:\n" title created
                     (my/denote-link-string (my/denote-pick "Area: " "area"))))
            ("ticket"
             (let ((parent (my/denote-pick "Area or project: " "area" "project")))
               (format "* TODO %s\n:PROPERTIES:\n%s:%s: %s\n:END:\n" title created
                       (if (member "project" (denote-extract-keywords-from-path parent))
                           "PROJECT" "AREA")
                       (my/denote-link-string parent))))
            ("meeting" (format "* %s\n:PROPERTIES:\n%s:END:\n" title created))))
         (denote-templates (cons (cons 'my-root root) denote-templates)))
    (denote title keywords 'org nil nil 'my-root)))

(map! :leader :desc "New typed Denote file" "n k" #'my/denote-new)

(setq org-agenda-files '("~/Dropbox/GTD/" "~/Dropbox/GTD/gcal/"))

;; This affects tasks blocked by subtasks
(after! org-agenda
  (set-face-attribute 'org-agenda-dimmed-todo-face nil
                      :foreground "#357ABD"
                      :weight 'normal
                      :slant 'italic))

(use-package! org-super-agenda
 :after org-agenda
 :init
 (setq org-agenda-include-deadlines t
       ;;       org-agenda-show-future-repeats t
       ;;       ;; org-agenda-repeating-timestamp-show-all t
       org-agenda-skip-scheduled-if-deadline-is-shown t
       ;;       org-agenda-compact-blocks t
       ;;       ;; org-agenda-show-all-dates t
       org-agenda-start-day nil
       org-agenda-skip-additional-timestamps-same-entry t
       org-agenda-span 'week
       ;; org-agenda-span 3
       ;;       org-deadline-warning-days 1
       org-agenda-start-on-weekday nil)
 :config
 (org-super-agenda-mode)
 )


(setq org-agenda-custom-commands
     '(
       ("o" "Super view"
        (

         (alltodo "" ((org-agenda-overriding-header "")
                     (org-super-agenda-groups
                      '(
                        (:name "Overdue"
                         :and (:deadline past :todo ("TODO" "NEXT" "WAIT"))
                         :and (:scheduled past :todo ("TODO" "NEXT" "WAIT")))
                        (:discard (:anything t)
                                  )))))
        (agenda "" ((org-agenda-overriding-header "")
                    (org-super-agenda-groups
                     '(
                       (
                        :name "Already Done"
                        :todo "DONE"
                        :log t
                        :order 2
                        )
                       (:name "Due Later"
                        :and (:deadline future :todo ("TODO" "NEXT" "WAIT"))
                        :order 11)
                       (:name "Today"
                        :time-grid t
                        :scheduled today
                        :deadline today
                        :order 1)
                       ))))
        ;; FIXME Add untaggeds
        (alltodo "" ((org-agenda-overriding-header "All TODOs")
                     (org-super-agenda-groups
                      '(
                        (:name "Scheduled Soon"
                         :scheduled future
                         :order 1)
                        (:name "Important"
                         :discard (:tag "Archived")
                         :and (:priority "A" :deadline t)
                         :order 2)
                        (:name "Meetings"
                         :category "Meetings"
                         :discard (:not (:todo ("TODO" "WAITING" "NEXT" )))
                         :order 3)
                        (:name "Concurso"
                         :category "Concurso"
                         :order 3
                         )
                        (:name "MADE"
                         :category "MADE"
                         :order 3
                         )
                        (:name "Reading list"
                         :category "Reading list"
                         :order 4
                         )
                        (:name "Bureaucracy"
                         :category "Bureaucracy"
                         :order 5
                         )
                        (:name "PhD"
                         :category "PhD"
                         :order 5
                         )
                        (:name "Conferences and Workshops"
                         :category "Conferences"
                         :order 5)
                        (:name "Active papers"
                         :category "Paper-related"
                         :property ("ORG_GTD"  "Project")
                         )
                        (:name "Ticklers"
                         :property ("ORG_GTD"  "Tickler")
                         :order 5)
                        (:name "PED"
                         :category "PED"
                         :order 6
                         )
                        (:name "Paper reviews"
                         :category "Paper reviews"
                         :order 8)
                        (:name "YSI Related"
                         :category "YSI"
                         :order 8
                         )
                        (:name "Habits"
                         :property ("ORG_GTD"  "Habit")
                         :order 12)
                        (:name "Home/Chores"
                         :category "Home/Chores"
                         :order 12)
                        (:name "Computer related"
                         :category "Computer-related"
                         :order 13)
                        (:name "Emacs related"
                         :category "Emacs-related"
                         :order 13)
                        (:name "Archive"
                         :tag "Archived"
                         :order 100
                         )
                        (:name "Someday"
                         :property ("ORG_GTD"  "Someday")
                         :order 100)
                        )
                      )
                     )
                 )
        )
       )
      )
    )
(map! :desc "Next line"
     :map org-super-agenda-header-map
     "j" 'org-agenda-next-line)

(map! :desc "Next line"
     :map org-super-agenda-header-map
     "k" 'org-agenda-previous-line)

;; Custom styles for dates in agenda
(custom-set-faces!
  '(org-agenda-date :inherit outline-1 :height 1.15)
  '(org-agenda-date-today :inherit outline-2 :height 1.15)
  '(org-agenda-date-weekend :inherit outline-1 :height 1.15)
  ;; '(org-agenda-date-weekend-today :inherit outline-2 :height 1.15)
  '(org-super-agenda-header :inherit custom-button :weight bold :height 1.05)
  `(link :foreground "orange" :underline nil :background ,(nth 1 (nth 7 doom-themes--colors))))



(setq org-agenda-prefix-format '(
                                 (agenda . " %?-2i %t ")
                                 (todo . "[%e]  %i %-12:c ")
                                 (alltodo . "[%e]  %i %-12:c [%e] ")
                                 (tags . "[%e]  %i %-12:c")
                                 (search . "[%e]  %i %-12:c")))
(setq org-agenda-category-icon-alist
      `(("Teaching" ,(list (nerd-icons-faicon "nf-fa-graduation_cap" :height 0.8)) nil nil :ascent center)
        ("Home" ,(list (nerd-icons-faicon "nf-fa-home" :v-adjust 0.005)) nil nil :ascent center)
        ("inbox" ,(list (nerd-icons-faicon "nf-fa-edit" :height 0.9)) nil nil :ascent center)
        ("PhD" ,(list (nerd-icons-faicon "nf-fa-pen" :height 0.9)) nil nil :ascent center)
        ("paper" ,(list (nerd-icons-faicon "nf-fa-newspaper" :height 0.9)) nil nil :ascent center)
        ("MADE" ,(list (nerd-icons-faicon "nf-fa-dollar" :height 0.9)) nil nil :ascent center)
        ("YSI" ,(list (nerd-icons-faicon "nf-fa-dollar" :height 0.9)) nil nil :ascent center)
        ("package" ,(list (nerd-icons-faicon "nf-fa-box" :height 0.9)) nil nil :ascent center)
        ("Events" ,(list (nerd-icons-faicon "nf-fa-plane_departure" :height 0.9)) nil nil :ascent center)
        ("Computer-related" ,(list (nerd-icons-faicon "nf-fa-computer_mouse" :height 0.9)) nil nil :ascent center)
        ("Github" ,(list (nerd-icons-faicon "nf-fa-github" :height 0.9)) nil nil :ascent center)
        ("Emacs" ,(list (nerd-icons-faicon "nf-fa-computer_mouse" :height 0.9)) nil nil :ascent center)
        ("Docs" ,(list (nerd-icons-faicon "nf-fa-wpforms" :height 0.9)) nil nil :ascent center)
        ("Meeting" ,(list (nerd-icons-faicon "nf-fa-message" :height 0.9)) nil nil :ascent center)
        ("group" ,(list (nerd-icons-faicon "nf-fa-group" :height 0.9)) nil nil :ascent center)
        ("Review" ,(list (nerd-icons-faicon "nf-fa-book_open_reader" :height 0.9)) nil nil :ascent center)
        ("Concurso" ,(list (nerd-icons-faicon "nf-fa-university" :height 0.9)) nil nil :ascent center)
        ("Bureaucracy" ,(list (nerd-icons-faicon "nf-fa-building" :height 0.9)) nil nil :ascent center)
        ("Email" ,(list (nerd-icons-faicon "nf-fa-mail_reply" :height 0.9)) nil nil :ascent center)
        ("Literature update" ,(list (nerd-icons-faicon "nf-fa-rss" :height 0.9)) nil nil :ascent center)
        ("Supervisions" ,(list (nerd-icons-faicon "nf-fa-route" :height 0.9)) nil nil :ascent center)
        ))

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
                    "|" "\\\\vert{}" (org-link-display-format (org-get-heading t t t t)))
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
                     (list (replace-regexp-in-string "|" "\\\\vert{}" (org-link-display-format (org-get-heading t t t t)))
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

(use-package! org-timeblock
  :after org-agenda
  )

(setq
 org-global-properties (quote ((
                                "Effort_ALL" .
                                "0:05 0:10 0:20 0:30 0:45 1:00 1:30 2:00 2:30 3:00 4:00 5:00 6:00 7:00 8:00")))
 )

(defvar my/gcal-enabled-p (file-exists-p "~/.authinfo.gpg")
  "Non-nil on machines where the Google credentials are available.")

(defvar my/gcal-directory "~/Dropbox/GTD/gcal/"
  "Directory holding one org file per synced Google calendar.")

(defvar my/gcal-calendars
  '("personal" "conferences" "teaching" "bureaucracy" "research-groups"
    "supervisions" "reviews" "research" "meetings" "ysi")
  "Slugs of the synced calendars.
Each maps to gcal/<slug>.org and to a `machine gcal:<slug>' line in
~/.authinfo.gpg holding the calendar ID.")

(defvar my/gtd-conflict-regexp "sync-conflict\\|conflicted copy\\|conflito"
  "File-name fragments of Syncthing and Dropbox conflict copies.")

(defun my/gtd-conflicts ()
  "List Dropbox/Syncthing conflict copies under the GTD directory in dired."
  (interactive)
  (let ((files (directory-files-recursively "~/Dropbox/GTD/" my/gtd-conflict-regexp)))
    (if files
        (dired (cons "~/Dropbox/GTD/" files))
      (message "No conflict copies under ~/Dropbox/GTD/"))))

(defun my/gcal-buffers ()
  "Buffers visiting a file under `my/gcal-directory'."
  (seq-filter (lambda (buf)
                (when-let ((file (buffer-file-name buf)))
                  (file-in-directory-p file my/gcal-directory)))
              (buffer-list)))

(defun my/gcal-before-sync (&rest _)
  "Refuse to sync over Syncthing conflicts or unsaved edits; else reload from disk."
  (when (directory-files my/gcal-directory nil my/gtd-conflict-regexp)
    (user-error "org-gcal: resolve the conflict copies in %s first"
                my/gcal-directory))
  (dolist (buf (my/gcal-buffers))
    (when (buffer-modified-p buf)
      (user-error "org-gcal: save %s before syncing" (buffer-name buf)))
    (with-current-buffer buf
      (revert-buffer :ignore-auto :noconfirm :preserve-modes))))

(defun my/gcal-save-after-sync (result)
  "Save the gcal buffers once the deferred RESULT of a sync settles."
  (deferred:try result
    :finally (lambda ()
               (dolist (buf (my/gcal-buffers))
                 (with-current-buffer buf
                   (when (buffer-modified-p) (save-buffer)))))))

(defvar my/gcal-fetch-timer nil
  "Repeating timer behind `my/gcal-fetch-quietly'.")

(defun my/gcal-fetch-quietly ()
  "Fetch from Google without pushing, unless it is unsafe to touch the files.
Gives up silently when a sync is already running, a gcal buffer has unsaved
edits, or a Syncthing conflict file exists."
  (unless (or (bound-and-true-p org-gcal--sync-lock)
              (directory-files my/gcal-directory nil my/gtd-conflict-regexp)
              (seq-some #'buffer-modified-p (my/gcal-buffers)))
    (org-gcal-sync 'skip-export 'silent)))

(defun my/gcal-capture-target ()
  "Prompt for a calendar slug and return its file, for the capture template.
Loads org-gcal so that its capture-finalize hook is in place and the entry
is posted as soon as the capture ends."
  (require 'org-gcal)
  (expand-file-name (concat (completing-read "Calendar: " my/gcal-calendars nil t) ".org")
                    my/gcal-directory))

(defun my/gcal-capture-action ()
  "Capture an org-gtd inbox item whose body links to the event at point."
  (interactive)
  (org-back-to-heading t)
  (let ((org-capture-initial
         (org-link-make-string (concat "id:" (org-id-get-create))
                               (org-get-heading t t t t))))
    (org-gtd-capture nil "i")))

(when my/gcal-enabled-p
  (setq epg-pinentry-mode 'loopback)
  (after! plstore
    (setq plstore-encrypt-to
          (list (epg-sub-key-id
                 (car (epg-key-sub-key-list
                       (car (epg-list-keys (epg-make-context 'OpenPGP) nil t))))))))
  ;; Must be set before org-gcal's load-time provider registration; oauth2-auto
  ;; is required by org-gcal before that point.
  (after! oauth2-auto
    (let ((entry (car (auth-source-search :host "org-gcal" :max 1
                                          :require '(:user :secret)))))
      (setq org-gcal-client-id (plist-get entry :user)
            org-gcal-client-secret (auth-info-password entry)))))

(use-package! org-gcal
  :when my/gcal-enabled-p
  :commands (org-gcal-sync org-gcal-fetch org-gcal-sync-buffer
             org-gcal-post-at-point org-gcal-delete-at-point
             org-gcal--sync-unlock)
  :init
  (map! :map org-mode-map
        :localleader
        (:prefix ("G" . "gcal")
         :desc "Sync"            "G" #'org-gcal-sync
         :desc "Fetch"           "f" #'org-gcal-fetch
         :desc "Sync buffer"     "b" #'org-gcal-sync-buffer
         :desc "Post at point"   "p" #'org-gcal-post-at-point
         :desc "Delete at point" "d" #'org-gcal-delete-at-point
         :desc "Capture action"  "c" #'my/gcal-capture-action
         :desc "Conflict copies" "x" #'my/gtd-conflicts
         :desc "Unlock"          "u" #'org-gcal--sync-unlock))
  :custom
  (org-gcal-up-days 30)
  (org-gcal-down-days 120)
  (org-gcal-strip-html-descriptions t)
  ;; Match the org-gtd cancellation keyword; never remove, auto-archive does it.
  (org-gcal-cancelled-todo-keyword "KILL")
  (org-gcal-remove-api-cancelled-events nil)
  :config
  (setq org-gcal-fetch-file-alist
        (mapcar (lambda (slug)
                  (cons (auth-source-pick-first-password :host (concat "gcal:" slug))
                        (expand-file-name (concat slug ".org") my/gcal-directory)))
                my/gcal-calendars))
  ;; Started here, so the first passphrase prompt is always user-initiated.
  (when my/gcal-fetch-timer (cancel-timer my/gcal-fetch-timer))
  (setq my/gcal-fetch-timer (run-with-timer 600 600 #'my/gcal-fetch-quietly))
  (advice-add 'org-gcal-sync :before #'my/gcal-before-sync)
  (advice-add 'org-gcal-sync :filter-return #'my/gcal-save-after-sync))

(use-package! org-transclusion
  :after org
  :init
  (map!
   :map global-map "<f12>" #'org-transclusion-add
   :leader
   :prefix "n"
   :desc "Org Transclusion Mode" "t" #'org-transclusion-mode))

;; (setq shell-file-name (executable-find "bash"))
;; (setq-default vterm-shell "/usr/bin/fish")
;; (setq-default explicit-shell-file-name "/usr/bin/fish")
;; (setq-default explicit-shell-file-name shell-file-name
;;               shell-file-name (executable-find "bash"))
(setq shell-file-name "/usr/bin/bash")
(setq-default explicit-shell-file-name "/usr/bin/bash")
(setq-default vterm-shell "/usr/bin/bash")

(use-package! flymake-vale
  :defer t
  :config
  (add-hook 'latex-mode-hook #'flymake-vale-load)
  (add-hook 'org-mode-hook #'flymake-vale-load)
  )

;; (use-package! flymake-languagetool
;;   :defer t
;;   :hook ((text-mode  . flymake-languagetool-load)
;;          (latex-mode . flymake-languagetool-load)
;;          (org-mode   . flymake-languagetool-load))
;;   :init
;;   (setq flymake-languagetool-server-jar "/opt/LanguageTool-5.5/languagetool-server.jar")
;;   :config
;;   (defun my-flymake-languagetool--pos-to-point-safe (orig-fun buf offset pos)
;;     "Clamp result to point-max to avoid 'Args out of range' when buffer shrinks."
;;     (min (funcall orig-fun buf offset pos)
;;          (with-current-buffer buf (point-max))))
;;   (advice-add 'flymake-languagetool--pos-to-point
;;               :around #'my-flymake-languagetool--pos-to-point-safe))

(setq rmh-elfeed-org-files '("~/Dropbox/Elfeed.org"))

(map! :map elfeed-search-mode-map
      :after elfeed-search
      [remap kill-this-buffer] "q"
      [remap kill-buffer] "q"
      :n doom-leader-key nil
      :n "q" #'+rss/quit
      :n "e" #'elfeed-update
      :n "r" #'elfeed-search-untag-all-unread
      :n "u" #'elfeed-search-tag-all-unread
      :n "s" #'elfeed-search-live-filter
      :n "RET" #'elfeed-search-show-entry
      :n "p" #'elfeed-show-pdf
      :n "+" #'elfeed-search-tag-all
      :n "-" #'elfeed-search-untag-all
      :n "S" #'elfeed-search-set-filter
      :n "b" #'elfeed-search-browse-url
      :n "y" #'elfeed-search-yank)
(map! :map elfeed-show-mode-map
      :after elfeed-show
      [remap kill-this-buffer] "q"
      [remap kill-buffer] "q"
      :n doom-leader-key nil
      :nm "q" #'+rss/delete-pane
      :nm "o" #'ace-link-elfeed
      :nm "RET" #'org-ref-elfeed-add
      :nm "n" #'elfeed-show-next
      :nm "N" #'elfeed-show-prev
      :nm "p" #'elfeed-show-pdf
      :nm "+" #'elfeed-show-tag
      :nm "-" #'elfeed-show-untag
      :nm "s" #'elfeed-show-new-live-search
      :nm "y" #'elfeed-show-yank)

(after! elfeed-search
  (set-evil-initial-state! 'elfeed-search-mode 'normal))
(after! elfeed-show-mode
  (set-evil-initial-state! 'elfeed-show-mode   'normal))

(after! evil-snipe
  (push 'elfeed-show-mode   evil-snipe-disabled-modes)
  (push 'elfeed-search-mode evil-snipe-disabled-modes))

(after! elfeed

  (elfeed-org)
  (use-package! elfeed-link)

  (setq elfeed-search-filter "@4-month-ago +unread"
        ;; elfeed-search-print-entry-function '+rss/elfeed-search-print-entry
        elfeed-search-title-min-width 80
        elfeed-show-entry-switch #'pop-to-buffer
        elfeed-show-entry-delete #'+rss/delete-pane
        ;; elfeed-show-refresh-function #'+rss/elfeed-show-refresh--better-style
        shr-max-image-proportion 0.6)

  (add-hook! 'elfeed-show-mode-hook (hide-mode-line-mode 1))
  (add-hook! 'elfeed-search-update-hook #'hide-mode-line-mode)
  )

(use-package! org-alert
  :after org
  :config
  (setq alert-default-style 'libnotify
        org-alert-interval 300
        alert-fade-time 15
        org-alert-notify-cutoff 10
        org-alert-notify-after-event-cutoff 30
        org-alert-time-match-string  "\\(?:SCHEDULED\\|DEADLINE\\):.*?<.*?\\([0-9]\\{2\\}:[0-9]\\{2\\}\\).*>")
  (org-alert-enable)
  )

(use-package! tempel
  :defer t
  :bind (("M-[" . tempel-complete) ;; Alternative tempel-expand
         ("M-]" . tempel-insert))
  :config
  (defun tempel-setup-capf ()
    (setq-local completion-at-point-functions
                (cons #'tempel-expand
                      completion-at-point-functions)))
  (add-hook 'conf-mode-hook 'tempel-setup-capf)
  (add-hook 'prog-mode-hook 'tempel-setup-capf)
  (add-hook 'prog-mode-hook 'tempel-abbrev-mode)
  (add-hook 'text-mode-hook 'tempel-setup-capf)
  (global-tempel-abbrev-mode))

(use-package! tempel-collection
  :after tempel)

(use-package! eglot-tempel
    :after eglot)

(use-package! org-gtd
  :after org
  :init
  ;; Suppress upgrade warnings (must be set before package loads)
  (setq org-gtd-update-ack "4.0.7")
  (setq org-gtd-directory "~/Dropbox/GTD/")
  :custom
  (org-gtd-keyword-mapping '((todo . "TODO")
                             (next . "NEXT")
                             (wait . "WAIT")
                             (done . "DONE")
                             (canceled . "KILL")))
  ;; Enable per-type refile prompting (recommended)
  ;; Without this, all items auto-refile to first target without prompting
  (org-id-link-to-org-use-id 'create-if-interactive-and-no-custom-id)
  (org-gtd-refile-to-any-target nil)
  :config
  (org-edna-mode)
  ;; Doom-style leader key bindings
  ;; Clarify map binding
  (map! :map org-mode-map
        :localleader
        (:prefix ("D" . "org-gtd")
         :desc "Capture"           "c"  #'org-gtd-capture
         :desc "Daily view"        "e"  #'my/gtd-daily-view
         :desc "Command center"    "a"  #'org-gtd-command-center
         :desc "Archive completed" "A"  #'org-gtd-archive-completed-items
         :desc "Process inbox"     "p"  #'org-gtd-process-inbox
         :desc "Show all next"     "n"  #'org-gtd-show-all-next
         :desc "Clarify item"      "k"  #'org-gtd-clarify-item
         :desc "Stuck projects"    "s"  #'org-gtd-reflect-stuck-projects
         :desc "Set area of focus" "f"  #'org-gtd-area-of-focus-set-on-item-at-point))
  (map! :leader
        (:prefix ("D" . "org-gtd")
         :desc "Capture"           "c"  #'org-gtd-capture
         :desc "Daily view"        "e"  #'my/gtd-daily-view
         :desc "Command center"    "a"  #'org-gtd-command-center
         :desc "Archive completed" "A"  #'org-gtd-archive-completed-items
         :desc "Process inbox"     "p"  #'org-gtd-process-inbox
         :desc "Show all next"     "n"  #'org-gtd-show-all-next
         :desc "Clarify item"      "k"  #'org-gtd-clarify-item
         :desc "Stuck projects"    "s"  #'org-gtd-reflect-stuck-projects
         :desc "Set area of focus" "f"  #'org-gtd-area-of-focus-set-on-item-at-point))
  (map! :map org-gtd-clarify-mode-map
        :desc "Organize this item" "C-c c" #'org-gtd-organize)
  ;; Quick task actions in agenda view
  (map! :map org-agenda-mode-map
        :desc "GTD quick actions" "C-c ." #'org-gtd-agenda-transient)
  )


(setq org-gtd-areas-of-focus
      '(
        ;; --- Academic core ---
        "Teaching"
        "Lectures"
        "Supervisions"
        "Paper-related"
        "Grants"
        "Service"
        "Editorial"
        "Paper reviews"
        ;; --- Institutions ---
        "Unicamp"
        "SantAnna"
        "MADE"
        "YSI"
        ;; --- Events ---
        "Conferences"
        "Events and Trips"
        ;; --- Personal development ---
        "Reading list"
        "Literature update"
        ;; --- Admin ---
        "Bureaucracy"
        "Email"
        "Meetings"
        "Planning"
        "Appointments"
        ;; --- Tech ---
        "Computer-related"
        "Emacs-related"
        "Github"
        "Package"
        ;; --- Research groups ---
        "Research Groups"
        ;; --- Personal ---
        "Home/Chores"
        "Health"
        ;; --- Catchall ---
        "Inbox"
        ))

(setq org-gtd-organize-hooks '(org-gtd-set-area-of-focus
                               org-set-tags-command
                               ))

(defun my-gtd-add-effort ()
  "Prompt for effort estimation when organizing single actions and projects."
  (when (org-gtd-organize-type-member-p '(single-action project-heading calendar delegated habit))
    (call-interactively #'org-set-effort)))

(add-to-list 'org-gtd-organize-hooks 'my-gtd-add-effort)

(defun my-gtd-add-priority ()
  "Prompt for priority when organizing single actions."
  (when (org-gtd-organize-type-member-p '(single-action project-heading calendar delegated habit))
    (call-interactively #'org-priority)))

(add-to-list 'org-gtd-organize-hooks 'my-gtd-add-priority)

(defun my-gtd-add-schedule ()
  "Prompt for schedule when organizing quick actions and single actions."
  (when (org-gtd-organize-type-member-p '(single-action quick-action))
    (call-interactively #'org-schedule)))

(add-to-list 'org-gtd-organize-hooks 'my-gtd-add-schedule)

(defun my-gtd-smart-schedule (orig-fun &optional arg time)
  "Schedule item, redirecting to ORG_GTD_TIMESTAMP for gtd-typed items."
  (let ((gtd-type (org-entry-get (point) "ORG_GTD")))
    (if (member gtd-type '("Tickler" "Calendar" "Delegated"))
        (let* ((prompt (cond ((equal gtd-type "Tickler")  "When to revisit?")
                             ((equal gtd-type "Calendar") "When is this happening?")
                             ((equal gtd-type "Delegated") "When to check in?")))
               (date (org-gtd-prompt-for-active-date prompt)))
          (org-entry-put (point) "ORG_GTD_TIMESTAMP" date))
      (funcall orig-fun arg time))))

(advice-add 'org-schedule :around #'my-gtd-smart-schedule)

(defun my-gtd-archive-killed-items ()
  "Archive all remaining KILL-state items not caught by org-gtd-archive-completed-items."
  (let ((org-archive-location (org-gtd--effective-archive-location))
        (canceled (org-gtd-keywords--canceled)))
    (org-map-entries
     (lambda ()
       (when (equal (org-get-todo-state) canceled)
         (setq org-map-continue-from
               (org-element-property :begin (org-element-at-point)))
         (org-archive-subtree-default)))
     nil
     'agenda)))

(advice-add 'org-gtd-archive-completed-items :after #'my-gtd-archive-killed-items)


(defun my/gtd-skip-unless-day-item ()
  "Keep org-gtd Calendar and Habit entries and Google Calendar events.
Replaces `org-gtd-view-lang--skip-unless-calendar-or-habit', which requires
ORG_GTD: the events mirrored into gcal/ are deliberately untyped, so that
past ones stay out of the type-filtered blocks."
  (if (and (or (member (org-entry-get (point) "ORG_GTD")
                       (list (org-gtd-type-org-gtd-value 'calendar)
                             (org-gtd-type-org-gtd-value 'habit)))
               (org-entry-get (point) "org-gcal-managed"))
           (not (org-entry-is-done-p)))
      nil
    (org-entry-end-position)))

(defun my/gtd-daily-view ()
  "Show planning views"
  (interactive)
  (org-gtd-view-show
   '(

     ((name . "󰃹 Overdue")
      (type . next-action)
      (scheduled . past)
      )

     ((name . "󰏺 Missed events")
      (type . calendar)
      (when . past)
      )

     ((name . "󰃹 Missed check-in")
      (type . tickler)
      (when . past)
      )

     ((name . "󰃭 Due today")
      (type . calendar)
      (when . today))

     ((name . "󰕪 Today's schedule")
      (native . (agenda ""
                        ((org-agenda-overriding-header "󰕪 Today's schedule")
                         (org-agenda-span 1)
                         (org-agenda-start-day nil)
                         (org-agenda-skip-additional-timestamps-same-entry t)
                         (org-agenda-skip-function 'my/gtd-skip-unless-day-item)))))

     ((name . "󰃶 Scheduled for today")
      (type . next-action)
      (scheduled . today)
      )

     ((name . "󰢌 Tickler items ready for today")
      (type . tickler)
      (when . today))

     ((name . " Delegation check-ins")
      (type . delegated)
      (when . today))


     ((name . " High priority focused Work for today")
      (type . next-action)
      (priority . A)
      (scheduled . today)
      (effort . (> "0:30"))
      )

      ((name . "󰒭 All actions ready to be executed")
       (type . next-action)
       )

      ((name . "󱙬 Next time-dependent events")
       (type . calendar)
       (when . future))



      ((name . " Low priority")
       (type . next-action)
       (priority . (B C))
       (effort . (> "0:30"))
       )

       ((name . " Easy picks")
        (effort . (between "0:05" "0:15"))
        (type . next-action)
        )


       ((name . " Completed projects")
        (type . completed-project)
        )

       ((name . " Stuck projects")
        (type . stuck-project)
        )

       ((name . " Tickler projects")
        (type . incubated-project)
        )

       ;; --- Academic core ---
       ((name . " Teaching")
        (area-of-focus . "Teaching")
        (type . next-action)
        )

       ((name . " Lectures")
        (area-of-focus . "Lectures")
        (type . next-action)
        )

       ((name . " Supervisions")
        (area-of-focus . "Supervisions")
        (type . next-action)
        )

       ((name . " Paper-related")
        (area-of-focus . "Paper-related")
        (type . next-action)
        )

       ((name . " Grants")
        (area-of-focus . "Grants")
        (type . next-action)
        )

       ((name . " Service")
        (area-of-focus . "Service")
        (type . next-action)
        )

       ((name . " Editorial")
        (area-of-focus . "Editorial")
        (type . next-action)
        )

       ((name . " Paper reviews")
        (area-of-focus . "Paper reviews")
        (type . next-action)
        )

       ;; --- Institutions ---
       ((name . " Unicamp")
        (area-of-focus . "Unicamp")
        (type . next-action)
        )

       ((name . " SantAnna")
        (area-of-focus . "SantAnna")
        (type . next-action)
        )

       ((name . " MADE")
        (area-of-focus . "MADE")
        (type . next-action)
        )

       ((name . " YSI")
        (area-of-focus . "YSI")
        (type . next-action)
        )

       ;; --- Events ---
       ((name . " Conferences")
        (area-of-focus . "Conferences")
        (type . next-action)
        )

       ((name . " Events and Trips")
        (area-of-focus . "Events and Trips")
        (type . next-action)
        )

       ;; --- Personal development ---
       ((name . " Learning")
        (area-of-focus . "Learning")
        (type . next-action)
        )

       ((name . " Reading list")
        (area-of-focus . "Reading list")
        (type . next-action)
        )

       ((name . " Literature update")
        (area-of-focus . "Literature update")
        (type . next-action)
        )

       ;; --- Admin ---
       ((name . " Bureaucracy")
        (area-of-focus . "Bureaucracy")
        (type . next-action)
        )

       ((name . " Email")
        (area-of-focus . "Email")
        (type . next-action)
        )

       ((name . " Meetings")
        (area-of-focus . "Meetings")
        (type . calendar)
        (when . future)
        )

       ((name . " Planning")
        (area-of-focus . "Planning")
        (type . next-action)
        )

       ((name . " Appointments")
        (area-of-focus . "Appointments")
        (type . next-action)
        )

       ;; --- Tech ---
       ((name . " Computer-related")
        (area-of-focus . "Computer-related")
        (type . next-action)
        )

       ((name . " Emacs-related")
        (area-of-focus . "Emacs-related")
        (type . next-action)
        )

       ((name . " Github")
        (area-of-focus . "Github")
        (type . next-action)
        )

       ((name . " Package")
        (area-of-focus . "Package")
        (type . next-action)
        )

       ;; --- Research groups ---
       ((name . " Research Groups")
        (area-of-focus . "Research Groups")
        (type . next-action)
        )

       ;; --- Personal ---
       ((name . " Home/Chores")
        (area-of-focus . "Home/Chores")
        (type . next-action)
        )

       ((name . " Health")
        (area-of-focus . "Health")
        (type . next-action)
        )

       ;; --- Catchall ---
       ((name . " Unestimated")
        (type . next-action)
        (effort . nil)
        )

       ((name . "Papers ideas")
        (type . someday)
        (area-of-focus . "Paper-related")
        )

       ((name . "󱫢 When idle")
        (type . next-action)
        (tags . ("@free"))
        )


       )
      )
     )


   (setq org-gtd-capture-templates
         `(
           ("i" "Inbox"
            entry  (file ,#'org-gtd-inbox-path)
            "* %?\n:PROPERTIES:\n:ID: %(org-id-uuid)\n:ORG_GTD_CAPTURED_AT: %U\n:END:\n  %i"
            :kill-buffer t)
           ("l" "Inbox with link"
            entry  (file ,#'org-gtd-inbox-path)
            "* %? [[%^{Link}][%^{Name}]]\n:PROPERTIES:\n:ID: %(org-id-uuid)\n:ORG_GTD_CAPTURED_AT: %U\n:END:\n  %i"
            :kill-buffer t)
           ("a" "Add to reading list"
            entry  (file ,#'org-gtd-inbox-path)
            "* Read [[%^{Link}][%^{Name}]]\n:PROPERTIES:\n:ID: %(org-id-uuid)\n:ORG_GTD_CAPTURED_AT: %U\n:DOI: %^{DOI}\n:Published: %^{Published?}\n:END:
          \n- Reason: %^{Reason}
          \n- Possible group: %^{Group}"
            :kill-buffer t)
           ("m" "Meeting"
            entry  (file ,#'org-gtd-inbox-path)
            "* Meeting with %^{With}: %?\n:PROPERTIES:\n:ID: %(org-id-uuid)\n:ORG_GTD_CAPTURED_AT: %U\n:END:"
            :kill-buffer t)
           ("p" "Paper idea"
            entry  (file ,#'org-gtd-inbox-path)
            "* %?\n:PROPERTIES:\n:ID: %(org-id-uuid)\n:ORG_GTD_CAPTURED_AT: %U\n:END:\n- Context: %^{Context}"
            :kill-buffer t)
           ("e" "Email to write"
            entry  (file ,#'org-gtd-inbox-path)
            "* Email %^{To}: %?  :@email:\n:PROPERTIES:\n:ID: %(org-id-uuid)\n:ORG_GTD_CAPTURED_AT: %U\n:END:"
            :kill-buffer t)
           ("d" "Appointment/Deadline"
            entry  (file ,#'org-gtd-inbox-path)
            "* %? %^T\n:PROPERTIES:\n:ID: %(org-id-uuid)\n:ORG_GTD_CAPTURED_AT: %U\n:END:"
            :kill-buffer t)
           ;; Lands in gcal/<calendar>.org; org-gcal posts it on finalize.
           ("g" "Google event"
            entry  (file ,#'my/gcal-capture-target)
            "* %^{Title}\n:org-gcal:\n%^T\n%?\n:END:"
            :kill-buffer t)
           )
         )

(setq auth-sources '(password-store "~/.authinfo.gpg"))

(with-eval-after-load 'hl-todo
  (dolist (kw
           '(("REFACTOR"    font-lock-keyword-face bold)
             ("CLEANUP"     font-lock-doc-face bold)
             ("OPTIMIZE"    warning bold)

             ("ASSUMPTION"  font-lock-type-face bold)
             ("CALIBRATION" font-lock-type-face bold)
             ("VALIDATION"  success bold)
             ("CONSISTENCY" success bold)
             ("EDGECASE"    warning bold)

             ("HELP"        success bold)
             ("QUESTION"    warning bold)
             ("EXAMPLE"     font-lock-doc-face bold)

             ("REVERT"      error bold)
             ("BREAKING"    error bold)

             ("DELEGATE"    font-lock-constant-face bold)
             ("BLOCKED"     error bold)
             ("PRIORITY"    warning bold)

             ("DEBUG"       font-lock-constant-face bold)
             ("OUTPUT"      font-lock-type-face bold)
             ("LOGIC"       font-lock-keyword-face bold)

             ("FUTURE"      warning bold)
             ("LAST-REVIEW" font-lock-doc-face bold)
             ("REVIEW-DATE" font-lock-doc-face bold)))

    ;; adiciona apenas se ainda não existir
    (unless (assoc (car kw) hl-todo-keyword-faces)
      (add-to-list 'hl-todo-keyword-faces kw t))))

(after! org-noter

  (setq
   org-noter-highlight-selected-text nil
   org-noter-doc-split-fraction '(0.7 . 0.625)
   org-noter-hide-other nil
   ;; Sessions show only the document; `my/org-noter-toggle-notes-window'
   ;; shows the notes on demand.
   org-noter-notes-window-behavior nil)

  (defun my/org-noter-toggle-notes-window ()
    "Show or hide the notes window of the current org-noter session."
    (interactive)
    (org-noter--with-valid-session
     (if-let* ((win (get-buffer-window (org-noter--session-notes-buffer session) t)))
         (delete-window win)
       (org-noter--get-notes-window 'force))))

  (add-hook! '(org-noter-notes-mode-hook org-noter-doc-mode-hook)
             #'evil-normalize-keymaps)

  ;; Ask for the marker set of `my/highlight-region' once per session.
  (add-hook 'org-noter-notes-mode-hook #'my/highlight--choose-sets-on-session))

(progn

  ;; Let-bound below; declared special so the binding reaches org-noter.
  (defvar org-noter-insert-note-no-questions)
  (defvar org-noter-highlight-selected-text)
  (defvar org-noter-max-short-selected-text-length)

  ;; Each entry: (CODE DESCRIPTION SIGN-P COLOR).
  ;; Non-nil SIGN-P asks for a sign (+ - ?), recorded in the marker text and
  ;; tags only; COLOR is the category color (the sign never sets the color).
  (defvar my/highlight-marker-sets
    '((selecao
       ("prob"  "PROBLEMA"                 t   "#c792ea")
       ("hip"   "HIPOTESE"                 t   "#82aaff")
       ("obj"   "OBJETIVOS"                t   "#5ec4e6")
       ("met"   "METODO"                   t   "#ffcb6b")
       ("fac"   "FACTIBILIDADE"            t   "#f78c6c")
       ("lit"   "LITERATURA"               t   "#c3e88d")
       ("con"   "CONTRIBUICAO"             t   "#00cc44")
       ("coe"   "COERENCIA"                t   "#ffff00")
       ("ade"   "ADERENCIA"                t   "#ff5370")
       ("esc"   "ESCRITA"                  t   "#b0b0b0")
       ("mot"   "carta de motivação"       t   "#89ddff")
       ("rec"   "carta de recomendação"    t   "#89ddff")
       ("cv"    "CV e histórico"           t   "#89ddff")
       ("arg"   "pergunta para a arguição" nil "#ff8800")
       ("risco" "risco principal"          nil "#ff0000"))
      ;; Reading of written work (course papers, theses, reports); signed
      ;; markers map onto rubric lines by section: data source, treatment,
      ;; context, technique, reading of results and interpretation.
      (trabalho
       ("fonte"  "FONTE E COLETA"             t   "#82aaff")
       ("trat"   "TRATAMENTO DOS DADOS"       t   "#5ec4e6")
       ("ctx"    "CONTEXTO E PROBLEMA"        t   "#c792ea")
       ("tec"    "TECNICA"                    t   "#ffcb6b")
       ("leit"   "LEITURA DOS RESULTADOS"     t   "#ffff00")
       ("interp" "INTERPRETACAO"              t   "#00cc44")
       ("escr"   "ESCRITA E FORMA"            t   "#b0b0b0")
       ("rep"    "CODIGO E REPRODUTIBILIDADE" t   "#f78c6c")
       ("dev"    "ponto para a devolutiva"    nil "#ff9cdb")
       ("arg"    "pergunta para a arguicao"   nil "#ff8800"))
      ;; Completeness reading (readiness for defense, not merit), e.g. the
      ;; religamento parecer; signed codes are the form items 1 to 4
      ;; (+ present, - missing or incomplete, ? to check); unsigned markers
      ;; pair announcements with deliveries and separate grade B from C.
      (completude
       ("red"    "REDACAO INTEGRAL"                   t   "#c792ea")
       ("mat"    "MATERIAL ANUNCIADO E ENTREGUE"      t   "#82aaff")
       ("resp"   "RESPOSTA LOCALIZAVEL A QUESTAO"     t   "#00cc44")
       ("rev"    "TEXTO REVISADO"                     t   "#b0b0b0")
       ("anun"   "anuncio de tabela, figura ou secao" nil "#5ec4e6")
       ("forma"  "pendencia de forma (grau B)"        nil "#ffcb6b")
       ("cont"   "pendencia de conteudo (grau C)"     nil "#ff8800")
       ("atest"  "diverge do atestado do orientador"  nil "#ff9cdb"))
      ;; Codes are the tags queried by `my/org-ql-paper-views' (section Org-ql);
      ;; colors follow the former org-noter categories (in comments).
      (research
       ("context"  "Background and motivation"        nil "#c792ea") ; Background
       ("theory"   "Supporting ideas and theory"      nil "#82aaff") ; Theoretical
       ("hypo"     "Hypothesis"                       nil "#ffff00") ; Arguments
       ("contrib"  "Purpose, relevance, contribution" nil "#ffff00") ; Contribution
       ("method"   "Methodology"                      nil "#ffff00") ; Methodology
       ("data"     "Data"                             nil "#82aaff") ; Data
       ("empirics" "Empirical strategy"               nil "#82aaff") ; Empirical
       ("formal"   "Formal model"                     nil "#82aaff") ; Model
       ("sim"      "Simulation"                       nil "#82aaff") ; Model
       ("results"  "Results"                          nil "#ffff00") ; Results
       ("discuss"  "Discussion"                       nil "#ffff00") ; Observations
       ("insight"  "Interesting finding"              nil "#00cc44") ; Takeaway
       ("misc"     "Not categorized"                  nil "#ffff00") ; Observations
       ("critique" "Critique"                         nil "#ff0000") ; Critique
       ("limits"   "Limitations"                      nil "#ff8800") ; Limitations
       ("policy"   "Policy implications"              nil "#ffff00") ; Policy
       ("future"   "Future research"                  nil "#ffff00") ; Future Work
       ("lit"      "Literature dialogue"              nil "#c792ea")) ; Literature
      ;; Refereeing journal manuscripts; codes match the Category column of
      ;; the findings ledger in Reviews/. The sign (+ strength, - problem,
      ;; ? doubt of the reader) goes to the marker text and tags.
      (referee
       ("theo"    "THEORY AND DERIVATION"          t   "#c792ea")
       ("spec"    "ECONOMETRIC SPECIFICATION"      t   "#ffcb6b")
       ("ident"   "IDENTIFICATION AND ENDOGENEITY" t   "#f78c6c")
       ("data"    "DATA, SOURCES AND MEASUREMENT"  t   "#82aaff")
       ("infer"   "INFERENCE AND DIAGNOSTICS"      t   "#5ec4e6")
       ("interp"  "INTERPRETATION OF RESULTS"      t   "#00cc44")
       ("refs"    "LITERATURE"                     t   "#c3e88d")
       ("prose"   "WRITING, TABLES AND FORM"       t   "#b0b0b0")
       ("major"   "major concern candidate"        nil "#ff8800")
       ("clarify" "clarification request"          nil "#ffff00")
       ("lookup"  "needs external search"          nil "#ff9cdb")))
    "Marker sets offered by `my/highlight-region'.")

  (defvar my/highlight-active-sets '(selecao trabalho completude research referee)
    "Marker sets offered by `my/highlight-region'; change with `my/highlight-choose-sets'.")

  (defvar my/highlight-sign-tags
    '((?+ . "pos") (?- . "neg") (?? . "doubt"))
    "Tag suffix for each sign; a signed marker adds the tag CODE_SUFFIX.")

  (defun my/highlight--tags (markers)
    "Org tags for MARKERS: each code, plus CODE_SIGN for signed markers."
    (delete-dups
     (mapcan (lambda (m)
               (let ((code (string-replace "-" "_" (nth 1 m)))
                     (sign (alist-get (nth 4 m) my/highlight-sign-tags)))
                 (if sign (list code (concat code "_" sign)) (list code))))
             markers)))

  (defvar my/highlight-palette
    '(("green"  . "#00cc44")
      ("red"    . "#ff0000")
      ("yellow" . "#ffff00")
      ("orange" . "#ff8800")
      ("purple" . "#c792ea")
      ("blue"   . "#82aaff"))
    "Colors offered when highlighting; any color name or hex code is also accepted.")

  (defun my/highlight--read-marker ()
    "Read code, sign and note; return (TEXT CODE COLOR TITLE SIGN).
TEXT is the marker as stored in the PDF (#codesign note); TITLE spells
out the code description for the org-noter heading; SIGN is a char or nil."
    (let* ((table
            (mapcan (lambda (set)
                      (mapcar (lambda (e)
                                (cons (format "#%-12s %s  [%s]" (nth 0 e) (nth 1 e) set) e))
                              (alist-get set my/highlight-marker-sets)))
                    my/highlight-active-sets))
           (e (cdr (assoc (completing-read "Marker: " table nil t) table)))
           (sign (when (nth 2 e)
                   (read-char-choice "Sign [+ - ?]: " '(?+ ?- ??))))
           (note (string-trim (read-string "Note: "))))
      (list (concat "#" (nth 0 e)
                    (when sign (string sign))
                    (unless (string-empty-p note) (concat " " note)))
            (nth 0 e)
            (nth 3 e)
            (concat (nth 1 e)
                    (when sign (format " (%c)" sign))
                    (unless (string-empty-p note) (concat ": " note)))
            sign)))

  (defun my/highlight--read-color (suggested)
    "Ask for a highlight color, offering SUGGESTED first."
    (let* ((name (or (car (rassoc suggested my/highlight-palette)) suggested))
           (choices (cons name (remove name (mapcar #'car my/highlight-palette))))
           (answer (completing-read (format "Color (default %s): " name)
                                    choices nil nil nil nil name)))
      (or (cdr (assoc answer my/highlight-palette)) answer)))

  (defun my/highlight--org-noter-note (text page markers)
    "Insert a note for the active region under the org-noter session heading.
The note title spells out the first marker, tags are the marker codes
(plus CODE_SIGN for signed markers), and the body lists the markers and
quotes TEXT with PAGE."
    ;; Every selection becomes the provisional title, so org-noter does not
    ;; insert its own QUOTE block (the body below is the only one).
    (let ((was-shown (get-buffer-window
                      (org-noter--session-notes-buffer org-noter--session) t)))
      (let ((org-noter-insert-note-no-questions t)
            (org-noter-highlight-selected-text nil)
            (org-noter-max-short-selected-text-length most-positive-fixnum))
        (org-noter-insert-precise-note))
      (when-let* ((notes-win (org-noter--get-notes-window)))
        (with-selected-window notes-win
          (org-back-to-heading t)
          (org-edit-headline (nth 3 (car markers)))
          (org-set-tags (my/highlight--tags markers))
          (org-end-of-meta-data t)
          (unless (bolp) (insert "\n"))
          (insert (mapconcat (lambda (m) (concat "- " (car m))) markers "\n") "\n")
          (unless (string-empty-p text)
            (insert "#+begin_quote\n" (string-trim-right text)
                    (format " (p. %d)" page) "\n#+end_quote\n")))
        ;; Insertion forces the notes window open; hide it again if it was hidden.
        (unless was-shown (delete-window notes-win)))))

  (defun my/highlight-region ()
    "Highlight the active region and store markers in the annotation contents.
With an active org-noter session, also insert a note under the session
heading.  All prompts come before any change, so C-g leaves nothing behind."
    (interactive)
    (pdf-util-assert-pdf-window)
    (let* ((pdf-win (selected-window))
           (region (pdf-view-active-region))
           (page (car region))
           (text (mapconcat #'identity (pdf-view-active-region-text) " "))
           (markers (list (my/highlight--read-marker))))
      (while (y-or-n-p "Another marker? ")
        (push (my/highlight--read-marker) markers))
      (setq markers (nreverse markers))
      (when (bound-and-true-p org-noter--session)
        (my/highlight--org-noter-note text page markers))
      ;; Color of the first marker; change later with `my/highlight-change-color'.
      (with-selected-window pdf-win
        (pdf-annot-add-markup-annotation
         region 'highlight (nth 2 (car markers))
         `((contents . ,(mapconcat #'car markers "\n"))))
        (pdf-view-deactivate-region))
      (select-window pdf-win)))

  (defun my/highlight-change-color ()
    "Click a highlight and choose a new color for it."
    (interactive)
    (pdf-util-assert-pdf-window)
    (let ((event nil))
      (while (not (eq 'mouse-1 (car-safe event)))
        (setq event (read-event "Click the highlight to recolor")))
      (let* ((a (pdf-annot-at-position (event-start event)))
             (color (my/highlight--read-color (pdf-annot-get a 'color))))
        (pdf-annot-put a 'color color))))

  (defun my/highlight-choose-sets ()
    "Choose the marker set offered by `my/highlight-region'; \"all\" offers every set."
    (interactive)
    (let* ((names (mapcar (lambda (s) (symbol-name (car s))) my/highlight-marker-sets))
           (choice (completing-read "Marker set (default all): "
                                    (cons "all" names) nil t nil nil "all")))
      (setq my/highlight-active-sets
            (if (string= choice "all")
                (mapcar #'car my/highlight-marker-sets)
              (list (intern choice))))
      (message "Active marker sets: %s" my/highlight-active-sets)))

  (defun my/highlight--choose-sets-on-session ()
    "Ask for the marker set when an org-noter session starts."
    (when (bound-and-true-p org-noter-notes-mode)
      ;; Deferred so the prompt comes after the session windows are set up.
      (run-at-time 0 nil #'my/highlight-choose-sets)))

  (map! :leader
        (:prefix ("N" . "noter/PDF")
         :desc "Start org-noter"        "n" #'org-noter
         :desc "Toggle notes window"    "t" #'my/org-noter-toggle-notes-window
         :desc "Highlight with markers" "g" #'my/highlight-region
         :desc "Highlight color"        "c" #'my/highlight-change-color
         :desc "Marker set"             "s" #'my/highlight-choose-sets
         :desc "List annotations"       "l" #'pdf-annot-list-annotations
         :desc "org-ql view"            "v" #'my/org-ql-view-current-buffer
         :desc "Kill org-noter session" "q" #'org-noter-kill-session)))

(use-package! org-ql

  :after org

  :config

  (require 'org-super-agenda)

  ;; ---------------------------------------------------------------------------
  ;; Views acadêmicas
  ;; ---------------------------------------------------------------------------

  (defvar my/org-ql-paper-views
    '(("Background and motivation"
       . (tags "context"))

      ("Supporting Ideas and hypothesis"
       . (or (tags "theory")
             (tags "hypo")))

      ("Purpose, Relevance, and Contribution"
       . (tags "contrib"))

      ("Methodology"
       . (or (tags "method")
             (tags "data")
             (tags "empirics")
             (tags "formal")
             (tags "sim")))

      ("Results"
       . (or (tags "results")
             (tags "discuss")))

      ("Interesting findings and not categorized stuff"
       . (or (tags "insight")
             (tags "misc")))

      ("Critics"
       . (or (tags "critique")
             (tags "limits")))

      ("Policy implications"
       . (tags "policy"))

      ("Future research"
       . (tags "future"))

      ("Literature dialogue"
       . (tags "lit"))

      ;; Marker set `completude' (section PDF highlights): form items 1 to 4.
      ("Completude 1: redacao integral"
       . (tags "red"))

      ("Completude 2: material anunciado e entregue"
       . (tags "mat" "anun"))

      ("Completude 3: resposta localizavel"
       . (tags "resp"))

      ("Completude 4: texto revisado"
       . (tags "rev"))

      ("Completude: ausencias (-)"
       . (tags "red_neg" "mat_neg" "resp_neg" "rev_neg"))

      ("Completude: grau B ou C"
       . (tags "forma" "cont"))

      ("Completude: atestado do orientador"
       . (tags "atest"))))

  ;; -------------------------------------------------------------------------
  ;; Fechar buffers org-ql rapidamente
  ;; -------------------------------------------------------------------------

  (map!
   :map org-ql-view-map
   :n "q" #'quit-window)


  ;; ---------------------------------------------------------------------------
  ;; Seleção interativa de views
  ;; ---------------------------------------------------------------------------

  (defun my/org-ql-view-current-buffer ()
    (interactive)

    (let* ((choice
            (completing-read
             "View: "
             (mapcar #'car my/org-ql-paper-views)
             nil t))

           (query
            (cdr (assoc choice my/org-ql-paper-views))))

      (org-ql-search
        (current-buffer)
        query
        :title
        (format "%s: %s"
                choice
                (buffer-name)))))

  ;; ---------------------------------------------------------------------------
  ;; Dashboard acadêmica
  ;; ---------------------------------------------------------------------------

  (defun my/org-ql-paper-dashboard ()
    (interactive)

    (org-ql-search
      (current-buffer)

      '(or
        (tags "context")
        (tags "theory")
        (tags "hypo")
        (tags "contrib")
        (tags "method")
        (tags "data")
        (tags "results")
        (tags "discuss")
        (tags "critique")
        (tags "limits")
        (tags "future")
        (tags "empirics")
        (tags "formal")
        (tags "sim")
        (tags "policy")
        (tags "lit")
        (tags "insight")
        (tags "misc"))

      :title
      (format "Paper dashboard: %s"
              (buffer-name))

      :super-groups
      '((:name "Background and motivation"
         :tag ("context"))

        (:name "Supporting Ideas and hypothesis"
         :tag ("theory" "hypo"))

        (:name "Purpose, Relevance, and Contribution"
         :tag ("contrib"))

        (:name "Methodology"
         :tag ("method"
               "data"
               "empirics"
               "formal"
               "sim"))

        (:name "Results"
         :tag ("results"
               "discuss"))

        (:name "Interesting findings and not categorized stuff"
         :tag ("insight"
               "misc"))

        (:name "Critics"
         :tag ("critique"
               "limits"))

        (:name "Policy implications"
         :tag ("policy"))

        (:name "Future research"
         :tag ("future"))

        (:name "Literature dialogue"
         :tag ("lit"))

        (:discard (:anything t)))))

  ;; ---------------------------------------------------------------------------
  ;; Keybindings
  ;; ---------------------------------------------------------------------------

  (map!
   :leader
   (:prefix ("n" . "notes")

    :desc "Paper dashboard"
    "D" #'my/org-ql-paper-dashboard

    :desc "Paper views"
    "V" #'my/org-ql-view-current-buffer)))

(after! org-ql-view
  ;; Checklist de comprovantes do DossIE: registros PENDENTE dos arquivos de grupo,
  ;; recortáveis pela data INICIO (ADR Skills de saída).
  (defvar my/dossie-directory "~/Documents/DossIE")

  (org-ql-defpred dossie-inicio (from to)
    "INICIO do registro entre FROM e TO (AAAA-MM-DD; nil = sem limite)."
    :body (let ((v (org-entry-get nil "INICIO")))
            (and v (string-match "[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}" v)
                 (let ((d (match-string 0 v)))
                   (and (or (null from) (not (string< d from)))
                        (or (null to) (not (string< to d))))))))

  (defun my/dossie-pendentes (&optional from to)
    "Lista os registros PENDENTE do DossIE por grupo; FROM e TO recortam INICIO."
    (interactive
     (mapcar (lambda (p) (let ((s (read-string p))) (unless (string-empty-p s) s)))
             '("INICIO a partir de (AAAA-MM-DD, vazio = sem limite): "
               "INICIO até (AAAA-MM-DD, vazio = sem limite): ")))
    (org-ql-search
      (directory-files my/dossie-directory t "__registros\\.org\\'")
      (if (or from to)
          `(and (todo "PENDENTE") (dossie-inicio ,from ,to))
        '(todo "PENDENTE"))
      :title "DossIE: comprovantes pendentes"
      :super-groups '((:name "Ensino" :file-path "--ensino__")
                      (:name "Pesquisa e produção" :file-path "--pesquisa__")
                      (:name "Orientação e bancas" :file-path "--orientacao-bancas__")
                      (:name "Serviço e gestão" :file-path "--servico-gestao__")
                      (:name "Vida funcional" :file-path "--vida-funcional__"))))

  (add-to-list 'org-ql-views (cons "DossIE: comprovantes pendentes" #'my/dossie-pendentes))

  ;; Changelog institucional: atos do acervo normativo com ALTERA ou REVOGA,
  ;; ordenados por PUBLICACAO (ADR Estrutura do acervo normativo e changelog, emenda).
  (defun my/dossie-changelog ()
    "Lista os atos do acervo normativo do DossIE que alteram ou revogam outros."
    (interactive)
    (org-ql-search
      (directory-files (expand-file-name "acervo" my/dossie-directory) t "--acervo-normativo__.*\\.org\\'")
      '(or (property "ALTERA") (property "REVOGA"))
      :title "DossIE: changelog institucional"
      :sort (lambda (a b)
              (string< (or (org-element-property :PUBLICACAO a) "")
                       (or (org-element-property :PUBLICACAO b) "")))))

  (add-to-list 'org-ql-views (cons "DossIE: changelog institucional" #'my/dossie-changelog)))

(after! org
  (add-to-list 'org-capture-templates
               '("D" "DossIE: registro" entry
                 (file (lambda ()
                         (car (directory-files "~/Documents/DossIE" t
                                               "--inbox-de-registros__inbox\\.org\\'"))))
                 "* PENDENTE %^{Título} %^g\n:PROPERTIES:\n:ID: %(org-id-uuid)\n:CREATED: %U\n:VINCULO: unicamp\n:INICIO: %^u\n:FIM:\n:END:\n%?"
                 :empty-lines 1)
               t))

(use-package! org-auto-tangle
  :hook (org-mode . org-auto-tangle-mode))
