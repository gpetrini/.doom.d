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

;; gcmh lowers the threshold to 800 KB when idle, which makes timers trigger
;; frequent collections, each one expensive with many Org buffers open.
(after! gcmh
  (setq gcmh-low-cons-threshold (* 16 1024 1024)))

;; Hide one expected warning only: undo-tree discards the saved history of a
;; file that changed outside Emacs (git, sync, agents).  Every other message,
;; including a corrupted history file, is still shown.  Do not widen this to
;; `inhibit-message' or `warning-minimum-level'.
(after! undo-tree
  (defadvice! my/undo-tree-quiet-stale-history-a (fn &rest args)
    :around #'undo-tree-load-history
    (let ((orig (symbol-function 'message)))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest rest)
                   (unless (and (stringp format)
                                (string-prefix-p "Buffer has been modified since undo-tree history"
                                                 format))
                     (apply orig format rest)))))
        (apply fn args)))))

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
;; ox-extra waits for ox: loading it inside (after! org) pulled every export
;; backend, ESS and org-agenda into startup.
(after! ox
  (use-package! ox-extra
    :config
    (ox-extras-activate '(latex-header-blocks ignore-headlines))))
(after! org
  (setq org-indirect-buffer-display 'dedicated-frame)

  ;; GTD vocabulary (MyOrg#12); a single sequence, so S-left/right cycle only these.
  (setq org-todo-keywords
        '((sequence
           "TODO(t)"  ; A task that needs doing & is ready to do
           "NEXT(n!)" ; Next actionable task; entry time logged
           "STRT(s)"  ; A task that is in progress
           "WAIT(w)"  ; Something external is holding up this task
           "|"
           "DONE(d)"  ; Task successfully completed
           "KILL(k)"))) ; Task was cancelled, aborted, or is no longer applicable
  ;; State-change notes (NEXT's "!") go to a LOGBOOK drawer, not the body.
  (setq org-log-into-drawer t)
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
;; languageserver >= 0.3.19 indexa o workspace inteiro; em ~/Documents/Lectures
;; isso bloqueia o primeiro completion por ~40 s e congela o Emacs.
;; A opção do R desliga a indexação (eglot-workspace-configuration chega tarde demais).
(after! eglot
  (set-eglot-client! 'ess-r-mode
    '("R" "--slave" "-e" "options(languageserver.index_mode = 'off'); languageserver::run()")))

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
(setq org-latex-src-block-backend 'engraved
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

(after! ox-latex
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
               ("\\subparagraph{%s}" . "\\subparagraph*{%s}"))))

(setq pdf-annot-activate-created-annotations nil
      pdf-view-display-size 'fit-width
      pdf-view-resize-factor 1.1)


(map!
 :after pdf-tools
 :map pdf-view-mode-map
 :localleader
 "b" #'pdf-history-backward
 "f" #'pdf-history-forward)

(setopt org-cite-csl-styles-dir "~/Zotero/styles")

(setopt ;; FIXME Generalize
 citar-bibliography '("~/Org/zotero_refs.bib")
 citar-library-paths '("/HDD/PDFs/")
 citar-notes-paths '("~/Org")
 )

(defconst my/fish-5ss-template
  "
* FISH-5SS

** 5SS

** Field

** Importance

** Supporting ideas

** Hypothesis

* Related Notes

* Metadata
- Abstract: "
  "Body of bibliographic notes (FISH-5SS), shared by the citar and Denote
templates; each appends its own abstract macro.")

(setq citar-templates
      `((main . "${author editor:30}     ${date year issued:4}     ${title:48}")
        (preview . "${author editor:30}     ${date year issued:4}     ${title:48}")
        (suffix . "          ${=key= id:15}    ${=type=:12}    ${tags keywords:*}")
        (note . ,(concat "
#+OPTIONS: num:nil ^:{} toc:nil
#+TITLE: ${author}: (${date year}, ${shortjournal})
#+SUBTITLE: ${author editor}: ${title} - (${date year issued:4}, ${journal shortjournal})
#+BIBLIOGRAPHY: ~/Org/zotero_refs.bib
#+SIGNATURE: ~/Org/zotero_refs.bib
#+cite_export: csl apa.csl
"
                         my/fish-5ss-template "${abstract}"))))

(setq enable-remote-dir-locals t)

;; :demand: my/denote-files-of-type, the GTD views and capture call denote
;; functions that have no autoload.
(use-package! denote
  :demand t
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

;; MyOrg#32: ~/Org first, since `(car (denote-directories))' is the default
;; (archive, contacts, new files). DossIE docs/ (ADRs, research notes) stay
;; out of prompts; nothing links to them with denote:.
(setopt denote-directory (mapcar #'expand-file-name
                                '("~/Org/" "~/Documents/Reviews/" "~/Documents/DossIE/"))
       denote-excluded-files-regexp "/Documents/DossIE/docs/")


(use-package! citar-denote
  :defer t
  :init
  (after! (:any citar denote) (citar-denote-mode))
  )
(defun my-denote-find-journal-file (name)
  "Return denote journal file matching NAME slug, or nil."
  (let ((slug (downcase (replace-regexp-in-string "[^a-z0-9]+" "-" name))))
    (car (denote-directory-files
          (concat "--" slug ".*__.*journal")))))

(defun my-denote-journal-link-for-template ()
  "For use in denote templates: prompt, find or create journal note, return link line."
  (let* ((name (read-string "Journal: "))
         (file (or (my-denote-find-journal-file name)
                   (let ((f (denote name '("journal") 'org)))
                     (with-current-buffer (find-file-noselect f)
                       (goto-char (point-max))
                       (insert "\n#+BEGIN: denote-backlinks :excluded-dirs-regexp nil :sort-by-component nil :reverse-sort nil :id-only nil :this-heading-only nil :include-date nil :not-regexp \"_\\\\(toread\\\\|meeting\\\\)\"\n#+END:\n")
                       (save-buffer)
                       (kill-buffer))
                     f))))
    (format "- Journal: [[denote:%s][%s]]"
            (denote-retrieve-filename-identifier file)
            name)))

(setopt denote-templates
       `((biblio . ,(concat "\n" my/fish-5ss-template "%^{abstract}"))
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
      (let ((inbox-dir (expand-file-name "inbox/" (car (denote-directories)))))
        (read-file-name "Selecione a nota PDF para Refile: "
                        (if (file-directory-p inbox-dir) inbox-dir (car (denote-directories)))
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
         (target-dir (file-name-as-directory (expand-file-name dest (car (denote-directories)))))
         (date-val (let ((raw-date (plist-get meta :date)))
                     (if (and raw-date (not (string-empty-p raw-date)))
                         raw-date
                       (format-time-string "%Y-%m-%d" (file-attribute-modification-time (file-attributes file))))))
         (id (funcall denote-get-identifier-function nil (denote-valid-date-p date-val)))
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

;; Autoloaded, not load!ed: the file requires org, and loading it at startup
;; pulled org, org-agenda, ox-latex and ESS into every launch.
(dolist (fn '(my/denote-suggest-links my/topic-links-apply-pair
              my/topic-links-apply-proposals my/topic-links-corpus
              my/topic-links-candidates my/topic-links-cited
              my/topic-links-batch my/topic-links-batch-by-citations
              my/denote-link-mentions))
  (autoload fn (expand-file-name "lisp/topic-links" doom-user-dir) nil
            (memq fn '(my/denote-suggest-links my/topic-links-apply-proposals
                       my/denote-link-mentions
                       my/topic-links-batch-by-citations))))
(map! :leader :desc "Suggest See also links" "n L" #'my/denote-suggest-links)
(map! :leader
      :desc "Link unlinked mentions" "n M" #'my/denote-link-mentions
      :desc "Backlinks with context" "n B" #'denote-backlinks)

(defun my/project-note-ids (dir)
  "Denote identifiers in the Projeto: line of DIR/CLAUDE.md, or nil."
  (let ((file (expand-file-name "CLAUDE.md" dir)) ids)
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (when (re-search-forward "^\\(?:- \\)?Projeto:" nil t)
          (while (re-search-forward "[0-9]\\{8\\}T[0-9]\\{6\\}" (line-end-position) t)
            (push (match-string 0) ids)))))
    (nreverse ids)))

(defun my/project-note-open ()
  "Open the Denote project note declared by the current repository."
  (interactive)
  (let* ((dir (or (locate-dominating-file default-directory #'my/project-note-ids)
                  (user-error "No CLAUDE.md with a Projeto: line above %s" default-directory)))
         (files (delq nil (mapcar #'denote-get-path-by-id (my/project-note-ids dir)))))
    (unless files (user-error "Project note of %s not found" dir))
    (find-file (if (cdr files) (completing-read "Project note: " files nil t) (car files)))))

(map! :leader :desc "Project note of this repository" "n P" #'my/project-note-open)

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
  "Return Denote files outside archive/ and tests/ whose keywords include one of TYPES."
  (denote-directory-files
   (format "__\\(?:[[:alnum:]]+_\\)*%s[_.]" (regexp-opt types))
   nil t "/\\(?:archive\\|tests\\)/"))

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
  (directory-files (expand-file-name "contacts/" (car (denote-directories))) t "\\.org\\'"))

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

;; Light CRM over contacts/ (Lectures #217): interactions are a dated list in
;; the body of the person's heading, before its first subheading.
(defun my/contact-log (link text)
  "Append \"- [DATE] TEXT\" to the interactions of the contact at LINK."
  (interactive (list (my/contact-pick "Contact: ") (read-string "Interaction: ")))
  (unless (string-match "\\[\\[denote:\\([^:]+\\)::#\\([^]]+\\)\\]" link)
    (user-error "Not a contact link: %s" link))
  (let ((file (denote-get-path-by-id (match-string 1 link)))
        (id (match-string 2 link))
        (line (format "- %s %s" (format-time-string "[%Y-%m-%d %a]") text)))
    (with-current-buffer (find-file-noselect file)
      (save-excursion
        (goto-char (or (org-find-property "CUSTOM_ID" id)
                       (user-error "No heading #%s in %s" id file)))
        (let ((limit (save-excursion (org-end-of-subtree t t) (point)))
              (meta (progn (org-end-of-meta-data t) (point))))
          (goto-char (if (re-search-forward org-outline-regexp-bol limit t)
                         (match-beginning 0)
                       limit))
          (skip-chars-backward " \t\n" meta)
          (if (bolp) (insert line "\n") (insert "\n" line))))
      (save-buffer))
    (message "Logged: %s" line)))

(defun my/contacts-students ()
  "org-ql view of the student, PED and supervisee contacts (Lectures #217)."
  (interactive)
  (org-ql-search (my/contact-files)
    '(and (level 1) (tags-local "aluno" "ped" "orientando"))
    :title "Alunos, PEDs e orientandos"
    :super-groups '((:name "Orientandos" :tag "orientando")
                    (:name "PED" :tag "ped")
                    (:name "Alunos" :tag "aluno"))))

(map! :leader
      :desc "Log contact interaction" "n i" #'my/contact-log
      :desc "Students, PEDs, supervisees" "n I" #'my/contacts-students)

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

;; Workflow #17: an immediate action made from an e-mail is due five days after
;; the message arrived; ticklers and items the user dated keep only their date.
(defun my/email--find (query)
  "Messages matching the mu QUERY, oldest first, as mu4e plists.
Only reads the mu index; signals an error when mu fails."
  (with-temp-buffer
    (let* ((coding-system-for-read 'utf-8)
           (status (call-process "mu" nil '(t nil) nil "find" query
                                 "--format=sexp" "--skip-dups" "--sortfield=date"))
           messages)
      (unless (memq status '(0 2))      ; 2: no matches
        (error "mu find failed (%s)" status))
      (when (eq status 0)
        (goto-char (point-min))
        (while (progn (skip-chars-forward " \n") (not (eobp)))
          (push (read (current-buffer)) messages)))
      (nreverse messages))))

(defun my/email--deadline (message)
  "Date, as an Org timestamp body, five days after MESSAGE was received."
  (format-time-string "%Y-%m-%d %a" (time-add (plist-get message :date) (days-to-time 5))))

(defun my/capture--email-deadline ()
  "Deadline of an action captured from the mu4e message at point, else nil."
  (when-let* ((message (and (derived-mode-p 'mu4e-view-mode 'mu4e-headers-mode)
                            (mu4e-message-at-point t))))
    (my/email--deadline message)))

(defun my/capture--action (keyword head &optional tags planning props)
  "Template for a KEYWORD action with HEAD text, TAGS, PLANNING line and PROPS lines.
Priority and effort are prompted and omitted when left empty.
Without PLANNING, an action captured from a mu4e message gets its five-day
DEADLINE and the link to the message."
  (let* ((prio (completing-read "Priority (RET = none): " '("A" "B" "C") nil t))
         (effort (read-string "Effort (RET = none): "))
         (due (unless planning (my/capture--email-deadline))))
    (concat "* " keyword " "
            (if (string-empty-p prio) "" (format "[#%s] " prio))
            head (or tags "") "\n"
            (or planning (if due (format "DEADLINE: <%s>\n" due) ""))
            ":PROPERTIES:\n:CREATED: %U\n"
            (if (string-empty-p effort) "" (format ":EFFORT: %s\n" effort))
            (or props "")
            ":END:\n" (if due "%a\n" "") "%i")))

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
  "The only file in contacts/, or the one chosen among them (Lectures #217)."
  (let ((files (or (my/contact-files) (user-error "No Org file in contacts/"))))
    (if (cdr files)
        (let ((names (mapcar (lambda (f) (cons (file-name-nondirectory f) f)) files)))
          (cdr (assoc (completing-read "Contact file: " names nil t) names)))
      (car files))))

(defun my/capture-contact-template ()
  "Contact heading whose CUSTOM_ID is the slug of its name (MyOrg#29)."
  (let ((name (read-string "Name (sem acentos): ")))
    (format (concat "* %s\n:PROPERTIES:\n:CUSTOM_ID: %s\n:CREATED: %%U\n"
                    ":NICKNAME: %%^{Nickname}\n:EMAIL: %%^{Email}\n:END:\n%%?")
            name (denote-sluggify-title name))))

(defun my/capture-ie-contact-file ()
  "The versioned contact file (not the _alunos files), for IE professors and staff."
  (or (denote-get-path-by-id "20261202T112041")
      (user-error "Contacts file 20261202T112041 not found")))

(defun my/capture-ie-contact-template (tags props)
  "Contact heading with TAGS whose PROPS (name . prompt) include RAMAL."
  (let ((name (read-string "Name (sem acentos): ")))
    (concat "* " name " " tags "\n:PROPERTIES:\n:CUSTOM_ID: "
            (denote-sluggify-title name) "\n:CREATED: %U\n"
            (mapconcat (lambda (p) (format ":%s: %%^{%s}\n" (car p) (cdr p))) props "")
            ":END:\n%?")))

(defun my/capture-professor-template ()
  (my/capture-ie-contact-template
   ":unicamp:" '(("NICKNAME" . "Nickname") ("EMAIL" . "Email") ("RAMAL" . "Ramal"))))

(defun my/capture-staff-template ()
  "Like `my/capture-professor-template', with RAMAL asked first."
  (my/capture-ie-contact-template
   ":unicamp:funcionario:" '(("RAMAL" . "Ramal") ("NICKNAME" . "Nickname") ("EMAIL" . "Email"))))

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
          ("T" "Tickler in the inbox" entry (file my/capture-inbox-file)
           "* %?\nSCHEDULED: %^{Show in the inbox on}t\n:PROPERTIES:\n:CREATED: %U\n:TICKLER: t\n:END:\n%i"
           :kill-buffer t)
          ("t" "Tickler" entry
           (file+function my/capture-target-file my/capture-goto-root)
           "* TODO %?\nSCHEDULED: %^{Tickle on}t\n:PROPERTIES:\n:CREATED: %U\n:TICKLER: t\n:END:\n%i"
           :kill-buffer t)
          ("d" "Commitment (timed)" entry
           (file+function my/capture-target-file my/capture-goto-root)
           "* TODO %?\nSCHEDULED: %^{When}T\n:PROPERTIES:\n:CREATED: %U\n:END:\n%i"
           :kill-buffer t)
          ("r" "Reading" entry (file+function my/reading-file my/reading-goto-root)
           (function my/reading-capture-template) :kill-buffer t)
          ("c" "Contact" entry (file my/capture-contact-file)
           (function my/capture-contact-template) :kill-buffer t)
          ("p" "Professor (IE)" entry (file my/capture-ie-contact-file)
           (function my/capture-professor-template) :kill-buffer t)
          ("f" "Staff (IE)" entry (file my/capture-ie-contact-file)
           (function my/capture-staff-template) :kill-buffer t))))

(defvar my/gtd-project-blocks
  (concat "\n** Itens abertos\n#+BEGIN: my-gtd :view project\n#+END:\n"
          "\n** Tickets\n#+BEGIN: my-gtd :view members\n#+END:\n"
          "\n** Reuniões\n#+BEGIN: my-gtd :view members :type \"meeting\"\n#+END:\n")
  "Views of a project's own items, tickets and meetings, appended to new
project and supervision files (update with C-c C-x C-u).")

(defun my/denote-new (type)
  "Create a Denote file of TYPE with its root heading.
TYPE is one of area, project, supervision, ticket or meeting; further
keywords are prompted.  A supervision is a _project in supervisions/ (MyOrg#34).
Contacts are headings in contacts/, captured with keys c, p and f."
  (interactive
   (list (completing-read "Type: " '("area" "project" "supervision" "ticket" "meeting") nil t)))
  (let* ((title (denote-title-prompt))
         (keywords (delete-dups (cons (if (equal type "supervision") "project" type)
                                      (denote-keywords-prompt))))
         (parent (and (member type '("ticket" "meeting"))
                      (my/denote-pick "Area or project: " "area" "project")))
         ;; Short ticket number as Denote signature, per project or area.
         (signature (and (equal type "ticket")
                         (my/ticket-next-number (denote-retrieve-filename-identifier parent))))
         (created (format ":CREATED: %s\n" (format-time-string (org-time-stamp-format t t))))
         (belongs (and parent
                       (format ":%s: %s\n"
                               (if (member "project" (denote-extract-keywords-from-path parent))
                                   "PROJECT" "AREA")
                               (my/denote-link-string parent))))
         (root
          (pcase type
            ("area" (format "* %s\n:PROPERTIES:\n%s:END:\n" title created))
            ("project"
             (concat
              (format "* TODO %s\n:PROPERTIES:\n%s:AREA: %s\n:END:\n" title created
                      (my/denote-link-string (my/denote-pick "Area: " "area")))
              my/gtd-project-blocks))
            ("supervision" (concat (my/supervision-root title created) my/gtd-project-blocks))
            ("ticket" (format "* TODO %s\n:PROPERTIES:\n%s%s:END:\n" title created belongs))
            ;; Meeting belongs to an area or project too, without TODO keyword.
            ("meeting" (format "* %s\n:PROPERTIES:\n%s%s:END:\n" title created belongs))))
         (denote-templates (cons (cons 'my-root root) denote-templates)))
    (denote title keywords 'org
            (and (equal type "supervision") (expand-file-name "supervisions/" (car (denote-directories))))
            nil 'my-root signature)))

(defun my/ticket-next-number (id)
  "Next ticket number of the project or area ID, by ~/Org/scripts/tickets."
  (with-temp-buffer
    (unless (zerop (call-process (expand-file-name "~/Org/scripts/tickets") nil
                                 (list t nil) nil "next" "--project" id))
      (user-error "tickets next failed for %s" id))
    (string-trim (buffer-string))))

(defun my/denote-retype (type parent)
  "Make the current Denote file a TYPE that belongs to PARENT.
TYPE is ticket, project or meeting; PARENT is an area or project (an
area for a project).  Updates the type keyword, the root heading
\(:PROJECT:/:AREA:, TODO keyword: none for a meeting) and the ticket
number: kept only by a ticket that stays in the same area or project,
next number of PARENT for a ticket otherwise, removed for other types."
  (interactive
   (let ((type (completing-read "New type: " '("ticket" "project" "meeting") nil t)))
     (list type (if (equal type "project")
                    (my/denote-pick "Area: " "area")
                  (my/denote-pick "Area or project: " "area" "project")))))
  (let* ((file (or (buffer-file-name) (user-error "Buffer is not visiting a file")))
         (old-kw (or (denote-extract-keywords-from-path file) '()))
         (pid (denote-retrieve-filename-identifier parent))
         (prop (if (member "project" (denote-extract-keywords-from-path parent)) "PROJECT" "AREA"))
         signature)
    (unless (denote-retrieve-filename-identifier file) (user-error "Not a Denote file"))
    (when (string-match-p "/archive/" file) (user-error "Unarchive it first"))
    (when (equal (file-truename parent) (file-truename file)) (user-error "A file cannot belong to itself"))
    (org-with-wide-buffer
     (goto-char (point-min))
     (unless (org-at-heading-p) (outline-next-heading))
     (unless (and (org-at-heading-p) (= (org-current-level) 1)) (user-error "No root heading"))
     ;; Number first, while the file on disk still has its old parent.
     (let* ((old-parent (car (my/gtd--link-file (or (org-entry-get nil "PROJECT")
                                                      (org-entry-get nil "AREA")))))
            (sig (denote-retrieve-filename-signature file)))
       (setq signature
             (cond ((not (equal type "ticket")) "")
                   ((and (member "ticket" old-kw) sig old-parent
                         (equal (file-truename old-parent) (file-truename parent)))
                    'keep-current)
                   (t (my/ticket-next-number pid)))))
     (org-entry-delete nil "PROJECT")
     (org-entry-delete nil "AREA")
     (org-entry-put nil prop (my/denote-link-string parent))
     (let (org-blocker-hook org-trigger-hook org-after-todo-state-change-hook (org-inhibit-logging t))
       (cond ((equal type "meeting") (org-todo 'none))
             ((not (org-get-todo-state)) (org-todo "TODO")))))
    (save-buffer)
    (let* ((keywords (cons type (seq-remove (lambda (k) (member k '("ticket" "project" "meeting")))
                                            old-kw)))
           (denote-rename-confirmations nil)
           (denote-save-buffers t))
      (denote-rename-file file 'keep-current keywords signature 'keep-current 'keep-current))))

(map! :leader :desc "New typed Denote file" "n k" #'my/denote-new)
(map! :leader :desc "Retype Denote file (type, parent)" "n K" #'my/denote-retype)

(defun my/agenda-files (&rest _)
  "Set `org-agenda-files' to the open GTD files (MyOrg#30).
GTD files are area, project, ticket and inbox files outside archive/.
Recomputed before each agenda, so new files need no restart."
  (my/org-repair-buffers)
  (setq org-agenda-files
        (my/denote-files-of-type "area" "project" "ticket" "inbox")))

(defun my/org-repair-buffers ()
  "Restart the major mode of .org buffers left in `fundamental-mode'.
A quit (C-g) while a file is being opened leaves its buffer that way, and
the agenda and `org-element' functions then fail on it."
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (and buffer-file-name
                 (string-suffix-p ".org" buffer-file-name)
                 (eq major-mode 'fundamental-mode)
                 (not (bound-and-true-p find-file-literally)))
        ;; Otherwise the mode hooks of the new mode would not run.
        (kill-local-variable 'delay-mode-hooks)
        (normal-mode)))))

;; Open the agenda files while Emacs is idle, so that the first agenda does
;; not pay for them.
;; Preloaded buffers stay out of the workspace and are unreal (hidden from
;; buffer switching) until shown in a window.
(defvar-local my/org-preloaded nil
  "Non-nil in a buffer opened by the preload and not yet shown.")
(put 'my/org-preloaded 'permanent-local t)

(defun my/org-preloaded-buffer-p (buffer)
  (buffer-local-value 'my/org-preloaded buffer))

(add-hook 'doom-unreal-buffer-functions #'my/org-preloaded-buffer-p)
;; Before the workspace hook, which skips unreal buffers.
(add-hook 'doom-switch-buffer-hook
          (defun my/org-preloaded-unmark-h () (setq my/org-preloaded nil))
          -90)

(defvar persp-add-buffer-on-find-file)

(defvar my/org-preload-queue nil
  "Agenda files still to be opened by `my/org-preload-step'.")

(defun my/org-preload-step ()
  "Open queued files until input arrives, then wait for the next idle period."
  (while (and my/org-preload-queue (not (input-pending-p)))
    (let ((file (pop my/org-preload-queue)))
      (unless (find-buffer-visiting file)
        ;; Preloaded files stay out of the recent files list, and a file with
        ;; unsafe local variables must not prompt from a timer.
        (let ((recentf-exclude (list #'always))
              (enable-local-variables :safe)
              (persp-add-buffer-on-find-file nil))
          (with-demoted-errors "Org preload: %S"
            (with-current-buffer (find-file-noselect file t)
              (setq my/org-preloaded t)))))))
  (if my/org-preload-queue
      (run-with-idle-timer (time-add (or (current-idle-time) 0) 0.5)
                           nil #'my/org-preload-step)
    ;; Only now, so that the first check finds the files already open.
    (org-alert-enable)))

(defun my/org-preload-start ()
  "Queue the agenda files and open them."
  (require 'org-agenda)
  (require 'denote)
  (my/agenda-files)
  (setq my/org-preload-queue (copy-sequence org-agenda-files))
  (my/org-preload-step))

(unless noninteractive
  (run-with-idle-timer 3 nil #'my/org-preload-start))

(advice-add 'org-agenda :before #'my/agenda-files)
(advice-add 'org-agenda-list :before #'my/agenda-files)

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
;; members [:type TYPE] lists the TYPE files (default ticket; e.g. meeting),
;; open or closed, whose root :PROJECT: or :AREA: is the file holding the block.
;; archive and archive-warning are defined in gtd-archive.el (MyOrg#26);
;; maps-reached (open maps without open children) in "Desbloqueio de tickets" (Workflow #18);
;; inbox stalled waiting tickler stale undated someday broken in gtd-review.el (MyOrg#31).

(require 'cl-lib)
(require 'subr-x)

(defvar my/gtd-horizon-days 2
  "Days ahead shown by the commitments and upcoming views.")

(defvar my/gtd-stale-days 21
  "A NEXT item whose last switch to NEXT is older than this is stagnant.")

;;;; Collection

;; `denote-get-path-by-id' lists every Denote file on each call, which made the
;; views spend most of their time there.  Inside `my/gtd--with-id-table' the
;; listing is done once.
(defvar my/gtd--id-table nil
  "Hash table from identifier to the files carrying it, or nil.")

(defun my/gtd--make-id-table ()
  (let ((table (make-hash-table :test #'equal)))
    (dolist (file (denote-directory-files nil nil nil nil :has-identifier))
      (push file (gethash (denote-retrieve-filename-identifier file) table)))
    table))

(defmacro my/gtd--with-id-table (&rest body)
  "Run BODY with the identifier table, building it unless already bound."
  (declare (indent 0))
  `(let ((my/gtd--id-table (or my/gtd--id-table (my/gtd--make-id-table))))
     ,@body))

(defun my/gtd--path-by-id (id)
  "Like `denote-get-path-by-id', using `my/gtd--id-table' when bound."
  (if (not my/gtd--id-table)
      (denote-get-path-by-id id)
    (when-let* ((files (reverse (gethash id my/gtd--id-table))))
      (if (cdr files)
          (denote--get-path-by-id-pick-likely-authoritative-file files)
        (car files)))))

(defun my/gtd--link-file (link)
  "Return (FILE . CUSTOM-ID) for the first denote: link in LINK, or nil."
  (when (and link (string-match "denote:\\([0-9T]+\\)\\(?:::#\\([^]]+\\)\\)?" link))
    (let* ((cid (match-string 2 link))
           (file (my/gtd--path-by-id (match-string 1 link))))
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
          :heading (concat
                    ;; Ticket number (Denote signature) before the root heading.
                    (let ((sig (and (= (org-current-level) 1) (member "ticket" kw)
                                    (denote-retrieve-filename-signature file))))
                      (if sig (format "#%s " sig) ""))
                    (replace-regexp-in-string
                     "|" "\\\\vert{}" (org-link-display-format (org-get-heading t t t t))))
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
          ;; A NEXT item dated today or later is planned, not stagnant.
          :stale (and (equal state "NEXT")
                      (not (and date (>= (org-time-stamp-to-now date) 0)))
                      (my/gtd--stale-p))
          :map (equal (org-entry-get nil "WAYFINDER") "map")
          :hidden (my/gtd--hidden-p))))

(defvar org-ql-cache)

(defun my/gtd--select (files query action)
  "`org-ql-select' over FILES; nil when FILES is empty.
\(`org-ql-select' on nil would search the current buffer.)
The org-ql cache is bypassed: it lasts until the buffer changes, but `:days',
`:stale' and `:blockers' also depend on today and on other files."
  (require 'org-ql)
  (when files
    (let ((org-ql-cache (make-hash-table :weakness 'key)))
      (org-ql-select files query :action action))))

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

(defun my/gtd--view-members (type)
  "Files of TYPE outside archive/ whose root :PROJECT: or :AREA: is this file."
  (let ((self (file-truename (buffer-file-name))))
    (my/gtd--table
     '("Data" "Estado" "Item")
     (cl-loop for f in (sort (my/denote-files-of-type type) #'string<)
              for parent = (car (my/gtd--link-file (or (my/gtd--root-prop f "PROJECT")
                                                       (my/gtd--root-prop f "AREA"))))
              when (and parent (equal (file-truename parent) self))
              collect (let ((id (denote-retrieve-filename-identifier f))
                            (sig (denote-retrieve-filename-signature f)))
                        (list (format "%s-%s-%s" (substring id 0 4) (substring id 4 6) (substring id 6 8))
                              (or (my/gtd--root-prop f "TODO") "")
                              (format "[[denote:%s][%s%s]]" id (if sig (format "#%s " sig) "")
                                      (denote-retrieve-title-or-filename f 'org))))))))

(defun org-dblock-write:my-gtd (params)
  "Dynamic block for the GTD views; see the commentary of gtd-views.el."
  (my/gtd--with-id-table
    (let* ((start (point))
           (view (plist-get params :view))
           (items (unless (memq view '(archive archive-warning maps-reached inbox someday members))
                    (my/gtd--items (plist-get params :not-regexp) (memq view '(tickler stalled)))))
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
        ('undated (my/gtd--view-undated items))
        ('someday (my/gtd--view-someday))
        ('broken (my/gtd--view-broken items))
        ('archive-warning (my/gtd--view-archive-warning))
        ('maps-reached (my/gtd--view-maps-reached))
        ('project
         (let ((self (buffer-file-name)))
           (my/gtd--items-table (seq-filter (lambda (it) (and (equal (plist-get it :project) self)
                                                              (not (and (plist-get it :root)
                                                                        (equal (plist-get it :file) self)))))
                                            items))))
        ('members (my/gtd--view-members (or (plist-get params :type) "ticket")))
        (_ (user-error "my-gtd: unknown :view %S" view)))
      (while (and (> (point) start) (eq (char-before) ?\n)) (delete-char -1)))))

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
;; `my/archive-closed-headings', `my/gtd-housekeeping'.
;; Dynamic block views (handled by `org-dblock-write:my-gtd'):
;;   :view archive          review list (closed not archived, archived with open root)
;;   :view archive-warning  overview warning (closed > 14 days, archived with open root)


(defvar my/gtd-archive-warn-days 14
  "A closed project or ticket not archived after this many days triggers the overview warning.")

;; Manual archiving of a heading follows the same scheme: SPC m s A (and
;; C-c C-x C-a) move it to the archive sibling, not to a separate _archive file.
(setq org-archive-default-command #'org-archive-to-archive-sibling)

(defconst my/gtd--archive-types '("project" "ticket")
  "Denote file types archived whole into archive/.")

;;;; Files

(defun my/gtd--archive-dir ()
  (expand-file-name "archive/" (car (denote-directories))))

(defun my/gtd--in-org-p (file)
  "Non-nil if FILE is under the first Denote directory (~/Org), MyOrg#32."
  (file-in-directory-p file (car (denote-directories))))

(defun my/gtd--archived-files ()
  "Project and ticket files inside archive/."
  (seq-filter (lambda (f) (and (string-match-p "/archive/" f)
                               (not (string-match-p "/tests/" f))))
              (denote-directory-files
               (format "__\\(?:[[:alnum:]]+_\\)*%s[_.]" (regexp-opt my/gtd--archive-types))
               nil t)))

(defun my/gtd--root-closure (file)
  "Return (STATE . CLOSED-DAYS) of the root heading of FILE.
CLOSED-DAYS is the age in days of the CLOSED timestamp, or nil.
A file that is not open is read into a temporary buffer, so that the views
do not leave a buffer behind for each archived file."
  (let ((read (lambda ()
                (org-with-wide-buffer
                 (goto-char (point-min))
                 (unless (org-at-heading-p) (outline-next-heading))
                 (when (org-at-heading-p)
                   (let ((closed (org-entry-get nil "CLOSED")))
                     (cons (org-get-todo-state)
                           (and closed (- (org-time-stamp-to-now closed)))))))))
        (buffer (find-buffer-visiting file)))
    (if buffer
        (with-current-buffer buffer (funcall read))
      (with-temp-buffer
        (insert-file-contents file)
        (delay-mode-hooks (org-mode))
        (funcall read)))))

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
    ;; Tracked files are moved with `git mv' and staged with their pending
    ;; changes; `vc-rename-file' would refuse a file edited since the last commit.
    ;; Untracked files (or no repository) fall back to a plain rename.
    (let ((default-directory (file-name-directory (expand-file-name file))))
      (if (eq 0 (process-file "git" nil nil nil "mv" "--" (expand-file-name file) new))
          (process-file "git" nil nil nil "add" "--" new)
        (rename-file file new)))
    (when buf
      (with-current-buffer buf (set-visited-file-name new t t)))
    (message "Moved to %s" (abbreviate-file-name new))
    new))

(defun my/denote-archive (&optional file)
  "Move the project or ticket FILE (default: current buffer) to archive/."
  (interactive)
  (let ((file (or file (buffer-file-name) (user-error "Buffer is not visiting a file"))))
    (my/gtd--archive-check-type file)
    (unless (my/gtd--in-org-p file)
      (user-error "Only files under %s are archived" (car (denote-directories))))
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
    (my/gtd--move-file file (car (denote-directories)))))

;;;; Headings

(defun my/archive-closed-headings ()
  "Move DONE/KILL headings to the archive sibling, in area, project and inbox
files outside archive/.
Root headings of area and project files are left alone (project files are
archived whole); inbox items are top-level headings and are archived."
  (interactive)
  (require 'org-archive)
  (let ((count 0))
    (dolist (file (my/denote-files-of-type "area" "project" "inbox"))
      (with-current-buffer (find-file-noselect file)
        (let ((min-level (if (member "inbox" (denote-extract-keywords-from-path file)) 1 2))
              points)
          (org-with-wide-buffer
           (org-map-entries
            (lambda ()
              (when (and (>= (org-current-level) min-level)
                         (my/gtd--closed-p (org-get-todo-state))
                         (not (org-in-archived-heading-p)))
                (push (point) points)))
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

;;;; Housekeeping

(defun my/gtd-housekeeping ()
  "Archive everything DONE or KILL: headings, then whole project and ticket files."
  (interactive)
  (my/org-repair-buffers)
  (let ((headings (my/archive-closed-headings))
        (files (my/gtd--closed-unarchived)))
    (dolist (row files)
      (my/denote-archive (car row)))
    (message "Housekeeping: %d heading(s), %d file(s) archived" headings (length files))))

;;;; Dynamic block views

(defun my/gtd--closed-unarchived ()
  "((FILE STATE DAYS) ...) for closed project/ticket files outside archive/."
  (cl-loop for f in (apply #'my/denote-files-of-type my/gtd--archive-types)
           for (state . days) = (my/gtd--root-closure f)
           when (and (my/gtd--closed-p state) (my/gtd--in-org-p f))
           collect (list f state days)))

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
;;                   and without any item dated today or later
;;   :view waiting   WAIT whose follow-up date is past or within a week
;;   :view tickler   ticklers revealed within the next week
;;   :view stale     NEXT stagnant for over `my/gtd-stale-days', not dated ahead
;;   :view undated   free items without SCHEDULED nor DEADLINE (Claude Code #34)
;;   :view someday   headings tagged someday (keyword or not)
;;   :view broken    :BLOCKED_BY: links without target


(defvar my/gtd-review-days 7
  "Look-ahead window, in days, of the waiting and tickler views.")

(defun my/gtd--item-link (it)
  (format "[[%s][%s]]" (plist-get it :link) (plist-get it :heading)))

(defun my/gtd--view-inbox ()
  (my/gtd--table
   '("Item" "Criado")
   (my/gtd--select (my/denote-files-of-type "inbox") '(and (level 1) (not (tags "ARCHIVE")))
                   (lambda ()
                     (list (replace-regexp-in-string "|" "\\\\vert{}" (org-link-display-format (org-get-heading t t t t)))
                           (my/gtd--date-string (org-entry-get nil "CREATED")))))))

(defun my/gtd--moving-p (it)
  "Non-nil if IT keeps its project moving: an open action or a date ahead."
  (let ((ts (or (plist-get it :date) (plist-get it :sched))))
    (or (and (not (plist-get it :hidden))
             (member (plist-get it :state) '("NEXT" "STRT" "WAIT")))
        (and ts (>= (org-time-stamp-to-now ts) 0)))))

(defun my/gtd--view-stalled (items)
  "Open, visible project roots with nothing moving (see `my/gtd--moving-p').
ITEMS must include hidden ones: a future tickler also keeps a project moving."
  (my/gtd--table
   '("Projeto" "Estado" "Área")
   (cl-loop for root in items
            for project = (plist-get root :project)
            when (and (plist-get root :root) (equal (plist-get root :file) project)
                      (not (plist-get root :hidden))
                      (not (seq-some (lambda (it)
                                       (and (equal (plist-get it :project) project)
                                            ;; The root counts by its date, not by its state.
                                            (if (and (plist-get it :root)
                                                     (equal (plist-get it :file) project))
                                                (and (plist-get it :days) (>= (plist-get it :days) 0))
                                              (my/gtd--moving-p it))))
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

(defun my/gtd--view-undated (items)
  "Free items without date, TODO last; project roots and maps are left out."
  (let ((free (my/gtd--sort
               (seq-remove (lambda (it) (or (plist-get it :date) (plist-get it :sched)
                                            (plist-get it :blockers) (plist-get it :map)
                                            (and (plist-get it :root)
                                                 (equal (plist-get it :file) (plist-get it :project)))))
                           items))))
    (my/gtd--table
     '("Estado" "Item" "Projeto" "Área")
     (mapcar (lambda (it) (list (plist-get it :state) (my/gtd--item-link it)
                                (my/gtd--name (plist-get it :project))
                                (my/gtd--name (plist-get it :area))))
             (append (seq-remove (lambda (it) (equal (plist-get it :state) "TODO")) free)
                     (seq-filter (lambda (it) (equal (plist-get it :state) "TODO")) free))))))

(defun my/gtd--view-someday ()
  "Headings with a local someday tag, with or without TODO keyword."
  (my/gtd--table
   '("Data" "Item" "Projeto" "Área")
   (mapcar (lambda (it) (list (my/gtd--date-string (or (plist-get it :date) (plist-get it :sched)))
                              (my/gtd--item-link it) (my/gtd--name (plist-get it :project))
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

;; MyOrg#39 Visão engage sobre Denote: live org-agenda analogous to
;; org-gtd-engage over `my/agenda-files' (no file, no git).

(defconst my/gtd--agenda-prefix
  '((agenda . " %-21(my/gtd--agenda-title)%?-12t% s")
    (todo . " %-21(my/gtd--agenda-title)")
    (tags . " %-21(my/gtd--agenda-title)"))
  "Agenda prefix: Denote title of the entry's file instead of the category.")

(defconst my/gtd--by-area '((:auto-map my/gtd--agenda-area))
  "org-super-agenda groups: one group per area.")

(defun my/gtd--agenda-title ()
  "Denote title of the file of the entry being formatted (empty on time-grid lines)."
  (let ((file (buffer-file-name (buffer-base-buffer))))
    (if file
        (truncate-string-to-width (denote-retrieve-title-or-filename file 'org) 20 nil nil "…")
      "")))

(defun my/gtd--area-of-point ()
  "Area file of the heading at point, resolved as in `my/gtd--item'."
  (let* ((file (buffer-file-name (buffer-base-buffer)))
         (kw (denote-extract-keywords-from-path file))
         (project (cond ((member "project" kw) file)
                        ((car (my/gtd--link-file (org-entry-get nil "PROJECT" t)))))))
    (cond ((member "area" kw) file)
          ((car (my/gtd--link-file (org-entry-get nil "AREA" t))))
          (project (car (my/gtd--link-file (my/gtd--root-prop project "AREA")))))))

(defun my/gtd--agenda-area (item)
  "org-super-agenda :auto-map key: Denote title of the area of agenda ITEM."
  (let ((marker (or (get-text-property 0 'org-hd-marker item)
                    (get-text-property 0 'org-marker item))))
    (or (and marker
             (org-with-point-at marker
               (let ((area (my/gtd--area-of-point)))
                 (and area (denote-retrieve-title-or-filename area 'org)))))
        "Sem área")))

(defun my/gtd--skip-hidden ()
  "Skip someday and future-tickler subtrees, as the overview does."
  (when (my/gtd--hidden-p)
    (save-excursion (org-end-of-subtree t) (point))))

(defun my/gtd--skip-inbox ()
  "Skip closed inbox items and inbox ticklers scheduled after today."
  (let ((time (org-get-scheduled-time (point))))
    (when (or (org-entry-is-done-p)
              (and time (> (time-to-days time) (org-today))))
      (save-excursion (org-end-of-subtree t) (point)))))

(defun my/gtd--skip-agenda ()
  "Skip tickler, WAIT and someday entries in the day block.
Tickler and WAIT have their own blocks; someday is hidden as in the overview."
  (when (or (equal (org-entry-get nil "TICKLER") "t")
            (equal (org-get-todo-state) "WAIT")
            (member "someday" (org-get-tags)))
    (save-excursion (outline-next-heading) (point))))

(defvar my/gtd-overdue-email-query
  "maildir:\"/gpetrinidasilveira@gmail.com/INBOX\" AND flag:unread AND date:..5d"
  "mu query of the INBOX messages unread for over five days (Workflow #17).")

(defun my/gtd--agenda-emails (_match)
  "Agenda block listing `my/gtd-overdue-email-query'; RET opens the message in mu4e."
  (org-agenda-prepare)
  (insert (propertize "E-mails não lidos há mais de 5 dias" 'face 'org-agenda-structure) "\n")
  (condition-case err
      (dolist (m (my/email--find my/gtd-overdue-email-query))
        (let ((from (car (plist-get m :from)))
              (id (plist-get m :message-id)))
          (insert-text-button
           (format " %-21s%s %s"
                   (truncate-string-to-width
                    (or (plist-get from :name) (plist-get from :email) "") 20 nil nil "…")
                   (format-time-string "%d/%m" (plist-get m :date))
                   (string-trim (or (plist-get m :subject) "(sem assunto)")))
           'face 'default
           'keymap (define-keymap :parent button-map "<return>" #'push-button)
           'action (lambda (_)
                     (require 'mu4e-org)
                     (mu4e-org-open (concat "msgid:" id))))
          (insert "\n")))
    ;; Shown in the block: an empty list must mean no overdue message.
    (error (insert " Consulta ao mu falhou: " (error-message-string err) "\n"))))

(after! org-agenda
  (add-to-list
   'org-agenda-custom-commands
   '("g" "GTD engage (MyOrg#39)"
     ((tags "LEVEL=1"
            ((org-agenda-overriding-header "Inbox (C-c . processa)")
             (org-agenda-files (list (my/capture-inbox-file)))
             (org-agenda-skip-function #'my/gtd--skip-inbox)))
      (agenda "" ((org-agenda-span 'day)
                  (org-agenda-overriding-header "Agenda do dia")
                  (org-agenda-skip-function #'my/gtd--skip-agenda)))
      (tags-todo "TICKLER=\"t\"+SCHEDULED<=\"<today>\""
                 ((org-agenda-overriding-header "Tickler")))
      (tags-todo "TODO=\"WAIT\"+SCHEDULED<=\"<today>\""
                 ((org-agenda-overriding-header "Delegados a cobrar")))
      (my/gtd--agenda-emails "")
      (todo "NEXT" ((org-agenda-overriding-header "NEXT por área")
                    (org-agenda-skip-function #'my/gtd--skip-hidden)
                    (org-super-agenda-groups my/gtd--by-area)))
      (todo "STRT" ((org-agenda-overriding-header "Em andamento (STRT)")))
      (tags-todo "WAYFINDER=\"map\""
                 ((org-agenda-overriding-header "Stuck maps (filhos abertos, nenhum NEXT/STRT)")
                  (org-agenda-skip-function #'my/gtd--skip-unless-stuck-map))))
     ((org-agenda-prefix-format my/gtd--agenda-prefix)
      (org-agenda-skip-scheduled-if-done t)
      (org-agenda-skip-deadline-if-done t)))))

(defun my/gtd-engage ()
  "Run `my/gtd-housekeeping', then the live engage view (MyOrg#39)."
  (interactive)
  (my/gtd--snapshot-agenda)
  ;; A failed archive is reported and must not block the view.
  (with-demoted-errors "Housekeeping: %S" (my/gtd-housekeeping))
  (my/gtd--with-id-table (org-agenda nil "g")))

(defun my/gtd-engage-tagged (tag)
  "NEXT items with context TAG, grouped by area (as `org-gtd-engage-tagged')."
  (interactive (list (completing-read "Contexto: " (mapcar #'car org-tag-alist) nil t)))
  (my/gtd--snapshot-agenda)
  (let ((org-agenda-custom-commands
         `(("G" ,(concat "NEXT " tag) tags-todo ,(concat tag "/NEXT")
            ((org-agenda-prefix-format my/gtd--agenda-prefix)
             (org-agenda-skip-function #'my/gtd--skip-hidden)
             (org-super-agenda-groups my/gtd--by-area))))))
    (my/gtd--with-id-table (org-agenda nil "G"))))

(defun my/gtd-overview ()
  "Open the GTD overview and refresh its dblocks (MyOrg#25).
Nothing is saved until \\`q', which also closes what the view opened."
  (interactive)
  (let ((before (buffer-list))
        (file (car (denote-directory-files "--overview__overview\\.org\\'" nil t "/archive/"))))
    (unless file (user-error "No --overview__overview file in denote-directory"))
    (find-file file)
    (unless my/gtd-overview-mode
      (setq my/gtd--overview-before before)
      (my/gtd-overview-mode 1))
    (my/gtd--with-id-table (org-update-all-dblocks))))

;;;; Updating the blocks of every file

(defun my/gtd--block-files ()
  "Denote files outside archive/ and tests/ with a my-gtd or my-supervisions block."
  (with-temp-buffer
    (apply #'call-process "grep" nil t nil "-rlE" "--include=*.org"
           "--exclude-dir=archive" "--exclude-dir=tests"
           "^[ \t]*#\\+BEGIN: my-(gtd|supervisions)" (denote-directories))
    (split-string (buffer-string) "\n" t)))

(defun my/gtd-update-blocks ()
  "Update the GTD blocks of every file that has them, and save those files.
Unedited buffers changed on disk are reloaded first, because the views read
the buffers.  A file with unsaved edits is updated but not saved."
  (interactive)
  (let ((before (buffer-list)) (files (my/gtd--block-files)) pending)
    (dolist (buffer before)
      (when (and (my/gtd--org-file-buffer-p buffer)
                 (not (buffer-modified-p buffer))
                 (file-exists-p (buffer-file-name buffer))
                 (not (verify-visited-file-modtime buffer)))
        (with-current-buffer buffer (revert-buffer t t t))))
    (my/gtd--with-id-table
      (dolist (file files)
        (with-current-buffer (find-file-noselect file)
          (let ((edited (buffer-modified-p)))
            (org-with-wide-buffer
             (org-map-dblocks
              (lambda ()
                (when (looking-at-p "[ \t]*#\\+BEGIN: my-\\(?:gtd\\|supervisions\\)")
                  (org-update-dblock)))))
            (if edited (push (buffer-name) pending) (save-buffer))))))
    (dolist (buffer (buffer-list))
      (when (and (not (memq buffer before))
                 (my/gtd--org-file-buffer-p buffer)
                 (not (buffer-modified-p buffer)))
        (kill-buffer buffer)))
    (message "Blocos atualizados em %d arquivos%s" (length files)
             (if pending (format "; com edição não salva: %s" (string-join pending ", ")) ""))))

(defun my/gtd-help ()
  "Open the GTD help file (shortcuts and ticket workflow); keep it in step with this section."
  (interactive)
  (let ((file (car (denote-directory-files "--ajuda-do-gtd__help\\.org\\'" nil t "/archive/"))))
    (unless file (user-error "No --ajuda-do-gtd__help file in denote-directory"))
    (find-file file)))

(map! :leader
      (:prefix ("o g" . "GTD")
       :desc "Engage" "e" #'my/gtd-engage
       :desc "Engage by context" "t" #'my/gtd-engage-tagged
       :desc "Overview" "o" #'my/gtd-overview
       :desc "Housekeeping (archive closed)" "a" #'my/gtd-housekeeping
       :desc "Import Google Tasks" "i" #'my/gtasks-import
       :desc "Update all blocks" "u" #'my/gtd-update-blocks
       :desc "Help" "h" #'my/gtd-help))

;; Workflow #18 Relações de desbloqueio no GTD sobre tickets Denote.
;; The state logic lives in ~/Org/scripts/tickets (promote, maps);
;; tests: ~/Org/tests/gtd-unblocking/run.sh (reads this block by name).

(defvar my/gtd-tickets-root (expand-file-name "~/Org/")
  "Root of the Denote tickets, passed to the script as TICKETS_ROOT.")

(defvar my/gtd-tickets-script (expand-file-name "~/Org/scripts/tickets")
  "Script that lists and promotes Denote tickets.")

(defun my/gtd--tickets (&rest args)
  "Rows (lists of TSV fields) printed by `my/gtd-tickets-script' with ARGS."
  (let ((process-environment (cons (concat "TICKETS_ROOT=" my/gtd-tickets-root)
                                   process-environment)))
    (with-temp-buffer
      (unless (zerop (apply #'call-process my/gtd-tickets-script nil '(t nil) nil args))
        (user-error "tickets %s failed" (string-join args " ")))
      (mapcar (lambda (line) (split-string line "\t"))
              (split-string (buffer-string) "\n" t)))))

(defun my/gtd--ticket-file-p (file)
  "Non-nil if FILE is a Denote ticket (keyword ticket in the name)."
  (and file (string-match-p "__\\([^_./]+_\\)*ticket\\(_[^./]+\\)*\\.org\\'" file)))

;;;; BLOCKER

(defun my/gtd-block-on-open-blockers (change)
  "`org-blocker-hook': refuse STRT or DONE while :BLOCKED_BY: is open or broken.
The refusal names the open blockers through `org-block-entry-blocking'."
  (let ((value (and (eq (plist-get change :type) 'todo-state-change)
                    (member (plist-get change :to) '("STRT" "DONE"))
                    (org-entry-get (plist-get change :position) "BLOCKED_BY")))
        open)
    (if (not (and value (setq open (my/gtd--blockers value))))
        t
      (setq org-block-entry-blocking
            (mapconcat (lambda (b) (format "%s (%s)" (car b) (cdr b))) open ", "))
      nil)))

(add-hook 'org-blocker-hook #'my/gtd-block-on-open-blockers)

;;;; Promotion when a ticket closes

(defun my/gtd-promote-after-close ()
  "After a ticket root goes DONE or KILL, run `tickets promote'.
Org buffers under `my/gtd-tickets-root' are saved first; buffers of the
rewritten files are reverted."
  (when (and (member org-state '("DONE" "KILL"))
             (= (org-current-level) 1)
             (my/gtd--ticket-file-p (buffer-file-name)))
    (save-some-buffers t (lambda () (and buffer-file-name (derived-mode-p 'org-mode)
                                         (file-in-directory-p buffer-file-name my/gtd-tickets-root))))
    (let ((changes (my/gtd--tickets "promote")))
      (dolist (c changes)
        (when-let* ((buf (find-buffer-visiting (nth 3 c))))
          (with-current-buffer buf (revert-buffer t t t))))
      (when changes
        (message "tickets promote: %s"
                 (mapconcat (lambda (c) (format "%s %s→%s" (nth 0 c) (nth 1 c) (nth 2 c)))
                            changes ", "))))))

(add-hook 'org-after-todo-state-change-hook #'my/gtd-promote-after-close)

;;;; Maps: stuck (engage) and destination reached (overview)

(defun my/gtd--maps ()
  "Open maps as plists (:id :state :open :active :blocked :title :file)."
  (mapcar (lambda (r)
            (list :id (nth 0 r) :state (nth 1 r)
                  :open (string-to-number (nth 2 r)) :active (string-to-number (nth 3 r))
                  :blocked (equal (nth 4 r) "1") :title (nth 5 r) :file (nth 6 r)))
          (my/gtd--tickets "maps")))

(defun my/gtd--map-stuck-p (m)
  "Unblocked map M with open children, none NEXT or STRT."
  (and (not (plist-get m :blocked)) (> (plist-get m :open) 0) (zerop (plist-get m :active))))

(defun my/gtd--map-reached-p (m)
  "Unblocked map M without open children."
  (and (not (plist-get m :blocked)) (zerop (plist-get m :open))))

(defvar my/gtd--stuck-maps nil
  "(TIME . IDS) of the last stuck-map computation; the skip function runs per heading.")

(defun my/gtd--stuck-map-ids ()
  "Identifiers of the stuck maps, recomputed when older than 10 seconds."
  (unless (and my/gtd--stuck-maps
               (< (float-time (time-since (car my/gtd--stuck-maps))) 10))
    (setq my/gtd--stuck-maps
          (cons (current-time)
                (mapcar (lambda (m) (plist-get m :id))
                        (seq-filter #'my/gtd--map-stuck-p (my/gtd--maps))))))
  (cdr my/gtd--stuck-maps))

(defun my/gtd--skip-unless-stuck-map ()
  "Agenda skip function: keep only the root heading of a stuck map."
  (let ((name (file-name-nondirectory (or (buffer-file-name (buffer-base-buffer)) ""))))
    (unless (and (= (org-current-level) 1)
                 (string-match "\\`[0-9]\\{8\\}T[0-9]\\{6\\}" name)
                 (member (match-string 0 name) (my/gtd--stuck-map-ids)))
      (save-excursion (outline-next-heading) (point)))))

(defun my/gtd--view-maps-reached ()
  "Overview warning (:view maps-reached): open maps without open children."
  (when-let* ((maps (seq-filter #'my/gtd--map-reached-p (my/gtd--maps))))
    (insert "*Aviso:* destino alcançado? fechar o mapa: "
            (mapconcat (lambda (m) (format "[[denote:%s][%s]]" (plist-get m :id) (plist-get m :title)))
                       maps ", ")
            "\n")))

;;;; Leaving a view

(defvar my/gtd--agenda-before nil
  "Buffers alive before the engage view was opened, or nil.")

(defvar-local my/gtd--overview-before nil
  "Buffers alive before the overview was opened.")

(defun my/gtd--snapshot-agenda ()
  "Remember the buffers alive before engage; a rebuild keeps the first list."
  (unless (and my/gtd--agenda-before
               (get-buffer (or (bound-and-true-p org-agenda-buffer-name) "*Org Agenda*")))
    (setq my/gtd--agenda-before (buffer-list))))

(defun my/gtd--org-file-buffer-p (buffer)
  "Non-nil if BUFFER visits an Org file under the Denote directory."
  (let ((file (buffer-file-name buffer)))
    (and file
         (with-current-buffer buffer (derived-mode-p 'org-mode))
         (file-in-directory-p file (car (denote-directories))))))

(defun my/gtd--close-view (before)
  "Save every modified Org buffer, then kill the Org buffers not in BEFORE.
A buffer that fails to save, or changed on disk, stays open and is reported."
  (let (failed)
    (dolist (buffer (buffer-list))
      (when (and (buffer-modified-p buffer) (my/gtd--org-file-buffer-p buffer))
        (with-current-buffer buffer
          (if (verify-visited-file-modtime buffer)
              (condition-case nil (save-buffer)
                (error (push (buffer-name) failed)))
            (push (buffer-name) failed)))))
    (dolist (buffer (buffer-list))
      (when (and (not (memq buffer before))
                 (my/gtd--org-file-buffer-p buffer)
                 (not (buffer-modified-p buffer)))
        (kill-buffer buffer)))
    (when failed
      (message "Não salvos: %s" (string-join failed ", ")))))

(defun my/gtd--after-agenda-quit (&rest _)
  (when my/gtd--agenda-before
    (my/gtd--close-view my/gtd--agenda-before)
    (setq my/gtd--agenda-before nil)))

(advice-add 'org-agenda-quit :after #'my/gtd--after-agenda-quit)

(defun my/gtd-overview-quit ()
  "Save the Org buffers and close the overview and what it opened."
  (interactive)
  (let ((overview (current-buffer))
        (before my/gtd--overview-before))
    ;; An overview already open before the command is closed too.
    (my/gtd--close-view (remq overview before))
    (when (buffer-live-p overview)
      (bury-buffer overview))))

(define-minor-mode my/gtd-overview-mode
  "Bind \\`q' to leave the GTD overview."
  :keymap (make-sparse-keymap))

(after! evil
  (evil-define-key* 'normal my/gtd-overview-mode-map "q" #'my/gtd-overview-quit)
  (add-hook 'my/gtd-overview-mode-hook #'evil-normalize-keymaps))

;;;; Acting on an item

(defconst my/gtd-area-keys
  '(("t" . "teaching") ("r" . "research") ("v" . "reviews") ("s" . "supervision")
    ("a" . "administration") ("b" . "bureaucracy") ("p" . "personal")
    ("w" . "workflow"))
  "Key of the processing menu and the slug of the area file it sends to.")

(defun my/gtd--target ()
  "Marker of the heading of the agenda line, or of the heading at point."
  (if (derived-mode-p 'org-agenda-mode)
      (or (org-get-at-bol 'org-hd-marker) (user-error "No item on this line"))
    (save-excursion (org-back-to-heading t) (point-marker))))

(defun my/gtd--inbox-item-p (marker)
  "Non-nil if MARKER is on a top-level heading of the inbox file."
  (org-with-point-at marker
    (let ((file (buffer-file-name (buffer-base-buffer))))
      (and file
           (member "inbox" (denote-extract-keywords-from-path file))
           (= (org-current-level) 1)))))

(defun my/gtd--flush-log ()
  "Write the pending state-change note now, so that the save includes it."
  (when (memq 'org-add-log-note (default-value 'post-command-hook))
    (org-add-log-note)))

(defun my/gtd--refresh ()
  (when (derived-mode-p 'org-agenda-mode)
    (my/gtd--with-id-table (org-agenda-redo))))

(defun my/gtd--on-item (fn)
  "Call FN on the target heading, save its file and refresh the agenda."
  (org-with-point-at (my/gtd--target)
    (funcall fn)
    (my/gtd--flush-log)
    (save-buffer))
  (my/gtd--refresh))

(defun my/gtd--shift (days)
  "Move SCHEDULED (else DEADLINE) by DAYS; schedule from today if undated."
  (let ((stamp (cond ((org-entry-get nil "SCHEDULED") org-scheduled-time-regexp)
                     ((org-entry-get nil "DEADLINE") org-deadline-time-regexp))))
    (if (not stamp)
        (org-schedule nil (format "+%dd" days))
      (save-excursion
        (org-back-to-heading t)
        (re-search-forward stamp (save-excursion (outline-next-heading) (point)))
        (goto-char (match-beginning 1))
        (org-timestamp-change days 'day)))))

(defun my/gtd-act-schedule ()
  (interactive)
  (my/gtd--on-item (lambda () (call-interactively #'org-schedule))))

(defun my/gtd-act-deadline ()
  (interactive)
  (my/gtd--on-item (lambda () (call-interactively #'org-deadline))))

(defun my/gtd-act-day ()
  (interactive)
  (my/gtd--on-item (lambda () (my/gtd--shift 1))))

(defun my/gtd-act-week ()
  (interactive)
  (my/gtd--on-item (lambda () (my/gtd--shift 7))))

(defun my/gtd-act-unschedule ()
  (interactive)
  (my/gtd--on-item (lambda () (org-schedule '(4)))))

(defun my/gtd-act-undeadline ()
  (interactive)
  (my/gtd--on-item (lambda () (org-deadline '(4)))))

(defun my/gtd-act-state ()
  (interactive)
  (my/gtd--on-item (lambda () (call-interactively #'org-todo))))

(defun my/gtd-act-done ()
  (interactive)
  (my/gtd--on-item (lambda () (org-todo "DONE"))))

(defun my/gtd-act-kill ()
  (interactive)
  (my/gtd--on-item (lambda () (org-todo "KILL"))))

(defun my/gtd--email-deadline ()
  "Give the undated action at point, if linked to an e-mail, its five-day DEADLINE."
  (unless (or (org-entry-get nil "SCHEDULED") (org-entry-get nil "DEADLINE"))
    (when-let* ((id (save-excursion
                      (org-back-to-heading t)
                      (when (re-search-forward "mu4e:msgid:\\([^] \t\n]+\\)"
                                               (save-excursion (org-end-of-subtree t) (point)) t)
                        (match-string-no-properties 1))))
                (message (car (my/email--find (concat "msgid:" id)))))
      (org-deadline nil (my/email--deadline message)))))

(defun my/gtd--move (dest)
  "Ask state and date of the inbox item, then refile it under the root of DEST."
  (let* ((marker (my/gtd--target))
         (state (pcase (read-char-choice "Estado: [n]ext [t]odo [w]ait [s]omeday "
                                         '(?n ?t ?w ?s))
                  (?n "NEXT") (?t "TODO") (?w "WAIT") (?s 'someday)))
         ;; An inbox tickler's date only revealed the item: ask a new one.
         (tickler (org-with-point-at marker (org-entry-get nil "TICKLER")))
         (scheduled (unless tickler
                      (org-with-point-at marker (org-entry-get nil "SCHEDULED"))))
         (delegate (when (equal state "WAIT") (my/contact-pick "Delegated to: ")))
         (when-str (cond (scheduled nil)
                         ((equal state "WAIT") (org-read-date nil nil nil "Follow up"))
                         (t (condition-case nil
                                 (org-read-date nil nil nil "SCHEDULED (C-g pula)")
                               (quit nil))))))
    (org-with-point-at marker
      (if (eq state 'someday)
          (progn (org-todo 'none) (org-toggle-tag "someday" 'on))
        (org-todo state))
      (my/gtd--flush-log)
      (when tickler
        (org-entry-delete nil "TICKLER")
        (org-schedule '(4)))
      (when (and when-str (not (string-empty-p when-str)))
        (org-schedule nil (org-read-date nil nil when-str)))
      (when (member state '("NEXT" "TODO"))
        ;; A mu failure is reported and must not block the refile.
        (with-demoted-errors "Prazo do e-mail: %S" (my/gtd--email-deadline)))
      (when delegate (org-entry-put nil "DELEGATED_TO" delegate))
      (let ((source (current-buffer))
            (target (find-file-noselect dest))
            rfloc)
        (with-current-buffer target
          (org-with-wide-buffer
           (my/capture-goto-root)
           (setq rfloc (list (org-get-heading t t t t) dest nil (point)))))
        (org-refile nil nil rfloc)
        ;; Destination first: a failure in between duplicates, never loses.
        (with-current-buffer target (save-buffer))
        (with-current-buffer source (save-buffer))))
    (my/gtd--refresh)
    (message "Movido para %s" (denote-retrieve-title-or-filename dest 'org))))

(defun my/gtd-process-area ()
  "Send the inbox item to the area of the key that invoked this command."
  (interactive)
  (let ((slug (cdr (assoc (string last-command-event) my/gtd-area-keys))))
    (my/gtd--move
     (or (seq-find (lambda (f) (equal (denote-retrieve-filename-title f) slug))
                   (my/denote-files-of-type "area"))
         (user-error "No area file %s" slug)))))

(defun my/gtd-process-project ()
  (interactive)
  (my/gtd--move (my/denote-pick "Project: " "project")))

(after! org
  (require 'transient)

  (transient-define-prefix my/gtd-item-menu ()
    "Act on the heading at point or on the agenda line."
    ["Data"
     ("s" "SCHEDULED" my/gtd-act-schedule)
     ("d" "DEADLINE" my/gtd-act-deadline)
     ("+" "Adiar 1 dia" my/gtd-act-day)
     ("w" "Adiar 1 semana" my/gtd-act-week)
     ("x" "Remover SCHEDULED" my/gtd-act-unschedule)
     ("X" "Remover DEADLINE" my/gtd-act-undeadline)]
    ["Estado"
     ("t" "Escolher estado" my/gtd-act-state)
     ("D" "DONE" my/gtd-act-done)
     ("K" "KILL" my/gtd-act-kill)])

  (transient-define-prefix my/gtd-inbox-menu ()
    "Process the inbox item at point."
    ["Mover para área"
     ("t" "Teaching" my/gtd-process-area)
     ("r" "Research" my/gtd-process-area)
     ("v" "Reviews" my/gtd-process-area)
     ("s" "Supervision" my/gtd-process-area)
     ("a" "Administration" my/gtd-process-area)
     ("b" "Bureaucracy" my/gtd-process-area)
     ("p" "Personal" my/gtd-process-area)
     ("w" "Workflow" my/gtd-process-area)
     ("P" "Projeto..." my/gtd-process-project)]
    ["Sem mover"
     ("D" "DONE" my/gtd-act-done)
     ("K" "KILL" my/gtd-act-kill)
     ("c" "Reagendar" my/gtd-act-schedule)
     ("." "Outras ações" my/gtd-item-menu)]))

(defun my/gtd-act (&optional arg)
  "Menu of the item: inbox processing or item actions.
In Org text outside a heading, run `org-timestamp' with ARG instead."
  (interactive "P")
  (cond ((and (derived-mode-p 'org-mode) (not (org-at-heading-p)))
         (org-timestamp arg))
        ((my/gtd--inbox-item-p (my/gtd--target))
         (my/gtd-inbox-menu))
        (t (my/gtd-item-menu))))

(map! :after org :map org-mode-map "C-c ." #'my/gtd-act)
(map! :after org-agenda :map org-agenda-mode-map "C-c ." #'my/gtd-act)
(map! :after evil-org-agenda :map evil-org-agenda-mode-map :m "q" #'org-agenda-quit)

;;;; Reading list

(defconst my/reading-placeholder "TO FILL"
  "Value of a reading's field still to be filled.")

(defconst my/reading-file-regexp "--reading-list__.*readinglist\\.org\\'")

(defun my/reading-file ()
  "The Denote reading list."
  (or (car (denote-directory-files my/reading-file-regexp nil t "/archive/"))
      (user-error "No --reading-list__readinglist file in denote-directory")))

(defun my/reading-goto-root ()
  "Move to the \"Readings\" heading, created before the first heading if missing."
  (goto-char (point-min))
  (unless (re-search-forward "^\\* Readings[ \t]*$" nil t)
    (goto-char (point-min))
    (if (re-search-forward "^\\* " nil t)
        (beginning-of-line)
      (goto-char (point-max))
      (unless (bolp) (insert "\n")))
    (insert "* Readings\n")
    (forward-line -1))
  (beginning-of-line))

(defun my/reading--clean (value)
  "VALUE without BibTeX braces and line breaks, or nil when empty."
  (when value
    (let ((v (string-trim (replace-regexp-in-string
                           "[ \t\n]+" " " (replace-regexp-in-string "[{}]" "" value)))))
      (unless (string-empty-p v) v))))

(defun my/reading--zotero-fields (key)
  "Plist of the metadata of Zotero entry KEY, read by citar from the exported bib."
  (cl-flet ((get (field) (my/reading--clean (citar-get-value field key))))
    (list :citekey key :title (get "title") :author (get "author")
          :year (let ((d (or (get "date") (get "year"))))
                  (and d (substring d 0 (min 4 (length d)))))
          :doi (get "doi") :url (get "url") :abstract (get "abstract"))))

(defun my/reading--doi (string)
  "The DOI contained in STRING, or nil."
  (when (string-match "\\(10\\.[0-9]\\{4,9\\}/[^ \t\n?#]+\\)" string)
    (match-string 1 string)))

(defun my/reading--crossref (doi)
  "Plist of the CrossRef metadata of DOI, or nil when the request fails."
  (with-demoted-errors "CrossRef: %S"
    (let ((buffer (url-retrieve-synchronously
                   (concat "https://api.crossref.org/works/"
                           (mapconcat #'url-hexify-string (split-string doi "/") "/"))
                   t t 15)))
      (when buffer
        (with-current-buffer buffer
          (unwind-protect
              (progn
                (goto-char (point-min))
                (when (and (looking-at "HTTP/[0-9.]+ 200")
                           (re-search-forward "\r?\n\r?\n" nil t))
                  (let* ((msg (alist-get 'message
                                         (json-parse-buffer :object-type 'alist
                                                            :array-type 'list)))
                         (authors (mapconcat (lambda (a) (alist-get 'family a))
                                             (alist-get 'author msg) " and ")))
                    (list :title (my/reading--clean (car (alist-get 'title msg)))
                          :author (my/reading--clean authors)
                          :year (let ((y (caar (alist-get 'date-parts (alist-get 'issued msg)))))
                                  (and y (number-to-string y)))
                          :abstract (my/reading--clean
                                     (replace-regexp-in-string
                                      "<[^>]+>" " " (or (alist-get 'abstract msg) "")))))))
            (kill-buffer buffer)))))))

(defun my/reading--link-fields ()
  "Plist of a reading given by URL or DOI."
  (let* ((input (string-trim (read-string "URL or DOI: ")))
         (url-p (string-match-p "\\`https?://" input))
         (doi (my/reading--doi input))
         (meta (and doi (my/reading--crossref doi))))
    (append (list :url (and url-p input) :doi doi)
            (if (plist-get meta :title)
                meta
              (append (list :title (read-string
                                    "Title: " (and url-p (ignore-errors
                                                           (org-cliplink-retrieve-title-synchronously input)))))
                      meta)))))

(defun my/reading--duplicate (fields)
  "Title of a reading with the citekey, DOI or URL of FIELDS, or nil."
  (with-current-buffer (find-file-noselect (my/reading-file))
    (org-with-wide-buffer
     (cl-loop for (prop key) in '(("CITEKEY" :citekey) ("DOI" :doi) ("URL" :url))
              for value = (plist-get fields key)
              when (and value
                        (progn (goto-char (point-min))
                               (re-search-forward
                                (format "^[ \t]*:%s:[ \t]+%s[ \t]*$" prop (regexp-quote value))
                                nil t)))
              return (org-get-heading t t t t)))))

(defun my/reading--ask-links ()
  "Denote links to areas, projects and tickets, picked until [done]."
  (let ((cands (cons '("[done]")
                     (mapcar (lambda (f) (cons (denote-retrieve-title-or-filename f 'org) f))
                             (my/denote-files-of-type "area" "project" "ticket"))))
        links file)
    (while (setq file (cdr (assoc (completing-read "Linked to: " cands nil t) cands)))
      (push (my/denote-link-string file) links))
    (nreverse links)))

(defun my/reading-entry (fields why links source &optional state)
  "Org text of a reading with metadata FIELDS, WHY, LINKS, SOURCE and STATE."
  (let ((get (lambda (key) (or (plist-get fields key) my/reading-placeholder))))
    (concat "* " (if state (concat state " ") "") (funcall get :title) "\n"
            ":PROPERTIES:\n"
            (format-time-string ":CREATED: [%Y-%m-%d %a %H:%M]\n")
            (mapconcat (lambda (p) (format ":%s: %s\n" (car p) (funcall get (cdr p))))
                       '(("CITEKEY" . :citekey) ("AUTHOR" . :author) ("YEAR" . :year)
                         ("DOI" . :doi) ("URL" . :url))
                       "")
            (if (string-empty-p source) "" (format ":SOURCE: %s\n" source))
            ":END:\n"
            "- Why :: " (if (string-empty-p why) my/reading-placeholder why) "\n"
            "- Linked to :: " (if links (string-join links ", ") "none") "\n"
            "- Abstract :: " (funcall get :abstract) "\n")))

(defvar my/reading--pending nil
  "Entry built by `my/reading-capture-template', inserted by the template.")

(defun my/reading-take-pending ()
  (prog1 my/reading--pending (setq my/reading--pending nil)))

(defun my/reading-capture-template ()
  "Ask for the reading and return a template that inserts it verbatim.
The text goes through %(...) so that a % in a title or abstract is not an escape."
  (let* ((fields (pcase (read-char-choice "Reading from: [z]otero [l]ink or DOI [t]itle "
                                          '(?z ?l ?t))
                   (?z (my/reading--zotero-fields (citar-select-ref)))
                   (?l (my/reading--link-fields))
                   (?t (list :title (read-string "Title: ")))))
         (dup (my/reading--duplicate fields)))
    (when (and dup (not (y-or-n-p (format "Already listed as \"%s\"; capture anyway? " dup))))
      (user-error "Capture cancelled"))
    (setq my/reading--pending
          (my/reading-entry fields
                            (read-string "Why: ")
                            (my/reading--ask-links)
                            (string-trim (read-string "Source (who or where; RET = none): "))))
    "%(my/reading-take-pending)%?"))

(defun my/reading--placeholder-p (value)
  (or (null value) (equal value my/reading-placeholder)))

(defun my/reading-link-zotero ()
  "Fill the reading at point (Org or agenda) from a Zotero entry; filled fields are kept."
  (interactive)
  (let ((fields (my/reading--zotero-fields (citar-select-ref))))
    (org-with-point-at (my/gtd--target)
      (pcase-dolist (`(,prop . ,key) '(("CITEKEY" . :citekey) ("AUTHOR" . :author)
                                       ("YEAR" . :year) ("DOI" . :doi) ("URL" . :url)))
        (when (and (plist-get fields key)
                   (my/reading--placeholder-p (org-entry-get nil prop)))
          (org-entry-put nil prop (plist-get fields key))))
      (when (and (plist-get fields :title)
                 (equal (org-get-heading t t t t) my/reading-placeholder))
        (org-edit-headline (plist-get fields :title)))
      (when (plist-get fields :abstract)
        (save-excursion
          (when (re-search-forward
                 (concat "^- Abstract :: " (regexp-quote my/reading-placeholder) "$")
                 (save-excursion (outline-next-heading) (point)) t)
            (replace-match (concat "- Abstract :: " (plist-get fields :abstract)) t t)))))))

(defun my/reading-create-note ()
  "Create the own note of the reading at point and record it in :NOTE:.
An existing citar-denote note of the citekey is linked instead of a new one."
  (interactive)
  (let* ((marker (my/gtd--target))
         (key (org-with-point-at marker (org-entry-get nil "CITEKEY")))
         (key (if (and (my/reading--placeholder-p key)
                       (y-or-n-p "No citekey: link it to Zotero first? "))
                  (progn (org-with-point-at marker (my/reading-link-zotero))
                         (org-with-point-at marker (org-entry-get nil "CITEKEY")))
                key))
         (file (if (my/reading--placeholder-p key)
                   (denote (org-with-point-at marker (org-get-heading t t t t))
                           (denote-keywords-prompt) 'org nil nil
                           (alist-get 'biblio denote-templates))
                 (or (car (gethash key (citar-denote--get-notes (list key))))
                     (progn (citar-create-note key) (buffer-file-name))))))
    (org-with-point-at marker
      (org-entry-put nil "NOTE" (my/denote-link-string file)))
    file))

(defun my/reading--on-state-change ()
  "A reading that becomes TOREAD gets its own note, once."
  (when (and (equal org-state "TOREAD")
             (buffer-file-name)
             (string-match-p my/reading-file-regexp (buffer-file-name))
             (not (org-entry-get nil "NOTE")))
    ;; Zotero tags first; a failure there (no key, offline) leaves
    ;; SPC o g T for later and still makes the note.
    (condition-case err
        (unless (org-entry-get nil "ZOTERO_TAGS") (my/reading-to-zotero))
      ((error quit) (message "Zotero skipped: %s" (error-message-string err)) (sit-for 2)))
    (my/reading-create-note)))

(add-hook 'org-after-todo-state-change-hook #'my/reading--on-state-change)

;;;; Zotero: vocabulary tags and items through the web API
;; pass entry zotero/api-key: first line the API key (write access to the
;; personal library); optional field user-id: the numeric library id,
;; otherwise asked once to the API (keys/current) and kept for the session.

(defconst my/zotero-pass-entry "zotero/api-key")

(defvar my/zotero--user-id nil
  "Numeric library id of the API key, once known.")

(defun my/zotero--user-id (key)
  "Library id of KEY: field user-id of the pass entry, else from the API."
  (or my/zotero--user-id
      (setq my/zotero--user-id
            (or (auth-source-pass-get "user-id" my/zotero-pass-entry)
                (let* ((url-request-method "GET")
                       (url-request-extra-headers
                        `(("Zotero-API-Key" . ,key) ("Zotero-API-Version" . "3")))
                       (buffer (url-retrieve-synchronously
                                "https://api.zotero.org/keys/current" t t 20)))
                  (unless buffer (user-error "Zotero: no answer"))
                  (with-current-buffer buffer
                    (unwind-protect
                        (progn
                          (goto-char (point-min))
                          (re-search-forward "\r?\n\r?\n" nil t)
                          (let ((id (alist-get 'userID
                                               (json-parse-buffer :object-type 'alist))))
                            (unless id (user-error "Zotero: the API key has no user id"))
                            (format "%s" id)))
                      (kill-buffer buffer))))))))

(defconst my/zotero-tag-regexp "\\`[a-z]+/[a-z0-9-]+\\'"
  "Form of a vocabulary tag: facet/name, lower case.")

(defun my/zotero-vocabulary-file ()
  (or (car (denote-directory-files "--zotero-tag-vocabulary__" nil t "/archive/"))
      (user-error "No --zotero-tag-vocabulary file in denote-directory")))

(defun my/zotero-vocabulary ()
  "Tags of the vocabulary file, in file order."
  (with-temp-buffer
    (insert-file-contents (my/zotero-vocabulary-file))
    (let (tags)
      (while (re-search-forward "^- =\\([a-z]+/[a-z0-9-]+\\)= ::" nil t)
        (push (match-string-no-properties 1) tags))
      (nreverse tags))))

(defun my/zotero-vocabulary-add (tag)
  "Add TAG to the vocabulary under its facet heading, created if missing."
  (let ((facet (car (split-string tag "/"))))
    (with-current-buffer (find-file-noselect (my/zotero-vocabulary-file))
      (org-with-wide-buffer
       (goto-char (point-min))
       (if (re-search-forward (format "^\\* %s[ \t]*$" (regexp-quote facet)) nil t)
           (org-end-of-subtree t)
         (goto-char (point-max))
         (insert "\n* " facet))
       (unless (bolp) (insert "\n"))
       (insert (format "- =%s= :: %s\n" tag my/reading-placeholder)))
      (save-buffer))))

(defun my/zotero-pick-tags ()
  "Tags picked from the vocabulary; a new one enters it after confirmation."
  (let* ((vocab (my/zotero-vocabulary))
         (picked (completing-read-multiple "Zotero tags: " vocab)))
    (seq-filter
     (lambda (tag)
       (or (member tag vocab)
           (if (not (string-match-p my/zotero-tag-regexp tag))
               (progn (message "Ignored %s: use facet/name, lower case" tag) (sit-for 1) nil)
             (when (y-or-n-p (format "Add %s to the vocabulary? " tag))
               (my/zotero-vocabulary-add tag)
               t))))
     picked)))

(defun my/zotero--request (method path &optional data version)
  "Call the Zotero web API; return (STATUS JSON)."
  (require 'auth-source-pass)
  (require 'json)
  (let* ((key (encode-coding-string ; unibyte: url.el refuses multibyte headers with an accented body
               (or (auth-source-pass-get 'secret my/zotero-pass-entry)
                   (user-error "No API key in pass entry %s" my/zotero-pass-entry))
               'utf-8))
         (user (my/zotero--user-id key))
         (url-request-method method)
         (url-request-extra-headers
          `(("Zotero-API-Key" . ,key) ("Zotero-API-Version" . "3")
            ,@(when data '(("Content-Type" . "application/json")))
            ,@(when version
                `(("If-Unmodified-Since-Version" . ,(format "%s" version))))))
         (url-request-data (and data (encode-coding-string (json-encode data) 'utf-8)))
         (buffer (url-retrieve-synchronously
                  (encode-coding-string
                   (format "https://api.zotero.org/users/%s/%s" user path) 'utf-8)
                  t t 20)))
    (unless buffer (user-error "Zotero: no answer"))
    (with-current-buffer buffer
      (unwind-protect
          (progn
            (goto-char (point-min))
            (let ((status (and (looking-at "HTTP/[0-9.]+ \\([0-9]+\\)")
                               (string-to-number (match-string 1)))))
              (re-search-forward "\r?\n\r?\n" nil t)
              (skip-chars-forward " \t\r\n")
              (list status
                    (unless (eobp)
                      (json-parse-buffer :object-type 'alist :array-type 'list
                                         :null-object nil :false-object nil)))))
        (kill-buffer buffer)))))

(defun my/zotero-find-item (title doi)
  "Data alist of the Zotero item with TITLE (and DOI, when given), or nil."
  (pcase-let ((`(,status ,items)
               (my/zotero--request
                "GET" (format "items/top?q=%s&qmode=titleCreatorYear&limit=10"
                              (url-hexify-string title)))))
    (unless (eql status 200) (user-error "Zotero search failed (HTTP %s)" status))
    (let ((data (mapcar (lambda (i) (alist-get 'data i)) items)))
      (or (and doi (seq-find (lambda (d) (equal (downcase (or (alist-get 'DOI d) ""))
                                                (downcase doi)))
                             data))
          (and (= (length data) 1) (car data))
          (let ((cands (mapcar (lambda (d) (cons (format "%s (%s)" (alist-get 'title d)
                                                         (alist-get 'date d))
                                                 d))
                               data)))
            (and cands
                 (cdr (assoc (completing-read "Zotero item: " (cons '("[none]") cands) nil t)
                             cands))))))))

(defun my/zotero--creators (authors)
  "Zotero creators from AUTHORS, written \"Last, First and Last, First\"."
  (vconcat
   (mapcar (lambda (a)
             (let ((parts (split-string a ", *")))
               (if (cdr parts)
                   `((creatorType . "author") (lastName . ,(car parts))
                     (firstName . ,(string-join (cdr parts) " ")))
                 `((creatorType . "author") (name . ,a)))))
           (split-string authors " and " t "[ \t]+"))))

(defun my/zotero--tags (tags)
  (vconcat (mapcar (lambda (tag) `((tag . ,tag))) tags)))

(defun my/reading-to-zotero ()
  "Tag the Zotero item of the reading at point with vocabulary tags.
A reading not yet in Zotero becomes a new item, from its own fields.
The tags picked are also recorded in :ZOTERO_TAGS:."
  (interactive)
  (let* ((marker (my/gtd--target))
         (field (lambda (prop)
                  (let ((v (org-with-point-at marker (org-entry-get nil prop))))
                    (unless (my/reading--placeholder-p v) v))))
         (title (org-with-point-at marker (org-get-heading t t t t)))
         (doi (funcall field "DOI"))
         (item (my/zotero-find-item title doi))
         (tags (my/zotero-pick-tags)))
    (if item
        (let ((status (car (my/zotero--request
                            "PATCH" (concat "items/" (alist-get 'key item))
                            `((tags . ,(my/zotero--tags
                                        (seq-uniq (append (mapcar (lambda (tg) (alist-get 'tag tg))
                                                                  (alist-get 'tags item))
                                                          tags)))))
                            (alist-get 'version item)))))
          (unless (eql status 204) (user-error "Zotero refused the tags (HTTP %s)" status)))
      (unless (y-or-n-p (format "\"%s\" is not in Zotero; create the item? " title))
        (user-error "Not in Zotero: add it, then SPC o g T"))
      (let* ((abstract (org-with-point-at marker
                         (save-excursion
                           (when (re-search-forward "^- Abstract :: \\(.*\\)$"
                                                    (save-excursion (outline-next-heading) (point)) t)
                             (match-string-no-properties 1)))))
             (url (funcall field "URL"))
             (result (my/zotero--request
                      "POST" "items"
                      (vector
                       `((itemType . ,(if (and url (not doi)) "webpage" "journalArticle"))
                         (title . ,title)
                         (creators . ,(my/zotero--creators (or (funcall field "AUTHOR") "")))
                         (date . ,(or (funcall field "YEAR") ""))
                         ,@(when doi `((DOI . ,doi)))
                         (url . ,(or url ""))
                         (abstractNote . ,(if (my/reading--placeholder-p abstract) "" abstract))
                         (tags . ,(my/zotero--tags tags)))))))
        (unless (and (eql (car result) 200) (alist-get 'successful (cadr result))
                     (not (alist-get 'failed (cadr result))))
          (user-error "Zotero did not create the item: %S" (cadr result)))))
    (org-with-point-at marker
      (org-entry-put nil "ZOTERO_TAGS" (string-join tags " ")))
    (message "Zotero: %s" (string-join tags ", "))))

(defun my/reading--year ()
  (let ((year (org-entry-get nil "YEAR")))
    (if (my/reading--placeholder-p year) "" year)))

(defun my/reading--group (item)
  "org-super-agenda :auto-map key: first link of the reading's Linked to item."
  (let ((marker (get-text-property 0 'org-hd-marker item)))
    (or (and marker
             (org-with-point-at marker
               (when (re-search-forward
                      "^- Linked to :: \\[\\[denote:[^]]+\\]\\[\\([^]]+\\)\\]\\]"
                      (save-excursion (outline-next-heading) (point)) t)
                 (match-string-no-properties 1))))
        "Not linked")))

(after! org-agenda
  (add-to-list
   'org-agenda-custom-commands
   '("L" "Reading list"
     ((todo "READING" ((org-agenda-overriding-header "Reading")))
      (todo "TOREAD" ((org-agenda-overriding-header "To read")))
      (tags "LEVEL=2+TODO=\"\"" ((org-agenda-overriding-header "Undecided"))))
     ((org-agenda-files (list (my/reading-file)))
      (org-agenda-prefix-format "  %-5(my/reading--year) ")
      (org-agenda-remove-tags t)
      (org-super-agenda-groups '((:auto-map my/reading--group)))))))

(defun my/reading-list-view ()
  "Agenda view of the reading list; \\`q' closes what it opened."
  (interactive)
  (my/gtd--snapshot-agenda)
  (org-agenda nil "L"))

(map! :leader
      (:prefix "o g"
       :desc "Reading list" "L" #'my/reading-list-view
       :desc "Reading: link Zotero" "z" #'my/reading-link-zotero
       :desc "Reading: create note" "N" #'my/reading-create-note
       :desc "Reading: tag in Zotero" "T" #'my/reading-to-zotero))

(load! "lisp/gtasks-import")

(defun my/gtasks-import-before-view (&rest _)
  "Start `my/gtasks-import' in the background; never block the GTD view."
  (ignore-errors (my/gtasks-import)))

(advice-add 'my/gtd-engage :before #'my/gtasks-import-before-view)
(advice-add 'my/gtd-overview :before #'my/gtasks-import-before-view)

;; MyOrg#33 Pareceres como projetos no Reviews.
;; Design: MyOrg#23 Estruturas de leitura, pareceres e orientações.
;; One _project per review inside its folder of ~/Documents/Reviews/, with
;; :REVIEW_ID:.  REGISTRY.org (local, untracked) maps ID -> folder -> year:
;; folder names are irregular, so the year comes from there, not from the path.
;;
;;   #+BEGIN: my-reviews :kind journal    reviews outside Defenses/
;;   #+BEGIN: my-reviews :kind defenses   theses committee reports (Defenses/)

(defvar my/reviews-root (expand-file-name "~/Documents/Reviews/"))

(defun my/reviews--registry-file () (expand-file-name "REGISTRY.org" my/reviews-root))

(defun my/reviews--registry ()
  "Rows (ID FOLDER YEAR) of the table in REGISTRY.org."
  (with-temp-buffer
    (insert-file-contents (my/reviews--registry-file))
    (cl-loop for line in (split-string (buffer-string) "\n")
             for cells = (mapcar #'string-trim (split-string line "|" t))
             when (and (string-prefix-p "|" line) (= (length cells) 3)
                       (string-match-p "\\`\\(R[0-9]+\\|D-[0-9a-f]+\\)\\'" (car cells)))
             collect cells)))

(defun my/reviews--folder (file)
  "FILE's folder relative to `my/reviews-root', without trailing slash."
  (directory-file-name (file-relative-name (file-name-directory file) my/reviews-root)))

(defun my/reviews--projects ()
  "_project files under `my/reviews-root'."
  (seq-filter (lambda (f) (string-prefix-p my/reviews-root (expand-file-name f)))
              (my/denote-files-of-type "project")))

(defun my/reviews-new-project (dir)
  "Create the _project of the review in DIR, a folder of `my/reviews-root'.
The ID comes from REGISTRY.org; a journal folder absent from it gets the
next free Rnn, appended to the registry.  Defense IDs come from
/monografia-preparar, so a Defenses/ folder must already be registered."
  (interactive (list (read-directory-name "Review folder: " my/reviews-root nil t)))
  (let* ((dir (file-name-as-directory (expand-file-name dir)))
         (folder (directory-file-name (file-relative-name dir my/reviews-root)))
         (rows (my/reviews--registry))
         (row (seq-find (lambda (r) (equal (nth 1 r) folder)) rows)))
    (unless (string-prefix-p my/reviews-root dir)
      (user-error "%s is outside %s" dir my/reviews-root))
    (when (seq-find (lambda (f) (equal (my/reviews--folder f) folder)) (my/reviews--projects))
      (user-error "%s already has a _project" folder))
    (unless row
      (when (string-prefix-p "Defenses/" folder)
        (user-error "%s is not in REGISTRY.org; run /monografia-preparar first" folder))
      (let* ((n (1+ (apply #'max 0 (mapcar (lambda (r) (if (string-match "\\`R\\([0-9]+\\)\\'" (car r))
                                                           (string-to-number (match-string 1 (car r))) 0))
                                           rows))))
             (id (format "R%02d" n))
             (year (read-string "Year: " (format-time-string "%Y"))))
        (unless (y-or-n-p (format "Register %s as %s (%s)? " folder id year)) (user-error "Aborted"))
        (with-current-buffer (find-file-noselect (my/reviews--registry-file))
          (goto-char (point-min))
          (re-search-forward (format "^| %s .*\n" (regexp-quote (car (car (last rows))))))
          (insert (format "| %s | %s | %s |\n" id folder year))
          (forward-line -1)
          (org-table-align)
          (save-buffer))
        (setq row (list id folder year))))
    (let* ((id (car row))
           (title (if (string-prefix-p "D-" id) (concat "Parecer de monografia " id) (concat "Parecer " id)))
           (root (format "* TODO %s\n:PROPERTIES:\n:CREATED: %s\n:AREA: %s\n:REVIEW_ID: %s\n:END:\n"
                         title (format-time-string (org-time-stamp-format t t))
                         (my/denote-link-string
                          (car (denote-directory-files "--reviews__area\\.org\\'" nil t))) id))
           (denote-templates (cons (cons 'my-root root) denote-templates)))
      (denote title '("project") 'org dir nil 'my-root)
      (save-buffer))))

(defun org-dblock-write:my-reviews (params)
  "Table of the review _projects of :kind journal or defenses (MyOrg#33)."
  (let* ((start (point))
         (defenses (eq (plist-get params :kind) 'defenses))
         (years (mapcar (lambda (r) (cons (car r) (nth 2 r))) (my/reviews--registry)))
         rows)
    (dolist (f (my/reviews--projects))
      (let* ((folder (my/reviews--folder f))
             (parts (split-string folder "/"))
             (id (or (my/gtd--root-prop f "REVIEW_ID") "?")))
        (when (eq defenses (equal (car parts) "Defenses"))
          (push (list (format "[[denote:%s][%s]]" (denote-retrieve-filename-identifier f) id)
                      (or (cdr (assoc id years)) "?")
                      (if defenses (nth 1 parts) (car parts))
                      (or (my/gtd--heading-state f nil) "")
                      (replace-regexp-in-string "\\`\\(....\\)\\(..\\)\\(..\\).*" "\\1-\\2-\\3"
                                                (denote-retrieve-filename-identifier f)))
                rows))))
    (my/gtd--table (list "ID" "Ano" (if defenses "Tipo" "Periódico") "Estado" "Criado")
                   (sort rows (lambda (a b) (if (equal (nth 1 a) (nth 1 b))
                                                (string< (nth 0 a) (nth 0 b))
                                              (string< (nth 1 a) (nth 1 b))))))
    (while (and (> (point) start) (eq (char-before) ?\n)) (delete-char -1))))

;; MyOrg#34 Orientações como projetos.
;; Design: MyOrg#23 Estruturas de leitura, pareceres e orientações.
;; One _project per student and level in ~/Org/supervisions/, created by
;; `my/denote-new' type supervision.  :STUDENT: links the contact heading;
;; :RECORD: links the DossIE record (denote:ID::#CUSTOM_ID, CUSTOM_ID = its
;; :ID:), the source of role, level and start.
;;
;;   #+BEGIN: my-supervisions    history per student (area Supervision)

(defconst my/supervision-tags '("orientacao" "coorientacao" "supervisao_posdoc")
  "DossIE record tags of a supervision.")

(defun my/supervision--records-file ()
  (car (denote-directory-files "--orientacao-bancas__registros\\.org\\'")))

(defun my/supervision-record-links ()
  "Alist of (TITLE . LINK) for the DossIE supervision records with CUSTOM_ID."
  (let ((file (my/supervision--records-file)) links)
    (with-current-buffer (find-file-noselect file)
      (org-map-entries
       (lambda ()
         (let ((title (substring-no-properties (org-get-heading t t t t)))
               (cid (org-entry-get nil "CUSTOM_ID")))
           (when (and cid (seq-intersection (org-get-tags nil t) my/supervision-tags))
             (push (cons title (format "[[denote:%s::#%s][%s]]"
                                       (denote-retrieve-filename-identifier file) cid title))
                   links))))
       "LEVEL=1"))
    (nreverse links)))

(defun my/supervision-root (title created)
  "Root heading of a supervision _project, prompting :STUDENT: and :RECORD:."
  (let* ((records (cons '("(sem registro)" . "") (my/supervision-record-links)))
         (record (cdr (assoc (completing-read "DossIE record: " records nil t) records))))
    (format "* TODO %s\n:PROPERTIES:\n%s:AREA: %s\n:STUDENT: %s\n:RECORD: %s\n:END:\n"
            title created
            (my/denote-link-string (car (denote-directory-files "--supervision__area\\.org\\'" nil t)))
            (my/contact-pick "Student: ") record)))

(defun my/supervision--record (link)
  "Plist (:role :level :start) of the DossIE record LINK points to, or nil."
  (when (and link (string-match "denote:\\([0-9T]+\\)::#\\([^]]+\\)" link))
    (let* ((cid (match-string 2 link))
           (file (denote-get-path-by-id (match-string 1 link))))
      (when file
        (with-current-buffer (find-file-noselect file)
          (org-with-wide-buffer
           (let ((pos (org-find-property "CUSTOM_ID" cid)))
             (when pos
               (goto-char pos)
               (list :role (car (seq-intersection (org-get-tags nil t) my/supervision-tags))
                     :level (org-entry-get nil "NIVEL")
                     :start (org-entry-get nil "INICIO"))))))))))

(defun my/supervision--link-desc (link)
  (if (and link (string-match "\\]\\[\\(.*\\)\\]\\]" link)) (match-string 1 link) (or link "?")))

(defun org-dblock-write:my-supervisions (_params)
  "History of supervision _projects (those with :STUDENT:), archive/ included."
  (let ((start (point)) rows)
    (dolist (f (denote-directory-files "__\\(?:[[:alnum:]]+_\\)*project[_.]" nil t "/tests/"))
      (let ((student (my/gtd--root-prop f "STUDENT")))
        (when student
          (let* ((link (my/gtd--root-prop f "RECORD"))
                 (rec (my/supervision--record link))
                 (unk (if (and link (not (string-empty-p link))) "?" "")))
            (push (list (my/supervision--link-desc student)
                        (my/denote-link-string f)
                        (or (plist-get rec :role) unk)
                        (let ((v (plist-get rec :level))) (if (and v (not (string-empty-p v))) v unk))
                        (let ((d (plist-get rec :start)))
                          (if (and d (string-match "[0-9-]\\{10\\}" d)) (match-string 0 d) unk))
                        (or (my/gtd--heading-state f nil) "")
                        (let ((d (my/gtd--root-prop f "DEADLINE")))
                          (if (and d (string-match "[0-9-]\\{10\\}" d)) (match-string 0 d) "")))
                  rows)))))
    (my/gtd--table '("Orientando" "Projeto" "Papel" "Nível" "Início" "Estado" "Defesa")
                   (sort rows (lambda (a b) (if (equal (car a) (car b))
                                                (string< (nth 4 a) (nth 4 b))
                                              (string< (car a) (car b))))))
    (while (and (> (point) start) (eq (char-before) ?\n)) (delete-char -1))))

(use-package! org-timeblock
  :after org-agenda
  )

(setq
 org-global-properties (quote ((
                                "Effort_ALL" .
                                "0:05 0:10 0:20 0:30 0:45 1:00 1:30 2:00 2:30 3:00 4:00 5:00 6:00 7:00 8:00")))
 )

(use-package! org-transclusion
  :after org
  :init
  (map!
   :map global-map "<f12>" #'org-transclusion-add
   :leader
   :prefix "n"
   :desc "Org Transclusion Mode" "t" #'org-transclusion-mode))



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

(set-email-account! "gmail"
                    '((user-mail-address  . "gpetrinidasilveira@gmail.com")
                      (user-full-name     . "Gabriel Petrini")
                      (mu4e-sent-folder   . "/gpetrinidasilveira@gmail.com/Sent Mail")
                      (mu4e-drafts-folder . "/gpetrinidasilveira@gmail.com/Drafts")
                      (mu4e-trash-folder  . "/gpetrinidasilveira@gmail.com/Trash")
                      (mu4e-refile-folder . "/gpetrinidasilveira@gmail.com/All Mail"))
                    t)

(after! mu4e
  (setq mu4e-get-mail-command "mbsync -a"
        mu4e-update-interval nil
        mu4e-change-filenames-when-moving t
        mu4e-trash-without-flag t
        mu4e-maildir-shortcuts
        '((:maildir "/gpetrinidasilveira@gmail.com/INBOX"     :key ?i)
          (:maildir "/gpetrinidasilveira@gmail.com/All Mail"  :key ?a)
          (:maildir "/gpetrinidasilveira@gmail.com/Sent Mail" :key ?s)
          (:maildir "/gpetrinidasilveira@gmail.com/Trash"     :key ?t)
          (:maildir "/gpetrinidasilveira@gmail.com/Drafts"    :key ?d))
        mu4e-bookmarks
        (cons '(:name "Unread in INBOX"
                :query "maildir:\"/gpetrinidasilveira@gmail.com/INBOX\" AND flag:unread"
                :key ?u)
              (mapcar (lambda (label)
                        (list :name (concat "Label " label)
                              :query (format "maildir:\"/gpetrinidasilveira@gmail.com/%s\"" label)
                              :key (aref label 0)))
                      '("next" "email" "agenda" "reading" "dossie" "info")))))

(use-package! org-alert
  :after org
  :config
  (setq alert-default-style 'libnotify
        org-alert-interval 300
        alert-fade-time 15
        org-alert-notify-cutoff 10
        org-alert-notify-after-event-cutoff 30
        org-alert-time-match-string  "\\(?:SCHEDULED\\|DEADLINE\\):.*?<.*?\\([0-9]\\{2\\}:[0-9]\\{2\\}\\).*>")
  ;; Check the GTD files only: before the first agenda `org-agenda-files' still
  ;; covers all of `org-directory'.  `my/org-preload-step' enables the timer.
  (advice-add 'org-alert-check :before #'my/agenda-files))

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
   ;; Plain "n": a (KEY . DESC) prefix here, run late, replaced the whole SPC n map.
   (:prefix "n"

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
                                               "--inbox-de-registros__triagem\\.org\\'"))))
                 "* PENDENTE %^{Título} %^g\n:PROPERTIES:\n:ID: %(org-id-uuid)\n:CREATED: %U\n:VINCULO: unicamp\n:INICIO: %^u\n:FIM:\n:END:\n%?"
                 :empty-lines 1)
               t))

;; Capture A: an act announced (e-mail, meeting) whose file is not at hand.
;; It becomes an OBTER heading in the acervo catalog, which arquivar-documento
;; completes when the file reaches etc/, plus a NEXT in Bureaucracy linked to
;; it (DossIE ADR Estrutura do acervo normativo e changelog, items 18-20).
(defconst my/dossie-act-types
  '("lei" "estatuto" "regimento" "deliberacao" "resolucao" "instrucao_normativa"
    "portaria" "edital" "formulario" "minuta" "procedimento")
  "Type tags of the acervo catalog (its #+TAGS group).")

(defun my/dossie-catalog-file ()
  (or (car (directory-files "~/Documents/DossIE/acervo" t
                            "--acervo-normativo__catalogo\\.org\\'"))
      (user-error "No acervo-normativo catalog in ~/Documents/DossIE/acervo")))

(defvar my/dossie--pending nil
  "(TEXT TITLE CUSTOM_ID DEADLINE) of the act being captured with A.")

(defun my/dossie-take-pending ()
  (car my/dossie--pending))

(defun my/dossie-pending-template ()
  "Ask for the announced act; the heading goes through %(...) to keep % literal."
  (let* ((title (read-string "Ato (título): "))
         (type (completing-read "Tipo: " my/dossie-act-types nil t))
         (emissor (string-trim (read-string "EMISSOR (ex.: CONSU, FAEPEX): ")))
         (codigo (string-trim (read-string "CODIGO (ex.: FAEPEX-007-2025; RET = a definir): ")))
         (custom-id (if (string-empty-p codigo)
                        (format-time-string "obter-%Y%m%dT%H%M%S")
                      codigo)))
    (setq my/dossie--pending
          (list (concat "* OBTER " title "  :" type ":\n"
                        ":PROPERTIES:\n"
                        ":ID:         " (org-id-uuid) "\n"
                        ":CUSTOM_ID:  " custom-id "\n"
                        (format-time-string ":CREATED:    [%Y-%m-%d %a %H:%M]\n")
                        ":CODIGO:     " codigo "\n"
                        ":EMISSOR:    " emissor "\n"
                        ":PUBLICACAO:\n:VIGENCIA:\n:URL:\n:ARQUIVO:\n:END:\n")
                title custom-id (my/capture--email-deadline)))
    "%(my/dossie-take-pending)Anunciado em: %a\n%?"))

(defun my/dossie-pending-action ()
  "After capture A, a NEXT in Bureaucracy to obtain the act, linked to its heading."
  (pcase-let ((`(,_ ,title ,custom-id ,due) my/dossie--pending))
    (setq my/dossie--pending nil)
    (unless org-note-abort
      (let ((area (seq-find (lambda (f) (equal (denote-retrieve-filename-title f) "bureaucracy"))
                            (my/denote-files-of-type "area")))
            (catalog (my/dossie-catalog-file)))
        (with-current-buffer (find-file-noselect area)
          (org-with-wide-buffer
           (goto-char (point-max))
           (unless (bolp) (insert "\n"))
           (insert "** NEXT Obter e arquivar no DossIE: " title "\n"
                   (if due (format "DEADLINE: <%s>\n" due) "")
                   ":PROPERTIES:\n"
                   (format-time-string ":CREATED: [%Y-%m-%d %a %H:%M]\n")
                   (format ":DOSSIE: [[denote:%s::#%s][%s]]\n"
                           (denote-retrieve-filename-identifier catalog) custom-id title)
                   ":END:\n"))
          (save-buffer))))))

(after! org
  (add-to-list 'org-capture-templates
               '("A" "DossIE: ato anunciado, arquivo a obter" entry
                 (file my/dossie-catalog-file)
                 (function my/dossie-pending-template)
                 :empty-lines 1 :after-finalize my/dossie-pending-action)
               t))

(use-package! org-auto-tangle
  :hook (org-mode . org-auto-tangle-mode))
