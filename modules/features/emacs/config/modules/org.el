;;; -*- lexical-binding: t -*-

;;; Calendar

(use-package calendar
  :commands calendar
  :config
  (setq calendar-mark-holidays-flag t
        calendar-time-display-form '( 24-hours ":" minutes
                                      (when time-zone (format "(%s)" time-zone)))
        calendar-time-zone-style 'numeric)
  (setopt calendar-week-start-day 1     ; Monday
          calendar-date-style 'iso))

;;; Org

(use-package org
  :ensure t
  :hook ((org-mode . turn-on-auto-fill)
         (org-mode . turn-on-org-cdlatex))
  :bind (("C-c o s" . org-store-link)
         :map org-mode-map
         ("M-g o" . consult-org-heading)
         :map org-cdlatex-mode-map
         ("`" . nil)
         (";" . cdlatex-math-symbol))
  :config
  (setopt org-enforce-todo-dependencies t
          org-enforce-todo-checkbox-dependencies t)
  ;; General settings
  (setq org-directory (expand-file-name "~/Documents/org")
        org-read-date-prefer-future 'time
        org-log-done 'time
        org-log-into-drawer t
        org-log-redeadline 'time
        org-log-reschedule 'time
        org-todo-keywords '((sequence "TODO(t)" "HOLD(h@/!)" "|" "CANCELED(c@)" "DONE(d!)"))
        org-archive-location (expand-file-name "archive/%s::" org-directory)
        ;; Subscript behavior
        org-use-sub-superscripts '{}
        org-export-with-sub-superscripts '{}
        ;; Appearance
        org-highlight-latex-and-related '(latex)
        org-hide-emphasis-markers t
        org-hide-leading-stars t
        org-pretty-entities t
        org-auto-align-tags nil
        org-tags-column 0
        ;; Keybinding behavior
        org-special-ctrl-a/e t
        org-special-ctrl-k t
        org-M-RET-may-split-line '((default . nil))
        org-insert-heading-respect-content t)
  (setf (alist-get "\\.pdf\\'" org-file-apps nil nil #'equal) 'emacs)
  (add-to-list 'org-structure-template-alist '("el" . "src emacs-lisp")))

(use-package org-entities
  :after org
  :config
  (setq org-entities-user
        '(("vdash" "\\vdash" t "⊢" "⊢" "⊢" "⊢")
          ("vDash" "\\vDash" t "⊨" "⊨" "⊨" "⊨")
          ("Vdash" "\\Vdash" t "⊩" "⊩" "⊩" "⊩")
          ("Vvdash" "\\Vvdash" t "⊪" "⊪" "⊪" "⊪")
          ("nvdash" "\\nvdash" t "⊬" "⊬" "⊬" "⊬")
          ("nvDash" "\\nvDash" t "⊭" "⊭" "⊭" "⊭")
          ("nVdash" "\\nVdash" t "⊮" "⊮" "⊮" "⊮")
          ("nVDash" "\\nVDash" t "⊯" "⊯" "⊯" "⊯")
          ("subseteq" "\\subseteq" t "⊆" "⊆" "⊆" "⊆")
          ("supseteq" "\\supseteq" t "⊇" "⊇" "⊇" "⊇")
          ("subsetneq" "\\subsetneq" t "⊊" "⊊" "⊊" "⊊")
          ("supsetneq" "\\supsetneq" t "⊋" "⊋" "⊋" "⊋")
          ("nsubseteq" "\\nsubseteq" t "⊈" "⊈" "⊈" "⊈")
          ("nsupseteq" "\\nsupseteq" t "⊉" "⊉" "⊉" "⊉")
          ("nsubseteqq" "\\nsubseteqq" t "⊈" "⊈" "⊈" "⊈")
          ("nsupseteqq" "\\nsupseteqq" t "⊉" "⊉" "⊉" "⊉")
          ("subsetneqq" "\\subsetneqq" t "⊊" "⊊" "⊊" "⊊")
          ("supsetneqq" "\\supsetneqq" t "⊋" "⊋" "⊋" "⊋")
          ("nsubset" "\\nsubset" t "⊄" "⊄" "⊄" "⊄")
          ("nsupset" "\\nsupset" t "⊅" "⊅" "⊅" "⊅"))))

(use-package org-capture
  :bind (("C-c o c" . org-capture)
         ("C-c o i" . +org/capture-inbox))
  :config
  (setopt org-capture-templates
          `(("i" "Inbox" entry (file "inbox.org")
             ,(concat "* TODO %^{Task}\n"
                      ":PROPERTIES:\n"
                      ":CREATED: %U\n"
                      ":END:\n"
                      "%?"))
            ("e" "Event" entry (file+headline "agenda.org" "Events")
             ,(concat "* %^{Event}\n"
                      ":PROPERTIES:\n"
                      ":CREATED: %U\n"
                      ":END:\n"
                      "%^{Scheduled}T\n"
                      "%?"))
            ("s" "Scheduled" entry (file+headline "agenda.org" "Scheduled")
             ,(concat "* TODO %^{Task}\n"
                      "SCHEDULED: %^{Scheduled}T\n"
                      ":PROPERTIES:\n"
                      ":CREATED: %U\n"
                      ":END:\n"
                      "%?"))
            ("d" "Deadline" entry (file+headline "agenda.org" "Deadlines")
             ,(concat "* TODO %^{Task}\n"
                      "DEADLINE: %^{Deadline}T\n"
                      ":PROPERTIES:\n"
                      ":CREATED: %U\n"
                      ":END:\n"
                      "%?"))
            ("r" "Recurring task" entry (file+headline "agenda.org" "Recurring")
             ,(concat "* TODO %^{Task}\n"
                      "SCHEDULED: %^{Scheduled}T\n"
                      ":PROPERTIES:\n"
                      ":CREATED: %U\n"
                      ":END:\n"
                      "%?"))))
  (defun +org/capture-inbox ()
    "Store a link of the current location and create an inbox `org-capture'."
    (interactive)
    (call-interactively 'org-store-link)
    (org-capture nil "i")))


(use-package org-latex-preview
  :hook (org-mode . org-latex-preview-mode)
  :config
  (setq org-latex-preview-persist-expiry 30
        org-latex-preview-mode-update-delay 0.5))

(use-package org-refile
  :after org
  :config
  (setq org-refile-targets `((,(expand-file-name "agenda.org" org-directory) . (:level . 2)))
        org-refile-use-outline-path 'file
        org-outline-path-complete-in-steps nil
        org-refile-allow-creating-parent-nodes 'confirm))

(use-package org-agenda
  :bind ("C-c o a" . org-agenda)
  :config
  (setq org-agenda-files (mapcar
                          (lambda (file) (expand-file-name file org-directory))
                          '("agenda.org" "inbox.org"))
        org-agenda-window-setup 'current-window
        org-deadline-past-days 365
        org-scheduled-past-days 365
        org-agenda-skip-timestamp-if-done t
        org-agenda-skip-deadline-if-done t
        org-agenda-skip-scheduled-if-done t))

(use-package denote
  :ensure t
  :hook ((dired-mode . denote-dired-mode)
         (after-init . denote-rename-buffer-mode))
  :bind (("C-c n n" . denote)
         ("C-c n N" . denote-type)
         ("C-c n o" . denote-open-or-create)
         ("C-c n r" . denote-rename-file)
         ("C-c n R" . denote-rename-file-using-front-matter)
         ("C-c n l" . denote-link)
         ("C-c n L" . denote-add-links)
         ("C-c n b" . denote-backlinks)
         ("C-c n d" . denote-dired)
         :map dired-mode-map
         ("C-c C-d C-i" . denote-dired-link-marked-notes)
         ("C-c C-d C-r" . denote-dired-rename-files)
         ("C-c C-d C-k" . denote-dired-rename-marked-files-with-keywords)
         ("C-c C-d C-R" . denote-dired-rename-marked-files-using-front-matter)))

(use-package denote-org
  :ensure t
  :after denote)

(use-package consult-denote
  :ensure t
  :hook (after-init . consult-denote-mode)
  :bind (("C-c n f" . consult-denote-find)
         ("C-c n g" . consult-denote-grep)))

;; [org-appear] Make invisible parts of org elements appear visible
(use-package org-appear
  :ensure t
  :after org
  :hook ((org-mode . org-appear-mode)
         (org-mode . (lambda ()
                      (add-hook 'meow-insert-enter-hook
                                #'org-appear-manual-start
                                nil
                                t)
                      (add-hook 'meow-insert-exit-hook
                                #'org-appear-manual-stop
                                nil
                                t))))
  :config
  (setq org-appear-trigger 'manual
        org-appear-autoemphasis t
        org-appear-autolinks t
        org-appear-autosubmarkers t
        org-appear-autoentities t
        org-appear-autokeywords nil
        org-appear-inside-latex t))

(use-package org-modern
  :ensure t
  :after org
  :hook ((org-mode . org-modern-mode)
         (org-agenda-finalize . org-modern-agenda))
  :config
  (setq org-modern-hide-stars nil)) ; org-indent-mode doesn't behave well with other values
