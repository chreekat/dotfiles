(eval-when-compile
  (require 'use-package))
(setq use-package-always-ensure t)

; Let emacsclient reach this session (e.g. for scripted org edits).
(server-start)

;; Switch theme in response to the freedesktop color-scheme preference.
(require 'dbus)
(defun my-handle-color-scheme-change (path var value)
  (when (and (string-equal path "org.freedesktop.appearance")
             (string-equal var "color-scheme"))
    (let ((scheme (car value)))
      (pcase scheme
        (1 (load-theme 'modus-vivendi t))
        (_ (progn
             ; just disable themes because the default is fine.
             ; but for some reason i need to re-link org-hide to the default
             ; background. This is probably a hack.
             (mapc #'disable-theme custom-enabled-themes)
             (set-face-foreground 'org-hide (face-background 'default))))))))

(dbus-register-signal
  :session
  "org.freedesktop.portal.Desktop"
  "/org/freedesktop/portal/desktop"
  "org.freedesktop.portal.Settings"
  "SettingChanged"
  #'my-handle-color-scheme-change)

(let ((current (dbus-call-method
                :session
                "org.freedesktop.portal.Desktop"
                "/org/freedesktop/portal/desktop"
                "org.freedesktop.portal.Settings"
                "Read"
                "org.freedesktop.appearance"
                "color-scheme")))
  (when (eq (caar current) 1)
    (load-theme 'modus-vivendi t)))

; delete extraneous whitespace on save
(use-package ws-butler
  :config
  (ws-butler-global-mode 1))

(use-package htmlize)

;; Cleanup the UI
(menu-bar-mode -1)
(tool-bar-mode -1)
(scroll-bar-mode -1)

;; Dear lord, no tabs
(setq-default indent-tabs-mode nil)

;; orgmode stuff

; orgmode is the only reason we're here.
(add-hook 'after-init-hook #'org-agenda-list)
(add-hook 'after-init-hook (lambda () (when (get-buffer "*scratch*") (kill-buffer "*scratch*"))))

; treat files that end with .org_archive as org-mode. This isn't the default?
(add-to-list 'auto-mode-alist '("\\.org_archive\\'" . org-mode))

;; Getting into the shit now! Customized functions and views.

(defun org-assign-ids-to-projects ()
  "Assign IDs to all headlines in agenda files with the todo state PROJ that don't already have one.
This version first collects all the relevant headlines as markers, then processes them,
so buffer modifications don't interfere with the iteration."
  (interactive)
  (dolist (file (org-agenda-files))
    (with-current-buffer (find-file-noselect file)
      (let ((org-inhibit-read-only t)
            (headlines-to-process '()))
        ;; Collect all headline markers that need an ID.
        (save-excursion
          (let ((ast (org-element-parse-buffer)))
            (dolist (hl (org-element-map ast 'headline 'identity))
              (goto-char (org-element-property :begin hl))
              (when (and (string= (org-get-todo-state) "PROJ")
                         (not (org-entry-get nil "ID")))
                ;; Use a marker so that even if the buffer is modified, we track the right position.
                (push (copy-marker (org-element-property :begin hl)) headlines-to-process)))))
        ;; Process all collected headlines.
        (dolist (marker (nreverse headlines-to-process))
          (goto-char marker)
          (org-id-get-create))))))

(defun org-capture-todo-entry (heading body)
  "Capture an entry through the Todo template without opening a capture buffer.
HEADING is the headline after the stars (keyword, priority, title, tags);
BODY goes under the logbook drawer verbatim. Returns a marker at the entry."
  (interactive "sHeading: \nsBody: ")
  (let* ((tpl (assoc "t" org-capture-templates))
         (placeholder "ORG-CAPTURE-TODO-ENTRY-HEADING")
         (org-capture-initial body)
         (org-capture-bookmark nil)
         (org-capture-templates
          (list (append (list "x" (nth 1 tpl) (nth 2 tpl) (nth 3 tpl)
                              (concat (replace-regexp-in-string
                                       "TODO %\\?" placeholder (nth 4 tpl) t t)
                                      (if (string-empty-p body) "" "\n%i\n")))
                        '(:immediate-finish t)))))
    (org-capture nil "x")
    (let ((entry (copy-marker org-capture-last-stored-marker)))
      (with-current-buffer (marker-buffer entry)
        (save-excursion
          (goto-char entry)
          ;; The template fills in %-escapes, so the heading goes in after.
          (search-forward placeholder (line-end-position))
          (replace-match heading t t)
          (org-align-tags))
        (save-buffer))
      entry)))

(defun org-auto-id-on-proj ()
  "Auto-assign an ID if a heading becomes a PROJ."
  (when (and (string= (org-get-todo-state) "PROJ")
             (not (org-entry-get nil "ID")))
    (org-id-get-create)))
(add-hook 'org-after-todo-state-change-hook #'org-auto-id-on-proj)

;; More straightforward configuration of orgmode.

(global-set-key (kbd "C-c c") #'org-capture)
(global-set-key (kbd "C-c a") #'org-agenda)

; Save automatically, frequently, for SyncThing's benefit.
(add-hook 'auto-save-hook 'org-save-all-org-buffers)

; enable auto-fill-mode on org buffers
(add-hook 'org-mode-hook 'turn-on-auto-fill)

(setq
    org-startup-folded t
    fill-column 100
    )

; :BLOCKER: ids(...) links between unrelated entries. Optional so Emacs still
; starts on a system built before nixos/mods/emacs.nix shipped it.
(when (require 'org-edna nil t)
  (org-edna-mode))
(setq org-agenda-dim-blocked-tasks 'invisible)

(defun org-agenda-never-block-projects (mark entry)
  "Mark ENTRY blocked as usual, unless it is a PROJ: open children are what keep
a project moving, not what block it."
  (if (equal (get-text-property 0 'todo-state entry) "PROJ")
      entry
    (funcall mark entry)))
(advice-add 'org-agenda--mark-blocked-entry :around #'org-agenda-never-block-projects)


; OBE = overcome by events
;
; I've created PROJ because I want a way to have hierarchical projects. Tagging
; a project explicitly as a *project* is my current idea for how to make that
; happen.
; WAIT exists so I know a project isn't "stuck".
(setq org-todo-keywords
      '((sequence "TODO(t)" "PROJ(p)" "WAIT(w@/!)" "|" "DONE(!)" "OBE(@)")))

(setq org-tag-alist '(
                      ; exclusive contexts
                      (:startgroup . nil)
                      ("@haskell_foundation" . ?h)
                      ("@centralapp" . ?c)
                      ("@p4lang" . ?P)
                      ("@freelance" . ?f)
                      ("@volunteering" . ?v)
                      ("@housework" . ?H)
                      ("@garage" . ?g)
                      ("@personal" . ?p)
                      ("@errands" . ?e)
                      (:endgroup . nil)
                      ; sizes
                      (:startgroup . nil)
                      ("small" . ?1)
                      ("medium" . ?2)
                      ("large" . ?3)
                      (:endgroup . nil)
                      ; non-exclusive attributes
                      ("cabal" . nil)
                      ("stackage" . nil)
                      ("cold" . ?C)
                      ("meatspace" . nil)
                      ("online" . nil)
                      ("pro_bono" . nil)
                      ("productivity_tools" . nil)
                      ("reading_list" . nil)
                      ("accounting" . nil)
                      ))

; Every entry carries its tags explicitly (so refiling can't change meaning);
; only `secondary' still inherits, since it works as a whole-file agenda filter.
(setq org-use-tag-inheritance '("secondary"))

(setq org-capture-templates
      '(("i" "Inbox" entry (file "/home/b/Syncthing/PhoneFiles/org/Inbox.org")
         "* %?\n:LOGBOOK:\n- Created on %U\n:END:\n")
        ("t" "Todo" entry (file "/home/b/Syncthing/PhoneFiles/org/todos.org")
         "* TODO %?\n:LOGBOOK:\n- Created on %U\n:END:\n")))

(define-key global-map (kbd "<f1>")
  (lambda () (interactive) (org-capture nil "i")))
(define-key global-map (kbd "<f2>")
  (lambda () (interactive) (org-capture nil "t")))

(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(global-auto-revert-mode t)
 '(inhibit-startup-screen t)
 '(org-agenda-custom-commands
   '(("z" "All categories"
      ((tags-todo
        "+@haskell_foundation-secondary-SCHEDULED>\"<tomorrow>\"/TODO"
        nil)
       (tags-todo
        "+@centralapp-secondary-SCHEDULED>\"<tomorrow>\"/TODO" nil)
       (tags-todo "+@p4lang-secondary-SCHEDULED>\"<tomorrow>\"/TODO"
                  nil)
       (tags-todo "+@personal-secondary-SCHEDULED>\"<tomorrow>\"/TODO"
                  nil)
       (tags-todo
        "+@freelance-secondary-SCHEDULED>\"<tomorrow>\"/TODO" nil)
       (tags-todo
        "+@housework-secondary-SCHEDULED>\"<tomorrow>\"/TODO" nil)
       (tags-todo
        "+@volunteering-secondary-SCHEDULED>\"<tomorrow>\"/TODO" nil))
      ((org-agenda-sorting-strategy '(priority-down))))
     ("U" "Un-labeled TODOs" tags-todo
      #("-{@.*}-secondary/TODO" 1 6 (regexp t)) nil)
     ("P" "Active projects" tags-todo "-secondary/PROJ"
      ((org-agenda-sorting-strategy '(priority-down))))
     ("W" "Waiting for..." tags-todo "-secondary/WAIT" nil)
     ("R" "Project review"
      ((stuck "")
       (tags-todo
        "-secondary+TIMESTAMP_IA<\"<-2w>\"|-secondary+TIMESTAMP_IA=\"\"/WAIT"
        ((org-agenda-overriding-header "Waiting for over 2 weeks")))
       (tags-todo "-secondary/PROJ"
                  ((org-agenda-overriding-header "Active projects")
                   (org-agenda-skip-function
                    '(org-agenda-skip-subtree-if 'notregexp
                                                 "^\\*+ \\(TODO\\|WAIT\\) "))
                   (org-agenda-sorting-strategy '(priority-down))))))))
 '(org-agenda-files
   '("/home/b/Syncthing/PhoneFiles/org/archive/2025-archive.org"
     "/home/b/Syncthing/PhoneFiles/org/books-to-read.org"
     "/home/b/Syncthing/PhoneFiles/org/thinking-about.org"
     "/home/b/Syncthing/PhoneFiles/org/maybe.org"
     "/home/b/Syncthing/PhoneFiles/org/Inbox.org"
     "/home/b/Syncthing/PhoneFiles/org/Tickler.org"
     "/home/b/Syncthing/PhoneFiles/org/agenda.org"
     "/home/b/Syncthing/PhoneFiles/org/projects.org"
     "/home/b/Syncthing/PhoneFiles/org/reference.org"
     "/home/b/Syncthing/PhoneFiles/org/todos.org"))
 '(org-agenda-show-future-repeats nil)
 '(org-agenda-skip-deadline-if-done t)
 '(org-agenda-skip-scheduled-if-done t)
 '(org-agenda-tags-todo-honor-ignore-options t)
 '(org-agenda-todo-ignore-scheduled 'future)
 '(org-capture-bookmark nil)
 '(org-ellipsis "……")
 '(org-enforce-todo-dependencies t)
 '(org-export-backends '(ascii beamer html icalendar latex md odt))
 '(org-indent-indentation-per-level 4)
 '(org-log-done 'time)
 '(org-log-into-drawer t)
 '(org-log-redeadline 'time)
 '(org-log-refile 'time)
 '(org-log-reschedule 'time)
 '(org-modules
   '(ol-bbdb ol-bibtex ol-docview ol-doi ol-eww ol-gnus org-habit org-id
             ol-info ol-irc ol-mhe ol-rmail ol-w3m))
 '(org-outline-path-complete-in-steps nil)
 '(org-priority-default 67)
 '(org-refile-targets '((org-agenda-files :maxlevel . 3)))
 '(org-refile-use-outline-path 'file)
 '(org-startup-indented t)
 '(org-stuck-projects '("-secondary/PROJ" ("TODO" "WAIT") nil ""))
 '(org-tags-column -85)
 '(org-todo-keyword-faces
   '(("PROJ" :foreground "blue" :weight bold)
     ("WAIT" :foreground "goldenrod" :weight normal)))
 '(org-todo-keywords
   '((type "TODO(t)" "PROJ(p)" "WAIT(w@/!)" "|" "DONE(!)" "OBE(@)")))
 '(package-selected-packages '(htmlize org-edna ws-butler)))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(default ((t (:inherit nil :extend nil :stipple nil :inverse-video nil :box nil :strike-through nil :overline nil :underline nil :slant normal :weight regular :height 120 :width normal :foundry "FSD " :family "PragmataPro Mono Liga")))))
