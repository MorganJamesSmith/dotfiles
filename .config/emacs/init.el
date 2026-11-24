;;; init.el --- My personal init file -*- lexical-binding: t; -*-

;; Copyright (C) 2019-2021 Morgan Smith

;;; Commentary:

;; This is my personal Emacs init file.
;; It is crafted with love, care, and stupidity.
;; Use at your own risk.

;;; Code:

;; FIXME: re-enable once packages update
(setopt warning-suppress-log-types '((files missing-lexbind-cookie)))

(require 'xdg)
(let ((secrets-file (expand-file-name "configs/private/emacs-secrets.el" (xdg-user-dir "DOCUMENTS"))))
  (add-to-list 'trusted-content secrets-file)
  (require 'emacs-secrets secrets-file))

(defconst EXTERNAL-PACKAGES? (not (eq system-type 'android)))

(setopt use-package-always-demand t)

(setopt source-directory "~/src/emacs/emacs")

;; This is non-nil for instances of Emacs started from within an
;; instance of Emacs
(defconst IS-INSIDE-EMACS (getenv "INSIDE_EMACS"))
(setenv "INSIDE_EMACS" emacs-version)

(require 'server)
(unless (or (server-running-p) IS-INSIDE-EMACS)
  (server-start))

(setopt user-full-name "Morgan Smith")
(setopt user-mail-address "Morgan.J.Smith@outlook.com")

(defun create-directory (dir &optional default-dir)
  "Return DIR as a directory and create DIR if it doesn't already exist.
If DIR is relative, it will be relative to DEFAULT-DIR
If DEFAULT-DIR isn't provided, DIR is relative to ~"
  (let ((directory (file-name-as-directory
                    (expand-file-name dir (or default-dir "~")))))
    (unless (file-exists-p directory)
      (make-directory directory t))
    directory))

(defvar last-unlock-gpg 0)
(defun unlock-gpg (&rest _ignore)
  "Using Emacs pinentry can cause a stalemate so call this before using GPG."
  (interactive)
  (unless (and
           (not (get-process "unlock-gpg"))
           ;; cache for 5 minutes since GPG caches for 10 minutes
           (time-less-p (time-since last-unlock-gpg) (seconds-to-time 300)))
    (let ((process
           (make-process
            :name "unlock-gpg"
            :command '("gpg" "--dry-run" "--sign" "/dev/null"))))
      (while (process-live-p process)
        (thread-yield)
        (sit-for 0.01))
      (when (eq 0 (process-exit-status process))
        (setq last-unlock-gpg (current-time))))))

(defun network-connectivityp ()
  "Do we currently have networking?"
  (eq 0 (call-process "nm-online" nil nil nil "--exit" "--timeout=0")))

(defun assert-network-connectivity ()
  "Throw error when there is no networking."
  (unless (network-connectivityp)
    (user-error "Not currently connected to the network")))

(setopt async-shell-command-buffer 'new-buffer)

;;; Optimization Section Begins

(setopt bidi-paragraph-direction 'left-to-right)
(setopt bidi-inhibit-bpa t)

(setopt redisplay-skip-fontification-on-input t)

(setopt normal-erase-is-backspace nil)

;; Display the bare minimum at startup
(setopt inhibit-startup-screen t)
(setopt inhibit-startup-echo-area-message user-login-name)
(setopt inhibit-default-init t) ; Don't load default.el
(setopt initial-major-mode 'fundamental-mode)
(setopt initial-scratch-message nil)
(fset #'display-startup-echo-area-message #'ignore)

;; Not entirely sure what this does.  Does it affect the system clipboard?
(setopt select-active-regions nil)

;; Only matters on multi-user systems
(setopt create-lockfiles nil)

(global-so-long-mode)

(setopt process-error-pause-time 0)

;; Apparently this function is slow so just bypass it
(add-function :override (symbol-function 'char-displayable-p) #'always)

(setq gc-cons-percentage 0.2)
(setq gc-cons-threshold (* 200 1000 1000))
(add-hook
 'after-init-hook
 (lambda () (setq gc-cons-threshold (* 20 1000 1000))))
;;; Optimization Section Ends


;;; Sensible Defaults Section Begins

;; Security stuff!!
(setopt gnutls-verify-error t)
(setopt gnutls-min-prime-bits 3072)

;; Don't ping random domain!!
(setopt ffap-machine-p-known 'reject)

(use-package autorevert
  :delight auto-revert-mode
  :custom
  (global-auto-revert-non-file-buffers t)
  (auto-revert-avoid-polling t)
  (auto-revert-check-vc-info t)
  :config
  (global-auto-revert-mode t))
(setopt revert-without-query '("."))
(setopt dired-auto-revert-buffer t)

(setopt shell-kill-buffer-on-exit t)

(setopt frame-resize-pixelwise t)
(setopt fit-window-to-buffer-horizontally t)
(setopt split-window-preferred-direction 'horizontal)

(setopt view-read-only t)

(setopt savehist-additional-variables '(register-alist kill-ring))
(savehist-mode 1)
(recentf-mode)

(add-hook 'savehist-save-hook
          (lambda ()
            (setq kill-ring
                  (mapcar #'substring-no-properties
                          (cl-remove-if-not #'stringp kill-ring)))))

(setopt help-enable-variable-value-editing t)
(setopt help-enable-symbol-autoload t)
(setopt help-window-select t)
(setopt help-window-keep-selected t)

;; Should be at least as wide as display so we can still see the line number in
;; `tabulated-list-mode'
(setopt line-number-display-limit-width 500)

;; Use ibuffer
;; FIXME: make this respect global-auto-revert-non-file-buffers
;; FIXME: make this not jump my cursor around on refresh when window not active
;; (add-hook 'ibuffer-hook 'ibuffer-auto-mode) ;; auto-revert ibuffer
(use-package ibuffer
  :bind ("C-x C-b" . ibuffer))

(defun image-scale-adjust (inc)
  "Adjust the image size by INC steps.
This is supposed to mimic `text-scale-adjust' so I can remap that in
`image-mode'."
  (interactive "P")
  (pcase-exhaustive (event-basic-type last-command-event)
    ((or ?+ ?=) (image-increase-size inc))
    (?- (image-decrease-size inc))))

(use-package image-mode
  ;; Useful keybinds:
  ;; "s w" - `image-transform-fit-to-window'
  :bind
  (:map image-mode-map
        ("<remap> <text-scale-adjust>" . image-scale-adjust))
  :custom
  (image-auto-resize 'fit-window))

(setopt read-mail-command 'gnus)
(setopt mail-user-agent 'gnus-user-agent)

(use-package sendmail
  :custom
  (sendmail-program "msmtp")
  (send-mail-function #'sendmail-send-it))

(use-package message
  :custom
  (message-sendmail-envelope-from 'header)
  :config
  (add-hook 'message-send-hook 'unlock-gpg))

;; Move gnus folders to the `user-emacs-directory'
(use-package gnus-start
  :custom
  (gnus-init-file (expand-file-name "gnus" user-emacs-directory))
  (gnus-home-directory (create-directory "gnus-files" user-emacs-directory))
  (gnus-directory (create-directory "News" gnus-home-directory))
  (gnus-save-newsrc-file nil)
  (gnus-read-newsrc-file nil)
  :config
  (add-to-list 'trusted-content gnus-init-file)
  (add-hook 'emacs-startup-hook 'gnus-read-init-file))
(setopt mail-source-directory (create-directory "Mail" gnus-home-directory))

(setopt mm-uu-hide-markers nil)
(setopt mml-attach-file-at-the-end t)

;;; Hard Newlines experiments
;; I've submitted these functions upstream:
;;   https://debbugs.gnu.org/cgi/bugreport.cgi?bug=82070
;; By running `use-hard-newlines' in a mail buffer, it gets sent using
;; format=flowed and looks pretty nice.  But there does seem to be some
;; features missing

;; It would be nice to have a feature like `ispell-skip-region-alist' but it
;; makes all newlines in a region hard.  Would be useful for codeblocks and
;; such
(defun make-region-hard (start end)
  "Make all newlines from START to END hard."
  (interactive "r")
  (save-excursion
    (goto-char start)
    (while (search-forward "\n" end t)
      (let ((pos (point)))
        (set-hard-newline-properties (1- pos) pos)))))

(defun font-lock-hard-newlines (limit)
  "Find next hard newline before LIMIT."
  (unless (get-text-property (point) 'hard)
    (goto-char
     (next-single-property-change (point) 'hard nil limit)))
  (and (get-text-property (point) 'hard)
       (looking-at "\n")
       (or (forward-char)
           t)))

(defun my-use-hard-newlines-hook ()
  "Function to use in `use-hard-newlines-hook'."
  (when (derived-mode-p 'message-mode)
    (defvar fill-flowed-encode-column)
    (require 'flow-fill)
    (setq fill-column fill-flowed-encode-column)
    (display-fill-column-indicator-mode))
  ;; font-lock stuff
  (setq-local font-lock-extra-managed-props '(display))
  (let ((keywords
         '((font-lock-hard-newlines
            (0 `(face 'font-lock-keyword-face
                      display (copy-sequence "¶\n")))))))
    (if use-hard-newlines
        (font-lock-add-keywords nil keywords)
      (font-lock-remove-keywords nil keywords)))
  (font-lock-update))

(add-hook 'use-hard-newlines-hook #'my-use-hard-newlines-hook)

(use-package imenu
  :custom
  (imenu-flatten 'prefix)
  (imenu-space-replacement nil)
  (imenu-auto-rescan t)
  (imenu-auto-rescan-maxout 50000000))

(setopt Man-notify-method 'aggressive)

(setopt browse-url-default-scheme "https")

;; save after every modification
(setopt bookmark-save-flag 0)

(setopt text-quoting-style 'grave)

;; Date should always be big to small (year/month/day)
(setopt calendar-date-style 'iso)

(setopt fill-column 79)

(setopt next-error-message-highlight t)

(setopt read-minibuffer-restore-windows nil)

(setopt translate-upper-case-key-bindings nil)

(setopt minibuffer-default-prompt-format " [%s]")
(minibuffer-electric-default-mode)
(setopt extended-command-suggest-shorter nil)
(setopt kill-do-not-save-duplicates t)
(setopt kill-read-only-ok t)
(setopt save-interprogram-paste-before-kill t)
(setopt kill-whole-line t)

(use-package info
  :hook (Info-mode . visual-line-mode)
  :bind
  (:map Info-mode-map
        ("<remap> <scroll-up>" . Info-scroll-up)))

(defun kill-all-processes ()
  "Kill all processes."
  (mapc #'delete-process (process-list)))

(add-hook 'kill-emacs-hook #'kill-all-processes)
;;; Sensible Defaults Section Ends


;;; Terrible Defaults Section Starts
(setopt use-short-answers t)

(setopt disabled-command-function nil)

;; Why would you want to leave?
(keymap-global-unset "C-x C-c")
;;; Terrible Defaults Section Ends


;;; Pretty Visuals Section Begins
(use-package emacs  ;; built-in themes can't be loaded
  :custom
  (modus-themes-bold-constructs t)
  (modus-themes-prompts '(bold))
  (modus-themes-org-blocks 'tinted-background)
  (modus-themes-headings '((0 . (2.5))
                           (agenda-structure . (1.5))))
  :config
  (load-theme 'modus-vivendi t))

;; Invisible fringes
(set-face-attribute 'fringe nil :background (face-background 'default))
(setopt visual-line-fringe-indicators '(left-curly-arrow right-curly-arrow))

(setopt proced-enable-color-flag t)

;; I dislike gui stuff
(setopt visible-bell t)
(setopt use-file-dialog nil)
(setopt use-dialog-box nil)
(blink-cursor-mode -1)
(setopt widget-image-enable nil)
;; Ok I need these on android
(when (not (eq system-type 'android))
  (tool-bar-mode -1)
  (tooltip-mode -1)
  (scroll-bar-mode -1)
  (menu-bar-mode -1))
;;; Pretty Visuals Section Ends

(when (eq system-type 'android)
  (keymap-global-set
   "<volume-up>"
   (lambda ()
     (interactive)
     (frame-toggle-on-screen-keyboard
      nil
      (>= 50 (frame-height)))))

  (keymap-global-set "<volume-down>" #'scroll-up))

(use-package view
  :hook messages-buffer-mode
  :bind
  (:map view-mode-map
        ("=" . text-scale-increase)
        ("-" . text-scale-decrease)
        ("0" . text-scale-adjust)))

;;; Modeline/Tab Bar Section Begins
(setopt display-time-24hr-format t)
(setopt display-time-day-and-date t)
(display-time-mode)

(setopt battery-mode-line-format "[%b%p%%, %r] ")
(setopt battery-upower-device "DisplayDevice")
(setopt battery-update-interval nil)
(display-battery-mode)
(size-indication-mode)
(column-number-mode)

;; CPU Frequency and Temp
(when (and (file-exists-p "/sys/devices/system/cpu/cpu0/cpufreq/scaling_cur_freq")
           (file-exists-p "/sys/class/thermal/thermal_zone0/temp"))
  (defvar cpu-mode-line-string-format "[CPU: %.1f (%.1f), %dC] ")
  (defvar cpu-mode-line-string "")
  (defun cpu-freq-update ()
    "Update CPU mode-line."
    (let* ((default-directory "/")
           (freq-list
            (mapcar
             #'string-to-number
             (split-string
              (shell-command-to-string "cat /sys/devices/system/cpu/cpu*/cpufreq/scaling_cur_freq"))))
           (cpu-freq-max (/ (apply #'max freq-list) 1000000.0))
           (cpu-freq-avg (/ (/ (apply #'+ freq-list) (length freq-list)) 1000000.0))
           (cpu-temp (/ (string-to-number (shell-command-to-string
                                           "cat /sys/class/thermal/thermal_zone0/temp"))
                        1000)))
      (setq cpu-mode-line-string
            (format cpu-mode-line-string-format
                    cpu-freq-max
                    cpu-freq-avg
                    cpu-temp))
      (force-mode-line-update)))
  (add-to-list 'global-mode-string 'cpu-mode-line-string t)
  (declare-function cpu-freq-update "init.el")
  (run-with-timer 5 5 #'cpu-freq-update))

(setopt mode-line-compact 'long)

(setopt tab-bar-format '(tab-bar-format-global)
        tab-bar-auto-width nil)
(tab-bar-mode)
;;; Modeline/Tab Bar Section Ends


;;; Org Section Begins
(require 'org-loaddefs)

(setopt org-fast-tag-selection-single-key t)

(use-package ox-html
  :custom
  (org-html-preamble nil)
  (org-html-postamble nil)
  (org-html-head-include-default-style nil)
  (org-html-meta-tags nil))

(use-package org
  :functions org-insert-timestamp
  :custom
  ;; Make org pretty
  (org-hide-emphasis-markers t)
  (org-pretty-entities t)
  (org-use-sub-superscripts '{}) ;; Require brackets for sub/super script
  (org-hidden-keywords '(title))

  (org-archive-location "::* archive")
  (org-archive-reversed-order t)
  (org-directory "~/documents/")
  (org-default-notes-file (expand-file-name "notes.org" org-directory))
  (org-preview-latex-image-directory
   (file-name-as-directory (expand-file-name "org-preview-latex" (xdg-cache-home))))
  (org-refile-targets
   `((,(expand-file-name "agenda/todo.org" org-directory) .
      (:regexp . "refile target"))
     (nil . (:maxlevel . 2))))
  (org-outline-path-complete-in-steps nil)
  (org-blank-before-new-entry '((heading . nil) (plain-list-item . nil)))
  (org-duration-format 'h:mm)
  (org-log-done 'time)
  (org-edit-src-content-indentation 0)
  (org-use-speed-commands t) ; org-speed-commands
  (org-src-ask-before-returning-to-edit-buffer nil)
  (org-src-window-setup 'current-window)
  (org-read-date-popup-calendar nil)
  (org-special-ctrl-a/e t)
  (org-fold-catch-invisible-edits 'show-and-error)
  (org-tags-sort-function #'org-tags-sort-hierarchy)
  (org-fast-tag-selection-single-key t)
  (org-enforce-todo-dependencies t)
  ;; STRT : Task is in progress and must be completed.
  ;; NEXT : Task is active and must be performed next.
  ;; TODO : Task is something to do in general.
  ;; WAIT : Task is waiting for something else.
  ;; CANX : Task has been canceled or delegated.
  ;; DONE : Task has been done.
  (org-todo-keywords
   '((sequence "TODO(t)" "WAIT(w)"
               "STRT(s)" "NEXT(n)"
               "|"
               "DONE(d)" "CANX(c)")
     (sequence "HABIT" "DONE")
     (sequence "PROJECT" "DONE")))
  ;; todo priorities
  ;; 1-9 do ASAP
  ;; 10-19 do soon
  ;; 20-29 default
  ;; 30-39 would improve my life but no deadline
  ;; 40-49 someday maybe
  (org-priority-highest 1)
  (org-priority-default 20)
  (org-priority-lowest  50)
  :config
  (push 'org-habit org-modules)

  ;; I keep accidentally archiving stuff
  (keymap-unset org-mode-map "C-c C-x C-s")

  :bind
  (;; Useful for more then just org
   ("C-c ." . org-timestamp)
   ("C-c !" . org-timestamp-inactive)
   ("C-c l" . org-store-link)

   (:map org-mode-map
         ("M-p" . org-metaup)
         ("M-n" . org-metadown))))

(setopt outline-minor-mode-cycle t)

(use-package org-indent
  ;; If this every gets accidentally loaded, immediately disable it
  :defer t
  :functions org-indent-mode
  :config (org-indent-mode -1))

(use-package org-inside
  :hook org-mode
  :custom
  (org-inside-appearance '(:unhide t))
  (org-inside-unhide-delay nil))

;; For when I use org-babel to create images
(add-hook 'org-babel-after-execute-hook #'org-link-preview-refresh)

(use-package holidays
  :custom
  (calendar-holidays
   '((holiday-fixed 1 1 "New Year's Day (National Holiday)")
     (holiday-fixed 2 2 "Groundhog Day")
     (holiday-fixed 2 14 "Valentine's Day")
     (holiday-float 2 1 3 "Family Day (Ontario Holiday)")
     (holiday-fixed 3 17 "Saint Patrick's Day")
     (holiday-fixed 4 1 "April Fool's Day")
     (holiday-fixed 4 6 "Tartan Day")
     (holiday-easter-etc -2 "Good Friday (National Holiday)")
     (holiday-easter-etc 0 "Easter Sunday")
     (holiday-easter-etc 1 "Easter Monday (Federal Holiday)")
     (holiday-fixed 4 22 "Earth Day")
     (holiday-float 5 1 -1 "Victoria Day (Federal and Ontario Holiday)" 25)
     (holiday-float 5 0 2 "Mother's Day")
     (holiday-float 6 0 3 "Father's Day")
     (holiday-fixed 7 1 "Canada Day (National Holiday)")
     (holiday-float 8 1 1 "Civic Holiday (Federal Holiday)")
     (holiday-float 9 1 1 "Labour Day (National Holiday)")
     (holiday-fixed 9 30 "National Day for Truth and Reconciliation (Federal Holiday)")
     (holiday-float 10 1 2 "Thanksgiving (Federal and Ontario Holiday)")
     (holiday-fixed 11 11 "Remembrance Day (Federal Holiday)")
     (holiday-fixed 12 25 "Christmas Day (National Holiday)")
     (holiday-fixed 12 26 "Boxing Day (Federal and Ontario Holiday)"))))

(use-package org-agenda
  :bind
  (("C-c a" . (lambda () (interactive) (org-agenda nil "o")))
   ("C-c t" . (lambda () (interactive) (org-agenda nil "p"))))
  :custom
  (org-agenda-sticky t)
  (org-agenda-prefix-format " ")
  (org-agenda-format-date "%F %a     (W%V)")
  (org-agenda-show-outline-path nil)
  (org-agenda-block-separator "")
  (org-agenda-scheduled-leaders '("" ""))
  (org-agenda-deadline-leaders '("" "" ""))
  (org-agenda-start-on-weekday nil)
  (org-agenda-use-time-grid nil)
  (org-agenda-time-leading-zero t)
  (org-agenda-window-setup 'current-window)
  (org-agenda-todo-keyword-format "")
  (org-agenda-remove-tags t)
  (org-agenda-tags-todo-honor-ignore-options t)
  (org-agenda-remove-timeranges-from-blocks t)
  (org-agenda-skip-timestamp-if-deadline-is-shown t)
  (org-agenda-skip-scheduled-if-deadline-is-shown t)
  (org-agenda-skip-scheduled-repeats-after-deadline t)
  (org-agenda-skip-timestamp-if-done t)
  (org-agenda-skip-deadline-if-done t)
  (org-agenda-sorting-strategy '(time-up priority-down tag-up todo-state-up category-keep))
  (org-stuck-projects '("TODO=\"PROJECT\"" ("TODO") nil ""))

  (org-agenda-files
   (list
    (expand-file-name "contacts.org" org-directory)
    (expand-file-name "agenda/daily.org" org-directory)
    (expand-file-name "agenda/events.org" org-directory)
    (expand-file-name "agenda/timetracking.org" org-directory)
    (expand-file-name "agenda/todo.org" org-directory)))

  (org-agenda-custom-commands
   '(("l" "Clocking for all time"
      ((agenda
        ""
        ((org-agenda-log-mode-items '(clock))
         (org-agenda-start-day "2019-05-05")
         (org-agenda-entry-types '())
         (org-agenda-span 2000)
         (org-agenda-overriding-header "Time Tracking:")
         (org-agenda-prefix-format "%-11t | %-17s | ")
         (org-agenda-show-all-dates nil)
         (org-agenda-show-log 'clockcheck)
         (org-agenda-files (list (expand-file-name "agenda/timetracking.org" org-directory)))))))
     ("p" "All TODO Items"
      ((tags-todo
        "-TODO=\"HABIT\"-goals"
        ((org-agenda-prefix-format "%-4.4T: %l")
         (org-agenda-todo-keyword-format "%-1s")
         (org-agenda-todo-ignore-scheduled 'all)
         (org-agenda-sorting-strategy '(timestamp-up priority-down tag-up category-keep))))))
     ("o" "My Agenda"
      (
       (tags-todo
        "+annual_goal"
        ((org-agenda-overriding-header "Annual Goals:")
         (org-use-tag-inheritance nil)
         (org-agenda-todo-ignore-timestamp 'future)
         (org-agenda-prefix-format "%(org-agenda-todo-blocked-count) ")
         (org-agenda-dim-blocked-tasks 'invisible)))
       (tags-todo
        "+monthly_goal"
        ((org-agenda-overriding-header "Monthly Goals:")
         (org-use-tag-inheritance nil)
         (org-agenda-todo-ignore-timestamp 'future)
         (org-agenda-prefix-format "%(org-agenda-todo-blocked-count) ")
         (org-agenda-dim-blocked-tasks 'invisible)))
       (tags-todo
        "+weekly_goal"
        ((org-agenda-overriding-header "Weekly Goals:")
         (org-use-tag-inheritance nil)
         (org-agenda-todo-ignore-timestamp 'future)
         (org-agenda-prefix-format "%(org-agenda-todo-blocked-count) ")
         (org-agenda-dim-blocked-tasks 'invisible)))
       (tags-todo
        "+daily_goal"
        ((org-agenda-overriding-header "Daily Goals:")
         (org-use-tag-inheritance nil)
         (org-agenda-todo-ignore-timestamp 'future)
         (org-agenda-prefix-format "%(org-agenda-todo-blocked-count) ")
         (org-agenda-dim-blocked-tasks 'invisible)))
       (agenda ;; habits
        ""
        (;; I do the header funny to avoid an extra newline
         (org-agenda-overriding-header (lambda () "Today's Habits: "))
         (org-agenda-format-date "")
         (org-agenda-prefix-format "%-4.4T: ")
         (org-agenda-span 'day)
         (org-habit-clock-completes-habit t) ;; my patch
         ;; (org-habit-show-done-always-green t) ;; FIXME: doesn't take effect here
         ;; (org-habit-graph-column 23) ;; FIXME: doesn't take effect here
         (org-agenda-entry-types '(:scheduled))
         (org-agenda-skip-function
          '(org-agenda-skip-entry-if 'nottodo '("HABIT")))))
       (agenda ;; schedule
        ""
        ((org-agenda-overriding-header "Schedule:")
         (org-agenda-prefix-format "    %-12t| %?-12:c %s")
         (org-agenda-span 60)
         (org-deadline-warning-days 0)
         (org-agenda-skip-function
          '(or (org-agenda-skip-entry-if 'todo '("HABIT"))
               (org-agenda-skip-entry-if 'regexp "_goal:")))))
       (tags-todo ;; todo
        "TODO=\"TODO\"-goals"
        ((org-agenda-overriding-header "Todo:")
         (org-agenda-prefix-format "%-4.4T: ")
         ;; Will show up in "Schedule" section
         (org-agenda-todo-ignore-deadlines 'all)
         (org-agenda-todo-ignore-scheduled 'all)
         (org-agenda-todo-ignore-timestamp 'all)))
       (todo ;; waiting for
        "WAIT"
        ((org-agenda-overriding-header "Waiting for:")))
       (todo
        "PROJECT"
        ((org-agenda-overriding-header "Projects:")
         (org-agenda-sorting-strategy '(category-keep))))
       ;; Don't need a list of stuck projects because any stuck projects will
       ;; show up as unblocked in the project section
       ;; FIXME: not true
       ;; (stuck "")
       (agenda
        ""
        ((org-agenda-overriding-header "Time Tracking:")
         (org-agenda-entry-types '())
         (org-agenda-prefix-format "%-11t | %-17s | ")
         (org-agenda-span 15)
         (org-agenda-show-all-dates nil)
         (org-agenda-show-log 'clockcheck)
         (org-agenda-files (list (expand-file-name "agenda/timetracking.org" org-directory))))))))))

(autoload 'org-entry-blocked-p "org")
(autoload 'org-timestamp-to-time "org")
(autoload 'outline-next-heading "outline")
(autoload 'org-element--property "org-element-ast")
(autoload 'org-element-type "org-element-ast")
(defun org-agenda-todo-blocked-count ()
  "Return the number of blocked TODO entries."
  (let* ((level (org-element-property :level (org-element-at-point)))
         (amount 1)
         (current-day (time-to-days (current-time)))
         (next-todo?
          (lambda ()
            (and (eq level (org-element-property :level (org-element-at-point)))
                 (org-entry-blocked-p))))
         (deadline-future?
          (lambda ()
            (> current-day
               (time-to-days (org-timestamp-to-time
                              (org-element-property :deadline (org-element-at-point))))))))
    (when (and (> level 1) (funcall deadline-future?))
      (save-excursion
        (while (and (outline-next-heading) (funcall next-todo?) (funcall deadline-future?))
          (incf amount))
        (when (funcall next-todo?)
          (incf amount))))
    (if (eq amount 1)
        "   "
      (format "%2dx" amount))))

(use-package org-habit
  :custom
  (org-habit-show-done-always-green t)
  (org-habit-graph-column 29)
  (org-habit-following-days 3)
  ;; FIXME: report use-package not being able to reference previously set variables
  (org-habit-preceding-days (- 103 3 29)) ;; (- 103 org-habit-following-days org-habit-graph-column))
  ;; org-habit has too many colors.  Use fewer
  (face-remapping-alist '((org-habit-clear-face . org-habit-ready-face)
                          (org-habit-alert-future-face . org-habit-overdue-face)
                          (org-habit-clear-future-face . org-habit-ready-future-face))))

(setopt
 org-agenda-clock-consistency-checks '(:max-gap "0:00")
 org-clock-continuously t
 org-clock-display-default-range 'untilnow
 org-clock-in-resume t
 org-clock-mode-line-total 'current
 org-clock-out-switch-to-state #'org-clock-out-state
 org-clock-persist t
 org-clock-persist-query-resume nil
 org-clock-report-include-clocking-task t)

(setopt org-clock-ask-before-exiting nil)


(defun org-clock-out-state (state)
  "State we should be after we clock out of STATE."
  (if (string= state "HABIT")
      "DONE"
    state))
(org-clock-persistence-insinuate)

(use-package org-clock
  :custom
  (org-clock-resolve-expert t)
  :config
  ;; This sorting doesn't work if there are multiple un-compacted levels.  But
  ;; as far as I can tell there is no built-in way to sort in that scenario
  (plist-put org-clocktable-defaults :sort '(2 . ?T))
  (plist-put org-clocktable-defaults :compact t)
  ;; Same width as header so tables are always the same width regardless of
  ;; contents
  (plist-put org-clocktable-defaults :narrow '12!)
  (plist-put org-clocktable-defaults :formula '%)
  (plist-put org-clocktable-defaults :match "-ignore")
  (plist-put org-clocktable-defaults :maxlevel 1)
  ;; Remove annoying file headers
  (plist-put org-clocktable-defaults :hidefiles t)
  (plist-put org-clocktable-defaults :fileskip0 t))

;; Prevent hang when clocking in
(add-function :around (symbol-function 'org-clock-in)
              (lambda (fun &rest args)
                (cl-letf (((symbol-function #'org-clock-sum-current-item)
                           (lambda (&rest _) 0)))
                  (apply fun args))))

;; org-capture-before-finalize-hook
(use-package org-capture
  :bind ("C-c c" . org-capture)
  :custom
  (org-bookmark-names-plist nil)
  (org-capture-templates
   '(
     ("i" "Inbox" entry (file "inbox.org") "* %?" :prepend t)
     ("w" "Weight"
      table-line (file+headline "wiki/morgan.org" "weight")
      "| %? | %U |" :jump-to-captured t :prepend t)
     ("h" "headache"
      table-line (file+headline "wiki/morgan.org" "headache")
      "| %^{Intensity
1: Slight pain
2: Pain
3: Trouble thinking
4: Light sensitive
5: Light and sound sensitive
||1|2|3|4|5} | %U |" :prepend t :immediate-finish t)
     ("m" "Mood"
      table-line (file+headline "wiki/morgan.org" "mood")
      "| %? | %U |" :prepend t)
     ("e" "Energy"
      table-line (file+headline "wiki/morgan.org" "energy")
      "| %^{Energy level
1: Eye's feel heavy
2: Yawning now and then
3: Average
4: Excited
5: Bursting with energy!
||1|2|3|4|5} | %U |" :prepend t :immediate-finish t)
     ("d" "Daily Rating"
      table-line (file+headline "wiki/morgan.org" "how was my day")
      "| %^{How was my day?
+5: Amazing!
+4:
+3: Good
+2:
+1:
 0: Fine
-1:
-2:
-3: Bad
-4:
-5: Awful
||+5|+4|+3|+2|+1|0|-1|-2|-3|-4|-5} | %u |" :prepend t :immediate-finish t))))

(setopt org-link-elisp-confirm-function nil)
(setopt org-link-abbrev-alist
        `(("guix" . "elisp:(guix-packages-by-name \"%s\")")
          ("possessions" . "file:~/documents/wiki/possessions.org::*")
          ("contact" . "file:~/documents/contacts.org::*")
          ("money" . ,(concat "file:" (getenv "LEDGER_FILE") "::[[possessions:%s]]"))))

(setopt org-imenu-depth 5)

;;;; Syncing calendar with my phone
(setopt org-icalendar-combined-agenda-file (expand-file-name "org.ics" org-directory))

;; FIXME: fix root cause: icalendar--convert-float-to-ical
;; diary-float entries get scheduled today without this
(setopt icalendar-export-sexp-enumerate-all t)

(setopt org-icalendar-exclude-tags '("goals" "annual_goal" "monthly_goal" "weekly_goal" "daily_goal"))
(setopt org-icalendar-use-scheduled '(event-if-not-todo))
;; 2 hours
(defvar update-org-icalendar-timer-loop-seconds (* 2 60 60))
(defvar update-org-icalendar-timer)

(defun maybe-update-org-icalendar ()
  "Update org icalendar file if it hasn't been updated in recently."
  (when (and
         ;; I export to sync to other devices so I only need to do this when connected to the network
         (network-connectivityp)
         (<
          update-org-icalendar-timer-loop-seconds
          (time-to-seconds
           (time-since (file-attribute-modification-time
                        (file-attributes org-icalendar-combined-agenda-file))))))
    (message "Updating org icalendar file")
    (let ((org-export-with-broken-links t)
          (org-agenda-files
           (remove (expand-file-name "agenda/timetracking.org" org-directory)
                   org-agenda-files))
          ;; FIXME: Look into these warnings
          (warning-inhibit-types '((holidays))))
      (org-icalendar-combine-agenda-files))
    (kill-buffer "*icalendar-errors*")
    (message "Updated org icalendar file")))

(defun update-org-icalendar-timer-loop ()
  "Keep the org icalendar file up to date."
  (run-with-idle-timer 5 nil #'maybe-update-org-icalendar)
  (cancel-function-timers #'update-org-icalendar-timer-loop)
  (run-with-timer update-org-icalendar-timer-loop-seconds
                  nil
                  #'update-org-icalendar-timer-loop))

(update-org-icalendar-timer-loop)
;;;; Syncing calendar with my phone


;; Half my 1920x1080 screen
(setopt org-plot/gnuplot-term-extra "size 960,1080")
;; Add a nice grid
(setopt org-plot/gnuplot-script-preamble "set grid")

(defun replace-region-with-org-timestamp (beg end)
  "Replace region BEG to END with an org timestamp."
  (interactive "r")
  (kill-region beg end)
  (let* ((time-string (downcase (car kill-ring)))
         (correction (or (and (string-suffix-p "pm" time-string) (* 60 60 12))
                         0)))
   (org-insert-timestamp (time-add (date-to-time time-string) correction) t t)))

(defun my-org-files (&optional excluded-directories)
  "Return a list of my org files.
Ignore any files in directories in EXCLUDED-DIRECTORIES."
  (directory-files-recursively
   (expand-file-name org-directory)
   "\\.org\\'"
   nil
   (lambda (directory)
     (not
      (member (file-name-nondirectory directory)
              (append '(".stversions" "school") excluded-directories))))))

(defvar org-lint-all-remaining nil)
(defun org-lint-all ()
  "Lint all my org files in my `org-directory'."
  (interactive)
  (unless org-lint-all-remaining
    (setq org-lint-all-remaining (my-org-files)))
  (let ((progress-reporter
         (make-progress-reporter
          "Linting Org files"
          0 (length org-lint-all-remaining)))
        (progress 0))
    (named-let loop
        ((file (car org-lint-all-remaining)))
      (let* ((existing-buffer (find-buffer-visiting file))
             (buffer (or existing-buffer (find-file-noselect file))))
        (with-current-buffer buffer
          (let ((inhibit-message t))
            (funcall-interactively #'org-lint)))
        (with-current-buffer "*Org Lint*"
          (when (string-empty-p (buffer-string))
            (pop org-lint-all-remaining)
            (unless existing-buffer
              (kill-buffer buffer))
            (if-let* ((next (car org-lint-all-remaining)))
                (progn
                  (progress-reporter-update progress-reporter (incf progress))
                  (loop next))
              (progress-reporter-done progress-reporter))))))))

(defun search-org-directory (regexp)
  "Search through my org files in my `org-directory' for REGEXP."
  (interactive "sRegex: ")
  (let ((files (my-org-files)))
    (xref-show-xrefs (lambda () (xref-matches-in-files regexp files)) nil)))
;;; Org Section Ends


;;; Programming Section Begins
(use-package project
  ;; dumb autoload to avoid warnings
  :autoload project-root-dir
  :custom
  (project-vc-ignores (list
                       "*.po" ; translation files
                       "ChangeLog.*"))
  :config
  (defun project-root-dir (root)
    "Return a function to set directories under ROOT to be a project."
    (setq root (file-name-as-directory root))
    (lambda (dir)
      (when (and (file-in-directory-p dir root)
                 (not (file-equal-p dir root)))
        (cons 'transient
              (file-name-as-directory
               (file-name-concat root
                                (car (file-name-split (file-relative-name dir root)))))))))

  (add-to-list 'project-find-functions (project-root-dir "/tmp") t)
  (add-to-list 'project-find-functions (project-root-dir "/gnu/store") t))

;; useful keybinds
;; C-<RET> - completion
;; C-c C-<RET> - execute upto point
;; C-c C-a C-b - describe thing
(use-package proof ;; Proof General
  :if EXTERNAL-PACKAGES?
  ;; FIXME: `completion-at-point' does not work :/
  ;; have to use C-<RET> for completion
  ;; FIXME: `pg-show-all-proofs' causes debug to pop up :/
  :custom
  ;; View tooltips with mouse hover or
  ;; \\[display-local-help] using \\`C-h .'
  (proof-full-annotation t)
  (proof-output-tooltips t)

  (coq-compile-before-require t)
  (proof-splash-enable nil)
  (proof-electric-terminator-enable t)
  :config
  ;; Annoying hack to fix their annoying hack :/
  (with-eval-after-load "coq"
    (setopt proof-output-tooltips t)))

(use-package elisp-mode
  :hook (emacs-lisp-mode
         .
         (lambda ()
           (when buffer-file-name
             (let ((file (shell-quote-argument buffer-file-name)))
               (setq-local
                compile-command
                (string-join
                 (list "emacs -Q --batch"
                       (shell-quote-argument "--eval=(setq byte-compile-warnings 'all)")
                       ;; (concat "--eval="
                       ;;         (shell-quote-argument
                       ;;          (concat "(checkdoc-file \"" file "\")")))
                       "-f batch-native-compile" file)
                 " "))))))
  ;; very laggy
  ;; :custom (elisp-fontify-semantically t)
  )

(use-package eldoc
  :delight
  :hook ielm-mode
  :custom
  (eldoc-idle-delay 0)
  (eldoc-help-at-pt t))

(use-package benchmark
  ;; Useful performance things
  ;; - `benchmark-elapse'
  ;; - `benchmark-run-compiled'
  )

(defmacro compile-form (form)
  "Compile FORM."
  (funcall
   (if (native-comp-available-p)
       #'native-compile
     #'byte-compile)
   (pcase form
     ((or `#',_ `(lambda . ,_)) form)
     (_ `(lambda () ,form)))))

(cl-defmacro profile (body &optional &key timeout)
  "Profile BODY with TIMEOUT."
  (let ((form (make-symbol "form")))
    `(let ((,form (compile-form ,body)))
       (prog1
           (,@(if timeout `(with-timeout (,timeout))
                '(progn))
            (unwind-protect
                (progn
                  (profiler-start 'cpu)
                  (funcall ,form))
              (profiler-stop)))
         (profiler-report)))))

(declare-function profiler-stop "profiler")
(declare-function profiler-report "profiler")

(defun profile-post-command-hook ()
  "Function to by run in `post-command-hook'."
  (unless (eq 'profile-next-command this-command)
    (profiler-stop)
    (remove-hook 'post-command-hook #'profile-post-command-hook)
    (profiler-report)))

(defun profile-next-command ()
  "Profile next interactive action taken."
  (interactive)
  (add-hook 'post-command-hook #'profile-post-command-hook)
  (profiler-start 'cpu))

(add-hook 'prog-mode-hook #'elide-head-mode)

;; Handy keybinds are
;; M-.     xref-find-definitions
;; M-,     xref-pop-marker-stack
;; M-?     xref-find-references
;; C-M-.   xref-find-apropos
(use-package ggtags
  :if EXTERNAL-PACKAGES?
  :delight
  :hook c-mode-common
  :functions ggtags-build-imenu-index
  :custom
  (ggtags-use-sqlite3 t)
  (ggtags-enable-navigation-keys nil)
  :config
  (setenv "GTAGSLABEL" "ctags")
  (add-hook
   'c-mode-common-hook
   (lambda ()
     (setq-local imenu-create-index-function #'ggtags-build-imenu-index))))

(use-package cwarn
  :delight
  :hook c-mode-common)

(use-package flymake
  :hook prog-mode
  :bind (:map flymake-mode-map
              ("M-n" . flymake-goto-next-error)
              ("M-p" . flymake-goto-prev-error))
  :custom
  (flymake-mode-line-format
   '("" flymake-mode-line-exception
     flymake-mode-line-counters))
  (flymake-inline-diagnostics 'fancy)
  (flymake-cc-command 'my-flymake-cc-command)
  :config
  (defun my-flymake-cc-command ()
    "Use the makefile at project root."
    (unless (executable-find "make") (error "Make not found"))
    `("make"
      "-s" "-C" ,(project-root (project-current t))
      "check-syntax"
      ,(format "CHK_SOURCES=-x %s -c -"
               (cond ((derived-mode-p 'c++-mode) "c++")
                     (t "c"))))))

(use-package electric
  :hook
  (((prog-mode conf-mode) . electric-layout-local-mode)
   ((prog-mode conf-mode) . electric-indent-local-mode)))

(use-package smartparens-config
  :if EXTERNAL-PACKAGES?
  :commands smartparens-global-mode
  :delight smartparens-mode
  :hook (eshell-mode . smartparens-mode)
  :custom
  (sp-base-key-bindings 'sp)
  :config
  ;; Performance issues when used with org-mode
  (add-to-list 'sp-ignore-modes-list 'org-mode)
  (smartparens-global-mode))

(use-package which-func
  :hook
  (xref-after-jump . which-func-update)
  :config
  (which-function-mode))

(setq-default c-auto-newline t)
(setq-default c-hungry-delete-key t)

(with-eval-after-load "cc-mode"
  (keymap-set c-mode-base-map "RET" 'c-context-line-break))

(setopt c-cleanup-list (list 'brace-else-brace
                             'brace-elseif-brace
                             'compact-empty-funcall
                             'comment-close-slash))

(with-eval-after-load "cc-vars"
  (setf (alist-get 'other c-default-style) "stroustrup"))


(use-package display-line-numbers
  :hook (prog-mode conf-mode))

(setopt gdb-many-windows t)

(use-package bug-reference
  :hook ((gnus-mode gnus-summary-mode gnus-article-mode log-view-mode debbugs-browse-mode)
         (prog-mode . bug-reference-prog-mode))
  :custom
  (bug-reference-url-format "https://debbugs.gnu.org/%s")
  ;; Take from [[info:guix#Viewing Bugs within Emacs]]
  (bug-reference-bug-regexp
   (rx (group (or (seq word-boundary
                       (or (seq (char "Bb") "ug"
                                (zero-or-one " ")
                                (zero-or-one "#"))
                           (seq (char "Pp") "atch"
                                (zero-or-one " ")
                                "#")
                           (seq (char "Ff") "ixes"
                                (zero-or-one ":")
                                (zero-or-one " ") "#")
                           (seq "RFE"
                                (zero-or-one " ") "#")
                           (seq "PR "
                                (one-or-more (char "a-z+-")) "/"))
                       (group (one-or-more (char "0-9"))
                              (zero-or-one
                               (seq "#" (one-or-more
                                         (char "0-9"))))))
                  (seq (? "<") "https://bugs.gnu.org/"
                       (group-n 2 (one-or-more (char "0-9")))
                       (? ">"))
                  (seq (? "<") "https://issues.guix.gnu.org/"
                       (? "issue/")
                       (group-n 2 (one-or-more (char "0-9")))
                       (? ">")))))))

(use-package debbugs-gnu
  :if EXTERNAL-PACKAGES?
  :commands debbugs-gnu
  :custom
  ;; seems to cause performance issues maybe?
  (debbugs-show-progress nil)
  ;; Show feature requests.
  (debbugs-gnu-default-severities
   '("serious" "important" "normal" "minor" "wishlist")))

(defun debbugs-gnu-guix ()
  "List Guix issues."
  (interactive)
  (debbugs-gnu '("serious" "important" "normal")
               '("guix" "guix-patches")
               nil
               t))

(defun debbugs-gnu-guile ()
  "List guile issues."
  (interactive)
  (debbugs-gnu '("serious" "important" "normal")
               '("guile")
               nil
               t))

(use-package forgejo
  :if EXTERNAL-PACKAGES?
  :custom
  (forgejo-hosts '(("https://codeberg.org")))
  (forgejo-watch-rules '(("guix/guix")))
  (forgejo-watch-filter-default "read:no"))

(setopt scheme-program-name "guile")
(setopt scheme-mit-dialect nil)

(use-package geiser
  :if EXTERNAL-PACKAGES?
  :custom
  (geiser-repl-history-filename
   (expand-file-name "geiser_history" user-emacs-directory))
  (geiser-mode-smart-tab-p t)
  (geiser-debug-jump-to-debug nil)
  (geiser-debug-show-debug nil)
  (geiser-guile-warning-level 'high))

(use-package guix-devel
  :if EXTERNAL-PACKAGES?
  :hook scheme-mode
  :config
  (defalias 'pcomplete/guix #'ignore)) ;; Freezes up eshell

(add-to-list 'trusted-content user-init-file)
(add-to-list 'trusted-content (expand-file-name "money/money.ledger" org-directory))

(add-to-list
 'safe-local-variable-directories
 "~/src/guix")

(add-to-list
 'safe-local-eval-forms
 '(add-to-list 'completion-ignored-extensions ".go"))


(use-package arei
  :if EXTERNAL-PACKAGES?)

(defun run-guile-server ()
  "Run a guile server for arei."
  (interactive)
  (make-process
   :name "guile-server" :buffer (generate-new-buffer "*guile-server*")
   :command (list
             "guix" "shell" "guile" "guile-ares-rs" "--"
             "guile" "-c" "((@ (ares server) run-nrepl-server))")))

;; I manually turn this on with `yas-minor-mode' when I need it.
(use-package yasnippet :if EXTERNAL-PACKAGES?)

(use-package compile
  :commands compilation-next-file compilation-previous-file
  ;; dumb autoload to avoid warnings
  :autoload compilation-sleep-block-sleep compilation-sleep-unblock-sleep
  :custom
  (ansi-osc-for-compilation-buffer t)
  (compilation-environment (list "TERM=dumb-emacs-ansi"))
  (compilation-max-output-line-length nil)
  (compilation-ask-about-save nil)
  :hook ((compilation-filter . ansi-color-compilation-filter)
         (compilation-filter . ansi-osc-compilation-filter))
  :bind (:map compilation-mode-map
              ("c" . compile))
  :config
  (defvar compilation-sleep-block-token nil)
  (defun compilation-sleep-block-sleep (_process)
    (block-sleep 'compilation-sleep-block-token "Compilation in progress"))

  (defun compilation-sleep-unblock-sleep (&rest _ignore)
    (when (and compilation-sleep-block-token
               (or (null compilation-in-progress)
                   (all (lambda (process) (not (process-live-p process))) compilation-in-progress)))
      (unblock-sleep 'compilation-sleep-block-token)))
  (add-hook 'compilation-mode-hook
            (lambda ()
              (add-hook 'kill-buffer-hook #'compilation-sleep-unblock-sleep nil t)))
  (add-to-list 'compilation-finish-functions #'compilation-sleep-unblock-sleep)
  (add-hook 'compilation-start-hook #'compilation-sleep-block-sleep))

(use-package sh-script
  :hook (sh-mode
         .
         (lambda ()
           (when buffer-file-name
             (let ((file (shell-quote-argument buffer-file-name)))
               ;; Use stdin to load file all at once so bash doesn't do garbage if the file is modified.
               ;; Use exec to set "$0".
               (setq-local compile-command
                           (string-join (list "cat" file "|"
                                              "exec" "-a" file "bash" "-euo pipefail" "-s" "-- ")
                                        " ")))))))

;; FIXME: why is this needed?
(declare-function compilation-sentinel "compile")
(defun fix-compilation-in-progress ()
  "Remove dangling compilation entries in `compilation-in-progress'."
  (mapc
   (lambda (p)
     (ding)
     (message "Failed to clean up compilation process.  Doing that now")
     (compilation-sentinel p "Failed to do cleanup"))
   (seq-filter (lambda (p) (not (process-live-p p)))
               compilation-in-progress)))

(use-package grep
  :custom
  (grep-highlight-matches 'always)
  (grep-use-headings t)
  :config
  (keymap-set grep-mode-map "C-c C-n" #'compilation-next-file)
  (keymap-set grep-mode-map "C-c C-p" #'compilation-previous-file))

(use-package xref
  :autoload xref--search-property
  ;; dumb autoload to avoid warnings
  xref-next-group-no-show xref-prev-group-no-show
  :custom
  (xref-search-program 'ripgrep)
  :config
  ;; FIXME: try to upstream these functions
  (defun xref-next-group-no-show ()
    "Move to the first item of the next xref group but don't display its source."
    (interactive)
    (xref--search-property 'xref-group)
    (xref--search-property 'xref-item))

  (defun xref-prev-group-no-show ()
    "Move to the first item of the previous xref group but don't display its source."
    (interactive)
    ;; Search for the xref group of the current item, provided that the
    ;; point is not already in an xref group.
    (unless (plist-member (text-properties-at (point)) 'xref-group)
      (xref--search-property 'xref-group t))
    ;; Search for the previous xref group.
    (xref--search-property 'xref-group t)
    (xref--search-property 'xref-item))

  ;; FIXME: tell upstream to rename this to an external name
  (keymap-set xref--xref-buffer-mode-map "C-c C-n" #'xref-next-group-no-show)
  (keymap-set xref--xref-buffer-mode-map "C-c C-p" #'xref-prev-group-no-show))


;; FIXME: upstream these to org
(autoload 'org-fold-show-context "org-fold")
(defun my-org-fold-maybe-show-context ()
  "If we are in `org-mode' then show context."
  (when (derived-mode-p 'org-mode)
    (org-fold-show-context 'org-goto)))
(add-hook 'xref-after-jump-hook
          #'my-org-fold-maybe-show-context)
;; FIXME: why doesn't xref call next-error-hook?
(add-hook 'next-error-hook
          #'my-org-fold-maybe-show-context)

(add-hook 'ispell-update-post-hook #'my-org-fold-maybe-show-context)

;; When following org-mode links, add the current location to the xref stack
(autoload 'xref-push-marker-stack "xref")
(defun xref-org-advice-marker (&optional pos buffer)
  "Add marker at POS and BUFFER to xref history."
  (let ((pos (or pos (point)))
        (buffer (or buffer (current-buffer))))
    (with-current-buffer buffer
      (org-with-point-at pos
        (xref-push-marker-stack)))))

(with-eval-after-load "org"
  (add-function :before (symbol-function 'org-mark-ring-push)
                #'xref-org-advice-marker))
;;; Programming Section Ends


;;; VC/Diffs Section Begins

(use-package diff-hl
  :if EXTERNAL-PACKAGES?
  :hook (dired-mode . diff-hl-dired-mode)
  :functions global-diff-hl-mode diff-hl-flydiff-mode
  :config
  (global-diff-hl-mode 1)
  (diff-hl-flydiff-mode 1))

(defvar vc-git-program)
(defun my-vc-filter-command (command file-or-list flags)
  "Never run git fetch.  I'll do that myself.
This allows me to fetch manually ahead of time and then use
`vc-log-incoming' without waiting for the network.
Checkdoc nonsense: COMMAND FILE-OR-LIST FLAGS."
  (if (and (string-equal vc-git-program command)
           (string-equal (nth 1 flags) "fetch"))
      (list "true" file-or-list flags)
    (list command file-or-list flags)))
(setopt vc-filter-command-function #'my-vc-filter-command)

(use-package vc
  :custom
  (vc-quick-select-current-working-tree t)
  (vc-log-short-style '(directory file))
  (vc-log-finish-functions nil)  ; no buffer resizing!
  ;; no buffer resizing!
  ;; Also stop asking me about safe local variables in diff buffers
  (vc-diff-finish-functions
   (list (lambda () (setq-local enable-local-variables :safe))))
  (vc-allow-async-diff t)
  (vc-allow-rewriting-published-history 'ask))

(use-package vc-hooks
  :custom
  (vc-handled-backends '(Git))
  (vc-auto-revert-mode t))

(use-package vc-git
  :custom
  (vc-git-annotate-switches '("-w" "-C" "-C" "-C"))
  (vc-git-print-log-follow t)
  :config
  (add-hook 'log-edit-done-hook #'unlock-gpg))

(use-package vc-dir
  :custom
  (vc-dir-auto-hide-up-to-date t)
  (vc-dir-save-some-buffers-on-revert t))

(use-package ediff
  :custom
  (ediff-window-setup-function #'ediff-setup-windows-plain)
  (ediff-diff-options "-w")
  (ediff-window-setup-function #'ediff-setup-windows-plain)
  (ediff-split-window-function #'split-window-horizontally))

(use-package diff-mode
  :bind
  (:map diff-mode-map
        ("C-c C-n" . diff-file-next)
        ("C-c C-p" . diff-file-prev)))
;;; VC/Diffs Section Ends


;;; Parens Section Begins
(use-package paren
  :custom
  (show-paren-delay 0.01)
  (show-paren-highlight-openparen t)
  (show-paren-style 'mixed) ;; value 'expression might be useful sometimes
  (show-paren-when-point-inside-paren t)
  (show-paren-when-point-in-periphery t)
  (show-paren-context-when-offscreen t))

(use-package rainbow-delimiters
  :if EXTERNAL-PACKAGES?
  :hook prog-mode)
;;; Parens Section Ends


;;; Whitespace Section Begins
(setq-default tab-width 4)
(setq-default indent-tabs-mode nil)
(setopt require-final-newline t)

;; FIXME: Why does `setopt' fail here?
(setq diff-whitespace-style
      '(face trailing tabs missing-newline-at-eof tab-mark))
(add-hook 'diff-mode-hook #'whitespace-mode)

(setopt adaptive-fill-mode nil)

(add-hook 'text-mode-hook 'turn-on-auto-fill)
;;; Whitespace Section Ends


;;; Auto-complete/Hints Section Begins
(setopt tab-always-indent 'complete)

(use-package completion-preview
  :delight
  :custom
  (completion-preview-exact-match-only t)
  :config
  (global-completion-preview-mode))

;; otherwise keeps adding a space while doing path completion in eshell which is quite annoying
(setopt pcomplete-termination-string "")

(use-package minibuffer
  :custom
  (completions-detailed t)
  :config
  (add-to-list 'completion-styles 'flex)
  (add-to-list 'completion-styles 'substring))

(setopt completions-format 'one-column)
(setopt completions-header-format nil)
(setopt completion-show-help nil)
(setopt completion-auto-help 'visible)
(setopt completion-fail-discreetly t)
(setopt completion-eager-update t)

(setopt completion-ignore-case t)
(setopt read-buffer-completion-ignore-case t)
(setopt read-file-name-completion-ignore-case t)

(setopt history-delete-duplicates t)

(setopt ido-enable-flex-matching t)
(setopt ido-everywhere t)
(setopt ido-auto-merge-work-directories-length -1)
(setopt ido-default-file-method 'selected-window)
(setopt ido-default-buffer-method 'selected-window)
(setopt ido-use-filename-at-point 'guess)
(setopt ido-use-url-at-point t)
(ido-mode 1)

(use-package which-key
  :delight
  :custom (which-key-idle-secondary-delay 0.05)
  :config (which-key-mode))
;;; Auto-complete/Hints Section Ends


;;; EWW Section Begins
(use-package elpher
  :if EXTERNAL-PACKAGES?
  :commands elpher-go
  ;; make keybindings like eww
  :bind (:map elpher-mode-map
              ("p" . elpher-back)))

(use-package transmission
  :if EXTERNAL-PACKAGES?
  :commands transmission-add)

(setopt eww-auto-rename-buffer 'title)

(setopt browse-url-browser-function 'eww-browse-url)
(setopt shr-use-colors nil)
(setopt shr-use-fonts nil)
(setopt shr-indentation 0)
(setopt shr-cookie-policy nil)
(setopt shr-width nil)
;; Send user agent as many sites require it
(setopt url-privacy-level '(email os emacs lastloc cookies))

(setopt eww-use-browse-url
        (rx
         (or (and string-start (or "gemini" "gopher" "mailto" "magnet") ":")
             "youtube.com"
             "youtu.be"
             (and (or ".mp3" ".mp4" ".torrent") string-end))))

(declare-function org-gnus-follow-link "ol-gnus")
(setopt browse-url-handlers
        `((,(rx string-start (or "gemini" "gopher") "://") .
           ,(lambda (host-or-url &rest _) (elpher-go host-or-url)))
          (,(rx (or (and string-start "magnet") (and ".torrent" string-end))) .
           ,(lambda (host-or-url &rest _) (transmission-add host-or-url)))
          (,(rx "." (or "webm" "mkv" "mp3" "mp4") string-end) .
           ,(lambda (host-or-url &rest _)
              (message "Downloading file")
              (make-process
               :name "wget" :buffer (generate-new-buffer "*wget*")
               :command (list
                         "wget"
                         (concat "--directory-prefix=" (xdg-user-dir "DOWNLOAD"))
                         "--progress=dot:mega"
                         host-or-url)
               :sentinel (lambda (_ ret_str) (message "Download: %s" ret_str)))))
          (,(rx (or "youtube.com" "youtu.be")) .
           ,(lambda (host-or-url &rest _)
              (message "Downloading file")
              (make-process
               :name "yt-dlp" :buffer (generate-new-buffer "*yt-dlp*")
               :command (list "yt-dlp" host-or-url)
               :sentinel (lambda (_ ret_str) (message "Download: %s" ret_str)))))
          (,(rx (or "list.orgmode.org/" "orgmode.org/list/")) .
           ,(lambda (host-or-url &rest _)
              (org-gnus-follow-link "nntp+nntp:emacs.orgmode"
                                    (string-trim
                                     host-or-url
                                     (rx (* anychar) (or (and "list.orgmode.org/" (? "orgmode/"))
                                                         "orgmode.org/list/"))
                                     "/.*"))))))
;;; EWW Section Ends


;;; auth Section Begins

;; Use only encrypted authinfo
(setopt auth-sources (list (expand-file-name "authinfo.gpg" user-emacs-directory))
        auth-source-save-behavior t
        auth-source-gpg-encrypt-to (list user-mail-address))

(setopt epg-user-id user-mail-address)
(setopt epg-pinentry-mode 'loopback)
(setopt epg-gpg-home-directory (getenv "GNUPGHOME"))

(use-package pinentry
  :if (and EXTERNAL-PACKAGES? (not IS-INSIDE-EMACS))
  :custom (pinentry-popup-prompt-window nil)
  :functions pinentry-start
  :config (pinentry-start))

;;; auth Section Ends

(use-package erc
  :if nil
  :custom
  (erc-nick "morgan")
  (erc-user-full-name "Morgan")
  (erc-server "irc.libera.chat")
  (erc-port 6667)
  (erc-anonymous-login t)
  (erc-prompt-for-nickserv-password nil)
  (erc-log-channels-directory (create-directory "erc-logs" user-emacs-directory))
  (erc-save-buffer-on-part t)
  (erc-header-line-format nil)
  (erc-autojoin-timing 'ident)
  (erc-kill-buffer-on-part t)
  :functions erc-services-mode erc-update-modules
  :config
  (add-to-list 'erc-modules 'keep-place)
  (add-to-list 'erc-modules 'log)
  (add-to-list 'erc-modules 'notifications)
  (add-to-list 'erc-modules 'spelling)
  (erc-services-mode 1)
  (erc-update-modules))

(use-package ispell
  :custom
  (ispell-format-word-function #'identity)
  :config
  (add-to-list 'ispell-skip-region-alist (list "ispell-skip-region-start"
                                               "ispell-skip-region-end")))

(use-package flyspell
  :if (executable-find "aspell")
  :bind ("M-$" . ispell-word)
  :hook ((prog-mode . flyspell-prog-mode)
         (text-mode . flyspell-mode))
  :custom
  (flyspell-mode-line-string "")
  (flyspell-use-meta-tab nil)
  (flyspell-check-changes t)
  (flyspell-delay-use-timer t))


;; Backups and auto-saves and deleting

(add-hook 'before-save-hook #'backup-buffer)

(setopt backup-directory-alist
        `((".*" . ,(create-directory "backups" user-emacs-directory))))
(setopt auto-save-file-name-transforms
        `((".*" ,(expand-file-name "auto-save-list/" user-emacs-directory) t)))
(setopt delete-auto-save-files nil)
(setopt trash-directory (create-directory "trash" user-emacs-directory))
(setopt make-backup-files t)
(setopt backup-by-copying t)
(setopt version-control t)
(setopt vc-make-backup-files t)
(setopt delete-old-versions -1)
(setopt delete-by-moving-to-trash t)

(use-package comint
  :autoload comint-osc-process-output ansi-osc-apply-on-region
  :custom
  (comint-pager "cat")
  (comint-terminfo-terminal "dumb-emacs-ansi")
  :config
  (add-hook 'comint-output-filter-functions #'comint-osc-process-output))

(use-package eshell
  :bind
  (("s-<return>" . eshell)
   ("s-RET"      . eshell))
  :hook
  ;; Save command history when commands are entered
  (eshell-pre-command . eshell-save-some-history)
  :custom
  (eshell-banner-message "")
  (eshell-history-size nil) ;; Pull history size from environment variables
  ;; FIXME: doesn't error when set to nil and HISTFILE isn't set
  (eshell-history-file-name nil) ;; Pull history file from environment variables
  (eshell-history-append t)
  (eshell-hist-ignoredups t)
  (eshell-cp-overwrite-files nil)
  (eshell-mv-overwrite-files nil)
  (eshell-destroy-buffer-when-process-dies t)
  (eshell-lexical-binding t)
  :config
  (add-to-list 'eshell-modules-list 'eshell-tramp))

(use-package esh-mode
  :autoload eshell-handle-ansi-osc
  :config
  (defun eshell-handle-ansi-osc ()
    (ansi-osc-apply-on-region eshell-last-output-start
                              eshell-last-output-end))
  (add-hook 'eshell-output-filter-functions #'eshell-handle-ansi-osc))

(use-package esh-var
  :config
  (add-to-list 'eshell-variable-aliases-list '("TERM" comint-terminfo-terminal t)))

(use-package eshell-syntax-highlighting
  :if EXTERNAL-PACKAGES?
  :hook eshell-mode)

(use-package em-term
  :config
  (add-to-list 'eshell-visual-commands "pulsemixer")
  (add-to-list 'eshell-visual-commands "alsamixer")
  (add-to-list 'eshell-visual-commands "weechat")
  (add-to-list 'eshell-visual-commands "pw-top"))


;; FIXME (orgmode): fix upstream
;; When `comint-terminfo-terminal' is customized, then the output gets mangled.
;; example:
;; #+begin_src sh :session build :async yes
;; ls /etc/hosts
;; #+end_src

;; #+RESULTS:
;; : ^[[?2004h ^[[?2004l
;; : /etc/hosts
;; : ^[[?2004h ^[[?2004l
(with-eval-after-load "ob-shell"
  (add-function :around (symbol-function 'org-babel-sh-initiate-session)
                (lambda (fun &rest args)
                  (let ((comint-terminfo-terminal "dumb"))
                    (apply fun args)))))

(use-package dired
  :commands dired-goto-file
  :bind
  (:map dired-mode-map
        ("C-c e a" . emms-add-dired)
        ("C-c e p" . emms-play-dired))
  :hook
  ((dired-mode . turn-on-gnus-dired-mode)
   (dired-mode . dired-hide-details-mode)
   (dired-mode . hl-line-mode))
  :custom
  (dired-dwim-target t)
  (dired-recursive-copies 'always)
  (dired-recursive-deletes 'always)
  (dired-listing-switches
   "-l --all --group-directories-first --si --sort=version")
  (dired-filename-display-length 'window)
  (dired-hide-details-hide-symlink-targets nil)
  (dired-create-destination-dirs 'ask)
  (wdired-allow-to-change-permissions t))

(autoload 'image-dired-original-file-name "image-dired-util")
(autoload 'image-dired-associated-dired-buffer "image-dired-util")
(use-package image-dired
  :functions dired-do-rename image-dired-rename-file
  :defines ido-use-filename-at-point
  :config
  (defun image-dired-rename-file ()
    (interactive nil image-dired-thumbnail-mode image-dired-image-mode)
    (image-dired--do-mark-command nil nil
      (let ((dired-dwim-target nil)
            (ido-use-filename-at-point nil))
        (dired-do-rename))))
  (keymap-set image-dired-thumbnail-mode-map "R" #'image-dired-rename-file))

(setopt tramp-default-method "ssh")
(setopt remote-file-name-inhibit-cache nil)
(setopt tramp-use-ssh-controlmaster-options nil) ;; Use system settings
(setopt vc-ignore-dir-regexp
        (format "%s\\|%s"
                vc-ignore-dir-regexp
                tramp-file-name-regexp))

(use-package tramp
  :defines tramp-remote-path
  :config
  ;; guix system bin
  (add-to-list 'tramp-remote-path "/run/current-system/profile/bin")
  (add-to-list 'tramp-remote-path "/run/current-system/profile/sbin")
  (add-to-list 'tramp-remote-path "/run/privileged/bin"))

(setopt time-stamp-format "%Y-%02m-%02d %3a %02H:%02M")
(add-hook 'before-save-hook 'time-stamp)

;; doesn't let me jump to errors :/
;; (add-hook 'ledger-report-mode-hook 'compilation-minor-mode)
(use-package ledger-mode
  :if EXTERNAL-PACKAGES?
  :mode "\\.ledger\\'"
  :custom
  (ledger-default-date-format ledger-iso-date-format))

(use-package ledger-flymake
  :if EXTERNAL-PACKAGES?
  :hook (ledger-mode . ledger-flymake-enable)
  :custom (ledger-binary-path "ledger"))

(use-package autoinsert
  :custom
  (auto-insert-query nil)
  (auto-insert t)
  :config
  (mapc
   (lambda (x) (push x auto-insert-alist))
   '((("\\.sh\\'" . "Shell Script")
      nil
      "#!/bin/sh\n"
      comment-start "Time-stamp: <>\n"
      '(copyright) "\n")
     (("\\.org\\'" . "Org mode file")
      nil
      "#+title: " (file-name-base buffer-file-name) "\n"
      "Time-stamp: <>\n")
     (("\\.scm\\'" . "Guile Script")
      nil
      "#!/usr/bin/env sh\n"
      "# -*- mode: scheme; -*-\n"
      "exec guile -s \"$0\" \"$@\"\n"
      "!#")))
  (auto-insert-mode 1))

(setopt copyright-names-regexp "Morgan Smith")
(setenv "ORGANIZATION" "Morgan Smith")

(keymap-global-set "C-c o" #'dictionary-lookup-definition)
(setopt dictionary-server "localhost")
(setopt dictionary-use-single-buffer t)

;; Use C-x r j to jump to a register
(mapc
 (lambda (args)
   (set-register (car args) (cons 'file (cdr args))))
 (list
  (cons ?c (locate-user-emacs-file "init.el"))
  (cons ?d (xdg-user-dir "DOWNLOAD"))
  (cons ?i (expand-file-name "inbox.org" org-directory))
  (cons ?j (expand-file-name "wiki/journal.org" org-directory))
  (cons ?w (expand-file-name "wiki/orgmode.org" org-directory))
  (cons ?m (expand-file-name "money/money.ledger" org-directory))
  (cons ?o (expand-file-name "wiki/contributions.org" org-directory))
  (cons ?p (expand-file-name "wiki/possessions.org" org-directory))
  (cons ?r (expand-file-name "wiki/routines.org" org-directory))
  (cons ?t (expand-file-name "agenda/todo.org" org-directory))))

(setopt register-use-preview nil)

(use-package doc-view
  :bind
  (:map doc-view-mode-map
        ("r" . image-rotate)
        ("<remap> <fit-window-to-buffer>" . doc-view-fit-window-to-page))
  :config
  (defun doc-view-toggle-use-svg ()
    "Sometimes SVG doesn't work."
    (interactive nil doc-view-mode)
    (setq doc-view-mupdf-use-svg (not doc-view-mupdf-use-svg)))

  (defun doc-view-invert-face ()
    "Applying dark theme to SVGs often hides stuff and looks wrong."
    (interactive nil doc-view-mode)
    (let* ((default-foreground (face-attribute 'default :foreground))
           (default-background (face-attribute 'default :background))
           (invert? (eq default-foreground (face-attribute 'doc-view-svg-face :foreground)))
           (new-foreground (if invert? default-background default-foreground))
           (new-background (if invert? default-foreground default-background)))
      (set-face-foreground 'doc-view-svg-face new-foreground)
      (set-face-background 'doc-view-svg-face new-background))
    (revert-buffer-quick)))

(setopt image-use-external-converter t)

(setopt ibuffer-expert t)
(setopt ibuffer-saved-filter-groups
        `(("default"
           ("erc" (mode . erc-mode))
           ("emacs" (or
                     (name . "*scratch*")
                     (name . "*Warnings*")
                     (name . "*Flymake log*")
                     (mode . pinentry-prompt-mode)
                     (mode . debugger-mode)
                     (mode . messages-buffer-mode)
                     (mode . completion-list-mode)
                     (mode . native-comp-limple-mode)))
           ("gnus/debbugs" (or
                            (mode . message-mode)
                            (mode . bbdb-mode)
                            (mode . mail-mode)
                            (mode . gnus-group-mode)
                            (mode . gnus-summary-mode)
                            (mode . gnus-article-mode)
                            (mode . gnus-sticky-article-mode)
                            (name . "^\\.bbdb$")
                            (name . "^\\.newsrc-dribble")
                            (mode . debbugs-gnu-mode)

                            (mode . forgejo-issue-list-mode)
                            (mode . forgejo-issue-view-mode)
                            (mode . forgejo-notification-list-mode)
                            (mode . forgejo-pull-list-mode)
                            (mode . forgejo-pull-view-mode)
                            (mode . forgejo-repo-search-mode)
                            (mode . forgejo-watch-list-mode)))
           ("compilations"
            (mode . compilation-mode))
           ("repl things" (or
                      (name . "*guile-server*")
                      (mode . arei-connection-mode)
                      (mode . geiser-repl-mode)
                      (mode . geiser-messages-mode)
                      (mode . geiser-debug-mode)
                      (mode . inferior-emacs-lisp-mode)))
           ("lisp" (or
                    (mode . emacs-lisp-mode)
                    (mode . scheme-mode)
                    (mode . lisp-mode)))
           ("internet" (or
                        (mode . eww-mode)
                        (mode . eww-history-mode)
                        (mode . eww-bookmark-mode)))
           ("agenda" (or
                      ,@(mapcar (lambda (file) `(filename . ,file)) org-agenda-files)
                      (mode . diary-mode)
                      (mode . org-agenda-mode)))
           ("dired" (mode . dired-mode))
           ("commands" (or
                        (name . ,shell-command-buffer-name-async)
                        (name . ,shell-command-buffer-name)
                        (mode . shell-mode)
                        (name . "*Async-native-compile-log*")))
           ("DocView" (mode . doc-view-mode))
           ("GDB" (or
                   (mode . gud-mode)
                   (mode . gdb-locals-mode)
                   (mode . gdb-inferior-io-mode)
                   (mode . gdb-threads-mode)
                   (mode . gdb-memory-mode)
                   (mode . gdb-disassembly-mode)
                   (mode . gdb-breakpoints-mode)
                   (mode . gdb-frames-mode)
                   (mode . gdb-registers-mode)))
           ("help" (or
                    (mode . help-mode)
                    (mode . Info-mode))))))

(use-package ibuffer
  :functions ibuffer-switch-to-saved-filter-groups
  :config
  (add-hook 'ibuffer-mode-hook
            (lambda ()
              (ibuffer-switch-to-saved-filter-groups "default"))))


(keymap-global-unset "C-z")
(keymap-global-unset "C-x C-z")

(global-auto-composition-mode -1)

(setopt repeat-exit-timeout 5)
(with-eval-after-load "em-prompt"
  ;; I want to use C-n and C-p for next and previous line
  (setq eshell-prompt-repeat-map nil))

(repeat-mode 1)

(use-package isearch
  :bind
  (:repeat-map
   isearch-repeat-map
   ("s" . isearch-repeat-forward)
   ("r" . isearch-repeat-backward))
  :custom
  (isearch-allow-motion t))

;;; EMMS
(autoload 'emms-volume-pulse-change "emms-volume-pulse")
(autoload 'emms-player-simple-regexp "emms-player-simple")
(autoload 'emms-add-playlist "emms-source-playlist")
(defvar emms-info-functions)
(use-package emms
  :if EXTERNAL-PACKAGES?
  :commands emms-stop emms-playlist-current-clear emms-shuffle emms-start
  :autoload emms-track-type emms-track-set emms-track-name
  :bind
  (("C-c p"     . emms-playlist-mode-go)
   ("s-p"       . emms-pause)
   ("s-<right>" . emms-next)
   ("s-<left>"  . emms-previous)
   ("s-<up>"    . emms-volume-raise)
   ("s-<down>"  . emms-volume-lower)))

(use-package emms-setup
  :after emms
  :autoload emms-all
  ;; dumb autoload to avoid warnings
  emms-info-file-name-base
  :config
  (emms-all)

  (setopt emms-playing-time-display-mode nil)
  (setopt emms-player-list '(;; emms-player-mpd
                             emms-player-mpv))
  (setopt emms-player-mpd-music-directory (xdg-user-dir "MUSIC"))

  (defun emms-info-file-name-base (track)
    "The TRACK file base name."
    (when (eq 'file (emms-track-type track))
      (emms-track-set track 'info-title
                      (file-name-base (emms-track-name track)))))
  (setopt emms-info-functions nil)
  (push #'emms-info-file-name-base emms-info-functions)

  ;; (setopt emms-repeat-playlist t)

  ;; FIXME: add normal mixer support to emms-volume-amixer-change.  Currently it
  ;; only supports simple mixers
  (setopt emms-volume-change-function #'emms-volume-pulse-change)

  (setopt emms-volume-change-amount 5)
  (setopt emms-mode-line-format " %s")

  ;; FIXME: auto get decoders from server
  ;; (emms-player-mpd-send "decoders" nil (lambda (_ string) (print string)))
  (setopt emms-player-mpd-supported-regexp
          (emms-player-simple-regexp
           "m3u" "ogg" "flac" "mp3" "wav" "mod" "au" "aiff"
           "opus" "m4a" "webm")))

(defun music-setup ()
  "Setup my music."
  (interactive)
  (emms-stop)
  (emms-playlist-current-clear)
  (emms-add-playlist (expand-file-name "playlist.pls" (xdg-user-dir "MUSIC")))
  (emms-shuffle)
  (emms-start))

(use-package abbrev
  :delight)

(when (and (display-graphic-p) (featurep 'pgtk))
  ;; Wayland pgtk stuff
  (setopt pgtk-wait-for-event-timeout nil)
  (defun fix-input () "." (pgtk-use-im-context nil))
  (add-hook 'emacs-startup-hook 'fix-input))

(defun occur-non-ascii ()
  "Find any non-ascii characters in the current buffer."
  (interactive)
  (occur "[^[:ascii:]]"))

(autoload 'url-cookie-delete-cookies "url-cookie")
(autoload 'url-gc-dead-buffers "url")
(autoload 'org-persist-gc "org-persist")
(autoload 'diff--cache-clean "diff-mode")
(autoload 'profiler-reset "profiler")
(autoload 'tramp-cleanup-all-connections "tramp-cmds")

(defun cleanup-idle (&rest _ignore)
  "Run various cleanup functions.
This function is intended to be run on an idle timer so nothing here
should affect the user."
  (fix-compilation-in-progress)
  (garbage-collect))

(run-with-idle-timer 15 t #'cleanup-idle)

(defun cleanup (&rest _ignore)
  "Cleanup stuff."
  (interactive)
  (cleanup-idle)
  (setq debug-on-error nil)
  (setq debug-on-quit nil)
  (cancel-debug-on-entry)
  (cancel-debug-on-variable-change)

  (save-some-buffers (not (called-interactively-p 'any)))
  (when (fboundp 'eglot-shutdown-all)
    (eglot-shutdown-all))
  (mapc #'kill-buffer (match-buffers "^\\*disk-usage"))
  (mapc #'kill-buffer (match-buffers "^ \\*org-src-fontification:"))
  (mapc
   (lambda (buffer)
     (ignore-errors
       (kill-buffer buffer)))
   '("*Async-native-compile-log*"
     "*Backtrace*"
     "*Completions*"
     "*Dictionary*"
     "*Flymake log*"
     "*Messages*"
     "*Multiple Choice Help*"
     "*Native-compile-Log*"
     "*gcc-flymake*"
     "*Org Clock*"
     "*Bugs*" ;; debbugs
     ;; FIXME: why does `log-edit-kill-buffer' hide this buffer instead of
     ;; killing it?
     "*log-edit-files*"
     "*vc*"))
  ;; De-duplicate HISTFILE
  (with-current-buffer (find-file-noselect (getenv "HISTFILE"))
    (delete-trailing-whitespace (point-min) (point-max))
    (delete-duplicate-lines (point-min) (point-max))
    (save-buffer)
    (kill-current-buffer))
  ;; FIXME: tell upstream to expose function
  ;; FIXME: this is causing many timers
  (when (timerp diff--cache-clean-timer)
    (cancel-timer diff--cache-clean-timer))
  (diff--cache-clean)
  (profiler-reset)
  (native-compile-prune-cache)
  (url-cookie-delete-cookies)
  (url-gc-dead-buffers)
  (tramp-cleanup-all-connections)
  (org-persist-gc)
  (garbage-collect))

(add-hook 'kill-emacs-hook #'cleanup)

(declare-function dbus-register-signal "dbus")
(defun register-cleanup ()
  "Run cleanup function on lock, sleep, and shutdown."
  (require 'system-sleep)
  (add-hook 'system-sleep-event-functions
            (lambda (sleep-event)
              (when (eq 'pre-sleep (sleep-event-state sleep-event))
                (cleanup))))
  (when (featurep 'dbusbind)
    (dbus-register-signal :system
                          "org.freedesktop.login1"
                          nil
                          "org.freedesktop.login1.Session"
                          "Lock"
                          #'cleanup
                          :path-namespace "/org/freedesktop/login1/session")))
(add-hook 'emacs-startup-hook #'register-cleanup)

(defvar block-sleep-token nil)
(defvar block-sleep-modeline-string
  ;; FIXME: doesn't show text properties for some reason
  (propertize "(si) " 'help-echo "Sleep Inhibit"))
(defun block-sleep (sleep-token-var message &optional modeline-var)
  "Block system from going to sleep.
SLEEP-TOKEN-VAR MESSAGE MODELINE-VAR."
  (interactive '(block-sleep-token "Emacs block sleep" block-sleep-modeline-string))
  (unless (symbol-value sleep-token-var)
    (when modeline-var
      (add-to-list 'global-mode-string modeline-var t #'eq))
    (set sleep-token-var (system-sleep-block-sleep message t))))

(defun unblock-sleep (sleep-token-var &optional modeline-var)
  "Unblock system from going to sleep.
SLEEP-TOKEN-VAR MODELINE-VAR."
  (interactive '(block-sleep-token block-sleep-modeline-string))
  (when (and (symbol-value sleep-token-var) (system-sleep-unblock-sleep (symbol-value sleep-token-var)))
    (setq global-mode-string (delq modeline-var global-mode-string))
    (set sleep-token-var nil)))

(use-package viper
  :if nil
  :custom
  (viper-expert-level 5) ;; viper-max-expert-level == 5
  (viper-inhibit-startup-message t)
  (viper-want-ctl-h-help t)
  (viper-ex-style-editing nil)
  (viper-no-multiple-ESC nil)
  (viper-syntax-preference 'emacs)
  (viper-vi-style-in-minibuffer nil)
  :init
  (copy-face 'default 'viper-minibuffer-vi)
  (copy-face 'default 'viper-minibuffer-insert)
  (copy-face 'default 'viper-minibuffer-emacs))

(use-package osm
  :if EXTERNAL-PACKAGES?
  :custom
  (osm-copyright nil)
  :bind
  (:map osm-mode-map
        (("<remap> <next-line>"     . osm-down)
         ("<remap> <previous-line>" . osm-up)
         ("<remap> <forward-char>"  . osm-right)
         ("<remap> <backward-char>" . osm-left)
         ("=" . osm-zoom-in)))
  :config
  (add-to-list 'osm-server-list
               '(arcgisonline :name "arcgisonline" :description "satellite map" :url
                              "https://services.arcgisonline.com/ArcGis/rest/services/World_Imagery/MapServer/tile/%z/%y/%x.jpeg"
                              :group "Satallite" :copyright ("idk")
                              :min-zoom 0 :max-zoom 23  :subdomains ("nope"))))

;; https://github.com/minad/osm/discussions/39
(autoload 'org-element-map "org-element")
(autoload 'org-element-parse-buffer "org-element")
(autoload 'osm--bookmark-record "osm")
(autoload 'osm--bookmark-name "osm")
(defun osm-override-bookmarks ()
  "Override bookmarks with links in current org buffer."
  (when (eq (with-current-buffer (window-buffer) major-mode) 'org-mode)
    (make-local-variable 'bookmark-alist)
    (setq bookmark-alist '())
    (let ((bookmark-save-flag nil))
      (org-element-map (with-current-buffer (window-buffer) (org-element-parse-buffer))
          '(link)
        (lambda (elem)
          (let ((url (org-element-property :path elem)))
            (if (and (string-equal "geo" (org-element-property :type elem))
                     ;; string-match bit copied from osm.el
                     (string-match
                      "\\`\\([0-9.-]+\\),\\([0-9.-]+\\)\\(?:,[0-9.-]+\\)?\\(;.+\\'\\|\\'\\)" url))
                (let* ((lat (string-to-number (match-string 1 url)))
                       (lon (string-to-number (match-string 2 url)))
                       (args (url-parse-args (match-string 3 url) ""))
                       (osm--zoom (cdr (assoc "z" args)))
                       ;; (server (cdr (assoc "s" args)))
                       (name (car (org-element-contents elem)))
                       (bookmark-make-record-function
                        (lambda () (osm--bookmark-record name lat lon name))))
                  (bookmark-set
                   (osm--bookmark-name lat lon name))))))))))

(add-hook 'osm-mode-hook 'osm-override-bookmarks)

(provide 'init.el)
;;; init.el ends here

;; Local Variables:
;; eval: (add-hook 'before-save-hook 'delete-trailing-whitespace nil t)
;; End:
