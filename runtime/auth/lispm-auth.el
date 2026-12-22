;;; lispm-auth.el --- LispM's secrets, encrypted and opened with a password  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-auth
;; Version: 0.2.12
;; Package-Requires: ((emacs "30.1"))
;; Keywords: tools, data
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; LispM Auth is where LispM keeps the API keys its backends ask with.
;; The keys are encrypted at rest by the Common Lisp authenticated-crypto
;; service, in a store opened by a password once a session.  A key is
;; never written in plaintext: each secret is authenticated independently
;; and written in one step.  No external encryption tool is needed.
;;
;; The password does not encrypt the secrets.  It unwraps one random data
;; key, kept wrapped in a file of its own, and that key alone is what
;; memory holds while the store is open: each secret is decrypted with
;; it when it is asked for, and only then.  Changing the password rewraps
;; the data key and writes no secret again.  The store locks when it is
;; not used for `lispm-auth-auto-lock' minutes.
;;
;; LispM itself keeps no store: its core says how a backend names a
;; secret, `:key (secret . ID)', and calls the functions here through
;; the hooks it documents, `lispm-secret-get-functions',
;; `lispm-secret-exists-functions' and the others beside it.  Loading
;; this file adds them.
;;
;;   (lispm-secret-get ID &optional NO-PROMPT)   a key, or nil
;;   (lispm-secret-exists-p ID)                  whether a key exists, without decrypting
;;   (lispm-secret-set ID SECRET)                keep a key
;;   (lispm-secret-delete ID)                    forget a key
;;   (lispm-secret-available-p)                  whether this store is here
;;
;; NO-PROMPT non-nil is how a window showing how a backend stands reads
;; a key: the store answers nil while locked, and asks for nothing,
;; touching none of the encrypted data.
;;
;; The password is asked for at startup, and only for an application
;; about to start that declares it uses secrets:
;;
;;   (lispm-auth-app-requires-password-p 'lispm)   => t, always
;;   (lispm-auth-app-requires-password-p 'desktop) => t, unless revoked
;;   (lispm-auth-set-app-requires-password 'desktop nil)
;;
;; `lispm' always declares: LispM's editor uses keys, and a request to
;; say otherwise is refused.  `desktop' declares until Control Panels
;; says otherwise.  Any other application declares nothing until it is
;; told to.  An application that declares nothing never has the store
;; opened on its behalf; the declarations themselves are not secrets,
;; and are kept unencrypted in `lispm-auth-apps-file' so that a start
;; can read them before asking anything.
;;
;; `lispm-auth-start-apps' is how an application starts: given the
;; symbols of the applications about to start, it asks for the
;; password once when at least one of them declares, and does nothing
;; at all when none does.  The first successful opening also moves any
;; key kept as a literal string in `lispm-backends' into the store,
;; leaving `:key (secret . ID)' in its place and saving the backends so
;; that the plaintext leaves the Customize file.  Keys in environment
;; variables, auth-source entries and characters' own endpoints are
;; left alone.
;;
;; Control Panels shows where the store stands, and changes its
;; password:
;;
;;   (lispm-auth-store-exists-p)          whether a password is set
;;   (lispm-auth-locked-p)                whether the store is locked now
;;   (lispm-auth-change-password NEW)     change it for the store it opens
;;   (lispm-auth-lock)                    lock it now, forgetting the key
;;   (lispm-auth-reset-store)             delete the store after two confirmations
;;
;; `lispm-auth-auto-lock' is how many minutes an open store may go unused
;; before it locks itself: 5, 15, 30, 60, 240 or 1440, or nil for never.
;; `lispm-auth-auto-lock-user-idle' defers that automatic lock while you
;; are actively typing in an interactive Emacs session.
;;
;; A password that is forgotten cannot be recovered: `lispm-auth-reset-store'
;; (or `C-r' on the unlock page) deletes the encrypted secrets after double
;; confirmation so a new password and fresh keys may be entered.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'url)

(declare-function lispm-backend-secret-id "lispm-settings" (name))
(declare-function lispm-settings-set "lispm-settings" (variable value &optional save))
(declare-function lispm-ui-palette-update "lispm-ui-palette" ())
(declare-function lispm-ui-grey "lispm-ui-palette" (palette level))
(declare-function lispm-ui-svg-fill "lispm-ui-draw" (svg x y width height color))
(declare-function lispm-ui-svg-row "lispm-ui-draw" (svg from to y color))
(declare-function lispm-ui-svg-column "lispm-ui-draw" (svg x from to color))
(declare-function lispm-ui-svg-embed "lispm-ui-draw" (svg child x y width height))
(declare-function lispm-ui-svg-content "lispm-ui-draw" (svg content x y height color &optional default-face))
(declare-function lispm-ui-svg-push-button "lispm-ui-controls" (svg x y palette label width &rest args))
(declare-function lispm-ui-push-button-width "lispm-ui-controls" (label))
(declare-function lispm-ui-title-layout "lispm-ui-window" (width title-width &optional controls margins))
(declare-function lispm-ui-draw-title-part "lispm-ui-window" (palette width &rest args))
(declare-function lispm-ui-text-width "lispm-ui-text" (string &optional face))
(declare-function lispm-ui-alert--wrap "lispm-ui-alert" (text width &optional face))
(declare-function lispm-ui-popup-set-size "lispm-ui-popup" (frame width height))
(declare-function lispm-ui-icon-file "lispm-ui-icons" (name))
(declare-function lispm-desktop-apps-screen "lispm-desktop-apps" (&optional frame))
(declare-function lispm-desktop-apps-hidden-p "lispm-desktop-apps" (&optional screen))
(declare-function lispm-desktop-started-as-terminal-p "lispm-desktop-start-as" ())
(declare-function lispm-terminal-p "lispm-terminal" (&optional frame))
(declare-function lispm-desktop-coherence--minibuffer "lispm-desktop-coherence" (screen))
(declare-function lispm-desktop-platinum-scroll-sync "lispm-desktop-platinum-scroll" ())
(defvar lispm-ui-current-palette)
(defvar lispm-ui-title-bar-height)
(defvar lispm-ui-button-height)
(defvar evil-emacs-state-cursor)
(defvar evil-normal-state-cursor)
(defvar evil-insert-state-cursor)
(defvar evil-motion-state-cursor)

;; LispM's own, in lispm-core.el; LispM Auth adds nothing to it, and must
;; work when LispM is not loaded.
(defvar lispm-backends)

;; Emacs', made special here so that binding it nil keeps a file's `#.'
;; forms from being evaluated when it is read.
(defvar read-eval)

(defgroup lispm-auth nil
  "LispM's secrets, encrypted and opened with a password."
  :group 'data
  :prefix "lispm-auth-")

;;;; Where things are

(defcustom lispm-auth-directory (locate-user-emacs-file "lispm-auth/")
  "Directory holding LispM Auth's store and its applications' declarations.
The store is encrypted; the declarations are not secrets.  Both are
kept private to you."
  :type 'directory
  :group 'lispm-auth)

(defcustom lispm-auth-password-attempts 3
  "How many times a wrong password may be given before LispM Auth gives up."
  :type 'integer
  :group 'lispm-auth)

(defcustom lispm-auth-auto-lock 30
  "Minutes an open store may go unused before it locks itself.
Each secret read, stored or deleted begins the time again.  When it runs
out the data key is forgotten, and the next use asks for the password
again; nil never locks the store by itself."
  :type '(choice (const :tag "5 minutes" 5)
                 (const :tag "15 minutes" 15)
                 (const :tag "30 minutes" 30)
                 (const :tag "1 hour" 60)
                 (const :tag "4 hours" 240)
                 (const :tag "24 hours" 1440)
                 (const :tag "Never" nil))
  :group 'lispm-auth)

(defcustom lispm-auth-auto-lock-user-idle 60
  "Seconds of Emacs user inactivity required before auto-locking.
When `lispm-auth-auto-lock' expires in an interactive Emacs session while
you are actively typing or using Emacs, locking is deferred until
`current-idle-time' reaches at least this many seconds.  0 or nil
disables user-idle deferral."
  :type '(choice (integer :tag "Seconds")
                 (const :tag "Immediate" nil))
  :group 'lispm-auth)

(defconst lispm-auth-always-required '(lispm)
  "Applications that always declare that they use secrets.
A request to say otherwise is refused, and nothing of it is kept.")

(defconst lispm-auth-required-by-default '(lispm desktop)
  "Applications that declare secret use until told otherwise.
`desktop' is one of them, and Control Panels may revoke it; `lispm' is
always required, see `lispm-auth-always-required'.")

(defvar lispm-auth-password-function #'lispm-auth--read-password
  "Function asking the user for the password.
It is called with a prompt and, non-nil, whether to ask for the
password twice, as `read-passwd' does; it returns the password, or nil
when the user gave none.  The default shows the password page, across
the monitor on a graphical display and across the frame on a terminal.
Tests replace it.")

(defvar lispm-auth--changing nil
  "Non-nil while the page is asking for a password that replaces
another.  The page then offers no way to change it again.")

(defvar lispm-auth-password-message nil
  "Why the password is asked for again, as the password page shows it.
LispM Auth sets it before a retry after a wrong password; on the first
asking it is nil.")

(defvar lispm-auth--starting-apps nil
  "The applications whose start is opening the store, while it does.
The password page names LispM after them; nil when the store is opened
by asking for a secret outside a start.")

(defcustom lispm-auth-page-background "#DDDDDD"
  "Background of the password page's window on a graphical display.
Platinum gray, as Mac OS 9's dialogs."
  :type 'color
  :group 'lispm-auth)

(defcustom lispm-auth-page-foreground "#000000"
  "Text color of the password page's window on a graphical display."
  :type 'color
  :group 'lispm-auth)

(defcustom lispm-auth-page-width 54
  "Width of the password page's content, in characters.
The rule under its title is eight characters narrower."
  :type 'integer
  :group 'lispm-auth)

(defcustom lispm-auth-page-logo nil
  "File of the logo the password page shows above its title.
nil means the LispM lambda that ships with LispM Auth, beside this file.
The logo is shown on a graphical display only."
  :type '(choice (const :tag "The one that ships with LispM Auth" nil)
                 file)
  :group 'lispm-auth)

(defcustom lispm-auth-page-logo-size 128
  "Width and height of the password page's logo, in pixels."
  :type 'integer
  :group 'lispm-auth)

(defcustom lispm-auth-page-field-width 30
  "Width of the password page's masked field, in characters."
  :type 'integer
  :group 'lispm-auth)

(defcustom lispm-auth-page-field-pixels 360
  "Width of the password page's field on a graphical display, in pixels."
  :type 'integer
  :group 'lispm-auth)

(defcustom lispm-auth-page-field-height 52
  "Height of the password page's field on a graphical display, in pixels."
  :type 'integer
  :group 'lispm-auth)

(defface lispm-auth-page-title
  '((t :family "Helvetica Neue" :weight bold :height 3.0 :foreground "#1B1B1B"))
  "Face of the password page's title."
  :group 'lispm-auth)

(defface lispm-auth-page-tagline
  '((t :family "Helvetica Neue" :slant italic :height 1.15
       :foreground "gray30"))
  "Face of the line under the password page's title."
  :group 'lispm-auth)

(defface lispm-auth-page-rule
  '((t :foreground "gray60" :height 0.9))
  "Face of the line under the password page's tagline."
  :group 'lispm-auth)

(defface lispm-auth-page-label
  '((t :family "Helvetica Neue" :height 1.1 :foreground "#303030"))
  "Face of the password page's prompt above its field."
  :group 'lispm-auth)

(defface lispm-auth-page-field
  '((((background dark)) :background "white" :foreground "black"
     :height 1.15 :box (:line-width 2 :color "gray25"))
    (((background light)) :background "white" :foreground "black"
     :height 1.15 :box (:line-width 2 :color "gray25"))
    (t :inverse-video t))
  "Face of the password page's masked password field."
  :group 'lispm-auth)

(defface lispm-auth-page-error
  '((t :foreground "red3" :weight bold))
  "Face of the password page's message about a wrong password."
  :group 'lispm-auth)

(defface lispm-auth-page-hint
  '((t :family "Helvetica Neue" :foreground "gray35" :slant italic
       :height 1.0))
  "Face of the password page's line saying what its keys do."
  :group 'lispm-auth)

(defface lispm-auth-page-footer
  '((t :family "Helvetica Neue" :foreground "gray45" :height 0.95))
  "Face of the password page's line of keys at its foot."
  :group 'lispm-auth)


(defun lispm-auth-native-directory ()
  "Return the directory holding LispM Auth's native encrypted store."
  (expand-file-name "native/" lispm-auth-directory))

(defun lispm-auth-key-file ()
  "Return the file the store's data key is wrapped in.
The key is 32 random bytes, encrypted with the password's key; the
secrets are encrypted with it, each in a file under
`lispm-auth--secrets-directory'."
  (expand-file-name "key" (lispm-auth-native-directory)))

(defun lispm-auth--secrets-directory ()
  "Return the directory the store keeps its secrets in, one file each."
  (expand-file-name "items/" (lispm-auth-native-directory)))

(defun lispm-auth-apps-file ()
  "Return the file LispM Auth keeps its applications' declarations in."
  (expand-file-name "apps.eld" lispm-auth-directory))

(defun lispm-auth--legacy-store-p ()
  "Return non-nil if an unsupported older store is present.
Even an incomplete store or dangling symlink must not be overwritten."
  (seq-some (lambda (name)
              (let ((file (expand-file-name name lispm-auth-directory)))
                (or (file-exists-p file) (file-symlink-p file))))
            '("key.gpg" "secrets.gpg" "secrets")))

(defun lispm-auth-store-exists-p ()
  "Return non-nil when a store, including an unsupported old one, exists.
Older stores count so that creating a new store cannot hide their secrets."
  (let ((native (directory-file-name (lispm-auth-native-directory))))
    (or (file-exists-p native) (file-symlink-p native)
        (lispm-auth--legacy-store-p))))

(define-error 'lispm-auth-error "LispM Auth error")
(define-error 'lispm-auth-wrong-password "Wrong password" 'lispm-auth-error)
(define-error 'lispm-auth-unavailable "LispM Auth service is not available" 'lispm-auth-error)

;;;; Reading what applications declare

(defvar lispm-auth--apps nil
  "The applications' declarations as read, an alist (APP . BOOLEAN).")

(defvar lispm-auth--apps-time nil
  "When `lispm-auth-apps-file' was last read, as a time value.")

(defun lispm-auth--app-symbol (app)
  "Return APP, an application, as a symbol."
  (cond ((symbolp app) app)
        ((stringp app) (intern app))
        (t (user-error "LispM Auth: %s is no application" app))))

(defun lispm-auth--read-apps (&optional force)
  "Return the applications' declarations, an alist (APP . BOOLEAN).
Read them again when FORCE is non-nil, or when the file changed since
they were read."
  (let* ((file (lispm-auth-apps-file))
         (time (and (file-exists-p file)
                    (file-attribute-modification-time (file-attributes file)))))
    (when (or force (null lispm-auth--apps) (not (time-equal-p time lispm-auth--apps-time)))
      (setq lispm-auth--apps
            (if (not (file-exists-p file))
                nil
              (condition-case err
                  (with-temp-buffer
                    (insert-file-contents file)
                    (goto-char (point-min))
                    (let* ((read-eval nil)
                           (form (read (current-buffer))))
                      (when (listp form)
                        (seq-filter (lambda (entry)
                                      (and (consp entry) (symbolp (car entry))
                                           (memq (cdr entry) '(nil t))))
                                    form))))
                (error
                 (message "LispM Auth: cannot read %s: %s"
                          file (error-message-string err))
                 nil)))
            lispm-auth--apps-time time))
    lispm-auth--apps))

(defun lispm-auth-app-requires-password-p (app)
  "Return non-nil when APP, an application, declares that it uses secrets.
APP is a symbol, such as `lispm' or `desktop'.  `lispm' always does;
`desktop' does unless Control Panels revoked it; any other application
does only when it was told to with
`lispm-auth-set-app-requires-password'."
  (let* ((app (lispm-auth--app-symbol app))
         (entry (assq app (lispm-auth--read-apps))))
    (cond ((memq app lispm-auth-always-required) t)
          (entry (and (cdr entry) t))
          (t (and (memq app lispm-auth-required-by-default) t)))))

(defun lispm-auth--write-apps (apps)
  "Write APPS, the applications' declarations, atomically."
  (let* ((directory (lispm-auth--ensure-directory))
         (file (lispm-auth-apps-file))
         (temporary (make-temp-file (expand-file-name ".apps-" directory))))
    (unwind-protect
        (progn
          (with-temp-file temporary
            (insert ";; LispM Auth: which applications declare that they use secrets.\n")
            (insert ";; `lispm' always does.  Change these in LispM's Control Panels.\n")
            (prin1 apps (current-buffer))
            (insert "\n"))
          (set-file-modes temporary #o600)
          (rename-file temporary file t)
          (setq lispm-auth--apps apps
                lispm-auth--apps-time
                (file-attribute-modification-time (file-attributes file)))
          apps)
      (when (file-exists-p temporary)
        (ignore-errors (delete-file temporary))))))

(defun lispm-auth-set-app-requires-password (app required)
  "Say whether APP, an application, uses secrets, and keep it for later.
APP is a symbol, such as `lispm' or `desktop'; REQUIRED non-nil means
that it declares secret use, nil that it does not.  `lispm' always
declares, so a request to say it does not is ignored.  Return the
declaration now in force."
  (let ((app (lispm-auth--app-symbol app))
        (required (and required t)))
    (cond
     ((memq app lispm-auth-always-required)
      (when (null required)
        (message "LispM always asks for the password: it cannot stop using secrets"))
      t)
     (t
      (let* ((apps (copy-sequence (lispm-auth--read-apps)))
             (cell (assq app apps)))
        (if cell
            (setcdr cell required)
          (push (cons app required) apps))
        (lispm-auth--write-apps apps)
        required)))))

;;;; The encrypted store

(defvar lispm-auth--data-key nil
  "The store's data key, 32 random bytes as hex, while it is open.
The secrets are encrypted with it, and it never lies in a file in
plaintext: the file that holds it holds it wrapped by the password's
key.  nil while the store is locked, and no secret is read then.")

(defvar lispm-auth--unlocked nil
  "Non-nil while the store is open this session.")

(defvar lispm-auth--last-use nil
  "When the store was last used, as a time value, while it is open.
`lispm-auth-auto-lock' counts from it.")

(defvar lispm-auth--lock-timer nil
  "The timer that locks the store when it is not used in time, or nil.")

(defvar lispm-auth--auto-lock-notify-timer nil
  "Pending idle-tick timer running `lispm-auth-auto-lock-hook', or nil.")

(defvar lispm-auth--migrated nil
  "Non-nil once backends' literal keys were moved into the store this session.")

(defvar lispm-auth-lock-hook nil
  "Normal hook run after `lispm-auth-lock' locks the store.")

(defvar lispm-auth-auto-lock-hook nil
  "Normal hook run after `lispm-auth--auto-lock' locks an expired store.")

(defvar lispm-auth-reset-hook nil
  "Normal hook run after `lispm-auth-reset-store' deletes the native store.")

(defvar lispm-auth-confirm-reset-function #'lispm-auth--confirm-reset
  "Function confirming that the user wants to reset LispM Auth's store.
Called with no arguments by `lispm-auth-reset-store' when its CONFIRM
argument is nil; returns non-nil only when the user confirmed deleting
all encrypted secrets in the store.  Tests or hosts may replace it.")

(defun lispm-auth--auto-lock-seconds ()
  "Return how long the store may stay unused, in seconds, or nil."
  (and lispm-auth-auto-lock (* 60 lispm-auth-auto-lock)))

(defun lispm-auth--user-idle-deferral-enabled-p ()
  "Return non-nil when interactive user-idle auto-lock deferral is active."
  (and (not noninteractive)
       (numberp lispm-auth-auto-lock-user-idle)
       (> lispm-auth-auto-lock-user-idle 0)))

(defun lispm-auth--user-idle-seconds ()
  "Return seconds since the last interactive user input event."
  (let ((idle (current-idle-time)))
    (if idle (float-time idle) 0.0)))

(defun lispm-auth--auto-lock-defer-seconds ()
  "Return seconds to defer auto-lock while the user is active, or nil."
  (when (lispm-auth--user-idle-deferral-enabled-p)
    (let ((remaining (- lispm-auth-auto-lock-user-idle
                        (lispm-auth--user-idle-seconds))))
      (and (> remaining 0) remaining))))

(defun lispm-auth--cancel-lock-timer ()
  "Stop the timer that would lock the store."
  (when (timerp lispm-auth--lock-timer)
    (cancel-timer lispm-auth--lock-timer))
  (setq lispm-auth--lock-timer nil))

(defun lispm-auth--cancel-auto-lock-notify-timer ()
  "Cancel any pending deferred auto-lock notification timer."
  (when (timerp lispm-auth--auto-lock-notify-timer)
    (cancel-timer lispm-auth--auto-lock-notify-timer))
  (setq lispm-auth--auto-lock-notify-timer nil))

(defun lispm-auth--notify-auto-lock ()
  "Notify auto-lock hooks on an event-loop turn if still locked."
  (setq lispm-auth--auto-lock-notify-timer nil)
  (when (lispm-auth-locked-p)
    (message "LispM Auth: the store is locked again")
    (run-hooks 'lispm-auth-auto-lock-hook)))

(defun lispm-auth--arm-lock-timer ()
  "Set the timer that locks the store when it is not used in time."
  (lispm-auth--cancel-lock-timer)
  (let ((seconds (lispm-auth--auto-lock-seconds)))
    (when (and seconds lispm-auth--unlocked)
      (setq lispm-auth--lock-timer
            (run-with-timer seconds nil #'lispm-auth--auto-lock)))))

(defun lispm-auth--expired-p ()
  "Return non-nil when the open store has gone unused for its time."
  (let ((seconds (lispm-auth--auto-lock-seconds)))
    (and seconds lispm-auth--last-use
         (>= (float-time (time-since lispm-auth--last-use)) seconds))))

(defun lispm-auth--auto-lock ()
  "Lock the store when `lispm-auth-auto-lock' has run out."
  (when lispm-auth--unlocked
    (cond
     ((not (lispm-auth--expired-p))
      (lispm-auth--reschedule-auto-lock))
     ((when-let* ((defer (lispm-auth--auto-lock-defer-seconds)))
        (lispm-auth--cancel-lock-timer)
        (setq lispm-auth--lock-timer
              (run-with-timer defer nil #'lispm-auth--auto-lock))
        t))
     (t
      (lispm-auth-lock)
      (message "LispM Auth: the store is locked again")
      (run-hooks 'lispm-auth-auto-lock-hook)))))

(defun lispm-auth--reschedule-auto-lock ()
  "Schedule the lock according to the time remaining since last use."
  (lispm-auth--cancel-lock-timer)
  (when-let* ((seconds (lispm-auth--auto-lock-seconds))
              (lispm-auth--unlocked)
              (lispm-auth--last-use))
    (let ((remaining (- seconds (float-time (time-since lispm-auth--last-use)))))
      (if (<= remaining 0)
          (if-let* ((defer (lispm-auth--auto-lock-defer-seconds)))
              (setq lispm-auth--lock-timer
                    (run-with-timer defer nil #'lispm-auth--auto-lock))
            (lispm-auth-lock)
            (run-hooks 'lispm-auth-auto-lock-hook))
        (setq lispm-auth--lock-timer
              (run-with-timer remaining nil #'lispm-auth--auto-lock))))))

(defun lispm-auth-set-auto-lock (minutes)
  "Set the idle lock time to MINUTES, or nil to disable it."
  (unless (or (null minutes) (and (numberp minutes) (> minutes 0)))
    (error "Auto-lock time must be positive or nil"))
  (setq lispm-auth-auto-lock minutes)
  (lispm-auth--reschedule-auto-lock))

(defun lispm-auth--touch ()
  "Note that the store was used, and begin its time again."
  (when lispm-auth--unlocked
    (lispm-auth--cancel-auto-lock-notify-timer)
    (setq lispm-auth--last-use (current-time))
    (lispm-auth--arm-lock-timer)))

(defun lispm-auth--lock-if-stale ()
  "Lock the store when its time ran out while Emacs was busy or asleep."
  (when (and lispm-auth--unlocked (lispm-auth--expired-p))
    (if-let* ((defer (lispm-auth--auto-lock-defer-seconds)))
        (unless (timerp lispm-auth--lock-timer)
          (setq lispm-auth--lock-timer
                (run-with-timer defer nil #'lispm-auth--auto-lock)))
      (lispm-auth-lock)
      ;; Defer hooks to a 0s timer so callers inside `redisplay_internal'
      ;; (such as mode-line evaluators) never launch a modal lock screen reentrantly.
      (unless (timerp lispm-auth--auto-lock-notify-timer)
        (setq lispm-auth--auto-lock-notify-timer
              (run-at-time 0 nil #'lispm-auth--notify-auto-lock))))))

(defun lispm-auth-locked-p ()
  "Return non-nil when the store is locked."
  (null lispm-auth--unlocked))

(defun lispm-auth-lock ()
  "Lock the store, forgetting its data key.
The store's files are not touched; the next use asks for the password."
  (interactive)
  (let ((was-unlocked lispm-auth--unlocked))
    (lispm-auth--cancel-lock-timer)
    (lispm-auth--cancel-auto-lock-notify-timer)
    (when (stringp lispm-auth--data-key)
      ;; A best effort: Lisp strings are not promised to be wiped.
      (ignore-errors (clear-string lispm-auth--data-key)))
    (setq lispm-auth--data-key nil
          lispm-auth--unlocked nil
          lispm-auth--last-use nil)
    (when was-unlocked
      (run-hooks 'lispm-auth-lock-hook))))

(defun lispm-auth--confirm-reset ()
  "Ask twice before permanently deleting LispM Auth's encrypted secrets.
Return non-nil only when the user answers `yes' and types `RESET'."
  (condition-case nil
      (let ((inhibit-message nil))
        (and (yes-or-no-p
              (concat (lispm-auth--tr
                       "Permanently delete all encrypted API keys and secrets in LispM Auth (conversations and files are untouched; keys must be entered again)?")
                      " "))
             (equal (read-string
                     (concat (lispm-auth--tr
                              "Type RESET to confirm deleting all LispM Auth secrets:")
                             " "))
                    "RESET")))
    (quit nil)))

(defun lispm-auth--delete-native-store ()
  "Remove LispM Auth's native store directory, if present."
  (let ((file-name-handler-alist nil)
        (entry (directory-file-name (lispm-auth-native-directory))))
    (cond ((or (file-symlink-p entry)
               (and (file-exists-p entry) (not (file-directory-p entry))))
           (delete-file entry))
          ((file-directory-p entry)
           (delete-directory entry t)))))

(defun lispm-auth-reset-store (&optional confirm)
  "Permanently delete LispM Auth's native store so a new password may be set.
Conversations, files and `lispm-auth-apps-file' are left untouched, while
all encrypted API keys and secrets in `lispm-auth-native-directory' are
erased and must be entered again.  Legacy OpenPGP stores are never touched.
When CONFIRM is nil (including interactively), ask twice via
`lispm-auth-confirm-reset-function'.  Run `lispm-auth-reset-hook' after
resetting, and return t when reset or nil when cancelled."
  (interactive)
  (when (lispm-auth--legacy-store-p)
    (signal 'lispm-auth-error
            '("Unsupported legacy OpenPGP store; automatic migration is not supported. Existing files were left unchanged")))
  (if (not (or confirm (funcall lispm-auth-confirm-reset-function)))
      (progn
        (message "%s" (lispm-auth--tr "LispM Auth: store reset cancelled."))
        nil)
    (lispm-auth-lock)
    (lispm-auth--delete-native-store)
    (run-hooks 'lispm-auth-reset-hook)
    (message "%s" (lispm-auth--tr "LispM Auth: the secret store has been reset."))
    t))

(add-hook 'suspend-resume-hook #'lispm-auth--lock-if-stale)

(defun lispm-auth--ensure-directory ()
  "Create and return LispM Auth's directory, private to you."
  (let ((directory (file-name-as-directory (expand-file-name lispm-auth-directory))))
    (unless (file-directory-p directory)
      (make-directory directory t)
      (ignore-errors (set-file-modes directory #o700)))
    directory))

;;;; The password page

;; The page is the same across a monitor on a graphical display and across
;; a terminal frame: a title, the prompt, a masked field, a message when the
;; password must be given again, and the keys that answer it.  The pages
;; that set a password are drawn as a window, as the setup assistant's are,
;; by the desktop's drawing; so is every page of an application opened on
;; its own.  The page that asks for the password a store already has at
;; LispM's own start fills the window instead, as the lock screen it is,
;; and so does every page elsewhere.

(defvar lispm-auth--page-event-function #'read-event
  "Function returning the next event on the password page.
Tests replace it.")

(defvar lispm-auth--page-show-function #'lispm-auth--page-show
  "Function showing the password page.  Tests replace it.")

(defvar lispm-auth--page-hide-function #'lispm-auth--page-hide
  "Function hiding the password page.  Tests replace it.")

(defvar lispm-auth-page-window-draw-function nil
  "Function drawing a password page as a window.
It is called with PAGE on a graphical display, instead of the built-in
drawing, for the pages that are windows: those that set a password, and
every page of an application opened on its own, see
`lispm-auth-page-windowed'.  The page that asks for the password a store
already has at LispM's own start fills the window instead.  The page is
drawn on the frame LispM started in, as the setup assistant's pages are;
the frame keeps the size and place it has.  PAGE's buffer is current and
empty, and its frame is shown; the function fills it and returns.  The
desktop sets this; nil draws every page the built-in way.")

(defvar lispm-auth-page-window-event-function nil
  "Translate a windowed password PAGE's mouse EVENT into an action.
Called with PAGE and EVENT for a primary-button click, when the desktop's
window drawing is in use.  Return `confirm', `cancel', or nil.  The
renderer is responsible for hit-testing the event in the page's window.")

(defvar lispm-auth-page-windowed nil
  "Non-nil when every password page is drawn as a window.
That is how an application opened on its own asks for the password, in a
window of LispM's own rather than across it.  The pages that set a
password are windows whether or not this is set; LispM's own start at the
password a store already has fills the window, the lock screen it is.")

(defvar lispm-auth-translate-function nil
  "Function translating user-facing messages on the password page, or nil.
Called with a message format string and optional `format' arguments, as
`lispm-desktop-tr' is.")

(defun lispm-auth--tr (message &rest args)
  "Translate MESSAGE with ARGS using `lispm-auth-translate-function'."
  (if lispm-auth-translate-function
      (apply lispm-auth-translate-function message args)
    (apply #'format message args)))


(define-derived-mode lispm-auth-page-mode special-mode "LispM Password"
  "Major mode of the page asking for LispM's password.
The page reads keys as events, see `lispm-auth--page-read'."
  (setq-local truncate-lines t
              mode-line-format nil
              ;; The desktop draws each window's title bar in its tab line;
              ;; a page drawn in that window draws its own, and the tab line
              ;; would take the window's whole body from the page's image.
              header-line-format nil
              tab-line-format nil
              left-fringe-width 0
              right-fringe-width 0
              left-margin-width 0
              right-margin-width 0
              fringe-indicator-alist nil
              auto-hscroll-mode nil
              hscroll-margin 0
              cursor-type nil
              ;; The desktop turns line numbers on in the buffers it shows;
              ;; they are no part of the page.
              display-line-numbers nil
              buffer-read-only t))

(defun lispm-auth--page-app-name ()
  "Return the name of the application the password is asked for."
  (let ((app (car lispm-auth--starting-apps)))
    (cond ((null app) "LispM")
          ((memq app '(lispm desktop)) "LispM")
          (t (capitalize (symbol-name app))))))

(defun lispm-auth--page-title (&optional page)
  "Return the title PAGE shows for itself.
A page asking for a new password says so; one asking for the password
the store has names LispM, or the application it is opening."
  (pcase (plist-get page :stage)
    ((or 'new 'again) (lispm-auth--tr "Set a Password"))
    (_ (lispm-auth--page-app-name))))

(defun lispm-auth--page-bullet ()
  "Return the character a typed password shows as."
  (if (and (display-graphic-p) (char-displayable-p ?•)) "•" "*"))

(defconst lispm-auth--package-directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory holding LispM Auth and its Common Lisp service.")

(defun lispm-auth--page-logo-file ()
  "Return the file of the password page's logo, or nil when there is none."
  (seq-find
   (lambda (file) (and (stringp file) (file-readable-p file)))
   (list lispm-auth-page-logo
         (when lispm-auth--package-directory
           (expand-file-name "images/lispm-lambda.png"
                             lispm-auth--package-directory))
         (when-let* ((library (locate-library "lispm-auth")))
           (expand-file-name "images/lispm-lambda.png"
                             (file-name-directory library)))
         (when load-file-name
           (expand-file-name "images/lispm-lambda.png"
                             (file-name-directory load-file-name)))
         (when (fboundp 'lispm-ui-icon-file)
           (ignore-errors (lispm-ui-icon-file 'lambda))))))

(defvar lispm-auth--page-logo-image nil
  "The logo image object the password page shows, once made.")
(defvar lispm-auth--page-logo-image-file nil
  "The file `lispm-auth--page-logo-image' was made from.")

(defun lispm-auth--page-logo-image ()
  "Return the password page's logo as an image, or nil when there is none."
  (let ((file (lispm-auth--page-logo-file)))
    (when file
      (unless (and lispm-auth--page-logo-image
                   (equal file lispm-auth--page-logo-image-file))
        (setq lispm-auth--page-logo-image
              (ignore-errors
                (create-image file 'png nil
                              :width lispm-auth-page-logo-size
                              :height lispm-auth-page-logo-size
                              :ascent 'center))
              lispm-auth--page-logo-image-file file))
      lispm-auth--page-logo-image)))

(defun lispm-auth--page-field (password)
  "Return PASSWORD as the terminal page's masked field.
A terminal draws no face box, so the field is brackets around
underscores, which every terminal shows."
  (let* ((bullet (lispm-auth--page-bullet))
         (width lispm-auth-page-field-width)
         (masked (mapconcat (lambda (_character) bullet) password "")))
    (concat (propertize "[" 'face 'lispm-auth-page-field)
            (propertize (concat masked
                                (make-string (max 1 (- width (length masked)))
                                             ?_))
                        'face 'lispm-auth-page-field)
            (propertize "]" 'face 'lispm-auth-page-field))))

(defun lispm-auth--page-placeholder (page)
  "Return the word PAGE's empty field shows, before a key is typed."
  (pcase (plist-get page :stage)
    ('current (lispm-auth--tr "Current password"))
    ('new (lispm-auth--tr "New password"))
    ('again (lispm-auth--tr "Enter it again"))
    (_ (lispm-auth--tr "LispM password"))))

(defun lispm-auth--page-field-image (page)
  "Return PAGE's field as an image: a white box with what is typed in it.
Drawing it as an image keeps it the size a field has, beside a logo
many times its height, in one line."
  (let* ((password (or (plist-get page :password) ""))
         (empty (string-empty-p password))
         (bullet (lispm-auth--page-bullet))
         (masked (mapconcat (lambda (_character) bullet) password ""))
         (masked (if (> (length masked) 26) (substring masked -26) masked))
         (shown (if empty (lispm-auth--page-placeholder page) masked))
         (width lispm-auth-page-field-pixels)
         (height lispm-auth-page-field-height)
         (svg (format (concat "<svg xmlns=\"http://www.w3.org/2000/svg\""
                              " width=\"%d\" height=\"%d\">"
                              "<rect x=\"0.5\" y=\"0.5\" width=\"%d\" height=\"%d\""
                              " rx=\"7\" fill=\"#FFFFFF\" stroke=\"#8A8A8A\"/>"
                              "<text x=\"20\" y=\"%d\""
                              " font-family=\"Helvetica Neue, Helvetica, Arial\""
                              " font-size=\"20\" letter-spacing=\"%d\""
                              " fill=\"%s\" font-style=\"%s\">%s</text></svg>")
                      width height (- width 1) (- height 1)
                      (+ (/ height 2) 7)
                      (if empty 0 3)
                      (if empty "#8A8A8A" "#111111")
                      (if empty "italic" "normal")
                      shown)))
    (create-image svg 'svg t :ascent 'center)))

(defun lispm-auth--page-divider-image ()
  "Return the upright rule between the page's logo and its field."
  (create-image (concat "<svg xmlns=\"http://www.w3.org/2000/svg\""
                        " width=\"2\" height=\"88\">"
                        "<rect width=\"2\" height=\"88\" rx=\"1\""
                        " fill=\"#A0A0A0\"/></svg>")
                'svg t :ascent 'center))

(defun lispm-auth--page-stretch-to (x)
  "Return a stretch space that puts the next character at X pixels."
  (propertize " " 'display
              (list 'space :align-to (list (round x)))))

(defun lispm-auth--page-text-width (page)
  "Return the width in pixels of the text area PAGE is drawn in."
  (let ((window (and (plist-get page :buffer)
                     (get-buffer-window (plist-get page :buffer) t))))
    (if window
        (window-body-width window t)
      (frame-pixel-width (plist-get page :frame)))))

(defun lispm-auth--page-row (page)
  "Return the line showing PAGE's logo, an upright rule, and its field.
The three are placed at absolute pixels, so that the logo can move to
the page's centre when PAGE's password is answered: `:slide' is how far
along that way it is, from 0 to 1."
  (let* ((window-width (lispm-auth--page-text-width page))
         (logo (lispm-auth--page-logo-image))
         (field (lispm-auth--page-field-image page))
         (divider (and logo (lispm-auth--page-divider-image)))
         (gap 24)
         (logo-width (if logo lispm-auth-page-logo-size 0))
         (divider-width (if logo 2 0))
         (field-width lispm-auth-page-field-pixels)
         (total (+ (if logo (+ logo-width gap divider-width gap) 0)
                   field-width))
         (left (max 0 (round (- window-width total) 2)))
         (divider-x (+ left logo-width (if logo gap 0)))
         (field-x (if logo (+ divider-x divider-width gap) left))
         (slide (plist-get page :slide))
         (centre-x (max 0 (round (- window-width logo-width) 2)))
         (logo-x (if (and slide logo)
                     (round (+ left (* slide (- centre-x left))))
                   left)))
    (propertize
     (concat
      (when logo
        (concat (lispm-auth--page-stretch-to logo-x)
                (propertize " " 'display logo 'lispm-auth-page-logo logo)))
      ;; The rule and the field are gone while the logo slides to the
      ;; page's centre: an absolute position cannot be given to them behind
      ;; a logo that has passed it, and they would drift across the page.
      (unless slide
        (concat (when divider
                  (concat (lispm-auth--page-stretch-to divider-x)
                          (propertize " " 'display divider)))
                (lispm-auth--page-stretch-to field-x)
                (propertize " " 'display field
                            'lispm-auth-page-field-image field))))
     'lispm-auth-page-row t)))

(defun lispm-auth--page-prompt (page)
  "Return the prompt PAGE asks its password with, without trailing blanks."
  (let ((prompt (string-trim-right
                 (if (eq (plist-get page :stage) 'again)
                     "Enter the new password again:"
                   (or (plist-get page :prompt) "LispM password:")))))
    (if (member prompt '("Enter the new password again:"
                         "LispM password:"
                         "New LispM password:"))
        (lispm-auth--tr prompt)
      prompt)))

(defun lispm-auth--page-answer (page)
  "Return the line under PAGE's field: its message, or what Return does."
  (if-let* ((message (plist-get page :message)))
      (propertize message 'face 'lispm-auth-page-error)
    (propertize (pcase (plist-get page :stage)
                  ('new (lispm-auth--tr "Choose a password for %s's secrets.  It is asked for at each start."
                                        (lispm-auth--page-app-name)))
                  ('again (lispm-auth--tr "It is asked for at each start."))
                  ('current (lispm-auth--tr "Return verifies the current password."))
                  (_ (lispm-auth--tr "Return opens the store.")))
                'face 'lispm-auth-page-hint)))

(defun lispm-auth--page-resettable-p (page)
  "Return non-nil when PAGE offers `C-r' to reset the store."
  (if (plist-member page :reset)
      (and (plist-get page :reset) t)
    (and (plist-get page :change) t)))

(defun lispm-auth--page-footer-items (page)
  "Return the key-hint strings PAGE shows at its foot."
  (delq nil
        (list (lispm-auth--tr "Return confirms")
              (lispm-auth--tr "Esc cancels")
              (and (plist-get page :change)
                   (lispm-auth--tr "C-p changes the password"))
              (and (lispm-auth--page-resettable-p page)
                   (lispm-auth--tr "C-r resets the store")))))

(defun lispm-auth--page-footer (page)
  "Return the line of keys PAGE answers to, at its foot."
  (let* ((items (lispm-auth--page-footer-items page))
         (separator (if (and (not (display-graphic-p)) (> (length items) 2))
                        "  "
                      "      ")))
    (string-join items separator)))


(defun lispm-auth--page-lines (page)
  "Return the lines PAGE shows, in order, each with the face it has.
A graphical display gets a composition with the logo and generous
spacing; a terminal, where a face's height is not drawn, the compact
one."
  (let* ((password (or (plist-get page :password) ""))
         (title (lispm-auth--page-title page))
         (prompt (lispm-auth--page-prompt page))
         (answer (lispm-auth--page-answer page))
         (footer (lispm-auth--page-footer page)))
    (if (display-graphic-p)
        (list (propertize title 'face 'lispm-auth-page-title)
              (propertize (lispm-auth--tr "Encrypted Secrets")
                          'face 'lispm-auth-page-tagline)
              ""
              (lispm-auth--page-row page)
              ""
              answer
              ""
              (propertize footer 'face 'lispm-auth-page-footer))
      (let ((rule (make-string (max 12 (- lispm-auth-page-width 8)) ?─)))
        (list (propertize title 'face 'lispm-auth-page-title)
              (propertize rule 'face 'lispm-auth-page-rule)
              (propertize (lispm-auth--tr "Encrypted Secrets")
                          'face 'lispm-auth-page-hint)
              ""
              prompt
              ""
              (lispm-auth--page-field password)
              ""
              answer
              ""
              (propertize footer 'face 'lispm-auth-page-hint))))))

(defun lispm-auth--page-group-width (lines)
  "Return the number of columns LINES take up, the widest of them."
  (apply #'max (mapcar #'string-width lines)))

(defun lispm-auth--page-text-margins ()
  "Return (LEFT TOP), in character cells, around the page on a terminal."
  (list 3 1))

(defun lispm-auth--page-line-pixels (line frame)
  "Return the height LINE takes in FRAME, in pixels."
  (cond ((get-text-property 0 'lispm-auth-page-row line)
         (max (frame-char-height frame) lispm-auth-page-logo-size))
        ((string-empty-p line) (frame-char-height frame))
        (t (let* ((face (get-text-property 0 'face line))
                  (height (and face
                               (ignore-errors
                                 (face-attribute face :height frame nil)))))
             (ceiling (* (frame-char-height frame)
                         (if (numberp height) height 1)))))))

(defun lispm-auth--page-text-height (page)
  "Return the height in pixels of the text area PAGE is drawn in."
  (let ((window (and (plist-get page :buffer)
                     (get-buffer-window (plist-get page :buffer) t))))
    (if window
        (window-body-height window t)
      (frame-pixel-height (plist-get page :frame)))))

(defun lispm-auth--page-top-lines (lines page)
  "Return how many blank lines go above LINES to centre them on PAGE.
The block sits a little above the middle, as a title page does."
  (let* ((frame (plist-get page :frame))
         (content (seq-reduce (lambda (total line)
                                (+ total (lispm-auth--page-line-pixels
                                           line frame)))
                              lines 0))
         (room (max 0 (- (lispm-auth--page-text-height page) content)))
         (top (* 0.44 room)))
    (max 0 (round top (max 1 (frame-char-height frame))))))

(defun lispm-auth--page-prefix (line)
  "Return a stretch space that centres LINE on the page's frame.
The space is an `:align-to' display specification, so faces whose font
is larger than the frame's own still centre on the screen's middle."
  (let ((logo (get-text-property 0 'lispm-auth-page-logo line)))
    (propertize " " 'display
                (if logo
                    (list 'space :align-to
                          (list '- 'center (cons 0.5 logo)))
                  (list 'space :align-to
                        (list '- 'center
                              (cons 0.5 (list (max 1 (string-pixel-width
                                                      line))))))))))

;;;; Windowed unlock page (for solo applications and password setup)

(defconst lispm-auth-window-width 520
  "Width in pixels of the windowed password dialog.")

(defconst lispm-auth-window-height 240
  "Height in pixels of the windowed password dialog.")

(defconst lispm-auth--window-margin 20
  "Pixels left clear between the password window's sides and its contents.")

(defconst lispm-auth--window-frame-inset '(6 . 1)
  "Where a window's content stands inside its Platinum frame: (LEFT . TOP).")

(defun lispm-auth--window-frame-margins ()
  "Return (LEFT TOP RIGHT BOTTOM) pixels around the Platinum window frame."
  (pcase-let ((`(,side . ,top) lispm-auth--window-frame-inset))
    (list side top (1+ side) (1+ side))))

(defun lispm-auth--window-palette ()
  "Return the palette the password window is drawn in."
  (or (bound-and-true-p lispm-ui-current-palette)
      (and (fboundp 'lispm-ui-palette-update)
           (ignore-errors (lispm-ui-palette-update)))
      '(:desktop "#6E6E6E" :content "#FFFFFF" :chrome "#DDDDDD"
        :light "#FFFFFF" :text "#000000" :muted "#777777"
        :outline "#000000" :alert-dark "#CE3131")))

(defun lispm-auth--window-grey (palette level)
  "Return grey LEVEL (0..255) in PALETTE."
  (if (fboundp 'lispm-ui-grey)
      (lispm-ui-grey palette level)
    (format "#%02X%02X%02X" level level level)))

(defun lispm-auth--svg-fill (svg x y width height color)
  "Fill a rectangle on SVG at X, Y, WIDTH by HEIGHT in COLOR."
  (if (fboundp 'lispm-ui-svg-fill)
      (lispm-ui-svg-fill svg x y width height color)
    (svg-rectangle svg x y width height :fill color :stroke "none")))

(defun lispm-auth--svg-row (svg from to y color)
  "Draw a horizontal 1px row on SVG from FROM to TO at Y in COLOR."
  (if (fboundp 'lispm-ui-svg-row)
      (lispm-ui-svg-row svg from to y color)
    (when (<= from to)
      (svg-rectangle svg from y (1+ (- to from)) 1 :fill color :stroke "none"))))

(defun lispm-auth--svg-column (svg x from to color)
  "Draw a vertical 1px column on SVG at X from FROM to TO in COLOR."
  (if (fboundp 'lispm-ui-svg-column)
      (lispm-ui-svg-column svg x from to color)
    (when (<= from to)
      (svg-rectangle svg x from 1 (1+ (- to from)) :fill color :stroke "none"))))

(defun lispm-auth--window-fit (string width)
  "Return STRING shortened with an ellipsis to fit WIDTH pixels."
  (if (<= (string-pixel-width string) width)
      string
    (let ((n (length string))
          (ellipsis (propertize "…" 'face (get-text-property (max 0 (1- (length string)))
                                                              'face string))))
      (while (and (> n 1)
                  (> (string-pixel-width (concat (substring string 0 n) ellipsis)) width))
        (setq n (max 1 (min (1- n)
                            (floor (* n (/ (float width)
                                           (max 1 (string-pixel-width
                                                   (substring string 0 n))))))))))
      (concat (substring string 0 n) ellipsis))))

(defun lispm-auth--draw-window-frame (palette width height &optional active)
  "Return an SVG of a Platinum window frame WIDTH by HEIGHT pixels in PALETTE."
  (let* ((w width)
         (h height)
         (svg (svg-create w h))
         (grey (lambda (level) (lispm-auth--window-grey palette level)))
         (outline (if active (or (plist-get palette :outline) "#000000")
                    (funcall grey #x55)))
         (title (or (bound-and-true-p lispm-ui-title-bar-height) 21))
         (right (- w 2))
         (bottom (- h 2)))
    (cl-flet ((row (from to y color) (lispm-auth--svg-row svg from to y color))
              (column (x from to color) (lispm-auth--svg-column svg x from to color)))
      (column (1- w) 2 (1- h) (or (plist-get palette :outline) "#000000"))
      (row 2 (1- w) (1- h) (or (plist-get palette :outline) "#000000"))
      (lispm-auth--svg-fill svg 1 1 5 (- h 3) (funcall grey (if active #xCC #xDD)))
      (lispm-auth--svg-fill svg (- w 7) 1 5 (- h 3) (funcall grey (if active #xCC #xDD)))
      (lispm-auth--svg-fill svg 1 (- h 7) (- w 3) 5 (funcall grey (if active #xCC #xDD)))
      (if (not active)
          (progn
            (column 5 (1+ title) (- h 7) outline)
            (column (- w 7) (1+ title) (- h 7) outline)
            (row 5 (- w 7) (- h 7) outline)
            (row 1 5 title outline)
            (row (- w 7) (- w 3) title outline))
        (column 1 1 (- h 4) (funcall grey #xFF))
        (row 1 (- w 4) (- h 3) (funcall grey #x99))
        (column (- w 3) 2 (- h 3) (funcall grey #x99))
        (column 4 (1+ title) (- h 7) (funcall grey #x99))
        (column (- w 6) (1+ title) (- h 6) (funcall grey #xFF))
        (row 4 (- w 6) (- h 6) (funcall grey #xFF))
        (column 5 title (- h 7) outline)
        (column (- w 7) title (- h 7) outline)
        (row 5 (- w 7) (- h 7) outline)
        (row 1 5 1 (funcall grey #xFF))
        (row (- w 7) (- w 4) 1 (funcall grey #xFF))
        (row 2 5 (1- title) (funcall grey #x99))
        (row (- w 7) (- w 4) (1- title) (funcall grey #x99))
        (row 1 5 title outline)
        (row (- w 7) (- w 3) title outline))
      (row 0 right 0 outline)
      (row 0 right bottom outline)
      (column 0 0 bottom outline)
      (column right 0 bottom outline))
    svg))

(defun lispm-auth--window-title (page)
  "Return the title of the password window showing PAGE."
  (if (eq (plist-get page :operation) 'change)
      (lispm-auth--tr "Change Password")
    (pcase (plist-get page :stage)
      ((or 'new 'again) (lispm-auth--tr "Set a Password"))
      (_ (lispm-auth--page-app-name)))))

(defun lispm-auth--window-label (page)
  "Return the label of the field PAGE asks its password in."
  (pcase (plist-get page :stage)
    ('current (lispm-auth--tr "Current password:"))
    ('new (lispm-auth--tr "New password:"))
    ('again (lispm-auth--tr "Repeat password:"))
    (_ (lispm-auth--tr "Password:"))))

(defun lispm-auth--window-detail (page)
  "Return what PAGE says under its heading, before its field."
  (pcase (plist-get page :stage)
    ('new (lispm-auth--tr "Choose a password for LispM's secrets."))
    ('again (lispm-auth--tr "Enter the new password again."))
    (_ (lispm-auth--tr "Enter the password for LispM's secrets."))))

(defun lispm-auth--window-answer (page)
  "Return what PAGE says under its field: the message, or what Return does."
  (if-let* ((message (plist-get page :message)))
      (lispm-auth--tr message)
    (pcase (plist-get page :stage)
      ('new (lispm-auth--tr "It is asked for at each start, and cannot be recovered."))
      ('again (lispm-auth--tr "It is asked for at each start."))
      ('current (lispm-auth--tr "Return verifies the current password."))
      (_ (lispm-auth--tr "Return opens the store.")))))

(defun lispm-auth--window-lock (svg palette x y size)
  "Draw a padlock SIZE pixels square on SVG at X, Y, in PALETTE."
  (let* ((unit (/ size 32.0))
         (ink (or (plist-get palette :text) "#000000"))
         (metal (lispm-auth--window-grey palette #xC8))
         (lit (lispm-auth--window-grey palette #xFF)))
    (svg-circle svg (+ x (* unit 16)) (+ y (* unit 12)) (* unit 7)
                :fill "none" :stroke ink :stroke-width (* unit 2.5))
    (svg-rectangle svg (+ x (* unit 5)) (+ y (* unit 12))
                   (* unit 22) (* unit 16) :rx (* unit 2)
                   :fill metal :stroke ink :stroke-width (* unit 1.5))
    (lispm-auth--svg-fill svg (+ x (* unit 7)) (+ y (* unit 14))
                          (* unit 18) 1 lit)
    (svg-circle svg (+ x (* unit 16)) (+ y (* unit 18)) (* unit 2.2)
                :fill ink :stroke "none")
    (svg-rectangle svg (+ x (* unit 15.1)) (+ y (* unit 18))
                   (* unit 1.8) (* unit 5) :fill ink :stroke "none")))

(defun lispm-auth--window-field (svg palette page x y width height)
  "Draw PAGE's masked password field on SVG at X, Y, WIDTH by HEIGHT pixels."
  (svg-rectangle svg x y width height
                 :fill (or (plist-get palette :content) "#FFFFFF")
                 :stroke (or (plist-get palette :outline) "#000000")
                 :stroke-width 1)
  (let* ((password (or (plist-get page :password) ""))
         (padding 7)
         (step 9)
         (left (+ x padding))
         (centre (+ y (/ height 2)))
         (dots (min (length password) (max 1 (/ (- width (* 2 padding)) step)))))
    (dotimes (index dots)
      (svg-circle svg (+ left 4 (* index step)) centre 3
                  :fill (or (plist-get palette :text) "#000000")
                  :stroke "none"))
    (lispm-auth--svg-fill svg (+ left (* dots step)) (- centre 6) 1 12
                          (or (plist-get palette :outline) "#000000"))))

(defun lispm-auth--window-buttons (cx cw cy ch)
  "Return the Cancel and Confirm button bounds inside CX, CW, CY, CH."
  (let* ((cancel-label (lispm-auth--tr "Cancel"))
         (confirm-label (lispm-auth--tr "Confirm"))
         (cancel-w (max 80 (if (fboundp 'lispm-ui-push-button-width)
                               (lispm-ui-push-button-width cancel-label)
                             80)))
         (confirm-w (max 80 (if (fboundp 'lispm-ui-push-button-width)
                                (lispm-ui-push-button-width confirm-label)
                              80)))
         (right (- (+ cx cw) lispm-auth--window-margin))
         (confirm-x (- right confirm-w 10))
         (cancel-x (- confirm-x cancel-w 10))
         (button-y (- (+ cy ch) 30)))
    (list :y button-y
          :cancel (list cancel-x cancel-w cancel-label)
          :confirm (list confirm-x confirm-w confirm-label))))

(defun lispm-auth--window-svg-text (svg text x y height color &optional face)
  "Render TEXT on SVG at X, Y with HEIGHT and COLOR."
  (if (fboundp 'lispm-ui-svg-content)
      (lispm-ui-svg-content svg text x y height color (or face 'default))
    (svg-text svg (substring-no-properties text)
              :x x :y (+ y (- height 4))
              :font-family "Helvetica Neue, Helvetica, Arial"
              :font-size (max 11 (- height 4))
              :fill color)))

(defun lispm-auth--window-draw-footer (svg palette page cx cy cw ch)
  "Draw PAGE's bottom rule, action buttons, and key hints onto SVG."
  (let* ((margin lispm-auth--window-margin)
         (field-width (- cw (* 2 margin)))
         (text (or (plist-get palette :text) "#000000"))
         (muted (or (plist-get palette :muted) "#777777"))
         (list-face (if (facep 'lispm-ui-list) 'lispm-ui-list 'default))
         (small-face (if (facep 'lispm-ui-small) 'lispm-ui-small 'default)))
    (lispm-auth--svg-fill svg (+ cx margin) (- (+ cy ch) 40) field-width 1
                          (lispm-auth--window-grey palette #xB4))
    (lispm-auth--svg-fill svg (+ cx margin) (- (+ cy ch) 39) field-width 1
                          (lispm-auth--window-grey palette #xFF))
    (pcase-let* ((buttons (lispm-auth--window-buttons cx cw cy ch))
                 (button-y (plist-get buttons :y))
                 (`(,cancel-x ,cancel-w ,cancel-label) (plist-get buttons :cancel))
                 (`(,confirm-x ,confirm-w ,confirm-label) (plist-get buttons :confirm))
                 (change (and (plist-get page :change)
                              (lispm-auth--tr "C-p changes the password")))
                 (reset (and (lispm-auth--page-resettable-p page)
                             (lispm-auth--tr "C-r resets the store"))))
      (if (fboundp 'lispm-ui-svg-push-button)
          (progn
            (lispm-ui-svg-push-button svg cancel-x button-y palette cancel-label cancel-w)
            (lispm-ui-svg-push-button svg confirm-x button-y palette confirm-label confirm-w))
        (svg-rectangle svg cancel-x button-y cancel-w 20 :rx 3 :fill "#DDDDDD" :stroke "#000000")
        (lispm-auth--window-svg-text svg cancel-label (+ cancel-x 14) (+ button-y 2) 16 text list-face)
        (svg-rectangle svg confirm-x button-y confirm-w 20 :rx 3 :fill "#DDDDDD" :stroke "#000000")
        (lispm-auth--window-svg-text svg confirm-label (+ confirm-x 14) (+ button-y 2) 16 text list-face))
      (cond
       ((and change reset)
        (lispm-auth--window-svg-text svg change (+ cx margin) (- button-y 5) 14 muted small-face)
        (lispm-auth--window-svg-text svg reset (+ cx margin) (+ button-y 9) 14 muted small-face))
       ((or change reset)
        (lispm-auth--window-svg-text svg (or change reset) (+ cx margin) button-y 16 muted small-face))))))

(defun lispm-auth--window-svg (width height page palette)
  "Return an SVG WIDTH by HEIGHT pixels of PAGE as a Platinum window."
  (ignore-errors (require 'lispm-ui nil t))
  (let* ((w lispm-auth-window-width)
         (h lispm-auth-window-height)
         (x (max 0 (/ (- width w) 2)))
         (y (max 0 (/ (- height h) 2)))
         (svg (svg-create width height))
         (text (or (plist-get palette :text) "#000000"))
         (muted (or (plist-get palette :muted) "#777777"))
         (margin lispm-auth--window-margin)
         (title-h (or (bound-and-true-p lispm-ui-title-bar-height) 21))
         (title-face (if (facep 'lispm-ui-title) 'lispm-ui-title 'bold))
         (list-face (if (facep 'lispm-ui-list) 'lispm-ui-list 'default))
         (title (propertize (lispm-auth--window-title page) 'face title-face)))
    (lispm-auth--svg-fill svg 0 0 width height
                          (if (or (> width w) (> height h))
                              (or (plist-get palette :desktop) "#6E6E6E")
                            (lispm-auth--window-grey palette #xDD)))
    (pcase-let* ((`(,left ,top ,right ,bottom) (lispm-auth--window-frame-margins))
                 (cx (+ x left))
                 (cy (+ y top title-h))
                 (cw (- w left right))
                 (ch (- h top bottom title-h))
                 (field-width (- cw (* 2 margin))))
      (if (fboundp 'lispm-ui-svg-embed)
          (lispm-ui-svg-embed
           svg (lispm-auth--draw-window-frame palette w h t) x y w h)
        (lispm-auth--svg-fill svg x y w h (lispm-auth--window-grey palette #xDD)))
      (if (and (fboundp 'lispm-ui-title-layout)
               (fboundp 'lispm-ui-draw-title-part)
               (fboundp 'lispm-ui-svg-embed))
          (let* ((tw (if (fboundp 'lispm-ui-text-width)
                         (lispm-ui-text-width title title-face)
                       (string-pixel-width title)))
                 (bar (lispm-ui-title-layout cw tw '(nil nil nil))))
            (lispm-ui-svg-embed
             svg (lispm-ui-draw-title-part
                  palette cw :active t :ridges (plist-get bar :ridges)
                  :label (lispm-auth--window-fit title (plist-get bar :title))
                  :label-x (plist-get bar :label-x))
             cx (1+ y) cw title-h))
        (lispm-auth--svg-fill svg cx (1+ y) cw title-h (lispm-auth--window-grey palette #xCC))
        (lispm-auth--window-svg-text svg title (+ cx (/ cw 3)) (1+ y) title-h text title-face))
      (lispm-auth--svg-fill svg cx cy cw ch (lispm-auth--window-grey palette #xDD))
      (lispm-auth--window-lock svg palette (+ cx margin) (+ cy 16) 32)
      (lispm-auth--window-svg-text
       svg (propertize (if (eq (plist-get page :operation) 'change)
                           (lispm-auth--tr "Change Password")
                         (lispm-auth--tr "Encrypted Secrets"))
                       'face '(:height 1.4))
       (+ cx 68) (+ cy 12) 26 text title-face)
      (let* ((top (+ cy 42))
             (detail (lispm-auth--window-detail page))
             (detail-lines (if (fboundp 'lispm-ui-alert--wrap)
                               (lispm-ui-alert--wrap detail (- cw 88) list-face)
                             (list detail))))
        (dolist (line detail-lines)
          (lispm-auth--window-svg-text svg line (+ cx 68) top 16 text list-face)
          (setq top (+ top 16)))
        (setq top (+ top 18))
        (lispm-auth--window-svg-text svg (lispm-auth--window-label page)
                                     (+ cx margin) top 16 text list-face)
        (setq top (+ top 20))
        (lispm-auth--window-field svg palette page (+ cx margin) top field-width 22)
        (setq top (+ top 32))
        (let* ((color (if (plist-get page :message)
                          (or (plist-get palette :alert-dark) "#CE3131")
                        muted))
               (ans (lispm-auth--window-answer page))
               (ans-lines (if (fboundp 'lispm-ui-alert--wrap)
                              (lispm-ui-alert--wrap ans field-width list-face)
                            (list ans))))
          (dolist (line ans-lines)
            (lispm-auth--window-svg-text svg line (+ cx margin) top 16 color list-face)
            (setq top (+ top 16)))))
      (lispm-auth--window-draw-footer svg palette page cx cy cw ch)
      svg)))

(defun lispm-auth--window-page-event (_page event)
  "Map a mouse EVENT on PAGE's buttons to an Auth action (`cancel' or `confirm')."
  (let* ((posn (or (event-end event) (event-start event)))
         (window (posn-window posn))
         (xy (posn-object-x-y posn)))
    (when (and (windowp window) (consp xy))
      (let* ((width (window-body-width window t))
             (height (window-body-height window t))
             (w lispm-auth-window-width)
             (h lispm-auth-window-height)
             (x (max 0 (/ (- width w) 2)))
             (y (max 0 (/ (- height h) 2)))
             (title-h (or (bound-and-true-p lispm-ui-title-bar-height) 21))
             (btn-h (or (bound-and-true-p lispm-ui-button-height) 20)))
        (pcase-let* ((`(,left ,top ,right ,bottom) (lispm-auth--window-frame-margins))
                     (cx (+ x left))
                     (cy (+ y top title-h))
                     (cw (- w left right))
                     (ch (- h top bottom title-h))
                     (buttons (lispm-auth--window-buttons cx cw cy ch))
                     (button-y (plist-get buttons :y))
                     (`(,cancel-x ,cancel-w ,_) (plist-get buttons :cancel))
                     (`(,confirm-x ,confirm-w ,_) (plist-get buttons :confirm)))
          (when (and (<= button-y (cdr xy))
                     (< (cdr xy) (+ button-y btn-h)))
            (cond ((and (<= cancel-x (car xy)) (< (car xy) (+ cancel-x cancel-w))) 'cancel)
                  ((and (<= confirm-x (car xy)) (< (car xy) (+ confirm-x confirm-w))) 'confirm))))))))

(defun lispm-auth--hide-page-cursor (&optional page)
  "Hide the cursor in PAGE's buffer and window."
  (let ((buf (or (and page (plist-get page :buffer))
                 (get-buffer " *LispM Password*"))))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (setq-local cursor-type nil
                    cursor-in-non-selected-windows nil
                    evil-emacs-state-cursor '(nil)
                    evil-normal-state-cursor '(nil)
                    evil-insert-state-cursor '(nil)
                    evil-motion-state-cursor '(nil)))
      (when-let* ((win (get-buffer-window buf t))
                  ((window-live-p win)))
        (internal-show-cursor win nil)
        (when (and (window-parameter win 'lispm-desktop-platinum-scroll-frame)
                   (fboundp 'lispm-desktop-platinum-scroll-sync))
          (lispm-desktop-platinum-scroll-sync))
        (set-window-scroll-bars win 0 nil 0 nil)))))

(defun lispm-auth--window-page-draw (page)
  "Draw PAGE as a 520x240 Platinum password window in its buffer."
  (setq-local left-fringe-width 0
              right-fringe-width 0
              left-margin-width 0
              right-margin-width 0
              vertical-scroll-bar nil
              horizontal-scroll-bar nil
              auto-hscroll-mode nil
              hscroll-margin 0
              scroll-margin 0
              fringe-indicator-alist nil)
  (let ((table (or buffer-display-table
                   (setq buffer-display-table (make-display-table)))))
    (set-display-table-slot table 'truncation (vector))
    (set-display-table-slot table 'wrap (vector)))
  (let* ((frame (plist-get page :frame))
         (window (get-buffer-window (current-buffer) t))
         (palette (lispm-auth--window-palette))
         (child-p (and (framep frame)
                       (or (frame-parent frame)
                           (frame-parameter frame 'lispm-auth-dialog)
                           (frame-parameter frame 'lispm-desktop-auth-dialog))))
         (bg (if child-p
                 (lispm-auth--window-grey palette #xDD)
               (or (plist-get palette :desktop) "#6E6E6E"))))
    (when (and (windowp window) (window-live-p window))
      (when (and (window-parameter window 'lispm-desktop-platinum-scroll-frame)
                 (fboundp 'lispm-desktop-platinum-scroll-sync))
        (lispm-desktop-platinum-scroll-sync))
      (set-window-scroll-bars window 0 nil 0 nil)
      (set-window-fringes window 0 0)
      (set-window-margins window 0 0))
    (let ((width (if window (window-body-width window t)
                   (if (framep frame) (frame-pixel-width frame) 520)))
          (height (if window (window-body-height window t)
                    (if (framep frame) (frame-pixel-height frame) 240))))
      (when (and (framep frame) (frame-live-p frame))
        (dolist (parameter `((background-color . ,bg)
                             (foreground-color . ,(or (plist-get palette :text) "#000000"))))
          (unless (equal (frame-parameter frame (car parameter)) (cdr parameter))
            (set-frame-parameter frame (car parameter) (cdr parameter))))
        (set-face-background 'fringe bg frame)
        (when (window-live-p (minibuffer-window frame))
          (set-window-fringes (minibuffer-window frame) 0 0)))
      (insert (propertize " " 'display
                          (svg-image (lispm-auth--window-svg width height page palette)
                                     :ascent 100 :scale 1)))
      (goto-char (point-min))
      (when (and (windowp window) (window-live-p window))
        (set-window-point window (point-min))
        (set-window-start window (point-min) t)
        (set-window-hscroll window 0)))))

(defvar lispm-auth--minibuffer-frame nil
  "Hidden minibuffer frame used by standalone Window Unlock dialog frames.")

(defun lispm-auth--dialog-minibuffer-window (&optional _screen)
  "Return a hidden minibuffer window for a top-level Window Unlock dialog frame."
  (if (frame-live-p lispm-auth--minibuffer-frame)
      (minibuffer-window lispm-auth--minibuffer-frame)
    (let ((after-make-frame-functions nil)
          (before-make-frame-hook nil))
      (setq lispm-auth--minibuffer-frame
            (make-frame '((minibuffer . only)
                          (visibility . nil)
                          (undecorated . t)
                          (no-accept-focus . t)
                          (no-focus-on-map . t)
                          (no-other-frame . t)
                          (skip-taskbar . t)
                          (desktop-dont-save . t)
                          (menu-bar-lines . 0)
                          (tool-bar-lines . 0)
                          (tab-bar-lines . 0)
                          (width . 10)
                          (height . 1))))
      (minibuffer-window lispm-auth--minibuffer-frame))))

(defvar lispm-auth--force-fullscreen nil
  "Non-nil when `lispm-auth-unlock-fullscreen' forces full-screen unlock.")

(defun lispm-auth--started-hidden-p ()
  "Return non-nil when the desktop frame is hidden out of sight."
  (if (fboundp 'lispm-desktop-apps-hidden-p)
      (lispm-desktop-apps-hidden-p)
    (and (member "--lispm-hidden" command-line-args) t)))

(defun lispm-auth--call-in-window (function)
  "Call FUNCTION in a standalone 520x240 Window Unlock dialog frame."
  (lispm-auth--page-clear-echo)
  (let ((echo-keystrokes 0)
        (inhibit-message t)
        (lispm-auth-page-windowed t))
    (lispm-auth--call-in-window-1 function)))

(defun lispm-auth--call-in-window-1 (function)
  "Open a 520x240 dialog frame on a graphical display and call FUNCTION in it."
  (if (or noninteractive
          (not (display-graphic-p))
          (eq lispm-auth-password-function #'read-passwd)
          (not (eq lispm-auth--page-show-function #'lispm-auth--page-show))
          (frame-parameter (selected-frame) 'lispm-auth-dialog)
          (frame-parameter (selected-frame) 'lispm-desktop-auth-dialog))
      (funcall function)
    (ignore-errors (require 'lispm-ui nil t))
    (let* ((previous (selected-frame))
           (screen (if (fboundp 'lispm-desktop-apps-screen)
                       (lispm-desktop-apps-screen)
                     previous))
           (parent (and (not (lispm-auth--started-hidden-p))
                        (or (not (framep screen))
                            (and (frame-live-p screen)
                                 (frame-visible-p screen)
                                 (not (frame-parameter screen 'lispm-desktop-hidden))
                                 (not (frame-parameter screen 'lispm-desktop-window))))
                        screen))
           (screen-w (if parent (frame-pixel-width screen) (display-pixel-width)))
           (screen-h (if parent (frame-pixel-height screen) (display-pixel-height)))
           (width (min lispm-auth-window-width screen-w))
           (height (min lispm-auth-window-height screen-h))
           (palette (lispm-auth--window-palette))
           (after-make-frame-functions nil)
           (before-make-frame-hook nil)
           (frame (make-frame `((parent-frame . ,parent)
                                (lispm-auth-dialog . t)
                                (lispm-desktop-auth-dialog . t)
                                (z-group . ,(unless parent 'above))
                                (minibuffer . ,(unless parent
                                                 (lispm-auth--dialog-minibuffer-window screen)))
                                (undecorated . t)
                                (visibility . nil)
                                (no-accept-focus . nil)
                                (left . ,(max 0 (/ (- screen-w width) 2)))
                                (top . ,(max 0 (/ (- screen-h height) 2)))
                                (width . (text-pixels . ,width))
                                (height . (text-pixels . ,height))
                                (background-color . ,(lispm-auth--window-grey palette #xDD))
                                (foreground-color . ,(or (plist-get palette :text) "#000000"))
                                (internal-border-width . 0)
                                (child-frame-border-width . 0)
                                (left-fringe . 0)
                                (right-fringe . 0)
                                (vertical-scroll-bars . nil)
                                (horizontal-scroll-bars . nil)
                                (menu-bar-lines . 0)
                                (tool-bar-lines . 0)
                                (tab-bar-lines . 0)
                                (unsplittable . t)
                                (no-other-frame . t)
                                (no-special-glyphs . t)
                                (line-spacing . 0)
                                (cursor-type . nil)
                                (desktop-dont-save . t)))))
      (unwind-protect
          (progn
            (let ((window (frame-root-window frame)))
              (when (window-live-p window)
                (set-window-fringes window 0 0)
                (set-window-margins window 0 0)))
            (if (fboundp 'lispm-ui-popup-set-size)
                (lispm-ui-popup-set-size frame width height)
              (let ((frame-resize-pixelwise t))
                (set-frame-size frame width height t)))
            (make-frame-visible frame)
            (when (and (not parent) (framep screen) (frame-live-p screen)
                       (or (lispm-auth--started-hidden-p)
                           (frame-parameter screen 'lispm-desktop-hidden))
                       (frame-visible-p screen))
              (ignore-errors (make-frame-invisible screen t)))
            (raise-frame frame)
            (select-frame-set-input-focus frame)
            (with-selected-frame frame (funcall function)))
        (when (frame-live-p frame)
          (ignore-errors (set-frame-position frame -10000 -10000))
          (ignore-errors (make-frame-invisible frame t))
          (delete-frame frame t))
        (when (and (not parent) (framep screen) (frame-live-p screen)
                   (or (lispm-auth--started-hidden-p)
                       (frame-parameter screen 'lispm-desktop-hidden))
                   (frame-visible-p screen))
          (ignore-errors (make-frame-invisible screen t)))
        (when (frame-live-p previous)
          (if (and (not (lispm-auth--started-hidden-p))
                   (or (not (framep previous)) (frame-visible-p previous)))
              (select-frame-set-input-focus previous)
            (select-frame previous 'norecord)))))))

(defun lispm-auth--page-windowed-p (page)
  "Return non-nil when PAGE is drawn as a window.
The pages that set a password are windows, as the setup assistant's
pages are, and so is the whole flow that changes one, which Control
Panels keeps; so is every page when `lispm-auth-page-windowed' says the
start is an application's own.  The page that asks for the password a
store already has, at LispM's own start, is not: it fills the window."
  (and (display-graphic-p)
       (or lispm-auth-page-window-draw-function
           (fboundp 'lispm-auth--window-page-draw))
       (or lispm-auth-page-windowed
           lispm-auth--changing
           (memq (plist-get page :stage) '(new again)))))

(defun lispm-auth--page-redraw (page)
  "Draw PAGE in its buffer as it stands now."
  (lispm-auth--hide-page-cursor page)
  (let ((buffer (plist-get page :buffer)))
    (when (buffer-live-p buffer)
      (let* ((frame (plist-get page :frame))
             (graphic (and (display-graphic-p) (frame-live-p frame))))
        (with-current-buffer buffer
          (let ((inhibit-read-only t))
            (erase-buffer)
            (cond
             ((lispm-auth--page-windowed-p page)
              (funcall (or lispm-auth-page-window-draw-function
                           #'lispm-auth--window-page-draw)
                       page))
             (graphic
              (let ((lines (lispm-auth--page-lines page)))
                (insert (make-string (lispm-auth--page-top-lines lines page)
                                     ?\n))
                (dolist (line lines)
                  (unless (or (string-empty-p line)
                              (get-text-property 0 'lispm-auth-page-row line))
                    (insert (lispm-auth--page-prefix line)))
                  (insert line "\n"))))
             (t
              (let ((lines (lispm-auth--page-lines page))
                    (margins (lispm-auth--page-text-margins)))
                (insert (make-string (nth 1 margins) ?\n))
                (dolist (line lines)
                  (insert (make-string (nth 0 margins) ?\s) line "\n")))))
            (goto-char (point-min)))))))
  (when (and (not noninteractive) (buffer-live-p (plist-get page :buffer)))
    (force-mode-line-update t)
    (sit-for 0)))

(defun lispm-auth--page-fill-frame (frame buffer &optional zero-margins)
  "Display BUFFER in the sole non-minibuffer window on FRAME.
When ZERO-MARGINS is non-nil, zero the selected window's fringes and margins."
  (when (and (window-live-p (selected-window))
             (or (window-minibuffer-p (selected-window))
                 (window-dedicated-p (selected-window))
                 (window-parameter (selected-window) 'window-side)))
    (when-let* ((main (or (and (framep frame)
                               (seq-find (lambda (w)
                                           (not (window-parameter w 'window-side)))
                                         (window-list frame 'no-mini)))
                          (window-main-window frame)
                          (frame-first-window frame))))
      (when (window-live-p main)
        (select-window main))))
  (when (and (framep frame) (frame-live-p frame) (fboundp 'walk-window-subtree))
    (walk-window-subtree
     (lambda (w) (set-window-parameter w 'window-atom nil))
     (frame-root-window frame) t))
  (let ((ignore-window-parameters t))
    (delete-other-windows))
  (let ((window (selected-window)))
    (when (window-live-p window)
      (set-window-dedicated-p window nil)
      (when zero-margins
        (set-window-fringes window 0 0)
        (set-window-margins window 0 0))
      (dolist (p '(window-side window-slot window-atom
                   no-other-window no-delete-other-windows))
        (set-window-parameter window p nil))
      (set-window-buffer window buffer)))
  (let ((switch-to-buffer-obey-display-actions nil))
    (switch-to-buffer buffer))
  (when (and (framep frame)
             (> (length (window-list frame 'no-mini)) 1))
    (when-let* ((win (get-buffer-window buffer frame)))
      (select-window win 'norecord))
    (let ((ignore-window-parameters t))
      (delete-other-windows (selected-window))))
  ;; The window's tab line goes with its buffer, and the page's image is
  ;; drawn to the body it leaves: redisplay first, so that the body's
  ;; size is the one the page is drawn to.
  (redisplay t))

(defun lispm-auth--page-show (page)
  "Show PAGE, where the page that asks for a password belongs.
A page drawn as a window, by the desktop's function, is a window in
LispM's own frame, as the setup assistant's pages are: the frame keeps
its size and place, and its windows and colours come back with the page.
Every other page fills the window it is shown in, in a terminal too."
  (let ((buffer (get-buffer-create " *LispM Password*")))
    (with-current-buffer buffer
      (lispm-auth-page-mode)
      ;; A global line-numbers mode may have come on after the page's
      ;; own mode, which runs before it; take it off the page here.
      (when (fboundp 'display-line-numbers-mode)
        (display-line-numbers-mode -1)))
    (setf (plist-get page :buffer) buffer)
    (when (not noninteractive)
      (let ((frame (selected-frame)))
        (cond
         ((lispm-auth--page-windowed-p page)
          ;; LispM's own window, as the setup assistant's pages: the frame
          ;; keeps its size and place, and what it showed comes back with
          ;; the page.
          (setf (plist-get page :frame) frame
                (plist-get page :window-configuration)
                (current-window-configuration frame)
                (plist-get page :frame-parameters)
                (append
                 (mapcar (lambda (parameter)
                           (cons parameter (frame-parameter frame parameter)))
                         '(background-color foreground-color))
                 ;; A frame started out of sight is invisible until the
                 ;; application it was started for opens; a page drawn as
                 ;; a window has to show it, and hide it again with the
                 ;; page.  See `lispm-auth-page-windowed'.
                 (unless (frame-visible-p frame)
                   (set-frame-parameter frame 'visibility t)
                   '((visibility . nil)))))
          (lispm-auth--page-fill-frame frame buffer))
         (t
          ;; The frame keeps its size, place and colours; its chrome bars
          ;; hide for the full-screen lock page and return when it closes.
          (setf (plist-get page :frame) frame
                (plist-get page :window-configuration)
                (current-window-configuration)
                (plist-get page :frame-parameters)
                (mapcar (lambda (parameter)
                          (cons parameter (frame-parameter frame parameter)))
                        '(menu-bar-lines tool-bar-lines tab-bar-lines)))
          (when (frame-live-p frame)
            (dolist (parameter '(menu-bar-lines tool-bar-lines tab-bar-lines))
              (set-frame-parameter frame parameter 0)))
          (lispm-auth--page-fill-frame frame buffer t)))))
    (lispm-auth--page-redraw page)))

(defun lispm-auth--page-hide (page)
  "Hide PAGE, forget its password, and put the windows back as they were."
  (let ((buffer (plist-get page :buffer))
        (configuration (plist-get page :window-configuration))
        (frame (plist-get page :frame))
        (parameters (plist-get page :frame-parameters)))
    (when (frame-live-p frame)
      ;; The page was drawn in LispM's own frame: the frame stays, and
      ;; takes back the colours and bars it had.
      (dolist (parameter parameters)
        (ignore-errors
          (set-frame-parameter frame (car parameter) (cdr parameter)))))
    (when configuration
      (ignore-errors (set-window-configuration configuration)))
    (when (buffer-live-p buffer)
      (ignore-errors (kill-buffer buffer)))
    (dolist (key '(:password :first))
      (let ((value (plist-get page key)))
        ;; `:result' is the very string `lispm-auth--page-read' returns,
        ;; and the store is encrypted with it once the page is gone:
        ;; clearing it here would answer with NUL characters.
        (when (and (stringp value) (> (length value) 0)
                   (not (eq value (plist-get page :result))))
          (ignore-errors (clear-string value)))))
    (setf (plist-get page :password) ""
          (plist-get page :first) nil
          (plist-get page :frame) nil
          (plist-get page :frame-parameters) nil
          (plist-get page :window-configuration) nil)))

(defun lispm-auth--page-add (page character)
  "Add CHARACTER to PAGE's password, and draw it masked."
  (setf (plist-get page :password)
        (concat (or (plist-get page :password) "") (char-to-string character))
        (plist-get page :message) nil)
  (lispm-auth--page-redraw page))

(defun lispm-auth--page-backspace (page)
  "Take the last character off PAGE's password."
  (let ((password (or (plist-get page :password) "")))
    (unless (string-empty-p password)
      (setf (plist-get page :password) (substring password 0 -1)
            (plist-get page :message) nil)
      (lispm-auth--page-redraw page))))

(defun lispm-auth--page-slide (page)
  "Slide PAGE's logo to its field's place, as a password is answered.
The page then closes, and what the password opened comes up in its
stead.  Nothing is drawn where a display cannot show the logo."
  (when (and (not noninteractive)
             (display-graphic-p)
             (not (lispm-auth--page-windowed-p page))
             (frame-live-p (plist-get page :frame))
             (lispm-auth--page-logo-image))
    (let ((steps 14))
      (dotimes (step (1+ steps))
        (setf (plist-get page :slide) (/ step (float steps)))
        (lispm-auth--page-redraw page)
        (sit-for 0.02))
      (setf (plist-get page :slide) nil))))

(defun lispm-auth--page-submit (page)
  "Answer PAGE as Return does: the password, or the second entry of a new one."
  (let ((password (or (plist-get page :password) ""))
        (stage (plist-get page :stage)))
    (cond
     ((string-empty-p password)
      (setf (plist-get page :message)
            (if (plist-get page :confirm)
                (lispm-auth--tr "Choose a password for LispM's secrets.")
              (lispm-auth--tr "Type the password.")))
      (lispm-auth--page-redraw page))
     ((memq stage '(single current))
      (setf (plist-get page :result) password)
      (lispm-auth--page-slide page)
      (setf (plist-get page :done) t))
     ((eq stage 'new)
      (setf (plist-get page :first) password
            (plist-get page :password) ""
            (plist-get page :stage) 'again
            (plist-get page :message) nil)
      (lispm-auth--page-redraw page))
     ((eq stage 'again)
      (if (equal password (plist-get page :first))
          (progn
            (setf (plist-get page :result) password)
            (lispm-auth--page-slide page)
            (setf (plist-get page :done) t))
        (setf (plist-get page :message)
              (lispm-auth--tr "The passwords do not match.  Try again.")
              (plist-get page :first) nil
              (plist-get page :password) ""
              (plist-get page :stage) 'new)
        (lispm-auth--page-redraw page))))))

(defun lispm-auth--page-handle (page event)
  "Answer PAGE's EVENT: a character, keyboard action, or window click."
  (let ((event-fn (or lispm-auth-page-window-event-function
                      #'lispm-auth--window-page-event)))
    (when (and (consp event)
               (memq (car event) '(mouse-1 drag-mouse-1 double-mouse-1 triple-mouse-1))
               event-fn
               (lispm-auth--page-windowed-p page))
      (setq event (funcall event-fn page event))))
  (cond
   ((or (eq event 'confirm) (eq event 'return) (eq event 'kp-enter)
        (eql event ?\r) (eql event ?\n))
    (lispm-auth--page-submit page))
   ((or (eq event 'escape) (eq event 'cancel)
        (eql event ?\C-g) (eql event 27))
    (setf (plist-get page :result) nil
          (plist-get page :done) t))
   ((and (or (eq event 'change) (eql event ?\C-p))
         (plist-get page :change))
    ;; The page asks for the password the store has; C-p says it is that
    ;; password the user wants to replace, and the change asks for the old
    ;; one and then for a new one twice.
    (setf (plist-get page :result) 'change
          (plist-get page :done) t))
   ((and (or (eq event 'reset) (eql event ?\C-r))
         (lispm-auth--page-resettable-p page))
    ;; C-r offers recovery when the password is forgotten: double-confirmed
    ;; store reset followed immediately by setting a new password.
    (setf (plist-get page :result) 'reset
          (plist-get page :done) t))
   ((or (eq event 'backspace) (eq event 'delete)
        (eql event ?\d) (eql event ?\C-h))
    (lispm-auth--page-backspace page))
   ((and (integerp event) (>= event 32) (/= event 127))
    (lispm-auth--page-add page event))))

(defun lispm-auth--page-clear-echo ()
  "Clear echoed keys and any minibuffer message while reading a password."
  (clear-this-command-keys)
  (when (and (not noninteractive) (current-message))
    (let ((message-log-max nil))
      (message nil))))

(defun lispm-auth--page-read-1 (prompt confirm message)
  "Show the password page on the selected frame and read a password."
  (let ((echo-keystrokes 0)
        (page (list :prompt prompt
                    :confirm (and confirm t)
                    :message message
                    :operation (cond (lispm-auth--changing 'change)
                                     (confirm 'setup)
                                     (t 'unlock))
                    :stage (cond (confirm 'new)
                                 (lispm-auth--changing 'current)
                                 (t 'single))
                    ;; Changing or resetting is offered only where a password
                    ;; is already set, and not again while it is being changed.
                    :change (and (not confirm)
                                 (not lispm-auth--changing)
                                 (lispm-auth-store-exists-p))
                    :reset (and (not confirm)
                                (not lispm-auth--changing)
                                (lispm-auth-store-exists-p))
                    :password ""
                    :first nil
                    :result nil
                    :done nil
                    ;; Keys `lispm-auth--page-show' fills: they are here,
                    ;; absent, so that putting them changes this list for
                    ;; the caller too.
                    :buffer nil
                    :frame nil
                    :frame-parameters nil
                    :slide nil
                    :window-configuration nil)))
    (unwind-protect
        (progn
          (lispm-auth--page-clear-echo)
          (funcall lispm-auth--page-show-function page)
          (while (not (plist-get page :done))
            (condition-case nil
                (let ((event (funcall lispm-auth--page-event-function)))
                  (lispm-auth--page-clear-echo)
                  (lispm-auth--page-handle page event))
              (quit (setf (plist-get page :result) nil
                          (plist-get page :done) t))))
          (plist-get page :result))
      (lispm-auth--page-clear-echo)
      (funcall lispm-auth--page-hide-function page))))

(defun lispm-auth--page-read (prompt confirm message)
  "Ask for a password on the page, at PROMPT, twice when CONFIRM is non-nil.
MESSAGE is shown under the field, as why it is asked again.  Return the
password, or nil when Escape was pressed."
  (if (and (not noninteractive)
           (display-graphic-p)
           (not lispm-auth--force-fullscreen)
           (eq lispm-auth--page-show-function #'lispm-auth--page-show)
           (not (frame-parameter (selected-frame) 'lispm-auth-dialog))
           (not (frame-parameter (selected-frame) 'lispm-desktop-auth-dialog))
           (or lispm-auth-page-windowed
               (lispm-auth--started-hidden-p)
               (frame-parameter (selected-frame) 'lispm-desktop-hidden)
               (frame-parameter (selected-frame) 'lispm-desktop-window)))
      (let ((lispm-auth-page-windowed t))
        (lispm-auth--call-in-window
         (lambda ()
           (lispm-auth--page-read-1 prompt confirm message))))
    (lispm-auth--page-read-1 prompt confirm message)))

(defun lispm-auth--read-password (prompt &optional confirm)
  "Ask for a password at PROMPT on the password page.
With CONFIRM non-nil, ask for it twice.  Return nil in a batch Emacs,
which cannot ask."
  (if noninteractive
      (progn
        (message "LispM Auth: a password is needed, and this Emacs cannot ask for one")
        nil)
    (lispm-auth--page-read prompt confirm lispm-auth-password-message)))

(defcustom lispm-auth-service-program nil
  "Absolute filename of the standalone LispM Auth crypto executable.
Nil uses prebuilt/<platform>/lispm-auth-service in this package, then the
fixed release installed by `lispm-auth-install-service'.  The service is
unavailable until an artifact is installed.  No PATH search,
shell, Lisp interpreter, or source-file fallback is used."
  :type '(choice (const :tag "Package executable" nil) file)
  :group 'lispm-auth)

(defconst lispm-auth-service-version "v0.2.8"
  "Fixed service release used by this client; never a moving latest URL.")

(defconst lispm-auth-service-sha256
  '(("darwin-arm64" . "883b7b863260f4c81e3739f9b0fb6948730f2c184cc614c8544b8347b2e3e4d7")
      ("linux-x86_64" . "fd974f8a1eea6a6b39c7e34e0285d1dd607e2b8ad9c952c231be6ddefb00104e")
      ("linux-arm64" . "e5d2bad8408e035fcf1956c6cc860b8857b6076d9f8960656cd9777190158677"))
  "Alist of (PLATFORM . SHA256) pins for the fixed service release.
Published assets were independently verified against the tested CI artifacts.
Never obtain trusted hashes from the same download as the executable.")

(defcustom lispm-auth-service-directory (locate-user-emacs-file "lispm-auth-service/")
  "Directory for explicitly installed, versioned service releases.
This is separate from the encrypted store.  Loading LispM Auth never downloads."
  :type 'directory :group 'lispm-auth)

(defun lispm-auth--installed-service-directory (platform)
  "Return the fixed release installation directory for PLATFORM."
  (expand-file-name (concat lispm-auth-service-version "/" platform "/")
                    lispm-auth-service-directory))

(defun lispm-auth--service-platform ()
  "Return the supported artifact platform name, or nil."
  (let ((os (pcase system-type ('darwin "darwin") ('gnu/linux "linux")))
        (arch (cond ((string-match-p "\\`\\(?:aarch64\\|arm64\\)" system-configuration)
                     "arm64")
                    ((string-match-p "\\`x86_64" system-configuration)
                     "x86_64"))))
    (let ((platform (and os arch (concat os "-" arch))))
      (and (member platform '("darwin-arm64" "linux-arm64" "linux-x86_64"))
           platform))))

(defun lispm-auth--require-service-platform ()
  "Return the supported platform, or explain why the service is unavailable."
  (or (lispm-auth--service-platform)
      (signal 'lispm-auth-unavailable
              (list (if (and (eq system-type 'darwin)
                             (string-match-p "\\`x86_64" system-configuration))
                        "Intel macOS is no longer supported; use native ARM64 Emacs on Apple Silicon"
                      "Unsupported platform; supported platforms are macOS ARM64, Linux x86_64 and Linux ARM64")))))

(defun lispm-auth--service-program ()
  "Resolve the standalone service executable, or signal unavailability."
  (let* ((platform (lispm-auth--require-service-platform))
         (packaged (and platform
                        (expand-file-name
                         (concat "prebuilt/" platform "/lispm-auth-service")
                         lispm-auth--package-directory)))
         (program (or lispm-auth-service-program
                      (and packaged (file-exists-p packaged) packaged)
                      (and platform
                           (expand-file-name "lispm-auth-service"
                                             (lispm-auth--installed-service-directory platform))))))
    (unless (and (stringp program)
                 (file-name-absolute-p program)
                 (not (file-remote-p program))
                 (file-regular-p program)
                 (file-executable-p program))
      (signal 'lispm-auth-unavailable
              '("Install the standalone service artifact or set lispm-auth-service-program to an absolute executable path")))
    program))

(defvar lispm-auth--service-verified nil
  "Cached `(PROGRAM . MTIME)' for a verified crypto service executable.")

(defun lispm-auth--service-cache-key (program)
  "Return cache key `(PROGRAM . MTIME)' for crypto service PROGRAM."
  (cons program (file-attribute-modification-time (file-attributes program))))

(defun lispm-auth--tar-number (text)
  "Read an unsigned octal USTAR numeric field TEXT, rejecting extensions."
  (let ((number (string-trim text "[ \0]+" "[ \0]+")))
    (unless (string-match-p "\\`[0-7]+\\'" number)
      (signal 'lispm-auth-error '("Invalid service archive number")))
    (string-to-number number 8)))

(defun lispm-auth--extract-service (archive directory)
  "Extract verified gzip USTAR ARCHIVE into empty DIRECTORY.
Only portable relative paths, regular files and directories are accepted.
No external archiver, symlinks, hardlinks, devices or archive extensions."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally archive)
    (unless (and (fboundp 'zlib-decompress-region)
                 (zlib-decompress-region (point-min) (point-max)))
      (signal 'lispm-auth-error '("Cannot decompress service archive")))
    (when (> (buffer-size) (* 128 1024 1024))
      (signal 'lispm-auth-error '("Service archive is too large")))
    (let ((position 1) (seen nil) (ended nil))
      (while (not ended)
        (when (> (+ position 511) (point-max))
          (signal 'lispm-auth-error '("Truncated service archive")))
        (let* ((header (buffer-substring position (+ position 512)))
               (name (car (split-string (substring header 0 100) "\0")))
               (size (unless (string= header (make-string 512 0))
                       (lispm-auth--tar-number (substring header 124 136)))))
          (if (null size)
              (progn
                (unless (and (>= (- (point-max) position) 1024)
                             (string-match-p "\\`\0*\\'"
                                             (buffer-substring position (point-max))))
                  (signal 'lispm-auth-error '("Invalid service archive trailer")))
                (setq ended t))
            (unless (and (string= (substring header 257 263) "ustar\0")
                         (string= (substring header 263 265) "00")
                         (string-match-p "\\`\0*\\'" (substring header 345 500))
                         (string-match-p "\\`[A-Za-z0-9_-][A-Za-z0-9_./+-]*\\'" name)
                         (not (member name seen))
                         (not (seq-some (lambda (part) (member part '("." ".." "")))
                                        (split-string (string-remove-suffix "/" name) "/")))
                         (memq (aref header 156) '(0 ?0 ?5)))
              (signal 'lispm-auth-error '("Unsafe service archive entry")))
            (let ((sum 0) (check (lispm-auth--tar-number (substring header 148 156))))
              (dotimes (i 512)
                (setq sum (+ sum (if (and (>= i 148) (< i 156)) 32 (aref header i)))))
              (unless (= sum check)
                (signal 'lispm-auth-error '("Invalid service archive checksum"))))
            (push name seen)
            (let ((file (expand-file-name name directory))
                  (start (+ position 512)))
              (when (> (+ start size) (point-max))
                (signal 'lispm-auth-error '("Truncated service archive entry")))
              (if (= (aref header 156) ?5)
                  (progn
                    (unless (zerop size)
                      (signal 'lispm-auth-error '("Invalid archive directory")))
                    (make-directory file t))
                (make-directory (file-name-directory file) t)
                (let ((coding-system-for-write 'no-conversion))
                  (write-region start (+ start size) file nil 'silent))
                (set-file-modes file (if (equal name "lispm-auth-service") #o700 #o600)))
              (setq position (+ start (* 512 (/ (+ size 511) 512)))))))))))

(defun lispm-auth--download-service (url file)
  "Download HTTPS URL to FILE on explicit installation only."
  (require 'url)
  (let ((url-request-extra-headers nil)
        (url-privacy-level 'paranoid))
    (url-copy-file url file t)))

(defun lispm-auth-install-service (&optional archive)
  "Install the fixed, SHA256-pinned service for this platform.
Interactively download only after confirmation; ARCHIVE supplies a local
release archive instead.  No valid pin means no network or extraction.
An existing installation is never overwritten."
  (interactive)
  (let* ((platform (lispm-auth--require-service-platform))
         (pin (cdr (assoc platform lispm-auth-service-sha256)))
         (destination (and platform (lispm-auth--installed-service-directory platform))))
    (unless (and platform (stringp pin)
                 (string-match-p "\\`[0-9a-f]\\{64\\}\\'" pin))
      (user-error "No verified %s service release pin is published for %s"
                  lispm-auth-service-version (or platform "this platform")))
    (when (or (file-exists-p (directory-file-name destination))
              (file-symlink-p (directory-file-name destination)))
      (user-error "Service installation already exists: %s" destination))
    (when (and (not archive) (called-interactively-p 'interactive)
               (not (yes-or-no-p (format "Download LispM Auth %s service? " lispm-auth-service-version))))
      (user-error "Service installation cancelled"))
    (make-directory (file-name-directory (directory-file-name destination)) t)
    (let ((temporary (make-temp-file "lispm-auth-release-"))
          (staging (make-temp-file
                    (expand-file-name ".install-" (file-name-directory
                                                   (directory-file-name destination))) t)))
      (unwind-protect
          (progn
            (if archive
                (copy-file archive temporary t)
              (lispm-auth--download-service
               (format "https://github.com/LispMachineLab/lispm-auth/releases/download/%s/lispm-auth-service-%s-%s.tar.gz"
                       lispm-auth-service-version lispm-auth-service-version platform)
               temporary))
            (when (> (file-attribute-size (file-attributes temporary)) (* 64 1024 1024))
              (signal 'lispm-auth-error '("Service download is too large")))
            (unless (equal pin (with-temp-buffer
                                (set-buffer-multibyte nil)
                                (insert-file-contents-literally temporary)
                                (secure-hash 'sha256 (current-buffer))))
              (signal 'lispm-auth-error '("Service archive SHA256 mismatch")))
            (lispm-auth--extract-service temporary staging)
            (let* ((lispm-auth-service-program (expand-file-name "lispm-auth-service" staging))
                   (probe (lispm-auth--service "random")))
              (unless (string-match-p "\\`[0-9a-f]\\{64\\}\\'" probe)
                (signal 'lispm-auth-error '("Installed service failed its probe"))))
            (rename-file staging (directory-file-name destination))
            (setq lispm-auth--service-verified nil)
            (message "LispM Auth service installed: %s" destination)
            destination)
        (delete-file temporary)
        (when (file-directory-p staging) (delete-directory staging t))))))

(defcustom lispm-auth-service-timeout 30
  "Maximum seconds for one crypto service request."
  :type 'number :group 'lispm-auth)

(defcustom lispm-auth-service-output-limit (* 4 1024 1024)
  "Maximum bytes accepted from the crypto service."
  :type 'integer :group 'lispm-auth)

(define-error 'lispm-auth-service-error "Crypto service rejected request" 'lispm-auth-error)
(define-error 'lispm-auth-service-auth-error "Crypto authentication failed" 'lispm-auth-service-error)

(defun lispm-auth--service (operation &rest fields)
  "Send OPERATION and hexadecimal FIELDS to a fresh crypto process.
Return its hexadecimal result.  Never retain or display its stderr."
  (let* ((program (lispm-auth--service-program))
         (request (concat (mapconcat #'identity (cons operation fields) "\t") "\n"))
         (output "") (overflow nil) (process nil) (stderr-process nil))
    (unwind-protect
        (with-timeout (lispm-auth-service-timeout
                       (setq lispm-auth--service-verified nil)
                       (signal 'lispm-auth-unavailable '("Crypto service timed out")))
          (condition-case nil
              (progn
                (setq stderr-process
                      (make-pipe-process :name "lispm-auth-stderr" :buffer nil
                                         :noquery t :coding 'no-conversion
                                         :filter (lambda (_process _data) nil)))
                (setq process
                      (make-process
                       :name "lispm-auth-service" :buffer nil :noquery t
                       :connection-type 'pipe :coding 'no-conversion
                       :command (list program)
                       :stderr stderr-process
                       :sentinel #'ignore
                       :filter (lambda (_process data)
                                 (if (> (+ (length output) (length data))
                                        lispm-auth-service-output-limit)
                                     (setq overflow t)
                                   (setq output (concat output data))))))
                (process-send-string process request)
                (process-send-eof process)
                (while (and (process-live-p process) (not overflow))
                  (accept-process-output process 0.1))
                ;; Drain any output delivered with process termination.
                (while (and (not overflow) (accept-process-output process 0.01)))
                (unless (and (not overflow) (eq (process-status process) 'exit)
                             (= (process-exit-status process) 0))
                  (setq lispm-auth--service-verified nil)
                  (signal 'lispm-auth-unavailable '("Crypto service failed")))
                (cond ((equal output "error\tauth\n")
                       (signal 'lispm-auth-service-auth-error nil))
                      ((member output '("error\tinvalid\n" "error\tinternal\n"))
                       (signal 'lispm-auth-service-error nil))
                      ((and (string-match "\\`ok\t\\([0-9a-f]*\\)\n\\'" output)
                            (zerop (% (length (match-string 1 output)) 2)))
                       (match-string 1 output))
                      (t
                       (setq lispm-auth--service-verified nil)
                       (signal 'lispm-auth-unavailable '("Invalid crypto service response")))))
            (file-error
             (setq lispm-auth--service-verified nil)
             (signal 'lispm-auth-unavailable '("Crypto service could not start")))))
      (let ((inhibit-quit t))
        (when (processp process) (delete-process process))
        (when (processp stderr-process) (delete-process stderr-process))
        (clear-string request)
        (clear-string output)))))

(defun lispm-auth--hex (text)
  (mapconcat (lambda (byte) (format "%02x" byte))
             (encode-coding-string text 'utf-8-unix) ""))

(defun lispm-auth--unhex (hex)
  (unless (and (zerop (% (length hex) 2))
               (string-match-p "\\`[0-9a-f]*\\'" hex))
    (error "LispM Auth: invalid native encoding"))
  (decode-coding-string
   (apply #'unibyte-string
          (cl-loop for i from 0 below (length hex) by 2
                   collect (string-to-number (substring hex i (+ i 2)) 16)))
   'utf-8-unix))

(defun lispm-auth--new-data-key ()
  (lispm-auth--service "random"))

;;;; The store's contents

(defun lispm-auth--write-ciphertext (ciphertext file)
  "Write CIPHERTEXT to FILE in one step, readable only by you; return FILE.
A failure leaves FILE as it was."
  (let* ((directory (file-name-directory file))
         (temporary (make-temp-file
                     (expand-file-name
                      (concat "." (file-name-nondirectory file) "-")
                      directory))))
    (unwind-protect
        (progn
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert ciphertext)
            (let ((coding-system-for-write 'no-conversion))
              (write-region (point-min) (point-max) temporary nil 'silent)))
          (set-file-modes temporary #o600)
          (rename-file temporary file t)
          file)
      (when (file-exists-p temporary)
        (ignore-errors (delete-file temporary))))))

(defun lispm-auth--read-data-key (password)
  (let ((blob (with-temp-buffer
                (insert-file-contents-literally (lispm-auth-key-file))
                (buffer-string))))
    (unless (string-match-p "\\`4c415701[0-9a-f]\\{176\\}\\'" blob)
      (signal 'lispm-auth-error '("Invalid wrapped key")))
    (condition-case nil
        (lispm-auth--service "unwrap" blob (lispm-auth--hex password))
      ;; Authentication failure also covers an intact-looking corrupted key.
      (lispm-auth-service-auth-error (signal 'lispm-auth-wrong-password nil)))))

(defun lispm-auth--write-data-key (key password)
  (let* ((file (lispm-auth-key-file))
         (directory (file-name-directory file))
         (new-directory (not (file-exists-p directory)))
         (wrapped (lispm-auth--service "wrap" key (lispm-auth--hex password)))
         (written nil))
    (unwind-protect
        (progn
          (make-directory directory t)
          (lispm-auth--write-ciphertext wrapped file)
          (setq written t))
      (when (and new-directory (not written) (file-directory-p directory))
        (ignore-errors (delete-directory directory)))))
  t)

(defun lispm-auth--id (id)
  "Return ID, a secret's name, as the string the store keeps.
LispM names a backend's key by a symbol; a caller may write the same
name as a string, and finding the secret should not depend on which."
  (cond ((stringp id) id)
        ((symbolp id) (symbol-name id))
        (t (format "%s" id))))

(defun lispm-auth--item-file (id)
  "Return the file the secret ID is kept in, one secret to a file."
  (expand-file-name
   (concat (secure-hash 'sha256
                        (encode-coding-string (lispm-auth--id id)
                                              'utf-8-unix))
           ".gpg")
   (lispm-auth--secrets-directory)))

(defun lispm-auth--item-text (id secret)
  "Return the text the file of secret ID, holding SECRET, keeps.
The name is inside the message too, so that a file put in another's
place is not read as the secret asked for."
  (prin1-to-string (cons id secret)))

(defun lispm-auth--read-item (id)
  (let ((file (lispm-auth--item-file id)))
    (when (file-exists-p file)
      (let* ((blob (with-temp-buffer (insert-file-contents-literally file) (buffer-string)))
             (text (lispm-auth--unhex
                    (lispm-auth--service "decrypt" lispm-auth--data-key
                                                    (lispm-auth--hex (lispm-auth--id id)) blob)))
             (read-eval nil)
             (pair (car (read-from-string text))))
        (unless (and (consp pair) (equal (car pair) (lispm-auth--id id)))
          (error "LispM Auth: invalid secret"))
        (cdr pair)))))

(defun lispm-auth--get (id &optional no-touch)
  "Return the secret ID the open store keeps, or nil.
When NO-TOUCH is non-nil, do not refresh the auto-lock idle timer."
  (when lispm-auth--unlocked
    (let ((secret (lispm-auth--read-item id)))
      (unless no-touch
        (lispm-auth--touch))
      secret)))

(defun lispm-auth-has-secret-p (id)
  "Return non-nil when the open store holds an encrypted secret for ID.
Checks without decrypting the ciphertext or extending the auto-lock timer."
  (lispm-auth--lock-if-stale)
  (and lispm-auth--unlocked
       (file-regular-p (lispm-auth--item-file id))
       t))

(defun lispm-auth--set (id secret)
  "Keep SECRET as ID in the open store; return non-nil when stored."
  (unless (stringp lispm-auth--data-key)
    (user-error "LispM Auth: the store is locked"))
  (let* ((id (lispm-auth--id id))
         (file (lispm-auth--item-file id))
         (directory (lispm-auth--secrets-directory)))
    (unless (file-directory-p directory)
      (make-directory directory t)
      (ignore-errors (set-file-modes directory #o700)))
    (lispm-auth--write-ciphertext
     (lispm-auth--service "encrypt" lispm-auth--data-key
                                    (lispm-auth--hex id)
                                    (lispm-auth--hex (lispm-auth--item-text id secret)))
     file)
    (lispm-auth--touch)
    t))

(defun lispm-auth--delete (id)
  "Remove ID from the open store; return non-nil when it was there."
  (when lispm-auth--unlocked
    (let ((file (lispm-auth--item-file id)))
      (when (file-exists-p file)
        (delete-file file)
        (lispm-auth--touch)
        t))))

;;;; Opening the store

(defun lispm-auth--check-store-format ()
  "Reject an unsupported or incomplete store without changing any files."
  (unless (file-exists-p (lispm-auth-key-file))
    (cond ((lispm-auth--legacy-store-p)
           (signal 'lispm-auth-error
                   '("Unsupported legacy OpenPGP store; automatic migration is not supported. Existing files were left unchanged")))
          ((lispm-auth-store-exists-p)
           (signal 'lispm-auth-error
                   '("Incomplete native store: wrapped key is missing; run M-x lispm-auth-reset-store to reset the store"))))))

(defun lispm-auth--open (password)
  "Return the store's data key, unwrapped with PASSWORD.
Signal `lispm-auth-wrong-password' when PASSWORD is not the one.
Unsupported old stores are never migrated or overwritten."
  (lispm-auth--check-store-format)
  (lispm-auth--read-data-key password))

(defun lispm-auth--create ()
  "Make a store with a new password; return non-nil when it was made."
  (lispm-auth--check-store-format)
  (when (lispm-auth-store-exists-p)
    (signal 'lispm-auth-error '("A store already exists")))
  (let* ((lispm-auth-password-message nil)
         (password (funcall lispm-auth-password-function
                            "New LispM password: " t)))
    (cond
     ((or (null password) (string-empty-p password))
      (message "LispM Auth: no password given, so no store was made")
      nil)
     ((string-match-p "\n" password)
      (user-error "LispM Auth: a password cannot span lines"))
     (t
      (let ((key (lispm-auth--new-data-key)))
        (condition-case err
            (progn
              (lispm-auth--write-data-key key password)
              (setq lispm-auth--data-key key
                    lispm-auth--unlocked t)
              (lispm-auth--touch)
              t)
          (error
           (ignore-errors (clear-string key))
           (signal (car err) (cdr err)))))))))

(defun lispm-auth--unlock-file ()
  "Ask for the store's password until it opens; return non-nil when it does.
The page also offers `C-p' to change the password and `C-r' to reset a
forgotten store after double confirmation and set a fresh password."
  (let ((attempt 0)
        (cancelled nil)
        (changing nil)
        (resetting nil)
        (wrong nil)
        (done nil)
        (password nil)
        (key nil)
        (lispm-auth-password-message nil))
    (while (and (not done) (not cancelled)
                (< attempt lispm-auth-password-attempts))
      (setq password (funcall lispm-auth-password-function "LispM password: "))
      (cond
       ((eq password 'change)
        (setq changing t
              done t))
       ((eq password 'reset)
        (if (lispm-auth-reset-store)
            (setq resetting t
                  done t)
          (setq lispm-auth-password-message nil)))
       ((or (null password) (string-empty-p password))
        (setq cancelled t))
       (t
        (condition-case nil
            (setq key (lispm-auth--open password)
                  done t)
          (lispm-auth-wrong-password
           (setq attempt (1+ attempt)
                 wrong t)
           (when (< attempt lispm-auth-password-attempts)
             (setq lispm-auth-password-message
                   (lispm-auth--tr "Wrong password.  Try again (%d of %d)."
                                   attempt lispm-auth-password-attempts))))))))
    (cond
     (resetting
      (lispm-auth--create))
     (changing
      ;; It asks for the old password first, then for the new one twice;
      ;; no password opens the store, and the start goes on as cancelled.
      (condition-case nil
          (and (lispm-auth-change-password) t)
        (user-error nil)))
     (done (setq lispm-auth--data-key key
                 lispm-auth--unlocked t)
           (lispm-auth--touch)
           t)
     ((and wrong (not cancelled))
      (user-error "LispM Auth: wrong password"))
     (t nil))))

(defun lispm-auth-unlock-window ()
  "Open the store using the windowed unlock dialog (for a solo application).
Return non-nil when the store is open, nil when the user gave no password."
  (interactive)
  (lispm-auth--check-store-format)
  (lispm-auth--lock-if-stale)
  (if (not (lispm-auth-locked-p))
      (progn (lispm-auth--touch) t)
    (let ((lispm-auth-page-windowed t))
      (if (and (not noninteractive)
               (display-graphic-p)
               (not (and (fboundp 'lispm-desktop-started-as-terminal-p)
                         (lispm-desktop-started-as-terminal-p)))
               (not (and (fboundp 'lispm-terminal-p)
                         (lispm-terminal-p)))
               (eq lispm-auth--page-show-function #'lispm-auth--page-show))
          (lispm-auth--call-in-window #'lispm-auth-unlock)
        (lispm-auth-unlock)))))

(defun lispm-auth--frame-depth-under (frame ancestor)
  "Return positive parent-chain depth of live FRAME under ANCESTOR, or nil."
  (when (and frame
             (frame-live-p frame)
             (not (eq frame ancestor)))
    (let ((parent (frame-parent frame))
          (seen (list frame))
          (depth 1))
      (while (and parent
                  (frame-live-p parent)
                  (not (eq parent ancestor))
                  (not (memq parent seen)))
        (push parent seen)
        (setq parent (frame-parent parent)
              depth (1+ depth)))
      (and (eq parent ancestor) depth))))

(defun lispm-auth--visible-descendant-frames (screen)
  "Return visible live frames whose `frame-parent' chain leads to SCREEN.
Frames are ordered outermost-first so parents become visible before nested
child frames on restore."
  (mapcar #'cdr
          (seq-sort-by #'car #'<
                       (seq-keep (lambda (f)
                                   (when-let* (((frame-live-p f))
                                               ((frame-visible-p f))
                                               (depth (lispm-auth--frame-depth-under
                                                       f screen)))
                                     (cons depth f)))
                                 (frame-list)))))

(defun lispm-auth-unlock-fullscreen ()
  "Open the store using the full-screen unlock page (for the desktop).
Return non-nil when the store is open, nil when the user gave no password."
  (interactive)
  (lispm-auth--check-store-format)
  (lispm-auth--lock-if-stale)
  (if (not (lispm-auth-locked-p))
      (progn (lispm-auth--touch) t)
    (let* ((lispm-auth-page-windowed nil)
           (lispm-auth--force-fullscreen t)
           (screen (and (fboundp 'lispm-desktop-apps-screen)
                        (lispm-desktop-apps-screen)))
           (use-screen (and (framep screen)
                            (frame-live-p screen)
                            (frame-visible-p screen)))
           (children (and use-screen
                          (lispm-auth--visible-descendant-frames screen))))
      (if use-screen
          (unwind-protect
              (progn
                (dolist (child (reverse children))
                  (ignore-errors (make-frame-invisible child t)))
                (with-selected-frame screen
                  (lispm-auth-unlock)))
            (dolist (child children)
              (when (frame-live-p child)
                (ignore-errors (make-frame-visible child)))))
        (lispm-auth-unlock)))))

(defun lispm-auth-unlock (&optional mode)
  "Open the store for this session, asking for its password once.
MODE may be `window' (open in a standalone 520x240 dialog window, for a
solo application), `fullscreen' (open on the full-screen lock page, for
the desktop), or nil (use `lispm-auth-page-windowed').
Return non-nil when it is open, nil when the user gave no password.
Make a store with a new password when there is none yet.  Signal
`user-error' when the password given is not the store's."
  (pcase mode
    ('window (lispm-auth-unlock-window))
    ('fullscreen (lispm-auth-unlock-fullscreen))
    (_
     (lispm-auth--check-store-format)
     (lispm-auth--lock-if-stale)
     (if (not (lispm-auth-locked-p))
         (progn (lispm-auth--touch) t)
       (let ((opened (if (lispm-auth-store-exists-p)
                         (lispm-auth--unlock-file)
                       (lispm-auth--create))))
         (when opened
           (unless lispm-auth--migrated
             (setq lispm-auth--migrated t)
             (lispm-auth--migrate))
           (setq opened t))
         opened)))))

(defun lispm-auth--prompt-allowed-p ()
  "Return non-nil when the store may ask for its password here."
  (not (and noninteractive
            (eq lispm-auth-password-function #'lispm-auth--read-password))))

(defun lispm-auth--check-current-password ()
  "Ask for the password the store has, and return non-nil when it opens it.
Ask again while it is wrong, as a start does.  The store stays as it is;
the password is only tried against it."
  (let ((attempt 0)
        (message nil)
        (ok nil))
    (while (and (not ok) (< attempt lispm-auth-password-attempts))
      (let ((password (let ((lispm-auth-password-message message))
                        (funcall lispm-auth-password-function
                                 "LispM password: "))))
        (cond
         ((or (null password) (string-empty-p password)
              (memq password '(change reset)))
          (setq attempt lispm-auth-password-attempts))
         (t
          (condition-case nil
              (progn (lispm-auth--open password)
                     (setq ok t))
            (lispm-auth-wrong-password
             (setq attempt (1+ attempt))
             (when (< attempt lispm-auth-password-attempts)
               (setq message
                     (lispm-auth--tr "Wrong password.  Try again (%d of %d)."
                                     attempt lispm-auth-password-attempts)))))))))
    ok))

(defun lispm-auth-change-password (&optional new-password)
  "Change the password that opens the store to NEW-PASSWORD.
With NEW-PASSWORD nil, the page asks for a new password twice.  The
store is first opened with the password it has — asking for it even when
it is open, so that a password given wrongly changes nothing; a store not
made yet is made with the new password.  Only the data key is wrapped
again: no secret is encrypted anew.  Return non-nil when the password
changed."
  (interactive)
  (lispm-auth--check-store-format)
  (let* ((store-exists (lispm-auth-store-exists-p))
         (lispm-auth--changing store-exists)
         (key nil))
    (when store-exists
      (unless (if lispm-auth--unlocked
                  (lispm-auth--check-current-password)
                (lispm-auth-unlock))
        (user-error "LispM Auth: the password was not given, so it is unchanged"))
      (setq key lispm-auth--data-key)
      (unless key
        (user-error "LispM Auth: the store is not open")))
    (let ((password (or new-password
                        (let ((lispm-auth-password-message nil))
                          (funcall lispm-auth-password-function
                                   "New LispM password: " t)))))
      (cond
       ((or (null password) (string-empty-p password))
        (user-error "LispM Auth: no password given, so it is unchanged"))
       ((string-match-p "\n" password)
        (user-error "LispM Auth: a password cannot span lines"))
       (t
        ;; The secrets are already encrypted with KEY; only it is rewrapped.
        (unless key
          (setq key (lispm-auth--new-data-key)))
        (lispm-auth--write-data-key key password)
        (unless lispm-auth--unlocked
          (setq lispm-auth--data-key key
                lispm-auth--unlocked t))
        (lispm-auth--touch)
        t)))))

(defun lispm-auth--ensure-open ()
  "Open the store, asking for its password, and return non-nil when it is.
An open store whose time ran out is locked before it is used again."
  (lispm-auth--lock-if-stale)
  (cond (lispm-auth--unlocked (lispm-auth--touch) t)
        ((not (lispm-auth--prompt-allowed-p)) nil)
        (t (lispm-auth-unlock))))

;;;; Moving backends' literal keys into the store

(defun lispm-auth--migrate ()
  "Move literal backend keys into the store, and save the backends.
Only keys kept as a string in `lispm-backends' move: a key from the
environment, an auth-source entry, a character's own endpoint or one
already in the store is left as it is."
  (when (and (boundp 'lispm-backends) lispm-backends
             (fboundp 'lispm-backend-secret-id))
    (let ((moved nil))
      (dolist (entry lispm-backends)
        (let* ((name (car entry))
               (backend (cdr entry))
               (key (plist-get backend :key)))
          (when (and (symbolp name)
                     (not (string-prefix-p "@" (symbol-name name)))
                     (stringp key)
                     (not (string-empty-p key))
                     (null (plist-get backend :key-env)))
            (let ((id (lispm-backend-secret-id name)))
              (condition-case err
                  (progn
                    (lispm-auth--set id key)
                    (plist-put backend :key (cons 'secret id))
                    (setq moved t))
                (error
                 (message "LispM Auth: cannot move %s's key into the store: %s"
                          name (error-message-string err))))))))
      (when moved
        (condition-case err
            (lispm-auth--save-backends)
          (error
           (message "LispM Auth: cannot save the backends: %s"
                    (error-message-string err))))))))

(defun lispm-auth--save-backends ()
  "Save `lispm-backends', so that a plaintext key leaves the Customize file."
  (cond ((fboundp 'lispm-settings-set)
         (lispm-settings-set 'lispm-backends lispm-backends t))
        ((fboundp 'customize-save-variable)
         (customize-save-variable 'lispm-backends lispm-backends))
        (t (customize-set-variable 'lispm-backends lispm-backends))))

;;;; Starting applications

(defun lispm-auth-start-apps (apps)
  "Open the store when one of APPS, applications, declares secret use.
APPS are symbols; a password is asked for once, and only when at least
one of them declares, so that an application that declares nothing
never touches the encrypted store.  When `desktop' is among APPS (and
Emacs was not started hidden as a solo application), use the full-screen
unlock page (`lispm-auth-unlock-fullscreen'); otherwise use the windowed
unlock dialog (`lispm-auth-unlock-window').  Return non-nil when the
store is open afterwards.  An error here is shown as a message and
answers nil, so that it cannot break the start of an application."
  (let ((desktop-p (and (or (memq 'desktop apps)
                            (and (fboundp 'lispm-desktop-started-as-terminal-p)
                                 (lispm-desktop-started-as-terminal-p))
                            (and (fboundp 'lispm-terminal-p)
                                 (lispm-terminal-p)))
                        (not lispm-auth-page-windowed)
                        (not (lispm-auth--started-hidden-p)))))
    (when (seq-some #'lispm-auth-app-requires-password-p apps)
      (let ((lispm-auth--starting-apps apps))
        (condition-case err
            (and (if desktop-p
                     (lispm-auth-unlock-fullscreen)
                   (lispm-auth-unlock-window))
                 t)
          (error
           (message "LispM Auth: %s" (error-message-string err))
           nil))))))

(defun lispm-auth-start-app (app)
  "Open the store at the start of APP, when APP declares secret use.
See `lispm-auth-start-apps'."
  (lispm-auth-start-apps (list app)))

;;;; The hooks LispM's core asks through

(defun lispm-auth--secret-get (id no-prompt)
  "Return the secret ID, as `lispm-secret-get-functions' asks.
NO-PROMPT non-nil asks for no password: answer nil while locked,
touch none of the encrypted data, and keep the auto-lock timer as it is."
  (lispm-auth--lock-if-stale)
  (cond
   (lispm-auth--unlocked (lispm-auth--get id no-prompt))
   (no-prompt nil)
   ((not (lispm-auth-store-exists-p)) nil)
   (t (when (lispm-auth--ensure-open)
        (lispm-auth--get id)))))

(defun lispm-auth--secret-exists (id)
  "Return non-nil when encrypted secret ID exists in the open store."
  (lispm-auth-has-secret-p id))

(defun lispm-auth--secret-set (id secret)
  "Keep SECRET as ID, as `lispm-secret-set-functions' asks.
Return non-nil when it was stored."
  (unless (stringp secret)
    (user-error "LispM Auth: a secret is a string"))
  (when (lispm-auth--ensure-open)
    (lispm-auth--set id secret)))

(defun lispm-auth--secret-delete (id)
  "Remove ID, as `lispm-secret-delete-functions' asks.
Return non-nil when it was there."
  (lispm-auth--lock-if-stale)
  (cond
   (lispm-auth--unlocked (lispm-auth--delete id))
   ((not (lispm-auth-store-exists-p)) nil)
   ((lispm-auth--ensure-open) (lispm-auth--delete id))))

(defun lispm-auth--secret-available ()
  "Return non-nil when LispM Auth can keep secrets here.
That is: the Common Lisp crypto service can run."
  (condition-case nil
      (let* ((program (lispm-auth--service-program))
             (key (lispm-auth--service-cache-key program)))
        (unless (equal lispm-auth--service-verified key)
          (lispm-auth--new-data-key)
          (setq lispm-auth--service-verified key))
        t)
    (error nil)))

(add-hook 'lispm-secret-get-functions #'lispm-auth--secret-get)
(add-hook 'lispm-secret-exists-functions #'lispm-auth--secret-exists)
(add-hook 'lispm-secret-set-functions #'lispm-auth--secret-set)
(add-hook 'lispm-secret-delete-functions #'lispm-auth--secret-delete)
(add-hook 'lispm-secret-available-functions #'lispm-auth--secret-available)

(provide 'lispm-auth)
;;; lispm-auth.el ends here
