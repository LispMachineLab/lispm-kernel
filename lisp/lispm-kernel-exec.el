;;; lispm-kernel-exec.el --- Programs run in the kernel, not in Emacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-kernel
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

;; A program Emacs runs, it forks itself to start, and reads what it
;; prints on its own thread; one it waits for, as with `call-process' or
;; `process-lines', freezes it until it exits: ps listing a thousand
;; processes, git describing a checkout.  The kernel's `exec' job runs
;; the program in the kernel instead, and Emacs hears how it went:
;;
;;   (lispm-kernel-exec "git" '("rev-parse" "HEAD")
;;                      (lambda (exit output errors) ...))
;;
;; The callback gets the program's exit code, or a sentence saying why it
;; did not run or exit, then what it printed to its standard output and
;; its standard error.  The program is found in `exec-path' and runs in
;; `default-directory' with `process-environment', as `call-process'
;; would run it.  Where no kernel that knows the job runs, or the program
;; or directory is not on this computer, Emacs runs it itself, in the
;; background, `lispm-kernel-exec-locally'.  The kernel is the one
;; `lispm-kernel-exec-runtime-function' returns, by default the desktop's.
;;
;; LispM runs its programs through `lispm-exec', lispm-agent's
;; (lispm-exec.el), which does not know the kernel:
;; `lispm-kernel-exec-mode' has it run them here, advising its
;; `lispm-exec-function', and turned off, gives them back.

;;; Code:

(require 'cl-lib)
(require 'lispm-kernel)

(defvar lispm-kernel-sessions-mode)
(defvar lispm-kernel-exec-mode)
(defvar lispm-exec-function)
(declare-function lispm-kernel-desktop-runtime "lispm-kernel-desktop" (&optional directory))

(defcustom lispm-kernel-exec-timeout 300
  "Seconds a program the kernel runs may take before it is stopped.
Nil lets it run for ever."
  :type '(choice (const :tag "Never" nil) integer) :group 'lispm-kernel)

(defvar lispm-kernel-exec-runtime-function #'lispm-kernel-exec-sessions-runtime
  "Function returning the runtime whose kernel runs programs, or nil for none.")

(defconst lispm-kernel-exec--owner 4
  "Fallback owner ID when no agent or session owner is supplied.")

(defconst lispm-kernel-exec--agent-owner-base 1000
  "Starting numeric kernel owner ID allocated for named agents or sessions.")

(defvar lispm-kernel-exec--owners (make-hash-table :test #'equal)
  "Map from named agent or session owner keys to integer kernel owner IDs.")

(defvar lispm-kernel-exec--next-owner lispm-kernel-exec--agent-owner-base
  "Next unassigned integer kernel owner ID for named owners.")

(defvar lispm-kernel-exec-owner nil
  "Dynamic owner key or integer used when `:owner' is omitted.")

(defun lispm-kernel-exec-owner-id (&optional owner)
  "Return the integer kernel owner ID for OWNER, falling back to default.
OWNER defaults to `lispm-kernel-exec-owner'.  Integers pass through
unchanged, named keys allocate a stable ID starting from
`lispm-kernel-exec--agent-owner-base', and nil uses the shared default."
  (let ((key (or owner lispm-kernel-exec-owner)))
    (cond ((null key) lispm-kernel-exec--owner)
          ((integerp key) key)
          (t (or (gethash key lispm-kernel-exec--owners)
                 (let ((id lispm-kernel-exec--next-owner))
                   (cl-incf lispm-kernel-exec--next-owner)
                   (puthash key id lispm-kernel-exec--owners)
                   id))))))

(defun lispm-kernel-exec-release-owner (owner)
  "Release any cached kernel owner ID mapping associated with OWNER."
  (when (and owner (not (integerp owner)))
    (remhash owner lispm-kernel-exec--owners)))

(defun lispm-kernel-exec--strip-owner (plist)
  "Return a fresh copy of PLIST without any `:owner' entry."
  (cl-loop for (key val) on plist by #'cddr
           unless (eq key :owner)
           append (list key val)))

(defun lispm-kernel-exec-sessions-runtime (&optional directory)
  "Return the agents' kernel for DIRECTORY in `lispm-kernel-sessions-mode'."
  (and (bound-and-true-p lispm-kernel-sessions-mode)
       (fboundp 'lispm-kernel-desktop-runtime)
       (condition-case nil
           (lispm-kernel-desktop-runtime directory)
         (wrong-number-of-arguments
          (and (not (and directory (file-remote-p directory)))
               (lispm-kernel-desktop-runtime))))))

(defalias 'lispm-kernel-exec--sessions-runtime #'lispm-kernel-exec-sessions-runtime)

(defun lispm-kernel-exec-runtime (&optional job directory)
  "Return a live runtime for DIRECTORY whose kernel knows JOB, or nil.
Public entry point for external callers (such as `lispm-agent' and
`lispm-desktop') so they do not depend on internal `lispm-kernel-exec--'
symbols."
  (when-let* ((runtime (and lispm-kernel-exec-runtime-function
                            (condition-case nil
                                (funcall lispm-kernel-exec-runtime-function directory)
                              (wrong-number-of-arguments
                               (funcall lispm-kernel-exec-runtime-function))))))
    (and (lispm-kernel-live-p runtime)
         (or (null directory) (lispm-kernel-same-host-p runtime directory))
         (memq (or job :exec) (plist-get (lispm-kernel-runtime-hello runtime) :jobs))
         runtime)))

(defalias 'lispm-kernel-exec--runtime #'lispm-kernel-exec-runtime)

(defun lispm-kernel-exec-environment (directory)
  "Return the environment Emacs gives a program it runs in DIRECTORY.
Normalizes `process-environment' so an earlier entry hides later entries of
the same name, a bare name without `=' removes it, and `PWD' is set to
DIRECTORY."
  (let ((seen (make-hash-table :test #'equal))
        (entries (list (concat "PWD=" (directory-file-name directory)))))
    (puthash "PWD" t seen)
    (dolist (entry process-environment)
      (let* ((equals (string-search "=" entry))
             (name (if equals (substring entry 0 equals) entry)))
        (unless (gethash name seen)
          (puthash name t seen)
          (when equals (push entry entries)))))
    (nreverse entries)))

(defalias 'lispm-kernel-exec--environment #'lispm-kernel-exec-environment)

(defconst lispm-kernel-exec--host-variables
  '("PATH" "HOME" "USER" "LOGNAME" "SHELL" "TMPDIR" "PWD" "OLDPWD" "SHLVL" "_"
    "COMSPEC" "SYSTEMROOT" "USERPROFILE" "APPDATA" "LOCALAPPDATA"
    "TEMP" "TMP" "PATHEXT" "WINDIR")
  "Environment variables owned by the host running the kernel.")

(defun lispm-kernel-exec-remote-environment (local-directory)
  "Return environment overrides for a remote kernel in LOCAL-DIRECTORY.
Host-owned variables such as `PATH' and `HOME' are omitted so the remote
host's environment is preserved, while `PWD' is set to LOCAL-DIRECTORY."
  (let ((seen (make-hash-table :test #'equal))
        (entries (list (concat "PWD=" (directory-file-name local-directory)))))
    (dolist (name lispm-kernel-exec--host-variables)
      (puthash name t seen))
    (dolist (entry process-environment)
      (let* ((equals (string-search "=" entry))
             (name (if equals (substring entry 0 equals) entry)))
        (unless (gethash name seen)
          (puthash name t seen)
          (when equals (push entry entries)))))
    (nreverse entries)))

(defalias 'lispm-kernel-exec--remote-environment #'lispm-kernel-exec-remote-environment)

(defun lispm-kernel-exec-call (callback &rest arguments)
  "Call CALLBACK with ARGUMENTS, demoting any signaled error."
  (with-demoted-errors "lispm-kernel-exec: %S"
    (apply callback arguments)))

(defalias 'lispm-kernel-exec--call #'lispm-kernel-exec-call)

;;;; In Emacs

(cl-defun lispm-kernel-exec-locally (program args callback &key input timeout on-output combine-error)
  "Run PROGRAM with ARGS as a process of Emacs's own, in the background.
CALLBACK, ARGS, INPUT, TIMEOUT, ON-OUTPUT and COMBINE-ERROR are as
`lispm-kernel-exec' has them."
  (let ((output (generate-new-buffer " *lispm-kernel-exec*" t))
        (errors (unless combine-error (generate-new-buffer " *lispm-kernel-exec errors*" t)))
        stderr timer)
    (condition-case err
        (let ((process
               (make-process
                :name program :buffer output :command (cons program args)
                :connection-type 'pipe :noquery t :coding 'utf-8
                :stderr (and errors
                             (setq stderr (make-pipe-process :name (concat program " errors") :buffer errors
                                                             :noquery t :coding 'utf-8 :sentinel #'ignore)))
                :filter (and on-output
                             (lambda (proc chunk)
                               (when (buffer-live-p (process-buffer proc))
                                 (with-current-buffer (process-buffer proc)
                                   (goto-char (point-max))
                                   (insert chunk)))
                               (lispm-kernel-exec-call on-output chunk)))
                :sentinel
                (lambda (process _event)
                  (when (and (not (process-live-p process)) (buffer-live-p output))
                    (when timer (cancel-timer timer))
                    (when stderr
                      ;; What it said last, read before its pipe goes.
                      (while (accept-process-output stderr 0 nil t))
                      (delete-process stderr))
                    (let ((exit (cond ((process-get process 'timed-out)
                                       (format "%s did not finish in %ss" program timeout))
                                      ((eq (process-status process) 'exit)
                                       (process-exit-status process))
                                      (t (format "%s ended by signal %s" program (process-exit-status process)))))
                          (printed (with-current-buffer output (buffer-string)))
                          (said (if errors (with-current-buffer errors (buffer-string)) "")))
                      (kill-buffer output)
                      (when errors (kill-buffer errors))
                      (lispm-kernel-exec-call callback exit printed said)))))))
          (when timeout
            (setq timer
                  (run-at-time timeout nil
                               (lambda ()
                                 (when (process-live-p process)
                                   (process-put process 'timed-out t)
                                   (ignore-errors (kill-process process)))))))
          ;; A program may be gone before it is sent its input, or the
          ;; end of it, as one reading none, as diff, may be: its
          ;; sentinel then says how it went, later.
          (ignore-errors
            (when input
              (process-send-string process input))
            (process-send-eof process)))
      (error (when timer (cancel-timer timer))
             (when (process-live-p stderr) (delete-process stderr))
             (kill-buffer output)
             (when errors (kill-buffer errors))
             ;; Never before the caller has its answer back.
             (run-at-time 0 nil #'lispm-kernel-exec-call callback (error-message-string err) "" "")))
    nil))

;;;; In the kernel

(defun lispm-kernel-exec-finish (program callback status value output)
  "Pass final outcome STATUS and VALUE of PROGRAM with OUTPUT to CALLBACK.
Translates kernel job settlement forms (`success', `failed', or other
statuses) into the `(EXIT-OR-ERROR STDOUT STDERR)' callback contract."
  (pcase (cons status value)
    (`(success . (:exit ,code :stderr ,said))
     (lispm-kernel-exec-call callback code output said))
    (`(success . (:signal ,signal :stderr ,said))
     (lispm-kernel-exec-call callback (format "%s ended by signal %s" program signal) output said))
    (`(failed . ,why)
     (lispm-kernel-exec-call callback (format "%s" why) output ""))
    (_ (lispm-kernel-exec-call callback (format "%s: %s" program (if value (list status value) status))
                               output ""))))

(defalias 'lispm-kernel-exec--finish #'lispm-kernel-exec-finish)

(cl-defun lispm-kernel-exec-submit (program args callback fallback
                                    &key input timeout on-output combine-error owner)
  "Submit PROGRAM with ARGS to the kernel and invoke CALLBACK when it ends.
Return a zero-argument cancellation function when accepted, or nil when no
eligible kernel runs or PROGRAM is missing.  INPUT, TIMEOUT, ON-OUTPUT and
COMBINE-ERROR configure standard input, time limit and streaming output.
OWNER identifies the submitting agent or session for admission quota
isolation.  When rejected for capacity, delegate to FALLBACK."
  (let* ((directory (expand-file-name default-directory))
         (remote (file-remote-p directory))
         (runtime (lispm-kernel-exec-runtime :exec directory))
         (local-cwd (and runtime (directory-file-name (lispm-kernel-local-path directory))))
         (local-program (and runtime (stringp program)
                             (or (not (file-remote-p program))
                                 (equal (file-remote-p program) remote))
                             (lispm-kernel-local-path program)))
         (search (and remote local-program (not (string-search "/" local-program)) t))
         (file (and runtime
                    (if remote
                        (and (stringp local-program)
                             (not (string-empty-p local-program))
                             (if search
                                 local-program
                               (expand-file-name local-program local-cwd)))
                      (and (file-directory-p directory)
                           (when-let* ((found (executable-find program)))
                             (and (file-name-absolute-p found)
                                  (expand-file-name found))))))))
    (when (and runtime file)
      (let ((environment process-environment)
            (effective-timeout (or timeout lispm-kernel-exec-timeout))
            (chunks nil)
            (aborted nil)
            id)
        (condition-case nil
            (progn
              (setq id
                    (lispm-kernel-submit
                     runtime 'exec
                     (list :program file :args args :cwd local-cwd
                           :env (if remote
                                    (lispm-kernel-exec-remote-environment local-cwd)
                                  (lispm-kernel-exec-environment directory))
                           :env-inherit (and remote t)
                           :search search
                           :stdin input
                           :timeout effective-timeout
                           :combine-error (and combine-error t))
                     :owner (lispm-kernel-exec-owner-id owner)
                     ;; The kernel stops the program first, and says so.
                     :timeout (and effective-timeout (+ effective-timeout 10))
                     :on-result
                     (lambda (kind value)
                       (unless aborted
                         (pcase kind
                           ('chunk
                            (push value chunks)
                            (when on-output
                              (lispm-kernel-exec-call on-output value)))
                           ('rejected
                            (let ((default-directory directory)
                                  (process-environment environment)
                                  (keys nil))
                              (when combine-error (setq keys (plist-put keys :combine-error combine-error)))
                              (when on-output (setq keys (plist-put keys :on-output on-output)))
                              (when timeout (setq keys (plist-put keys :timeout timeout)))
                              (when input (setq keys (plist-put keys :input input)))
                              (apply fallback program args callback keys)))
                           (_ (lispm-kernel-exec-finish program callback kind value
                                                        (apply #'concat (nreverse chunks)))))))))
              (lambda ()
                (setq aborted t)
                (lispm-kernel-cancel runtime id)))
          ;; The kernel went away meanwhile, or ARGS cannot go to it.
          (error nil))))))

(defalias 'lispm-kernel-exec--submit #'lispm-kernel-exec-submit)

;;;###autoload
(cl-defun lispm-kernel-exec (program args callback &key input timeout on-output combine-error owner)
  "Run PROGRAM with ARGS in the kernel, then call CALLBACK with how it went.
CALLBACK gets the exit code, an integer, or a string saying why PROGRAM
did not run or exit, then what it printed to its standard output and its
standard error, strings read as UTF-8; it is called later, never before
this returns.  PROGRAM is found in variable `exec-path' and runs in
`default-directory' with `process-environment', reading INPUT, a string,
when given, else nothing.  ON-OUTPUT receives each stdout chunk as it
arrives, COMBINE-ERROR merges stderr into stdout, and OWNER scopes
admission quotas per agent or session.  ARGS are strings.
Where no kernel knowing the `exec' job runs, see
`lispm-kernel-exec-runtime-function', or PROGRAM or `default-directory'
is not on this computer, Emacs runs it via `lispm-kernel-exec-locally'.
The kernel stops a program running past TIMEOUT (by default
`lispm-kernel-exec-timeout')."
  (unless (lispm-kernel-exec-submit program args callback #'lispm-kernel-exec-locally
                                    :input input :timeout timeout
                                    :on-output on-output :combine-error combine-error
                                    :owner owner)
    (lispm-kernel-exec-locally program args callback
                               :input input :timeout timeout
                               :on-output on-output :combine-error combine-error))
  nil)

;;;; HTTP streaming and parallel file search in the kernel

(cl-defun lispm-kernel-http-stream (url headers body on-chunk on-finish &key curl fallback owner)
  "POST BODY to URL with HEADERS in the kernel's `http-stream' job.
ON-CHUNK is called with each UTF-8 text chunk as it arrives; ON-FINISH
is called once at the end with the complete output (or stderr if output
is empty).  OWNER scopes kernel admission quotas per agent or session.
When the kernel rejects the request for capacity and FALLBACK is given,
call FALLBACK with no arguments.  Return a zero-argument cancellation
function when the kernel took the request, or nil when it cannot."
  (when-let* ((runtime (lispm-kernel-exec-runtime :http-stream)))
    (let ((chunks nil)
          (aborted nil)
          (fallback-proc nil)
          id)
      (condition-case nil
          (progn
            (setq id
                  (lispm-kernel-submit
                   runtime 'http-stream
                   (list :url url :headers headers :body body
                         :curl (or (and curl (executable-find curl)) curl "curl")
                         :speed-time 600
                         :env (lispm-kernel-exec-environment
                               (if (file-remote-p default-directory)
                                   temporary-file-directory
                                 (expand-file-name default-directory))))
                   :owner (lispm-kernel-exec-owner-id owner)
                   :timeout 920
                   :on-result
                   (lambda (kind value)
                     (unless aborted
                       (pcase kind
                         ('chunk
                          (push value chunks)
                          (when on-chunk
                            (lispm-kernel-exec-call on-chunk value)))
                         ((and 'rejected (guard fallback))
                          (setq fallback-proc (funcall fallback)))
                         ('success
                          (let ((output (apply #'concat (nreverse chunks)))
                                (stderr (plist-get value :stderr)))
                            (lispm-kernel-exec-call
                             on-finish
                             (if (and (string-empty-p output) (stringp stderr))
                                 stderr
                               output))))
                         (_
                          (let ((output (apply #'concat (nreverse chunks))))
                            (lispm-kernel-exec-call
                             on-finish
                             (if (string-empty-p output)
                                 (format "http-stream %s: %s" kind (or value ""))
                               output)))))))))
            (lambda ()
              (setq aborted t)
              (if (processp fallback-proc)
                  (progn
                    (process-put fallback-proc 'lispm-aborted t)
                    (ignore-errors (delete-process fallback-proc)))
                (lispm-kernel-cancel runtime id))))
        (error nil)))))

(defun lispm-kernel-exec--search-result (runtime value)
  "Re-attach RUNTIME's host prefix to file paths in search-files VALUE."
  (if (not (and (lispm-kernel-runtime-p runtime) (lispm-kernel-runtime-host runtime)))
      value
    (let ((items (mapcar (lambda (item)
                           (let ((copy (copy-sequence item)))
                             (when-let* ((file (plist-get copy :file)))
                               (setq copy (plist-put copy :file (lispm-kernel-host-path runtime file))))
                             copy))
                         (plist-get value :items))))
      (list :items items :large (plist-get value :large)))))

(cl-defun lispm-kernel-search-files (files pattern case-fold callback
                                     &key glob glob-dir open-files
                                     max-file-size max-matches owner)
  "Search FILES for PATTERN in the kernel's `search-files' job.
When CASE-FOLD is non-nil, match case-insensitively.  GLOB, GLOB-DIR,
OPEN-FILES, MAX-FILE-SIZE and MAX-MATCHES filter and bound the scan.
OWNER identifies the agent or session for admission quota isolation.
Call CALLBACK with (:items ITEMS :large LARGE) on success, or (:error WHY)
if the job fails or is rejected.  Return a zero-argument cancellation
function when the kernel took the request, or nil when it cannot."
  (when (and (consp files) (stringp (car files)))
    (let ((host (file-remote-p (car files))))
      (when-let* (((cl-every (lambda (f) (and (stringp f) (equal (file-remote-p f) host))) files))
                  (runtime (lispm-kernel-exec-runtime :search-files (car files))))
        (let ((aborted nil)
              (local-files (mapcar #'lispm-kernel-local-path files))
              (local-open (mapcar #'lispm-kernel-local-path
                                  (cl-remove-if-not
                                   (lambda (f) (and (stringp f) (equal (file-remote-p f) host)))
                                   open-files)))
              id)
          (condition-case nil
              (progn
                (setq id
                      (lispm-kernel-submit
                       runtime 'search-files
                       (list :files local-files
                             :pattern pattern
                             :case-fold (and case-fold t)
                             :glob glob
                             :glob-dir glob-dir
                             :open-files local-open
                             :max-file-size (or max-file-size 1048576)
                             :max-matches (or max-matches 200))
                       :owner (lispm-kernel-exec-owner-id owner)
                       :timeout 120
                       :on-result
                       (lambda (kind value)
                         (unless aborted
                           (pcase kind
                             ('chunk nil)
                             ('success (lispm-kernel-exec-call
                                        callback (lispm-kernel-exec--search-result runtime value)))
                             (_ (lispm-kernel-exec-call callback (list :error (or value kind)))))))))
                (lambda ()
                  (setq aborted t)
                  (lispm-kernel-cancel runtime id)))
            (error nil)))))))

(defun lispm-kernel-exec--delta-kind (kw)
  "Convert wire keyword KW (`:text', `:thinking', `:tool', etc.) to symbol."
  (pcase kw
    (:text 'text)
    (:thinking 'thinking)
    (:tool 'tool)
    (:tool-input 'tool-input)
    (_ (if (keywordp kw) (intern (substring (symbol-name kw) 1)) kw))))

(cl-defun lispm-kernel-llm-stream (dialect url headers body on-delta on-done
                                   &key curl coalesce fallback owner)
  "POST BODY to URL in the kernel's `llm-stream' job for DIALECT.
ON-DELTA receives (KIND VALUE) with KIND one of `text', `thinking', `tool',
or `tool-input'.  ON-DONE receives the canonical kernel result plist once.
COALESCE defaults to t.  FALLBACK and OWNER behave as in
`lispm-kernel-http-stream'.  Return a cancellation function or nil."
  (when-let* ((runtime (lispm-kernel-exec-runtime :llm-stream)))
    (let ((aborted nil)
          (fallback-proc nil)
          id)
      (condition-case nil
          (progn
            (setq id
                  (lispm-kernel-submit
                   runtime 'llm-stream
                   (list :dialect (if (eq dialect 'openai) :openai :anthropic)
                         :url url
                         :headers headers
                         :body body
                         :curl (or (and curl (executable-find curl)) curl "curl")
                         :speed-time 600
                         :coalesce (if (null coalesce) nil t)
                         :env (lispm-kernel-exec-environment
                               (if (file-remote-p default-directory)
                                   temporary-file-directory
                                 (expand-file-name default-directory))))
                   :owner (lispm-kernel-exec-owner-id owner)
                   :timeout 920
                   :on-result
                   (lambda (kind value)
                     (unless aborted
                       (pcase kind
                         ('chunk
                          (when (and on-delta (consp value) (eq (car value) :delta))
                            (lispm-kernel-exec-call
                             on-delta
                             (lispm-kernel-exec--delta-kind (nth 1 value))
                             (nth 2 value))))
                         ((and 'rejected (guard fallback))
                          (setq fallback-proc (funcall fallback)))
                         ('success
                          (lispm-kernel-exec-call on-done value))
                         ('cancelled nil)
                         (_
                          (lispm-kernel-exec-call
                           on-done
                           (list :ok nil :status 0 :type "network_error"
                                 :message (format "llm-stream %s: %s" kind (or value ""))))))))))
            (lambda ()
              (setq aborted t)
              (if (processp fallback-proc)
                  (progn
                    (process-put fallback-proc 'lispm-aborted t)
                    (ignore-errors (delete-process fallback-proc)))
                (lispm-kernel-cancel runtime id))))
        (error nil)))))

;;;; Agent control-plane client helpers

(defun lispm-kernel-agent-available-p (&optional runtime)
  "Return non-nil when RUNTIME (or active exec runtime) supports `:agent-actors'."
  (let ((rt (or runtime (lispm-kernel-exec-runtime :exec))))
    (and (lispm-kernel-feature-p rt :agent-actors) rt)))

(defun lispm-kernel-agent-start (runtime session config)
  "Initialize or update agent SESSION in RUNTIME with CONFIG plist."
  (lispm-kernel-send-control runtime `(agent-start ,session ,config)))

(defun lispm-kernel-agent-turn (runtime session input)
  "Start a turn for SESSION in RUNTIME with INPUT plist."
  (lispm-kernel-send-control runtime `(agent-turn ,session ,input)))

(defun lispm-kernel-agent-cancel (runtime session)
  "Cancel active work of agent SESSION in RUNTIME."
  (lispm-kernel-send-control runtime `(agent-cancel ,session)))

(defun lispm-kernel-agent-effect-reply (runtime session effect-id status result)
  "Send Emacs effect reply for SESSION's EFFECT-ID to RUNTIME."
  (lispm-kernel-send-control runtime `(agent-effect-reply ,session ,effect-id ,status ,result)))

(defun lispm-kernel-agent-approval-decision (runtime session call-id decision &optional reason)
  "Send approval DECISION for SESSION's CALL-ID with optional REASON to RUNTIME."
  (lispm-kernel-send-control
   runtime
   (if reason
       `(agent-approval-decision ,session ,call-id ,decision :reason ,reason)
     `(agent-approval-decision ,session ,call-id ,decision))))

(defun lispm-kernel-agent-viewport-subscribe (runtime session mode)
  "Set RUNTIME viewport subscription MODE (`:visible' or `:hidden') for SESSION."
  (lispm-kernel-send-control runtime `(agent-viewport-subscribe ,session ,mode)))

(defun lispm-kernel-agent-resync (runtime session &optional since-seq)
  "Request snapshot and events since SINCE-SEQ for SESSION from RUNTIME."
  (lispm-kernel-send-control
   runtime
   (if since-seq
       `(agent-resync ,session :since-seq ,since-seq)
     `(agent-resync ,session))))

(defun lispm-kernel-agent-list (runtime)
  "Request a summary list of live agent sessions in RUNTIME."
  (lispm-kernel-send-control runtime '(agent-list)))

(defun lispm-kernel-agent-stop (runtime session)
  "Stop and remove agent SESSION from RUNTIME."
  (lispm-kernel-send-control runtime `(agent-stop ,session)))

;;;; lispm-agent's programs

(defun lispm-kernel-exec--around (original program args callback &rest keys)
  "Run PROGRAM with ARGS in the kernel, else call ORIGINAL with CALLBACK and KEYS."
  (or (apply #'lispm-kernel-exec-submit program args callback original keys)
      (apply original program args callback (lispm-kernel-exec--strip-owner keys))))

(defun lispm-kernel-exec-enabled-p ()
  "Return non-nil when `lispm-kernel-exec-mode' is active for `lispm-exec'.
Checks that `lispm-kernel-exec-mode' is enabled and, when `lispm-exec-function'
is bound to a function, that `lispm-kernel-exec--around' is still installed on
it."
  (and (bound-and-true-p lispm-kernel-exec-mode)
       (or (not (boundp 'lispm-exec-function))
           (not (functionp lispm-exec-function))
           (advice-function-member-p 'lispm-kernel-exec--around lispm-exec-function))
       t))

(defun lispm-kernel-exec--hook ()
  "Advise `lispm-exec-function' while the mode is on and it is there."
  (when (and lispm-kernel-exec-mode (boundp 'lispm-exec-function))
    (add-function :around lispm-exec-function #'lispm-kernel-exec--around)))

;;;###autoload
(define-minor-mode lispm-kernel-exec-mode
  "Have the kernel run the programs LispM runs in the background.
LispM runs them through `lispm-exec', which the mode advises: the kernel
`lispm-kernel-exec-runtime-function' returns, by default the agents'
while `lispm-kernel-sessions-mode' runs it, runs them; while none that
knows the `exec' job runs, `lispm-exec' runs them as without the mode."
  :global t :group 'lispm-kernel
  (if lispm-kernel-exec-mode
      (if (boundp 'lispm-exec-function)
          (lispm-kernel-exec--hook)
        (with-eval-after-load 'lispm-exec (lispm-kernel-exec--hook)))
    (when (boundp 'lispm-exec-function)
      (remove-function lispm-exec-function #'lispm-kernel-exec--around))))

(defun lispm-kernel-exec-unload-function ()
  "Give `lispm-exec' its programs back before `unload-feature' runs."
  (when lispm-kernel-exec-mode (lispm-kernel-exec-mode -1))
  nil)

(provide 'lispm-kernel-exec)
;;; lispm-kernel-exec.el ends here
