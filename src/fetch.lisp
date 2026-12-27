;;;; fetch.lisp --- Event-driven downloads Emacs does not wait on

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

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

;;; Downloads URL into FILE via `curl' without polling: an async-signal-safe
;;; self-pipe wakes `poll(2)' immediately when either `curl' exits
;;; (`:status-hook' on `SIGCHLD') or the request's `cancel-token' fires.

(in-package #:lispm-kernel)

(defparameter *fetch-protocols* "=http,https"
  "The protocols curl may fetch with, and be redirected to, as its --proto
option takes them.")

(defun fetch-arguments (url file &key proxy timeout)
  "Return curl's arguments to download URL into FILE, through PROXY or
none, giving up after TIMEOUT seconds when given."
  (append (list "--fail" "--silent" "--show-error" "--location" "--compressed"
                "--proto" *fetch-protocols* "--proto-redir" *fetch-protocols*
                "--output" file)
          (if proxy
              (list "--proxy" proxy)
              (list "--noproxy" "*"))
          (when timeout
            (list "--max-time" (princ-to-string timeout)))
          (list "--url" url)))

(defun curl-failure (process)
  "Return why PROCESS, curl, failed: the last line it said, else its code."
  (let ((said (handler-case
                  (loop with last = nil
                        for line = (read-line (sb-ext:process-error process) nil nil)
                        while line
                        unless (zerop (length (string-trim " " line)))
                          do (setf last (string-trim " " line))
                        finally (return last))
                (stream-error () nil))))
    (or said (format nil "curl exited with code ~D" (sb-ext:process-exit-code process)))))

(defparameter *fetch-kill-seconds* 2
  "Seconds to wait after SIGTERM before sending SIGKILL to curl.")

(define-job (fetch :class :io) (input)
  "Download URL into FILE, through PROXY or none, in at most TIMEOUT
seconds; return FILE's size.  INPUT is a plist of them."
  (destructuring-bind (&key url file proxy (timeout 300)) input
    (check-type url string)
    (check-type file string)
    (check-type proxy (or null string))
    (check-type timeout (integer 1 3600))
    (checkpoint)
    (let* ((pipe (open-wakeup-pipe))
           (token (current-cancel-token))
           (process nil)
           (fetched nil))
      (unwind-protect
           (progn
             (setf process
                   (sb-ext:run-program
                    "curl" (fetch-arguments url file :proxy proxy :timeout timeout)
                    :search t :wait nil :input nil :output nil :error :stream
                    :external-format '(:utf-8 :replacement #\?)
                    :status-hook (lambda (proc)
                                   (unless (sb-ext:process-alive-p proc)
                                     (wakeup-poke pipe)))))
             (when token
               (register-cancel-hook token (lambda () (wakeup-poke pipe))))
             (loop while (sb-ext:process-alive-p process)
                   do (checkpoint)
                      (wait-wakeup-pipe pipe 1000))
             (checkpoint)
             (unless (eql (sb-ext:process-exit-code process) 0)
               (fetch-error "~A" (curl-failure process)))
             (prog1 (let ((st (lispm-kernel/files:file-stamp file)))
                      (if st (lispm-kernel/files:stamp-size st) 0))
               (setf fetched t)))
        (when process
          (stop-process process pipe *fetch-kill-seconds*)
          (sb-ext:process-close process))
        (close-wakeup-pipe pipe)
        (unless fetched
          (lispm-kernel/files:unlink-file-quietly file))))))
