;;; lispm-kernel-acp.el --- Offload ACP JSON-RPC transports to lispm-kernel  -*- lexical-binding: t; -*-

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

;; Offload `acp.el' (used by `agent-shell') child process I/O and NDJSON
;; parsing to `lispm-kernel''s `P_acp' multiplexed proxy.
;;
;; When `lispm-kernel-acp-mode' is enabled and a local `lispm-kernel'
;; advertising the `:acp-proxy' feature is running, local ACP clients
;; run their agent subprocesses inside the kernel instead of Emacs:
;;
;;   - Incoming NDJSON is parsed off Emacs's main thread.
;;   - Consecutive `agent_message_chunk' and `agent_thought_chunk' text
;;     deltas are coalesced in the kernel within `lispm-kernel-acp-coalesce-ms'
;;     and delivered as pre-structured S-expressions, avoiding Emacs JSON
;;     parsing and O(N^2) queue appends during streaming bursts.
;;   - Control responses, tool calls, and non-text chunks flush pending
;;     deltas strictly in order and pass through losslessly.
;;   - Remote (TRAMP) directories or environments without a live `:acp-proxy'
;;     kernel fall back transparently to native `acp.el'.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'lispm-kernel)
(require 'lispm-kernel-exec)

(defvar acp--jsonrpc-version)
(defvar acp-logging-enabled)

(declare-function acp--parse-json "acp" (json))
(declare-function acp--serialize-json "acp" (object))
(declare-function acp--make-message "acp" (&rest args))
(declare-function acp--route-incoming-message "acp" (&rest args))
(declare-function acp--route-stderr-line "acp" (&rest args))
(declare-function acp--fail-pending-requests "acp" (&rest args))
(declare-function acp--log "acp" (client label format-string &rest args))
(declare-function acp--log-traffic "acp" (client direction kind message))

(defcustom lispm-kernel-acp-coalesce-ms 16
  "Milliseconds to coalesce consecutive ACP text or thought chunks in the kernel.
Set to 0 to disable coalescing while keeping off-thread NDJSON parsing."
  :type 'integer
  :group 'lispm-kernel)

(defcustom lispm-kernel-acp-coalesce-max-chars 65536
  "Character threshold that flushes a coalesced ACP chunk immediately."
  :type 'integer
  :group 'lispm-kernel)

(defcustom lispm-kernel-acp-sync-timeout 30.0
  "Seconds a synchronous ACP request waits before timing out."
  :type 'number
  :group 'lispm-kernel)

(defvar lispm-kernel-acp-runtime-function #'lispm-kernel-acp--default-runtime
  "Function returning a live runtime supporting `:acp-proxy', or nil.")

(cl-defstruct (lispm-kernel-acp--session
               (:constructor lispm-kernel-acp--make-session
                (&key id runtime client))
               (:copier nil))
  "Bookkeeping for one ACP client proxied by `lispm-kernel'."
  (id 0 :type integer :read-only t)
  (runtime nil :read-only t)
  (client nil :read-only t)
  (pid nil)
  (live t :type boolean))

(defvar lispm-kernel-acp--next-id 1
  "Next monotonically increasing ACP proxy session ID.")

(defvar lispm-kernel-acp--sessions (make-hash-table :test #'eql)
  "Map from integer ACP proxy session ID to `lispm-kernel-acp--session'.")

(defvar lispm-kernel-acp--client-sessions (make-hash-table :test #'eq :weakness 'key)
  "Weak map from `acp.el' client alist to `lispm-kernel-acp--session'.")

(defun lispm-kernel-acp--runtime-supports-p (runtime)
  "Return non-nil when RUNTIME is live and advertises `:acp-proxy'."
  (and runtime
       (lispm-kernel-live-p runtime)
       (memq :acp-proxy (plist-get (lispm-kernel-runtime-hello runtime) :features))
       t))

(defun lispm-kernel-acp--default-runtime (&optional directory)
  "Return a live local kernel runtime supporting `:acp-proxy' for DIRECTORY."
  (unless (and directory (file-remote-p directory))
    (when-let* ((runtime (and lispm-kernel-exec-runtime-function
                              (condition-case nil
                                  (funcall lispm-kernel-exec-runtime-function directory)
                                (wrong-number-of-arguments
                                 (funcall lispm-kernel-exec-runtime-function))))))
      (when (lispm-kernel-acp--runtime-supports-p runtime)
        runtime))))

(defun lispm-kernel-acp--runtime (&optional directory)
  "Return a live kernel runtime for DIRECTORY supporting `:acp-proxy', or nil."
  (when lispm-kernel-acp-runtime-function
    (let ((runtime (condition-case nil
                       (funcall lispm-kernel-acp-runtime-function directory)
                     (wrong-number-of-arguments
                      (funcall lispm-kernel-acp-runtime-function)))))
      (when (lispm-kernel-acp--runtime-supports-p runtime)
        runtime))))

(defun lispm-kernel-acp--client-session (client)
  "Return the live `lispm-kernel-acp--session' attached to CLIENT, or nil."
  (let ((session (and client (gethash client lispm-kernel-acp--client-sessions))))
    (when (and (lispm-kernel-acp--session-p session)
               (lispm-kernel-acp--session-live session)
               (lispm-kernel-live-p (lispm-kernel-acp--session-runtime session)))
      session)))

(defun lispm-kernel-acp--client-started-p (orig-fn client)
  "Advice for `acp--client-started-p' recognizing kernel-proxied CLIENT."
  (or (not (null (lispm-kernel-acp--client-session client)))
      (funcall orig-fn client)))

(defun lispm-kernel-acp--make-text-chunk-object (session-id update text)
  "Build an ACP `session/update' alist for SESSION-ID, UPDATE, and TEXT."
  `((jsonrpc . ,(if (boundp 'acp--jsonrpc-version) acp--jsonrpc-version "2.0"))
    (method . "session/update")
    (params . ((sessionId . ,session-id)
               (update . ((sessionUpdate . ,update)
                          (content . ((type . "text")
                                      (text . ,text)))))))))

(defun lispm-kernel-acp--route-object (client object raw-json)
  "Deliver parsed ACP OBJECT and RAW-JSON into CLIENT's handlers."
  (let ((print-circle t)
        (print-level 25)
        (print-length 200))
    (acp--route-incoming-message
     :message (acp--make-message :json raw-json :object object)
     :client client
     :on-notification
     (lambda (notification)
       (dolist (handler (map-elt client :notification-handlers))
         (condition-case-unless-debug err
             (funcall handler notification)
           (error
            (acp--log client "NOTIFICATION HANDLER ERROR"
                      "Failed with error: %S" err)))))
     :on-request
     (lambda (request)
       (dolist (handler (map-elt client :request-handlers))
         (condition-case-unless-debug err
             (funcall handler request)
           (error
            (acp--log client "REQUEST HANDLER ERROR"
                      "Failed with error: %S" err))))))))

(defun lispm-kernel-acp--terminate-session (session event-text)
  "Mark SESSION dead, remove it from maps, and fail pending requests."
  (when (lispm-kernel-acp--session-live session)
    (let ((id (lispm-kernel-acp--session-id session))
          (client (lispm-kernel-acp--session-client session)))
      (setf (lispm-kernel-acp--session-live session) nil)
      (remhash id lispm-kernel-acp--sessions)
      (remhash client lispm-kernel-acp--client-sessions)
      (when (fboundp 'acp--fail-pending-requests)
        (acp--fail-pending-requests :client client :event event-text)))))

(defun lispm-kernel-acp--handle-event (runtime message)
  "Handle `(acp-event ID PLIST)' or `(runtime-lost)' MESSAGE from RUNTIME."
  (cond
    ((eq (car message) 'runtime-lost)
     (let (affected)
       (maphash (lambda (_id session)
                  (when (eq (lispm-kernel-acp--session-runtime session) runtime)
                    (push session affected)))
                lispm-kernel-acp--sessions)
       (dolist (session affected)
         (lispm-kernel-acp--terminate-session session "lispm-kernel exited\n"))))
    ((eq (car message) 'acp-event)
     (let* ((id (nth 1 message))
            (plist (nth 2 message))
            (session (gethash id lispm-kernel-acp--sessions)))
       (when (and session
                  (eq (lispm-kernel-acp--session-runtime session) runtime)
                  (lispm-kernel-acp--session-live session))
         (let ((client (lispm-kernel-acp--session-client session))
               (kind (plist-get plist :kind)))
           (pcase kind
             (:started
              (setf (lispm-kernel-acp--session-pid session) (plist-get plist :pid)))
             (:text-chunk
              (let ((object (lispm-kernel-acp--make-text-chunk-object
                             (plist-get plist :session)
                             (plist-get plist :update)
                             (plist-get plist :text))))
                (lispm-kernel-acp--route-object client object nil)))
             (:json
              (let* ((line (plist-get plist :line))
                     (object (condition-case nil
                                 (acp--parse-json line)
                               (error
                                (acp--log client "JSON PARSE ERROR" "Invalid JSON: %s" line)
                                nil))))
                (when object
                  (lispm-kernel-acp--route-object client object line))))
             (:stderr
              (when-let* ((line (plist-get plist :line)))
                (acp--route-stderr-line :client client :line line)))
             (:error
              (when-let* ((msg (plist-get plist :message)))
                (acp--route-stderr-line :client client :line (concat msg "\n"))))
             (:exit
              (let* ((code (plist-get plist :code))
                     (sig (plist-get plist :signal))
                     (reason (plist-get plist :reason))
                     (event (cond
                             (reason (concat reason "\n"))
                             ((eql code 0) "finished\n")
                             (code (format "exited abnormally with code %d\n" code))
                             (sig (format "killed by signal %d\n" sig))
                             (t "exited\n"))))
                (lispm-kernel-acp--terminate-session session event))))))))))

(cl-defun lispm-kernel-acp--start-client (orig-fn &key client)
  "Advice for `acp--start-client' spawning local CLIENT in `lispm-kernel'."
  (unless client
    (error ":client is required"))
  (let* ((remote (file-remote-p default-directory))
         (runtime (and (not remote) (lispm-kernel-acp--runtime default-directory))))
    (if (not runtime)
        (funcall orig-fn :client client)
      (let ((command (map-elt client :command)))
        (unless command
          (error ":command is required"))
        (unless (executable-find command nil)
          (error "\"%s\" command line utility not found.  Please install it" command))
        (when (lispm-kernel-acp--client-session client)
          (error "Client already started"))
        (let* ((id lispm-kernel-acp--next-id)
               (env (append (map-elt client :environment-variables)
                            (lispm-kernel-exec--environment default-directory)))
               (spec (list :program (executable-find command nil)
                           :args (or (map-elt client :command-params) '())
                           :cwd (expand-file-name default-directory)
                           :env env
                           :env-inherit nil
                           :search nil
                           :coalesce-ms (max 0 (min 1000 lispm-kernel-acp-coalesce-ms))
                           :coalesce-max-chars (max 1 (min 1048576 lispm-kernel-acp-coalesce-max-chars))))
               (session (lispm-kernel-acp--make-session
                         :id id :runtime runtime :client client)))
          (cl-incf lispm-kernel-acp--next-id)
          (puthash id session lispm-kernel-acp--sessions)
          (puthash client session lispm-kernel-acp--client-sessions)
          (condition-case err
              (lispm-kernel-acp-start runtime id spec)
            (error
             (setf (lispm-kernel-acp--session-live session) nil)
             (remhash id lispm-kernel-acp--sessions)
             (remhash client lispm-kernel-acp--client-sessions)
             (signal (car err) (cdr err))))
          session)))))

(defun lispm-kernel-acp--send-json (session json)
  "Send serialized JSON string over SESSION's kernel proxy."
  (lispm-kernel-acp-write (lispm-kernel-acp--session-runtime session)
                          (lispm-kernel-acp--session-id session)
                          json))

(cl-defun lispm-kernel-acp--request-sender (orig-fn &key client request buffer
                                                    on-success on-failure sync)
  "Advice for `acp--request-sender' writing through `lispm-kernel'."
  (let ((session (lispm-kernel-acp--client-session client)))
    (if (not session)
        (funcall orig-fn
                 :client client :request request :buffer buffer
                 :on-success on-success :on-failure on-failure :sync sync)
      (when-let* ((decorator (map-elt client :outgoing-request-decorator)))
        (if-let* ((decorated (funcall decorator request)))
            (setq request decorated)
          (acp--log client "DECORATOR ERROR"
                    "Outgoing request decorator returned nil for \"%s\", sending original request"
                    (map-elt request :method))))
      (let* ((method (map-elt request :method))
             (params (map-elt request :params))
             (request-id (1+ (map-elt client :request-id)))
             (payload `((jsonrpc . ,acp--jsonrpc-version)
                        (method . ,method)
                        (id . ,request-id)
                        ,@(when params `((params . ,params)))))
             (result nil)
             (done nil))
        (map-put! client :request-id request-id)
        (map-put! client :pending-requests
                  (cons (cons request-id `((:request . ,payload)
                                           (:buffer . ,buffer)
                                           (:on-success . ,on-success)
                                           (:on-failure . ,on-failure)))
                        (map-elt client :pending-requests)))
        (when sync
          (map-put! (map-nested-elt client `(:pending-requests ,request-id)) :on-success
                    (lambda (data) (setq result data done t)))
          (map-put! (map-nested-elt client `(:pending-requests ,request-id)) :on-failure
                    (lambda (data) (setq result data done 'error))))
        (acp--log client "OUTGOING OBJECT" "%s" payload)
        (let ((json (acp--serialize-json payload)))
          (acp--log client "OUTGOING TEXT" "%s" json)
          (acp--log-traffic client 'outgoing 'request
                            (acp--make-message :object payload :json json))
          (lispm-kernel-acp--send-json session json))
        (when sync
          (let* ((rt (lispm-kernel-acp--session-runtime session))
                 (proc (lispm-kernel-runtime-process rt))
                 (deadline (+ (float-time) lispm-kernel-acp-sync-timeout)))
            (while (and (not done)
                        (lispm-kernel-acp--session-live session)
                        (lispm-kernel-live-p rt)
                        (< (float-time) deadline))
              (accept-process-output proc 0.01))
            (unless done
              (map-put! client :pending-requests
                        (map-delete (map-elt client :pending-requests) request-id))
              (if (not (lispm-kernel-live-p rt))
                  (progn
                    (lispm-kernel-acp--terminate-session session "lispm-kernel exited\n")
                    (error "ACP request failed: lispm-kernel exited"))
                (error "ACP request timed out after %.1fs" lispm-kernel-acp-sync-timeout))))
          (if (eq done 'error)
              (error "ACP request failed: %s" result)
            result))))))

(cl-defun lispm-kernel-acp--response-sender (orig-fn &key client response)
  "Advice for `acp--response-sender' writing through `lispm-kernel'."
  (let ((session (lispm-kernel-acp--client-session client)))
    (if (not session)
        (funcall orig-fn :client client :response response)
      (let* ((request-id (map-elt response :request-id))
             (result-data (map-elt response :result))
             (error-data (map-elt response :error))
             (payload (if error-data
                          `((jsonrpc . ,acp--jsonrpc-version)
                            (id . ,request-id)
                            (error . ,error-data))
                        `((jsonrpc . ,acp--jsonrpc-version)
                          (id . ,request-id)
                          (result . ,result-data))))
             (json (acp--serialize-json payload)))
        (acp--log-traffic client 'outgoing 'response
                          (acp--make-message :object payload :json json))
        (lispm-kernel-acp--send-json session json)))))

(cl-defun lispm-kernel-acp--notification-sender (orig-fn &key client notification sync)
  "Advice for `acp--notification-sender' writing through `lispm-kernel'."
  (let ((session (lispm-kernel-acp--client-session client)))
    (if (not session)
        (funcall orig-fn :client client :notification notification :sync sync)
      (let* ((method (map-elt notification :method))
             (params (map-elt notification :params))
             (payload `((jsonrpc . ,acp--jsonrpc-version)
                        (method . ,method)
                        ,@(when params `((params . ,params)))))
             (json (acp--serialize-json payload)))
        (acp--log client "OUTGOING OBJECT" "%s" payload)
        (acp--log client "OUTGOING TEXT" "%s" json)
        (acp--log-traffic client 'outgoing 'notification
                          (acp--make-message :object payload :json json))
        (lispm-kernel-acp--send-json session json)))))

(cl-defun lispm-kernel-acp--shutdown (orig-fn &key client)
  "Advice for `acp-shutdown' stopping a kernel-proxied CLIENT."
  (when-let* ((session (and client (gethash client lispm-kernel-acp--client-sessions))))
    (when (lispm-kernel-acp--session-p session)
      (let ((id (lispm-kernel-acp--session-id session))
            (runtime (lispm-kernel-acp--session-runtime session)))
        (setf (lispm-kernel-acp--session-live session) nil)
        (remhash id lispm-kernel-acp--sessions)
        (remhash client lispm-kernel-acp--client-sessions)
        (lispm-kernel-acp-stop runtime id))))
  (funcall orig-fn :client client))

(defun lispm-kernel-acp--install-advice ()
  "Install `lispm-kernel-acp' advice onto `acp.el' transport entry points."
  (advice-add 'acp--client-started-p :around #'lispm-kernel-acp--client-started-p)
  (advice-add 'acp--start-client :around #'lispm-kernel-acp--start-client)
  (advice-add 'acp--request-sender :around #'lispm-kernel-acp--request-sender)
  (advice-add 'acp--response-sender :around #'lispm-kernel-acp--response-sender)
  (advice-add 'acp--notification-sender :around #'lispm-kernel-acp--notification-sender)
  (advice-add 'acp-shutdown :around #'lispm-kernel-acp--shutdown))

(defun lispm-kernel-acp--remove-advice ()
  "Remove `lispm-kernel-acp' advice from `acp.el' transport entry points."
  (advice-remove 'acp--client-started-p #'lispm-kernel-acp--client-started-p)
  (advice-remove 'acp--start-client #'lispm-kernel-acp--start-client)
  (advice-remove 'acp--request-sender #'lispm-kernel-acp--request-sender)
  (advice-remove 'acp--response-sender #'lispm-kernel-acp--response-sender)
  (advice-remove 'acp--notification-sender #'lispm-kernel-acp--notification-sender)
  (advice-remove 'acp-shutdown #'lispm-kernel-acp--shutdown))

(defun lispm-kernel-acp--stop-all-sessions ()
  "Stop and drain all active kernel-proxied ACP sessions."
  (while (> (hash-table-count lispm-kernel-acp--sessions) 0)
    (let (active)
      (maphash (lambda (_id session) (push session active))
               lispm-kernel-acp--sessions)
      (dolist (session active)
        (let ((id (lispm-kernel-acp--session-id session))
              (runtime (lispm-kernel-acp--session-runtime session)))
          (lispm-kernel-acp--terminate-session session "lispm-kernel-acp-mode disabled\n")
          (lispm-kernel-acp-stop runtime id))))))

;;;###autoload
(define-minor-mode lispm-kernel-acp-mode
  "Offload local `acp.el' (`agent-shell') subprocesses to `lispm-kernel'.
When enabled and a live local `lispm-kernel' supports `:acp-proxy',
incoming NDJSON is parsed off-thread with text-delta coalescing."
  :global t
  :group 'lispm-kernel
  (if lispm-kernel-acp-mode
      (progn
        (add-hook 'lispm-kernel-event-functions #'lispm-kernel-acp--handle-event)
        (lispm-kernel-acp--install-advice))
    (lispm-kernel-acp--remove-advice)
    (lispm-kernel-acp--stop-all-sessions)
    (remove-hook 'lispm-kernel-event-functions #'lispm-kernel-acp--handle-event)))

(provide 'lispm-kernel-acp)

;;; lispm-kernel-acp.el ends here
