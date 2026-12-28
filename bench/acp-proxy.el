;;; acp-proxy.el --- Isolated ACP / agent-shell benchmark harness  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Invoked by `scripts/bench-acp.py' inside a fresh batch Emacs process
;; per arm to compare native `acp.el' and `agent-shell' against
;; `lispm-kernel-acp-mode' (both 0ms and 16ms coalescing) with exact
;; SHA-256 buffer content verification.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'map)
(require 'lispm-kernel)
(require 'lispm-kernel-desktop)
(require 'lispm-kernel-exec)
(require 'lispm-kernel-acp)

(defvar agent-shell-transcript-file-path-function)
(defvar agent-shell-mock-agent-acp-command)
(defvar agent-shell--state)

(declare-function acp-make-client "acp" (&rest args))
(declare-function acp-subscribe-to-notifications "acp" (&rest args))
(declare-function acp-send-request "acp" (&rest args))
(declare-function acp-make-initialize-request "acp" (&rest args))
(declare-function acp-make-session-new-request "acp" (&rest args))
(declare-function acp-make-session-prompt-request "acp" (&rest args))
(declare-function acp-shutdown "acp" (&rest args))
(declare-function agent-shell-mock-agent-make-agent-config "agent-shell-mock-agent" ())
(declare-function agent-shell--start "agent-shell" (&rest args))
(declare-function agent-shell-subscribe-to "agent-shell" (&rest args))
(declare-function agent-shell--send-command "agent-shell" (&rest args))
(declare-function lispm-acp-start "lispm-acp" (program &rest args))
(declare-function lispm-acp-initialize "lispm-acp" (client on-ready &optional on-error client-capabilities timeout))
(declare-function lispm-acp-session-new "lispm-acp" (client cwd &optional mcp-servers on-session on-error timeout))
(declare-function lispm-acp-prompt "lispm-acp" (client prompt &optional on-done on-error timeout))
(declare-function lispm-acp-stop "lispm-acp" (client))

(defun lispm-bench-acp--percentile (sorted-vec pct)
  "Return the PCT-th percentile from SORTED-VEC, or 0.0 when empty."
  (let ((n (length sorted-vec)))
    (if (zerop n)
        0.0
      (aref sorted-vec (min (1- n) (max 0 (floor (* (/ pct 100.0) (1- n)))))))))

(defun lispm-bench-acp--start-kernel (program coalesce-ms)
  "Start kernel PROGRAM and enable `lispm-kernel-acp-mode' with COALESCE-MS."
  (setq lispm-kernel-desktop-program program
        lispm-kernel-acp-coalesce-ms coalesce-ms)
  (lispm-kernel-sessions-mode 1)
  (let ((rt (lispm-kernel-desktop-runtime))
        (deadline (+ (float-time) 5.0)))
    (while (and (null (lispm-kernel-runtime-hello rt)) (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (unless (memq :acp-proxy (plist-get (lispm-kernel-runtime-hello rt) :features))
      (error "Kernel does not advertise :acp-proxy"))
    (lispm-kernel-acp-mode 1)
    rt))

(defun lispm-bench-acp--emit-result (arm handshake-ms wall-ms lags gcs gc-ms notifs hashes)
  "Print one JSON result line for ARM with metrics and SHA-256 HASHES."
  (let* ((sorted (sort (copy-sequence lags) #'<))
         (vec (vconcat sorted))
         (n (length vec))
         (p95 (if (zerop n) wall-ms (lispm-bench-acp--percentile vec 95)))
         (p99 (if (zerop n) wall-ms (lispm-bench-acp--percentile vec 99)))
         (mx (if (zerop n) wall-ms (aref vec (1- n))))
         (stalls (if (zerop n)
                     (if (> wall-ms 16.0) 1 0)
                   (cl-count-if (lambda (x) (> x 16.0)) sorted))))
    (princ (concat "RESULT_JSON:"
                   (json-encode
                    `((arm . ,arm)
                      (handshake_ms . ,handshake-ms)
                      (wall_ms . ,wall-ms)
                      (p95_ms . ,p95)
                      (p99_ms . ,p99)
                      (max_ms . ,mx)
                      (stalls_16ms . ,stalls)
                      (samples . ,n)
                      (gcs . ,gcs)
                      (gc_ms . ,gc-ms)
                      (notifs . ,notifs)
                      (hash . ,(car hashes))
                      (all_hashes_equal . ,(if (cl-every (lambda (h) (equal h (car hashes))) hashes)
                                               t
                                             :json-false))))
                   "\n"))))

(defun lispm-bench-acp--run-acp (arm program mock-script use-kernel coalesce-ms
                                     n-clients chunks delay-ms)
  "Run one isolated `acp.el' arm with N-CLIENTS streaming CHUNKS at DELAY-MS."
  (require 'acp)
  (let ((rt nil)
        (clients nil)
        (ready-count 0)
        (done-per-client (make-hash-table :test #'eq))
        (done-count 0)
        (notif-calls 0)
        (errors nil)
        (interval 0.002)
        (lags nil)
        (last 0.0)
        (timer nil)
        (handshake-ms 0.0)
        (wall-ms 0.0)
        (gcs 0)
        (gc-ms 0.0)
        (hashes nil))
    (unwind-protect
        (progn
          (when use-kernel
            (setq rt (lispm-bench-acp--start-kernel program coalesce-ms)))
          (garbage-collect)
          (let ((handshake-t0 (float-time)))
            (dotimes (i n-clients)
              (let* ((buf (generate-new-buffer (format "*bench-acp-%d*" i)))
                     (client (acp-make-client
                              :context-buffer buf
                              :command "python3"
                              :command-params (list "-u" mock-script)))
                     (entry (list :client client :buf buf :sid nil)))
                (push entry clients)
                (puthash client 0 done-per-client)
                (acp-subscribe-to-notifications
                 :client client :buffer buf
                 :on-notification
                 (lambda (notif)
                   (when (equal (map-elt notif 'method) "session/update")
                     (cl-incf notif-calls)
                     (let* ((update (map-nested-elt notif '(params update)))
                            (text (map-nested-elt update '(content text))))
                       (when (stringp text)
                         (goto-char (point-max))
                         (insert text))))))
                (acp-send-request
                 :client client :buffer buf
                 :request (acp-make-initialize-request :protocol-version 1)
                 :on-success
                 (lambda (_r)
                   (acp-send-request
                    :client client :buffer buf
                    :request (acp-make-session-new-request :cwd "/tmp" :mcp-servers [])
                    :on-success
                    (lambda (resp)
                      (plist-put entry :sid (map-elt resp 'sessionId))
                      (cl-incf ready-count))
                    :on-failure (lambda (e) (push e errors) (cl-incf ready-count))))
                 :on-failure (lambda (e) (push e errors) (cl-incf ready-count)))))
            (setq clients (nreverse clients))
            (let ((deadline (+ (float-time) 15.0)))
              (while (and (< ready-count n-clients) (< (float-time) deadline))
                (accept-process-output nil 0.005)))
            (when errors (error "ACP handshake errors: %S" errors))
            (unless (= ready-count n-clients) (error "ACP handshake timeout"))
            (setq handshake-ms (* 1000.0 (- (float-time) handshake-t0))))
          (when use-kernel
            (dolist (entry clients)
              (unless (lispm-kernel-acp--client-session (plist-get entry :client))
                (error "ACP client was not routed through lispm-kernel-acp"))))
          (garbage-collect)
          (let ((gc0 gcs-done)
                (gct0 gc-elapsed)
                (t0 (float-time)))
            (setq lags nil last t0 notif-calls 0)
            (setq timer
                  (run-at-time interval interval
                               (lambda ()
                                 (let* ((now (float-time))
                                        (lag-ms (max 0.0 (* 1000.0 (- (- now last) interval)))))
                                   (push lag-ms lags)
                                   (setq last now)))))
            (dolist (entry clients)
              (let ((c (plist-get entry :client)))
                (acp-send-request
                 :client c
                 :buffer (plist-get entry :buf)
                 :request (acp-make-session-prompt-request
                           :session-id (plist-get entry :sid)
                           :prompt (list (list (cons 'type "text")
                                               (cons 'text (format "mode=markdown chunks=%d delay_ms=%s"
                                                                   chunks delay-ms)))))
                 :on-success (lambda (_r)
                               (puthash c (1+ (gethash c done-per-client 0)) done-per-client)
                               (cl-incf done-count))
                 :on-failure (lambda (e) (push e errors) (cl-incf done-count)))))
            (let ((deadline (+ (float-time) 45.0)))
              (while (and (< done-count n-clients) (< (float-time) deadline))
                (accept-process-output nil 0.005)))
            (when (timerp timer) (cancel-timer timer) (setq timer nil))
            (setq wall-ms (* 1000.0 (- (float-time) t0))
                  gcs (- gcs-done gc0)
                  gc-ms (* 1000.0 (- gc-elapsed gct0))))
          (when errors (error "ACP turn errors: %S" errors))
          (dolist (entry clients)
            (unless (= (gethash (plist-get entry :client) done-per-client 0) 1)
              (error "Expected exactly 1 completion per ACP client")))
          (setq hashes
                (mapcar (lambda (entry)
                          (with-current-buffer (plist-get entry :buf)
                            (secure-hash 'sha256 (buffer-substring-no-properties (point-min) (point-max)))))
                        clients)))
      (when (timerp timer) (cancel-timer timer))
      (dolist (entry clients)
        (ignore-errors (acp-shutdown :client (plist-get entry :client)))
        (when (buffer-live-p (plist-get entry :buf))
          (kill-buffer (plist-get entry :buf))))
      (when use-kernel
        (lispm-kernel-acp-mode -1)
        (when rt (ignore-errors (lispm-kernel-stop rt)))))
    (lispm-bench-acp--emit-result arm handshake-ms wall-ms lags gcs gc-ms notif-calls hashes)))

(defun lispm-bench-acp--run-agent-shell (arm program mock-script use-kernel coalesce-ms
                                             n-shells chunks delay-ms)
  "Run one isolated `agent-shell' arm with N-SHELLS streaming CHUNKS at DELAY-MS."
  (require 'agent-shell)
  (require 'agent-shell-mock-agent)
  (setq agent-shell-transcript-file-path-function nil
        agent-shell-mock-agent-acp-command (list "python3" "-u" mock-script))
  (let* ((rt nil)
         (buffers nil)
         (done-per-shell (make-hash-table :test #'eq))
         (done-count 0)
         (notif-calls 0)
         (count-fn (lambda (&rest _args) (cl-incf notif-calls)))
        (interval 0.002)
        (lags nil)
        (last 0.0)
        (timer nil)
        (handshake-ms 0.0)
        (wall-ms 0.0)
        (gcs 0)
        (gc-ms 0.0)
        (hashes nil))
    (advice-add 'agent-shell--on-notification :before count-fn)
    (unwind-protect
        (progn
          (when use-kernel
            (setq rt (lispm-bench-acp--start-kernel program coalesce-ms)))
          (garbage-collect)
          (let ((handshake-t0 (float-time)))
            (dotimes (i n-shells)
              (let* ((cfg (agent-shell-mock-agent-make-agent-config))
                     (buf (agent-shell--start
                           :config cfg
                           :no-focus t
                           :new-session t
                           :cwd "/tmp"
                           :buffer-name (format "Bench-%s-%d" arm i)
                           :fixed-buffer-name t)))
                (push buf buffers)
                (puthash buf 0 done-per-shell)
                (agent-shell-subscribe-to
                 :shell-buffer buf :event 'turn-complete
                 :on-event (lambda (_ev)
                             (puthash buf (1+ (gethash buf done-per-shell 0)) done-per-shell)
                             (cl-incf done-count)))))
            (setq buffers (nreverse buffers))
            (let ((deadline (+ (float-time) 15.0)))
              (while (and (cl-some (lambda (b)
                                     (with-current-buffer b
                                       (null (map-nested-elt agent-shell--state '(:session :id)))))
                                   buffers)
                          (< (float-time) deadline))
                (accept-process-output nil 0.005)))
            (when (cl-some (lambda (b)
                             (with-current-buffer b
                               (null (map-nested-elt agent-shell--state '(:session :id)))))
                           buffers)
              (error "agent-shell handshake timed out"))
            (setq handshake-ms (* 1000.0 (- (float-time) handshake-t0))))
          (when use-kernel
            (dolist (b buffers)
              (with-current-buffer b
                (unless (lispm-kernel-acp--client-session (map-elt agent-shell--state :client))
                  (error "agent-shell client in %s was not routed through lispm-kernel-acp"
                         (buffer-name b))))))
          (garbage-collect)
          (let ((gc0 gcs-done)
                (gct0 gc-elapsed)
                (t0 (float-time)))
            (setq lags nil last t0 notif-calls 0)
            (setq timer
                  (run-at-time interval interval
                               (lambda ()
                                 (let* ((now (float-time))
                                        (lag-ms (max 0.0 (* 1000.0 (- (- now last) interval)))))
                                   (push lag-ms lags)
                                   (setq last now)))))
            (dolist (buf buffers)
              (with-current-buffer buf
                (agent-shell--send-command
                 :prompt (format "mode=markdown chunks=%d delay_ms=%s" chunks delay-ms)
                 :shell-buffer buf)))
            (let ((deadline (+ (float-time) 45.0)))
              (while (and (< done-count n-shells) (< (float-time) deadline))
                (accept-process-output nil 0.005)))
            (when (timerp timer) (cancel-timer timer) (setq timer nil))
            (setq wall-ms (* 1000.0 (- (float-time) t0))
                  gcs (- gcs-done gc0)
                  gc-ms (* 1000.0 (- gc-elapsed gct0))))
          (dolist (b buffers)
            (unless (= (gethash b done-per-shell 0) 1)
              (error "Expected exactly 1 completion for %s, got %d"
                     (buffer-name b) (gethash b done-per-shell 0))))
          (setq hashes
                (mapcar (lambda (b)
                          (with-current-buffer b
                            (secure-hash 'sha256 (buffer-substring-no-properties (point-min) (point-max)))))
                        buffers)))
      (advice-remove 'agent-shell--on-notification count-fn)
      (when (timerp timer) (cancel-timer timer))
      (dolist (b buffers)
        (when (buffer-live-p b)
          (let ((kill-buffer-query-functions nil))
            (kill-buffer b))))
      (when use-kernel
        (lispm-kernel-acp-mode -1)
        (when rt (ignore-errors (lispm-kernel-stop rt)))))
    (lispm-bench-acp--emit-result arm handshake-ms wall-ms lags gcs gc-ms notif-calls hashes)))

(defun lispm-bench-acp--run-lispm-acp (arm mock-script n-clients chunks delay-ms)
  "Run one isolated `lispm-acp' arm with N-CLIENTS streaming CHUNKS at DELAY-MS."
  (require 'lispm-acp)
  (let ((clients nil)
        (ready-count 0)
        (done-per-client (make-hash-table :test #'eq))
        (done-count 0)
        (notif-calls 0)
        (errors nil)
        (interval 0.002)
        (lags nil)
        (last 0.0)
        (timer nil)
        (handshake-ms 0.0)
        (wall-ms 0.0)
        (gcs 0)
        (gc-ms 0.0)
        (hashes nil))
    (garbage-collect)
    (unwind-protect
        (progn
          (let ((handshake-t0 (float-time)))
            (dotimes (i n-clients)
              (let* ((buf (generate-new-buffer (format "*bench-lispm-acp-%d*" i)))
                     (client
                      (lispm-acp-start
                       "python3"
                       :args (list "-u" mock-script)
                       :directory "/tmp"
                       :on-update
                       (lambda (_c ev)
                         (cl-incf notif-calls)
                         (let ((text (plist-get ev :text)))
                           (when (and (stringp text) (buffer-live-p buf))
                             (with-current-buffer buf
                               (goto-char (point-max))
                               (insert text))))))))
                (push (cons client buf) clients)
                (puthash client 0 done-per-client)
                (lispm-acp-initialize
                 client
                 (lambda (_r)
                   (lispm-acp-session-new
                    client "/tmp" nil
                    (lambda (_s) (cl-incf ready-count))
                    (lambda (e) (push e errors) (cl-incf ready-count))))
                 (lambda (e) (push e errors) (cl-incf ready-count)))))
            (setq clients (nreverse clients))
            (let ((deadline (+ (float-time) 15.0)))
              (while (and (< ready-count n-clients) (< (float-time) deadline))
                (accept-process-output nil 0.005)))
            (when errors (error "lispm-acp handshake errors: %S" errors))
            (unless (= ready-count n-clients) (error "lispm-acp handshake timeout"))
            (setq handshake-ms (* 1000.0 (- (float-time) handshake-t0))))
          (garbage-collect)
          (let ((gc0 gcs-done)
                (gct0 gc-elapsed)
                (t0 (float-time)))
            (setq lags nil last t0 notif-calls 0)
            (setq timer
                  (run-at-time interval interval
                               (lambda ()
                                 (let* ((now (float-time))
                                        (lag-ms (max 0.0 (* 1000.0 (- (- now last) interval)))))
                                   (push lag-ms lags)
                                   (setq last now)))))
            (dolist (pair clients)
              (let ((c (car pair)))
                (lispm-acp-prompt
                 c
                 (format "mode=markdown chunks=%d delay_ms=%s" chunks delay-ms)
                 (lambda (_r)
                   (puthash c (1+ (gethash c done-per-client 0)) done-per-client)
                   (cl-incf done-count))
                 (lambda (e) (push e errors) (cl-incf done-count)))))
            (let ((deadline (+ (float-time) 45.0)))
              (while (and (< done-count n-clients) (< (float-time) deadline))
                (accept-process-output nil 0.005)))
            (when (timerp timer) (cancel-timer timer) (setq timer nil))
            (setq wall-ms (* 1000.0 (- (float-time) t0))
                  gcs (- gcs-done gc0)
                  gc-ms (* 1000.0 (- gc-elapsed gct0))))
          (when errors (error "lispm-acp turn errors: %S" errors))
          (dolist (pair clients)
            (unless (= (gethash (car pair) done-per-client 0) 1)
              (error "Expected exactly 1 completion per lispm-acp client")))
          (setq hashes
                (mapcar (lambda (pair)
                          (with-current-buffer (cdr pair)
                            (secure-hash 'sha256 (buffer-substring-no-properties (point-min) (point-max)))))
                        clients)))
      (when (timerp timer) (cancel-timer timer))
      (dolist (pair clients)
        (ignore-errors (lispm-acp-stop (car pair)))
        (when (buffer-live-p (cdr pair))
          (kill-buffer (cdr pair)))))
    (lispm-bench-acp--emit-result arm handshake-ms wall-ms lags gcs gc-ms notif-calls hashes)))

(defun lispm-bench-acp-batch ()
  "Batch entry point invoked by `scripts/bench-acp.py'."
  (let ((arm (getenv "BENCH_ARM"))
        (program (getenv "LISPM_KERNEL_PROGRAM"))
        (mock (getenv "BENCH_MOCK_ACP"))
        (n (string-to-number (or (getenv "BENCH_SHELLS") "1")))
        (chunks (string-to-number (or (getenv "BENCH_CHUNKS") "300")))
        (delay (string-to-number (or (getenv "BENCH_DELAY") "0"))))
    (pcase arm
      ("lispm-acp"
       (lispm-bench-acp--run-lispm-acp arm mock n chunks delay))
      ("native-acp"
       (lispm-bench-acp--run-acp arm program mock nil 0 n chunks delay))
      ("kernel-acp-0ms"
       (lispm-bench-acp--run-acp arm program mock t 0 n chunks delay))
      ("kernel-acp-16ms"
       (lispm-bench-acp--run-acp arm program mock t 16 n chunks delay))
      ("native-agent-shell"
       (lispm-bench-acp--run-agent-shell arm program mock nil 0 n chunks delay))
      ("kernel-agent-shell-0ms"
       (lispm-bench-acp--run-agent-shell arm program mock t 0 n chunks delay))
      ("kernel-agent-shell-16ms"
       (lispm-bench-acp--run-agent-shell arm program mock t 16 n chunks delay))
      (_ (error "Unknown BENCH_ARM: %S" arm)))))

(provide 'acp-proxy)

;;; acp-proxy.el ends here
