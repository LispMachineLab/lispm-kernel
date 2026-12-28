;;; lispm-kernel-acp-test.el --- Tests for lispm-kernel-acp  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'lispm-kernel)
(require 'lispm-kernel-acp)

(defvar lispm-kernel-acp-test-program
  (or (getenv "LISPM_KERNEL_PROGRAM")
      (expand-file-name "../build/lispm-kernel"
                        (file-name-directory (or load-file-name buffer-file-name)))))

(ert-deftest lispm-kernel-acp-builds-exact-text-chunk-alist ()
  (let ((obj (lispm-kernel-acp--make-text-chunk-object
              "sess-42" "agent_message_chunk" "hello world")))
    (should (equal (alist-get 'jsonrpc obj) "2.0"))
    (should (equal (alist-get 'method obj) "session/update"))
    (let* ((params (alist-get 'params obj))
           (update (alist-get 'update params))
           (content (alist-get 'content update)))
      (should (equal (alist-get 'sessionId params) "sess-42"))
      (should (equal (alist-get 'sessionUpdate update) "agent_message_chunk"))
      (should (equal (alist-get 'type content) "text"))
      (should (equal (alist-get 'text content) "hello world")))))

(ert-deftest lispm-kernel-acp-mode-installs-and-removes-advice-cleanly ()
  (unwind-protect
      (progn
        (lispm-kernel-acp-mode 1)
        (should (memq #'lispm-kernel-acp--handle-event lispm-kernel-event-functions))
        (should (advice-member-p #'lispm-kernel-acp--start-client 'acp--start-client))
        (should (advice-member-p #'lispm-kernel-acp--shutdown 'acp-shutdown))
        (lispm-kernel-acp-mode -1)
        (should-not (memq #'lispm-kernel-acp--handle-event lispm-kernel-event-functions))
        (should-not (advice-member-p #'lispm-kernel-acp--start-client 'acp--start-client))
        (should-not (advice-member-p #'lispm-kernel-acp--shutdown 'acp-shutdown)))
    (lispm-kernel-acp-mode -1)))

(ert-deftest lispm-kernel-acp-live-kernel-advertises-feature-and-proxies-roundtrip ()
  (skip-unless (and lispm-kernel-acp-test-program
                    (file-executable-p lispm-kernel-acp-test-program)
                    (executable-find "python3")))
  (let* ((rt (lispm-kernel-start lispm-kernel-acp-test-program))
         (events nil)
         (done nil)
         (script "import sys, json
for line in sys.stdin:
    msg = json.loads(line)
    rid = msg.get('id')
    for i in range(6):
        sys.stdout.write(json.dumps({'jsonrpc':'2.0','method':'session/update','params':{'sessionId':'s1','update':{'sessionUpdate':'agent_message_chunk','content':{'type':'text','text':f'p{i}-'}}}}) + '\\n')
    sys.stdout.write(json.dumps({'jsonrpc':'2.0','id':rid,'result':{'ok':True}}) + '\\n')
    sys.stdout.flush()
")
         (handler (lambda (runtime message)
                    (when (and (eq runtime rt) (eq (car message) 'acp-event)
                               (eql (nth 1 message) 77))
                      (let ((plist (nth 2 message)))
                        (push plist events)
                        (when (and (eq (plist-get plist :kind) :json)
                                   (string-search "\"ok\"" (plist-get plist :line)))
                          (setq done t)))))))
    (unwind-protect
        (progn
          (let ((deadline (+ (float-time) 5.0)))
            (while (and (null (lispm-kernel-runtime-hello rt)) (< (float-time) deadline))
              (accept-process-output (lispm-kernel-runtime-process rt) 0.01)))
          (should (memq :acp-proxy (plist-get (lispm-kernel-runtime-hello rt) :features)))
          (add-hook 'lispm-kernel-event-functions handler)
          (lispm-kernel-acp-start
           rt 77
           (list :program (executable-find "python3")
                 :args (list "-u" "-c" script)
                 :search nil
                 :coalesce-ms 40
                 :coalesce-max-chars 65536))
          (lispm-kernel-acp-write rt 77 "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\"}")
          (let ((deadline (+ (float-time) 5.0)))
            (while (and (not done) (< (float-time) deadline))
              (accept-process-output (lispm-kernel-runtime-process rt) 0.01)))
          (should done)
          (let* ((ordered (nreverse events))
                 (chunks (seq-filter (lambda (e) (eq (plist-get e :kind) :text-chunk)) ordered))
                 (joined (mapconcat (lambda (e) (plist-get e :text)) chunks ""))
                 (merged (apply #'+ (mapcar (lambda (e) (plist-get e :merged)) chunks))))
            (should (= merged 6))
            (should (< (length chunks) 6))
            (should (equal joined "p0-p1-p2-p3-p4-p5-")))
          (lispm-kernel-acp-stop rt 77))
      (remove-hook 'lispm-kernel-event-functions handler)
      (lispm-kernel-stop rt))))

(ert-deftest lispm-kernel-acp-mode-disable-and-runtime-lost-drain-sessions ()
  (let* ((fake-rt (list 'fake-runtime))
         (fake-client (list (cons :id 1)))
         (stopped-ids nil)
         (failed-events nil))
    (cl-letf (((symbol-function 'lispm-kernel-acp-stop)
               (lambda (_rt id) (push id stopped-ids)))
              ((symbol-function 'acp--fail-pending-requests)
               (lambda (&rest args) (push (plist-get args :event) failed-events))))
      (unwind-protect
          (progn
            (lispm-kernel-acp-mode 1)
            (let ((s1 (lispm-kernel-acp--make-session :id 501 :runtime fake-rt :client fake-client)))
              (puthash 501 s1 lispm-kernel-acp--sessions)
              (puthash fake-client s1 lispm-kernel-acp--client-sessions)
              (lispm-kernel-acp--handle-event fake-rt '(runtime-lost))
              (should-not (lispm-kernel-acp--session-live s1))
              (should-not (gethash 501 lispm-kernel-acp--sessions))
              (should-not (gethash fake-client lispm-kernel-acp--client-sessions))
              (should (equal failed-events '("lispm-kernel exited\n"))))
            (let ((s2 (lispm-kernel-acp--make-session :id 502 :runtime fake-rt :client fake-client)))
              (puthash 502 s2 lispm-kernel-acp--sessions)
              (puthash fake-client s2 lispm-kernel-acp--client-sessions)
              (lispm-kernel-acp-mode -1)
              (should-not (lispm-kernel-acp--session-live s2))
              (should-not (gethash 502 lispm-kernel-acp--sessions))
              (should (equal stopped-ids '(502)))))
        (clrhash lispm-kernel-acp--sessions)
        (clrhash lispm-kernel-acp--client-sessions)
        (lispm-kernel-acp-mode -1)))))

(ert-deftest lispm-kernel-acp-explicit-kernel-stop-emits-runtime-lost ()
  (skip-unless (and lispm-kernel-acp-test-program
                    (file-executable-p lispm-kernel-acp-test-program)))
  (let* ((rt (lispm-kernel-start lispm-kernel-acp-test-program))
         (fake-client (list (cons :id 9)))
         (failed-events nil))
    (cl-letf (((symbol-function 'acp--fail-pending-requests)
               (lambda (&rest args) (push (plist-get args :event) failed-events))))
      (unwind-protect
          (progn
            (lispm-kernel-acp-mode 1)
            (let ((s (lispm-kernel-acp--make-session :id 601 :runtime rt :client fake-client)))
              (puthash 601 s lispm-kernel-acp--sessions)
              (puthash fake-client s lispm-kernel-acp--client-sessions)
              (lispm-kernel-stop rt)
              (should-not (lispm-kernel-acp--session-live s))
              (should-not (gethash 601 lispm-kernel-acp--sessions))
              (should (equal failed-events '("lispm-kernel exited\n")))))
        (clrhash lispm-kernel-acp--sessions)
        (clrhash lispm-kernel-acp--client-sessions)
        (lispm-kernel-acp-mode -1)
        (lispm-kernel-stop rt)))))

(provide 'lispm-kernel-acp-test)

;;; lispm-kernel-acp-test.el ends here
