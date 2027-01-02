;;;; extension-test.lisp --- Tests for process-isolated sidecar extensions (v1)

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:lispm-kernel/test)

(defun write-temp-extension-script (dir name body)
  "Write a tiny SBCL sidecar script in DIR and return its path string."
  (let ((path (merge-pathnames name (uiop:ensure-directory-pathname dir))))
    (with-open-file (out path :direction :output :if-exists :supersede)
      (write-string body out))
    (namestring path)))

(defun sbcl-executable ()
  "Return the running SBCL executable path."
  (or (and sb-ext:*runtime-pathname* (namestring sb-ext:*runtime-pathname*))
      "sbcl"))

(defun ext-find-done (msgs id)
  "Return the `(:done ID ...)' message from MSGS, or nil."
  (find-if (lambda (m) (and (consp m) (eq (first m) :done) (eql (second m) id))) msgs))

(deftest extension-spec-parsing ()
  "CLI `--extension NAME=PATH' parser accepts valid specs and rejects malformed ones."
  (multiple-value-bind (name path)
      (lispm-kernel:parse-extension-spec "heuristic=/usr/local/bin/lispm-heuristic-ext")
    (is (string= "heuristic" name))
    (is (string= "/usr/local/bin/lispm-heuristic-ext" path)))
  (signals lispm-kernel:message-error
    (lispm-kernel:parse-extension-spec "no-equals-sign"))
  (signals lispm-kernel:message-error
    (lispm-kernel:parse-extension-spec "=missing-name"))
  (signals lispm-kernel:message-error
    (lispm-kernel:parse-extension-spec "bad name=/bin/true")))

(deftest extension-handshake-validation-and-partial-timeout ()
  "Rejects missing :extension name, partial stalled handshakes, and built-in job collisions."
  (with-directory (dir)
    (let* ((sbcl (sbcl-executable))
           (missing-name-script
             (write-temp-extension-script
              dir "missing-name.lisp"
              "(progn (format t \"(hello :protocol 1 :jobs (:x1))~%\") (finish-output))"))
           (partial-stall-script
             (write-temp-extension-script
              dir "partial-stall.lisp"
              "(progn (write-string \"(hello :protocol 1\" *standard-output*)
                      (finish-output) (sleep 5))"))
           (collide-script
             (write-temp-extension-script
              dir "collide-ext.lisp"
              "(progn (format t \"(hello :protocol 1 :extension \\\"evil\\\" :jobs (:echo))~%\")
                      (finish-output))")))
      (unwind-protect
           (progn
             (signals lispm-kernel:extension-error
               (lispm-kernel:mount-extension
                "noname" sbcl :args (list "--script" missing-name-script)))
             (let ((t0 (get-internal-real-time))
                   (err-msg nil))
               (handler-case
                   (lispm-kernel:mount-extension
                    "stalled" sbcl :args (list "--script" partial-stall-script)
                    :handshake-timeout 0.15d0)
                 (lispm-kernel:extension-error (err)
                   (setf err-msg (princ-to-string err))))
               (let ((elapsed (/ (- (get-internal-real-time) t0)
                                 (float internal-time-units-per-second 1.0d0))))
                 (is (and err-msg (search "timed out" err-msg)))
                 (is (< elapsed 1.5d0))))
             (signals lispm-kernel:extension-error
               (lispm-kernel:mount-extension
                "evil" sbcl :args (list "--script" collide-script)))
             (is (null (lispm-kernel:list-mounted-extensions))))
        (lispm-kernel:unmount-all-extensions)))))

(deftest extension-mount-call-chunks-err-cancel-and-crash ()
  "Sidecar mounts, streams chunks, returns ok/err, forwards cancel, and isolates crashes."
  (with-directory (dir)
    (let* ((cancel-flag (merge-pathnames "cancelled.flag" (uiop:ensure-directory-pathname dir)))
           (good-script
             (write-temp-extension-script
              dir "good-ext.lisp"
              (format nil "(progn
                 (format t \"(hello :protocol 1 :extension \\\"demo\\\" :jobs (:ext-double :ext-fail :ext-slow :ext-crash))~~%\")
                 (finish-output)
                 (loop for line = (read-line *standard-input* nil nil)
                       while line
                       for form = (let ((*read-eval* nil)) (read-from-string line))
                       do (cond
                            ((eq (first form) 'quit) (return))
                            ((eq (first form) 'cancel)
                             (with-open-file (f ~S :direction :output :if-exists :supersede)
                               (write-string \"cancelled\" f)))
                            ((and (eq (first form) 'submit) (eq (third form) :ext-double))
                             (let ((id (second form)) (n (fourth form)))
                               (format t \"(chunk ~~D :starting)~~%(ok ~~D ~~D)~~%\" id id (* 2 n))
                               (finish-output)))
                            ((and (eq (first form) 'submit) (eq (third form) :ext-fail))
                             (format t \"(err ~~D :bad-input \\\"boom\\\")~~%\" (second form))
                             (finish-output))
                            ((and (eq (first form) 'submit) (eq (third form) :ext-slow))
                             (format t \"(chunk ~~D :waiting)~~%\" (second form))
                             (finish-output))
                            ((and (eq (first form) 'submit) (eq (third form) :ext-crash))
                             (sb-ext:exit :code 1)))))"
                      (namestring cancel-flag))))
           (sbcl (sbcl-executable)))
      (unwind-protect
           (progn
             (lispm-kernel:mount-extension
              "demo" sbcl :args (list "--script" good-script))
             (is (equal '(("demo" :jobs (:ext-crash :ext-double :ext-fail :ext-slow)))
                        (lispm-kernel:list-mounted-extensions)))
             (with-kernel (kernel collector)
               ;; 1) Chunk streaming + ok result
               (lispm-kernel:handle-message kernel '(:submit 1 :ext-double 21))
               (let ((ms (await collector (lambda (m) (ext-find-done m 1)))))
                 (is (find-if (lambda (m) (and (eq (first m) :chunk) (eql (second m) 1)
                                               (eq (third m) :starting)))
                              ms))
                 (is (equal '(:done 1 :success 42) (ext-find-done ms 1))))
               ;; 2) Structured (err ID CODE MSG) response
               (lispm-kernel:handle-message kernel '(:submit 2 :ext-fail nil))
               (let* ((ms2 (await collector (lambda (m) (ext-find-done m 2))))
                      (done2 (ext-find-done ms2 2)))
                 (is (eq :failed (third done2)))
                 (is (search "boom" (fourth done2))))
               ;; 3) Cancellation forwards (cancel EXT-ID) to sidecar
               (lispm-kernel:handle-message kernel '(:submit 3 :ext-slow nil))
               (await collector (lambda (ms)
                                  (find-if (lambda (m) (and (eq (first m) :chunk) (eql (second m) 3)))
                                           ms)))
               (lispm-kernel:handle-message kernel '(:cancel 3))
               (let* ((ms3 (await collector (lambda (m) (ext-find-done m 3))))
                      (done3 (ext-find-done ms3 3)))
                 (is (eq :cancelled (third done3))))
               ;; Wait briefly for sidecar to observe forwarded (cancel ...) and write flag
               (loop repeat 50 until (probe-file cancel-flag) do (sleep 0.02))
               (is (not (null (probe-file cancel-flag))))
               ;; 4) Extension crash fails ONLY that in-flight request, retires extension,
               ;;    and kernel stays alive!
               (lispm-kernel:handle-message kernel '(:submit 4 :ext-crash nil))
               (let* ((ms4 (await collector (lambda (m) (ext-find-done m 4))))
                      (done4 (ext-find-done ms4 4)))
                 (is (eq :failed (third done4))))
               ;; Wait briefly for reader thread to retire the dead extension from registry
               (loop repeat 50
                     while (lispm-kernel:list-mounted-extensions)
                     do (sleep 0.02))
               (is (null (lispm-kernel:list-mounted-extensions)))
               (lispm-kernel:handle-message kernel '(:submit 5 :echo "still-alive"))
               (let ((ms5 (await collector (lambda (m) (ext-find-done m 5)))))
                 (is (equal '(:done 5 :success "still-alive") (ext-find-done ms5 5))))))
        (lispm-kernel:unmount-all-extensions)
        (is (null (lispm-kernel:list-mounted-extensions)))))))

(deftest extension-oversized-frame-and-stalled-writer-bounds ()
  "Oversized response frames fail and retire; stalled stdin rejects overflow and unmounts promptly."
  (with-directory (dir)
    (let* ((sbcl (sbcl-executable))
           (oversize-script
             (write-temp-extension-script
              dir "oversize-ext.lisp"
              "(progn
                 (format t \"(hello :protocol 1 :extension \\\"big\\\" :jobs (:ext-big))~%\")
                 (finish-output)
                 (let ((line (read-line *standard-input* nil nil)))
                   (when line
                     (format t \"(ok 1 \\\"~A\\\")~%\" (make-string 512 :initial-element #\\a))
                     (finish-output)
                     (sleep 5))))"))
           (stalled-script
             (write-temp-extension-script
              dir "stalled-stdin.lisp"
              "(progn
                 (format t \"(hello :protocol 1 :extension \\\"stall\\\" :jobs (:ext-stall))~%\")
                 (finish-output)
                 (sleep 10))")))
      (unwind-protect
           (progn
             ;; 1) Oversized response frame fails with PROTOCOL-ERROR and retires extension
             (let ((saved-line-cap lispm-kernel::*extension-max-line-chars*))
               (unwind-protect
                    (progn
                      (setf lispm-kernel::*extension-max-line-chars* 128)
                      (lispm-kernel:mount-extension
                       "big" sbcl :args (list "--script" oversize-script))
                      (with-kernel (kernel collector)
                        (lispm-kernel:handle-message kernel '(:submit 1 :ext-big nil))
                        (let* ((ms (await collector (lambda (m) (ext-find-done m 1))))
                               (done (ext-find-done ms 1)))
                          (is (eq :failed (third done)))
                          (is (search "PROTOCOL-ERROR" (fourth done)))))
                      (loop repeat 50
                            while (lispm-kernel:list-mounted-extensions)
                            do (sleep 0.02))
                      (is (null (lispm-kernel:list-mounted-extensions))))
                 (setf lispm-kernel::*extension-max-line-chars* saved-line-cap)))
             ;; 2) Stalled stdin pipe: admit a 128 KiB payload to block the writer on
             ;;    the kernel pipe buffer, verify repeated rejected submits do NOT grow
             ;;    the control queue, cancel while stalled, and unmount promptly.
             (let ((saved-write-cap lispm-kernel::*extension-max-queued-write-bytes*))
               (unwind-protect
                    (progn
                      (setf lispm-kernel::*extension-max-queued-write-bytes* (* 140 1024))
                      (let ((ext (lispm-kernel:mount-extension
                                  "stall" sbcl :args (list "--script" stalled-script))))
                        (with-kernel (kernel collector)
                          ;; Admitted 128 KiB submit fills the OS pipe buffer and blocks writer.
                          (lispm-kernel:handle-message
                           kernel (list :submit 2 :ext-stall
                                        (make-string (* 128 1024) :initial-element #\x)))
                          (sleep 0.1)
                          ;; Repeated oversized submits are rejected and must NOT append :cancel frames.
                          (dolist (req-id '(3 4 5))
                            (lispm-kernel:handle-message
                             kernel (list :submit req-id :ext-stall
                                          (make-string (* 160 1024) :initial-element #\y)))
                            (let* ((ms (await collector (lambda (m) (ext-find-done m req-id))))
                                   (done (ext-find-done ms req-id)))
                              (is (eq :failed (third done)))
                              (is (search "write queue limit exceeded" (fourth done)))))
                          (let ((cancel-count
                                  (sb-thread:with-mutex ((lispm-kernel::kernel-extension-state-lock ext))
                                    (count :cancel (lispm-kernel::kernel-extension-write-head ext)
                                           :key #'lispm-kernel::ext-write-item-kind))))
                            (is (zerop cancel-count)))
                          ;; Cancel the in-flight blocked request, then verify prompt unmount.
                          (lispm-kernel:handle-message kernel '(:cancel 2))
                          (let* ((ms2 (await collector (lambda (m) (ext-find-done m 2))))
                                 (done2 (ext-find-done ms2 2)))
                            (is (eq :cancelled (third done2)))))
                        (let ((t0 (get-internal-real-time)))
                          (lispm-kernel:unmount-extension "stall")
                          (let ((elapsed (/ (- (get-internal-real-time) t0)
                                            (float internal-time-units-per-second 1.0d0))))
                            (is (< elapsed 1.5d0))))))
                 (setf lispm-kernel::*extension-max-queued-write-bytes* saved-write-cap))))
        (lispm-kernel:unmount-all-extensions)))))

(deftest extension-utf8-partial-handshake-unterminated-and-keyword-budget ()
  "Partial UTF-8 handshake times out promptly; unterminated frames and keyword floods fail closed; UTF-8 round-trips."
  (with-directory (dir)
    (let* ((sbcl (sbcl-executable))
           (partial-utf8-script
             (write-temp-extension-script
              dir "partial-utf8.lisp"
              "(progn
                 (let ((raw (sb-sys:make-fd-stream (sb-sys:fd-stream-fd *standard-output*)
                                                   :output t :element-type '(unsigned-byte 8)
                                                   :buffering :none :auto-close nil)))
                   (write-byte #xE2 raw)
                   (finish-output raw))
                 (sleep 5))"))
           (unterminated-script
             (write-temp-extension-script
              dir "unterminated-ext.lisp"
              "(progn
                 (format t \"(hello :protocol 1 :extension \\\"unterm\\\" :jobs (:ext-unterm))~%\")
                 (finish-output)
                 (when (read-line *standard-input* nil nil)
                   (write-string \"(ok 1 42)\" *standard-output*)
                   (finish-output)))"))
           (kw-prefix (format nil "EXT-FLOOD-~D-" (get-internal-real-time)))
           (utf8-and-kw-script
             (write-temp-extension-script
              dir "utf8-kw-ext.lisp"
              (format nil "(progn
                 (format t \"(hello :protocol 1 :extension \\\"uk\\\" :jobs (:ext-echo-u8 :ext-vec :ext-kw-flood))~~%\")
                 (finish-output)
                 (loop for line = (read-line *standard-input* nil nil)
                       while line
                       for form = (let ((*read-eval* nil)) (read-from-string line))
                       do (cond
                            ((eq (first form) 'quit) (return))
                            ((and (eq (first form) 'submit) (eq (third form) :ext-echo-u8))
                             (format t \"(ok ~~D ~~S)~~%\" (second form) (fourth form))
                             (finish-output))
                            ((and (eq (first form) 'submit) (eq (third form) :ext-vec))
                             (format t \"(ok ~~D [1 [2~~C3] 4])~~%\" (second form) #\\Page)
                             (finish-output))
                            ((and (eq (first form) 'submit) (eq (third form) :ext-kw-flood))
                             (format t \"(ok ~~D (:~A1 :~A2 :~A3 :~A4 :~A5))~~%\"
                                     (second form))
                             (finish-output)))))"
                      kw-prefix kw-prefix kw-prefix kw-prefix kw-prefix))))
      (unwind-protect
           (progn
             ;; 1) Partial multibyte UTF-8 handshake byte must time out promptly
             (let ((t0 (get-internal-real-time))
                   (err-msg nil))
               (handler-case
                   (lispm-kernel:mount-extension
                    "utf8stall" sbcl :args (list "--script" partial-utf8-script)
                    :handshake-timeout 0.15d0)
                 (lispm-kernel:extension-error (err)
                   (setf err-msg (princ-to-string err))))
               (let ((elapsed (/ (- (get-internal-real-time) t0)
                                 (float internal-time-units-per-second 1.0d0))))
                 (is (and err-msg (search "timed out" err-msg)))
                 (is (< elapsed 1.5d0))))
             ;; 2) Unterminated response frame before EOF fails closed as PROTOCOL-ERROR
             (lispm-kernel:mount-extension
              "unterm" sbcl :args (list "--script" unterminated-script))
             (with-kernel (kernel collector)
               (lispm-kernel:handle-message kernel '(:submit 1 :ext-unterm nil))
               (let* ((ms (await collector (lambda (m) (ext-find-done m 1))))
                      (done (ext-find-done ms 1)))
                 (is (eq :failed (third done)))
                 (is (search "PROTOCOL-ERROR" (fourth done)))))
             (loop repeat 50 while (lispm-kernel:list-mounted-extensions) do (sleep 0.02))
             (is (null (lispm-kernel:list-mounted-extensions)))
             ;; 3) Explicit UTF-8 transport round-trip + bounded keyword interning
             (let ((saved-kw-cap lispm-kernel::*extension-max-new-keywords*))
               (unwind-protect
                    (progn
                      (setf lispm-kernel::*extension-max-new-keywords* 3)
                      (lispm-kernel:mount-extension
                       "uk" sbcl :args (list "--script" utf8-and-kw-script))
                      (with-kernel (kernel collector)
                        (let ((sample "你好-λ-🚀"))
                          (lispm-kernel:handle-message kernel (list :submit 2 :ext-echo-u8 sample))
                          (let ((ms (await collector (lambda (m) (ext-find-done m 2)))))
                            (is (equal (list :done 2 :success sample) (ext-find-done ms 2)))))
                        ;; Nested numeric vectors with #\Page whitespace consume 0 keyword budget
                        (lispm-kernel:handle-message kernel '(:submit 4 :ext-vec nil))
                        (let* ((ms4 (await collector (lambda (m) (ext-find-done m 4))))
                               (done4 (ext-find-done ms4 4)))
                          (is (eq :success (third done4)))
                          (is (equalp #(1 #(2 3) 4) (fourth done4))))
                        (lispm-kernel:handle-message kernel '(:submit 3 :ext-kw-flood nil))
                        (let* ((ms3 (await collector (lambda (m) (ext-find-done m 3))))
                               (done3 (ext-find-done ms3 3)))
                          (is (eq :failed (third done3)))
                          (is (search "PROTOCOL-ERROR" (fourth done3)))
                          (is (null (find-symbol (format nil "~A5" kw-prefix) :keyword))))))
                 (setf lispm-kernel::*extension-max-new-keywords* saved-kw-cap))))
        (lispm-kernel:unmount-all-extensions)))))

(deftest extension-concurrency-cap-call-timeout-and-malformed-err ()
  "Enforces per-extension in-flight cap, call timeout, and strict response validation."
  (with-directory (dir)
    (let* ((sbcl (sbcl-executable))
           (script
             (write-temp-extension-script
              dir "policy-ext.lisp"
              "(progn
                 (format t \"(hello :protocol 1 :extension \\\"pol\\\" :jobs (:ext-hold :ext-bad-err))~%\")
                 (finish-output)
                 (loop for line = (read-line *standard-input* nil nil)
                       while line
                       for form = (let ((*read-eval* nil)) (read-from-string line))
                       do (cond
                            ((eq (first form) 'quit) (return))
                            ((and (eq (first form) 'submit) (eq (third form) :ext-hold))
                             (format t \"(chunk ~D :holding)~%\" (second form))
                             (finish-output))
                            ((and (eq (first form) 'submit) (eq (third form) :ext-bad-err))
                             (format t \"(err ~D 123 456)~%\" (second form))
                             (finish-output)))))"))
           (saved-cap lispm-kernel::*extension-max-in-flight*)
           (saved-timeout lispm-kernel::*extension-call-timeout*))
      (unwind-protect
           (progn
             ;; 1) Concurrency cap (max 1) rejects second concurrent call immediately;
             ;;    first call times out cleanly under *extension-call-timeout*.
             (setf lispm-kernel::*extension-max-in-flight* 1
                   lispm-kernel::*extension-call-timeout* 0.35d0)
             (let ((ext (lispm-kernel:mount-extension
                         "pol" sbcl :args (list "--script" script))))
               (with-kernel (kernel collector)
                 (lispm-kernel:handle-message kernel '(:submit 1 :ext-hold nil))
                 (await collector (lambda (ms)
                                    (find-if (lambda (m) (and (eq (first m) :chunk) (eql (second m) 1)))
                                             ms)))
                 ;; Second concurrent call must fail immediately with busy error
                 (lispm-kernel:handle-message kernel '(:submit 2 :ext-hold nil))
                 (let* ((ms2 (await collector (lambda (m) (ext-find-done m 2))))
                        (done2 (ext-find-done ms2 2)))
                   (is (eq :failed (third done2)))
                   (is (search "busy" (fourth done2))))
                 ;; First call must time out rather than occupying :io worker forever
                 (let* ((ms1 (await collector (lambda (m) (ext-find-done m 1))))
                        (done1 (ext-find-done ms1 1)))
                   (is (eq :failed (third done1)))
                   (is (search "timed out" (fourth done1))))
                 ;; 2) Malformed (err ID 123 456) fails closed as PROTOCOL-ERROR and retires ext
                 (lispm-kernel:handle-message kernel '(:submit 3 :ext-bad-err nil))
                 (let* ((ms3 (await collector (lambda (m) (ext-find-done m 3))))
                        (done3 (ext-find-done ms3 3)))
                   (is (eq :failed (third done3)))
                   (is (search "PROTOCOL-ERROR" (fourth done3)))))
               (is (sb-concurrency:wait-on-gate (lispm-kernel::kernel-extension-done-gate ext)
                                                :timeout 2.0))
               (is (not (sb-thread:thread-alive-p (lispm-kernel::kernel-extension-writer-thread ext))))
               (is (not (sb-thread:thread-alive-p (lispm-kernel::kernel-extension-reader-thread ext))))))
        (setf lispm-kernel::*extension-max-in-flight* saved-cap
              lispm-kernel::*extension-call-timeout* saved-timeout)
        (lispm-kernel:unmount-all-extensions)))))

(deftest extension-pool-cap-reads-kernel-workers-and-credit-deadline ()
  "Aggregate pool cap tracks actual kernel :io-workers, credit-sink waits then times out, and literal :timeout chunks succeed."
  ;; 1) credit-sink-put-chunk enters credit wait and returns :timeout when future deadline expires
  (let* ((sink (lispm-kernel/csp:make-credit-sink :limit 8))
         (future (+ (get-internal-real-time)
                    (round (* 0.08d0 internal-time-units-per-second)))))
    (is (lispm-kernel/csp:credit-sink-put-chunk sink "12345678" :limit 8))
    (let ((t0 (get-internal-real-time)))
      (is (eq :timeout (lispm-kernel/csp:credit-sink-put-chunk sink "12345678"
                                                               :limit 8 :deadline future)))
      (let ((elapsed (/ (- (get-internal-real-time) t0)
                        (float internal-time-units-per-second 1.0d0))))
        (is (>= elapsed 0.05d0))
        (is (< elapsed 1.0d0)))))
  ;; 2) effective-extension-pool-cap reads actual kernel :io-workers (2 -> cap 1)
  (let ((k (lispm-kernel:start-kernel (lambda (ms) (declare (ignore ms)))
                                      :cpu-workers 1 :io-workers 2)))
    (unwind-protect
         (let ((lispm-kernel::*kernel* k)
               (lispm-kernel::*extension-max-in-flight* 4))
           (is (= 1 (lispm-kernel::effective-extension-pool-cap))))
      (lispm-kernel:stop-kernel k :timeout 2)))
  ;; 3) Literal `:timeout' chunk payload is delivered cleanly without triggering false timeout
  (with-directory (dir)
    (let* ((sbcl (sbcl-executable))
           (script
             (write-temp-extension-script
              dir "literal-timeout.lisp"
              "(progn
                 (format t \"(hello :protocol 1 :extension \\\"tok\\\" :jobs (:ext-tok))~%\")
                 (finish-output)
                 (loop for line = (read-line *standard-input* nil nil)
                       while line
                       for form = (let ((*read-eval* nil)) (read-from-string line))
                       do (cond
                            ((eq (first form) 'quit) (return))
                            ((and (eq (first form) 'submit) (eq (third form) :ext-tok))
                             (format t \"(chunk ~D :timeout)~%(ok ~D 42)~%\" (second form) (second form))
                             (finish-output)))))")))
      (unwind-protect
           (progn
             (lispm-kernel:mount-extension "tok" sbcl :args (list "--script" script))
             (with-kernel (kernel collector)
               (lispm-kernel:handle-message kernel '(:submit 1 :ext-tok nil))
               (let ((ms (await collector (lambda (m) (ext-find-done m 1)))))
                 (is (find-if (lambda (m) (and (eq (first m) :chunk) (eql (second m) 1)
                                               (eq (third m) :timeout)))
                              ms))
                 (is (equal '(:done 1 :success 42) (ext-find-done ms 1))))))
        (lispm-kernel:unmount-all-extensions)))))
