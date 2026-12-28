;;;; acp-proxy-test.lisp --- Tests for the bidirectional ACP JSON-RPC proxy

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:lispm-kernel/test)

(defun make-acp-text-chunk-json (session update text)
  (format nil "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":~S,\"update\":{\"sessionUpdate\":~S,\"content\":{\"type\":\"text\",\"text\":~S}}}}"
          session update text))

(deftest acp-classify-pure-text-and-thought-chunks ()
  (let ((msg (lispm-kernel:classify-acp-line
              (make-acp-text-chunk-json "s1" "agent_message_chunk" "hello ")))
        (thought (lispm-kernel:classify-acp-line
                  (make-acp-text-chunk-json "s1" "agent_thought_chunk" "hmm"))))
    (is (equal '(:text-chunk "s1" "agent_message_chunk" "hello ") msg))
    (is (equal '(:text-chunk "s1" "agent_thought_chunk" "hmm") thought))))

(deftest acp-classify-preserves-metadata-and-non-text-as-raw-json ()
  (let* ((with-meta "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"s1\",\"update\":{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"hi\",\"_meta\":{\"k\":1}}}}}")
         (with-top-ext "{\"jsonrpc\":\"2.0\",\"_meta\":{\"trace\":\"abc\"},\"method\":\"session/update\",\"params\":{\"sessionId\":\"s1\",\"update\":{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"hi\"}}}}")
         (tool-call "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"s1\",\"update\":{\"sessionUpdate\":\"tool_call\",\"toolCallId\":\"t1\"}}}")
         (response "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"stopReason\":\"end_turn\"}}")
         (bad "{not valid json"))
    (is (equal (list :json with-meta) (lispm-kernel:classify-acp-line with-meta)))
    (is (equal (list :json with-top-ext) (lispm-kernel:classify-acp-line with-top-ext)))
    (is (equal (list :json tool-call) (lispm-kernel:classify-acp-line tool-call)))
    (is (equal (list :json response) (lispm-kernel:classify-acp-line response)))
    (is (equal '(:invalid) (lispm-kernel:classify-acp-line bad)))))

#+unix
(deftest acp-proxy-failed-start-emits-terminal-exit ()
  (let* ((events (sb-concurrency:make-queue :name "acp-fail-events"))
         (gate (sb-concurrency:make-gate :name "acp-fail-exit" :open nil))
         (kernel (lispm-kernel:start-kernel
                  (lambda (messages)
                    (dolist (msg messages)
                      (let ((datum (read-message msg)))
                        (sb-concurrency:enqueue datum events)
                        (when (and (consp datum)
                                   (eq (first datum) :acp-event)
                                   (eql (second datum) 99)
                                   (eq (getf (third datum) :kind) :exit))
                          (sb-concurrency:open-gate gate))))))))
    (unwind-protect
         (progn
           (lispm-kernel:handle-message
            kernel (list :acp-start 99
                         (list :program "/nonexistent/lispm-acp-binary-xyz"
                               :args '()
                               :search nil)))
           (is (sb-concurrency:wait-on-gate gate :timeout 5))
           (let ((received '()))
             (loop (multiple-value-bind (item ok) (sb-concurrency:dequeue events)
                     (unless ok (return))
                     (push item received)))
             (is (some (lambda (e)
                         (and (eq (first e) :acp-event)
                              (eql (second e) 99)
                              (eq (getf (third e) :kind) :error)))
                       received))
             (is (some (lambda (e)
                         (and (eq (first e) :acp-event)
                              (eql (second e) 99)
                              (eq (getf (third e) :kind) :exit)
                              (stringp (getf (third e) :reason))))
                       received))))
      (lispm-kernel:stop-kernel kernel :timeout 5))))

(deftest acp-coalescer-merges-consecutive-and-flushes-before-control ()
  (let ((coal (lispm-kernel:make-acp-coalescer)))
    (is (lispm-kernel:acp-coalescer-empty-p coal))
    (is (null (lispm-kernel:acp-coalescer-push coal '(:text-chunk "s1" "agent_message_chunk" "A") 100 65536 16)))
    (is (null (lispm-kernel:acp-coalescer-push coal '(:text-chunk "s1" "agent_message_chunk" "B") 102 65536 16)))
    (is (null (lispm-kernel:acp-coalescer-push coal '(:text-chunk "s1" "agent_message_chunk" "C") 105 65536 16)))
    (let ((ev1 (lispm-kernel:acp-coalescer-push coal '(:text-chunk "s1" "agent_thought_chunk" "T1") 106 65536 16)))
      (is (= 1 (length ev1)))
      (is (equal '(:kind :text-chunk :session "s1" :update "agent_message_chunk"
                   :text "ABC" :merged 3)
                 (first ev1))))
    (let ((ev2 (lispm-kernel:acp-coalescer-push coal '(:json "{\"id\":1,\"result\":{}}") 107 65536 16)))
      (is (= 2 (length ev2)))
      (is (equal '(:kind :text-chunk :session "s1" :update "agent_thought_chunk"
                   :text "T1" :merged 1)
                 (first ev2)))
      (is (equal '(:kind :json :line "{\"id\":1,\"result\":{}}") (second ev2)))
      (is (lispm-kernel:acp-coalescer-empty-p coal)))))

(deftest acp-coalescer-respects-max-chars-and-zero-window ()
  (let ((coal (lispm-kernel:make-acp-coalescer)))
    (let ((ev (lispm-kernel:acp-coalescer-push coal '(:text-chunk "s1" "agent_message_chunk" "hi") 100 65536 0)))
      (is (= 1 (length ev)))
      (is (equal "hi" (getf (first ev) :text)))
      (is (= 1 (getf (first ev) :merged)))
      (is (lispm-kernel:acp-coalescer-empty-p coal)))
    (is (null (lispm-kernel:acp-coalescer-push coal '(:text-chunk "s1" "agent_message_chunk" "123") 100 5 16)))
    (let ((ev (lispm-kernel:acp-coalescer-push coal '(:text-chunk "s1" "agent_message_chunk" "456") 101 5 16)))
      (is (= 1 (length ev)))
      (is (equal "123456" (getf (first ev) :text)))
      (is (= 2 (getf (first ev) :merged)))
      (is (lispm-kernel:acp-coalescer-empty-p coal)))))

#+unix
(deftest acp-proxy-live-bidirectional-coalescing-roundtrip ()
  (let* ((events (sb-concurrency:make-queue :name "acp-test-events"))
         (gate (sb-concurrency:make-gate :name "acp-test-done" :open nil))
         (kernel (lispm-kernel:start-kernel
                  (lambda (messages)
                    (dolist (msg messages)
                      (let ((datum (read-message msg)))
                        (sb-concurrency:enqueue datum events)
                        (when (and (consp datum)
                                   (eq (first datum) :acp-event)
                                   (eq (getf (third datum) :kind) :json)
                                   (search "end_turn" (getf (third datum) :line)))
                          (sb-concurrency:open-gate gate))))))))
    (unwind-protect
         (let ((script "import sys, json
for line in sys.stdin:
    msg = json.loads(line)
    rid = msg.get('id')
    for i in range(10):
        sys.stdout.write(json.dumps({'jsonrpc':'2.0','method':'session/update','params':{'sessionId':'s1','update':{'sessionUpdate':'agent_message_chunk','content':{'type':'text','text':f'c{i},'}}}}) + '\\n')
    sys.stdout.write(json.dumps({'jsonrpc':'2.0','id':rid,'result':{'stopReason':'end_turn'}}) + '\\n')
    sys.stdout.flush()
"))
           (lispm-kernel:handle-message
            kernel (list :acp-start 42
                         (list :program "python3"
                               :args (list "-u" "-c" script)
                               :search t
                               :coalesce-ms 50
                               :coalesce-max-chars 65536)))
           (lispm-kernel:handle-message
            kernel (list :acp-write 42 "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"session/prompt\"}"))
           (is (sb-concurrency:wait-on-gate gate :timeout 5))
           (lispm-kernel:handle-message kernel (list :acp-stop 42))
           (let ((received '()))
             (loop (multiple-value-bind (item ok) (sb-concurrency:dequeue events)
                     (unless ok (return))
                     (push item received)))
             (setf received (nreverse received))
             (let* ((chunks (remove-if-not (lambda (e)
                                             (and (eq (first e) :acp-event)
                                                  (eq (getf (third e) :kind) :text-chunk)))
                                           received))
                    (jsons (remove-if-not (lambda (e)
                                            (and (eq (first e) :acp-event)
                                                 (eq (getf (third e) :kind) :json)))
                                          received))
                    (joined (apply #'concatenate 'string
                                   (mapcar (lambda (e) (getf (third e) :text)) chunks)))
                    (total-merged (loop for e in chunks sum (getf (third e) :merged))))
               (is (plusp (length chunks)))
               (is (< (length chunks) 10))
               (is (= 10 total-merged))
               (is (string= "c0,c1,c2,c3,c4,c5,c6,c7,c8,c9," joined))
               (is (= 1 (length jsons)))
               (is (not (null (search "end_turn" (getf (third (first jsons)) :line))))))))
      (lispm-kernel:stop-kernel kernel :timeout 5))))
