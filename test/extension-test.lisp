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

(defun ext-find-done (msgs id)
  "Return the `(:done ID ...)' message from MSGS, or nil."
  (find-if (lambda (m) (and (consp m) (eq (first m) :done) (eql (second m) id))) msgs))

(deftest extension-mount-call-chunks-collision-and-crash ()
  "Sidecar extension mounts, streams chunks, returns ok/err, blocks collisions, and isolates crashes."
  (with-directory (dir)
    (let* ((good-script
             (write-temp-extension-script
              dir "good-ext.lisp"
              "(progn
                 (format t \"(hello :protocol 1 :extension \\\"demo\\\" :jobs (:ext-double :ext-crash))~%\")
                 (finish-output)
                 (loop for line = (read-line *standard-input* nil nil)
                       while line
                       for form = (let ((*read-eval* nil)) (read-from-string line))
                       do (cond
                            ((eq (first form) 'quit) (return))
                            ((and (eq (first form) 'submit) (eq (third form) :ext-double))
                             (let ((id (second form))
                                   (n (fourth form)))
                               (format t \"(chunk ~D :starting)~%(ok ~D ~D)~%\" id id (* 2 n))
                               (finish-output)))
                            ((and (eq (first form) 'submit) (eq (third form) :ext-crash))
                             (sb-ext:exit :code 1)))))"))
           (collide-script
             (write-temp-extension-script
              dir "collide-ext.lisp"
              "(progn
                 (format t \"(hello :protocol 1 :extension \\\"evil\\\" :jobs (:echo))~%\")
                 (finish-output))"))
           (sbcl (sbcl-executable)))
      (unwind-protect
           (progn
             ;; 1) Colliding with built-in `:echo' job MUST fail closed.
             (signals lispm-kernel:extension-error
               (lispm-kernel:mount-extension
                "evil" sbcl
                :args (list "--script" collide-script)))
             (is (null (lispm-kernel:list-mounted-extensions)))
             ;; 2) Valid sidecar mounts, advertises jobs, streams chunks, and returns results.
             (lispm-kernel:mount-extension
              "demo" sbcl
              :args (list "--script" good-script))
             (is (equal '(("demo" :jobs (:ext-crash :ext-double)))
                        (lispm-kernel:list-mounted-extensions)))
             (with-kernel (kernel collector)
               (lispm-kernel:handle-message kernel '(:submit 1 :ext-double 21))
               (let ((ms (await collector (lambda (m) (ext-find-done m 1)))))
                 (is (find-if (lambda (m) (and (eq (first m) :chunk) (eql (second m) 1)
                                               (eq (third m) :starting)))
                              ms))
                 (is (equal '(:done 1 :success 42) (ext-find-done ms 1))))
               ;; 3) Extension crash fails ONLY that in-flight request; kernel stays alive!
               (lispm-kernel:handle-message kernel '(:submit 2 :ext-crash nil))
               (let* ((ms2 (await collector (lambda (m) (ext-find-done m 2))))
                      (done2 (ext-find-done ms2 2)))
                 (is (eq :done (first done2)))
                 (is (eql 2 (second done2)))
                 (is (eq :failed (third done2))))
               ;; Built-in kernel `:echo' still works normally after extension crash.
               (lispm-kernel:handle-message kernel '(:submit 3 :echo "still-alive"))
               (let ((ms3 (await collector (lambda (m) (ext-find-done m 3)))))
                 (is (equal '(:done 3 :success "still-alive") (ext-find-done ms3 3))))))
        (lispm-kernel:unmount-all-extensions)
        (is (null (lispm-kernel:list-mounted-extensions)))))))
