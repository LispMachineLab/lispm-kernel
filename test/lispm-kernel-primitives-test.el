;;; lispm-kernel-primitives-test.el --- Tests for runtime exec, HTTP, and WebSocket -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Verifies that `lispm-exec', `lispm-local-http', and `lispm-websocket'
;; load and work inside `lispm-kernel' with zero dependency on `lispm-agent'
;; or `lispm-ui'.

;;; Code:

(require 'ert)
(require 'lispm-exec)
(require 'lispm-local-http)
(require 'lispm-websocket)

(ert-deftest lispm-kernel-primitives-test-exec-shell-command ()
  "Build local and remote shell command lists cleanly."
  (should (equal (lispm-exec-shell-command "/bin/sh" "-c" "echo hi")
                 '("/bin/sh" "-c" "echo hi")))
  (let ((remote (lispm-exec-shell-command "/bin/sh" "-c" "echo hi" t)))
    (should (= (length remote) 6))
    (should (equal (nth 0 remote) "/bin/sh"))
    (should (equal (nth 1 remote) "-c"))
    (should (equal (nth 5 remote) "echo hi"))))

(ert-deftest lispm-kernel-primitives-test-exec-override ()
  "Custom `lispm-exec-function' receives program, args, callback, and keywords."
  (let (seen result)
    (let ((lispm-exec-function
           (lambda (program args callback &rest options)
             (setq seen (list program args options))
             (funcall callback 0 "ok\n" ""))))
      (lispm-exec "echo" '("ok")
                  (lambda (exit out err)
                    (setq result (list exit out err)))
                  :input "hello" :timeout 5)
      (should (equal seen '("echo" ("ok") (:input "hello" :timeout 5))))
      (should (equal result '(0 "ok\n" ""))))))

(ert-deftest lispm-kernel-primitives-test-local-http-loopback-predicates ()
  "Loopback Host and Origin predicates admit only loopback targets."
  (should (lispm-local-http-loopback-host-p nil))
  (should (lispm-local-http-loopback-host-p "127.0.0.1:8080"))
  (should (lispm-local-http-loopback-host-p "localhost:3000"))
  (should (lispm-local-http-loopback-host-p "[::1]:9000"))
  (should-not (lispm-local-http-loopback-host-p "example.com"))
  (should (lispm-local-http-loopback-origin-p nil))
  (should (lispm-local-http-loopback-origin-p "http://127.0.0.1:8080"))
  (should (lispm-local-http-loopback-origin-p "https://localhost:3000"))
  (should-not (lispm-local-http-loopback-origin-p "https://evil.example")))

(ert-deftest lispm-kernel-primitives-test-local-http-headers ()
  "Header parser downcases names and trims surrounding whitespace."
  (let ((headers (lispm-local-http-headers
                  "GET / HTTP/1.1\r\nHost: 127.0.0.1:8080\r\nX-Token:  secret \r\n")))
    (should (equal (cdr (assoc "host" headers)) "127.0.0.1:8080"))
    (should (equal (cdr (assoc "x-token" headers)) "secret"))))

(ert-deftest lispm-kernel-primitives-test-websocket-api ()
  "WebSocket server module defines the RFC 6455 GUID and public entrypoints."
  (should (equal lispm-websocket-guid "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"))
  (should (fboundp 'lispm-websocket-serve))
  (should (fboundp 'lispm-websocket-send))
  (should (fboundp 'lispm-websocket-close)))

(provide 'lispm-kernel-primitives-test)
;;; lispm-kernel-primitives-test.el ends here
