;;;; lispm-kernel.asd --- The LispM kernel, a Lisp beside Emacs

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

(defsystem "lispm-kernel"
  :description "LispM's kernel: work Emacs should not wait on, done on threads of a Lisp of its own"
  :author "Ryan.K"
  :license "AGPL-3.0-or-later"
  :depends-on ((:require "sb-posix")
               (:require "sb-concurrency")
               (:require "sb-bsd-sockets"))
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "csp")
               (:file "wire")
               (:file "json")
               (:file "files")
               (:file "runtime")
               (:file "jobs")
               (:file "extension")
               (:file "exec")
               (:file "reactor")
               (:file "acp-proxy")
               (:file "sse")
               (:file "fetch")
               (:file "search")
               (:file "sessions")
               (:file "merkle-hash")
               (:module "plan"
                :serial t
                :components ((:file "plan")
                             (:file "plan-compile")
                             (:file "algebraic-sandbox")
                             (:file "plan-exec")
                             (:file "plan-continuation-store")
                             (:file "plan-continuation-snapshot")
                             (:file "plan-continuation-resume")))
               (:file "agent-tools")
               (:file "agent")
               (:file "merkle-diff")
               (:file "merkle")
               (:file "merkle-jobs")
               (:module "prolog"
                :serial t
                :components ((:file "term")
                             (:file "parser")
                             (:file "check")
                             (:file "indexing")
                             (:file "builtins")
                             (:file "tabling")
                             (:file "engine")
                             (:file "org-project")
                             (:file "jobs")))
               (:file "main"))
  :in-order-to ((test-op (test-op "lispm-kernel/test"))))

(defsystem "lispm-kernel/test"
  :description "Tests of the LispM kernel"
  :author "Ryan.K"
  :license "AGPL-3.0-or-later"
  :depends-on ("lispm-kernel")
  :pathname "test/"
  :serial t
  :components ((:file "harness")
               (:file "csp-test")
               (:file "wire-test")
               (:file "json-test")
               (:file "files-test")
               (:file "runtime-test")
               (:file "extension-test")
               (:file "sessions-test")
               (:file "fetch-test")
               (:file "exec-test")
               (:file "acp-proxy-test")
               (:file "search-test")
               (:file "sse-test")
               (:file "plan-test")
               (:file "plan-continuation-test")
               (:file "agent-test")
               (:file "merkle-test")
               (:file "prolog-test"))
  :perform (test-op (operation component)
             (unless (uiop:symbol-call :lispm-kernel/test :run-tests)
               (error "The kernel's tests failed"))))
