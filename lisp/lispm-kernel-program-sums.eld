;;; lispm-kernel-program-sums.eld --- The kernel programs LispM downloads  -*- lisp-data -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; The SHA-256 of each program of the release kernel-program-VERSION, as
;; published, compressed: the program lispm-kernel-program.el downloads
;; for these sources.  A program whose SHA-256 is not the one here is
;; refused.  VERSION must be the version of the sources beside this file.
;; `lispm-kernel-program-batch-pin' writes it once the kernel-program
;; workflow has published that release.

(:version "80c3c96428fc229e"
 :programs (("aarch64-apple-darwin" . "3dc0f41bf53b0bfcf3fb6684333825d6569197b8ea9bceeb67ed1f16a6c18bd3")
            ("x86_64-apple-darwin" . "e05c6d1f90339a7b952c3f09a305eb4d522b8a6b18c94b5ee525e1f500b2ee3d")
            ("x86_64-unknown-linux-gnu" . "513194e6fa951f5bd96585b9b7b6ac7ba8c0604f2302c0d23411702c6e95c3f2")))
