;;; lispm-kernel-program-sums.eld --- The kernel programs LispM downloads  -*- lisp-data -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; The SHA-256 of each program of the release kernel-program-VERSION, as
;; published, compressed: the program lispm-kernel-program.el downloads
;; for these sources.  A program whose SHA-256 is not the one here is
;; refused.  VERSION must be the version of the sources beside this file.
;; `lispm-kernel-program-batch-pin' writes it once the kernel-program
;; workflow has published that release.

(:version "3b0d10c3ab855ff7"
 :programs (("aarch64-apple-darwin" . "c7273f122ae76b1afcc86437f344b58dad54c7b62311f309a320fa5cc9248ec3")
            ("x86_64-apple-darwin" . "a91c9672d4662577ef97d492b27c5e2972abe09aea1208a63f8fba128f9a3092")
            ("x86_64-unknown-linux-gnu" . "6f3f31c02105f14ae457266dd8416f0d46127745cf0db167b11bfb782f630da8")))
