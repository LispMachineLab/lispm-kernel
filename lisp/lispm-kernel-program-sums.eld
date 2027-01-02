;;; lispm-kernel-program-sums.eld --- The kernel programs LispM downloads  -*- lisp-data -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; The SHA-256 of each program of the release kernel-program-VERSION, as
;; published, compressed: the program lispm-kernel-program.el downloads
;; for these sources.  A program whose SHA-256 is not the one here is
;; refused.  VERSION must be the version of the sources beside this file.
;; `lispm-kernel-program-batch-pin' writes it once the kernel-program
;; workflow has published that release.

(:version "d5199b5acca11ff3"
 :programs (("aarch64-apple-darwin" . "498620d9686c7d049c0a27a25cedbfab785b501f8b6df289c7f41f56b5c588f5")
            ("x86_64-apple-darwin" . "19714c444cb57569f8cb064248e022fd409143091b7510e4129d61dd946c64a2")
            ("x86_64-unknown-linux-gnu" . "b1c985901d67b92b5e8a59e87d84c555998bff1162e4fd9a505318a48f24bffb")))
