# lispm-kernel

<p align="center"><a href="https://lispm.ai">Website</a> · <a href="https://github.com/LispMachineLab/lispm">LispM</a> · <a href="https://github.com/LispMachineLab/lispm-desktop">LispM Desktop</a> · <a href="https://github.com/LispMachineLab/lispm-agent">LispM Agent</a></p>

LispM's background runtime kernel: a multi-threaded Common Lisp (SBCL) process beside GNU Emacs
that handles session scanning, package/TLS downloads, and subprocess execution over an
S-expression protocol so Emacs never freezes.

<p align="center"><img src="https://lispm.ai/assets/screenshots/kernel-panel.webp" alt="LispM Kernel running in Control Panels inside LispM Desktop" width="820" /></p>

## Quick start

In LispM Desktop, enable **Use LispM Kernel** in **Control Panels › Kernel**.  In standalone
Emacs 30.1+:

```elisp
(add-to-list 'load-path "/path/to/lispm-kernel/lisp")
(require 'lispm-kernel-desktop)
(require 'lispm-kernel-package)
(require 'lispm-kernel-exec)
(lispm-kernel-sessions-mode 1)
(lispm-kernel-package-mode 1)
(lispm-kernel-exec-mode 1)
```

A SHA-256 verified prebuilt binary downloads automatically on first use (no local SBCL required).

## What it offloads

- **Agent session scanning**: Reads Codex and Claude Code transcripts in parallel across SBCL threads with incremental caching.
- **Package & binary downloads**: Moves `package.el` and `lispm-prebuilt` TLS handshakes and downloads off Emacs's main thread.
- **Subprocess execution & runtime primitives**: Provides `lispm-exec`, `lispm-local-http`, and `lispm-websocket` without blocking `fork`s in Emacs.

## Reference & AI docs

- Full S-expression protocol, architecture (`docs/architecture.md`), build/test commands, and release process: [llms.txt](llms.txt)

## License

AGPL-3.0-or-later. See [LICENSE](LICENSE).
