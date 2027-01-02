# Copyright (C) 2026  Ryan.K
# SPDX-License-Identifier: AGPL-3.0-or-later
#
#   make              build the kernel program, build/lispm-kernel
#   make test         the kernel's own tests, then Emacs's with that program
#   make test-lisp    the kernel's own tests
#   make test-emacs   Emacs's tests (lispm-agent's beside, or LISPM_AGENT)
#   make compile      byte-compile the Emacs Lisp, warnings failing it
#   make bench        measure session discovery against Emacs's own reader
#   make pin              pin the published programs of these sources
#   make check-pins       check the pins against the release (notice if stale)
#   make check-pins-strict fail unless pins match the current sources and release

SBCL ?= sbcl
EMACS ?= emacs
# lisp/ of lispm-agent, the editor's agents, whose session readers the
# kernel feeds: a checkout beside this one by default.
LISPM_AGENT ?= ../lispm-agent/lisp
LISPM_AGENT_DEPS ?= $(dir $(patsubst %/,%,$(LISPM_AGENT))).deps
# LispM UI (including Kit), which translates the agent's words and asks
# for it: a checkout beside this one by default.
LISPM_UI ?= ../lispm-ui
# LispM Auth, which `lispm-agent' requires for encrypted secrets.
LISPM_AUTH ?= ../lispm-auth
# LispM Desktop's lisp/, whose terminals and frame clock the terminals
# benchmark runs with: a checkout beside this one by default.
LISPM_DESKTOP ?= ../lispm-desktop/lisp
# The session benchmark, see docs/benchmark.md.  BENCH_TERMINALS=8
# measures discovery while the desktop's terminals draw.
BENCH_REPEATS ?= 4
BENCH_TERMINALS ?= 0
BENCH_OUTPUT ?= docs/session-benchmark.json
BENCH_AGENTS ?= 8,24,32
BENCH_AGENT_OUTPUT ?= docs/agent-benchmark.json
AGENT_SHELL ?= ../agent-shell
ACP_EL ?= ../acp.el
SHELL_MAKER ?= ../shell-maker
LISPM_ACP ?= ../lispm-acp
BENCH_ACP_REPEATS ?= 3
BENCH_ACP_OUTPUT ?= docs/acp-benchmark.json
SBCL_RUN = $(SBCL) --non-interactive --no-sysinit --no-userinit
PROGRAM = build/lispm-kernel
SOURCES = lispm-kernel.asd scripts/build.lisp $(wildcard src/*.lisp) $(wildcard src/plan/*.lisp) $(wildcard src/prolog/*.lisp)
AGENTS = $(wildcard $(LISPM_AGENT)/lispm-agents.el)
AUTH = $(wildcard $(LISPM_AUTH)/lispm-auth.el)
UI_DIRS = $(LISPM_UI) $(wildcard $(LISPM_UI)/src $(LISPM_UI)/src/*)
EMACS_BATCH = $(EMACS) -Q --batch -L lisp $(if $(AGENTS),$(addprefix -L ,$(UI_DIRS)) $(if $(AUTH),-L $(LISPM_AUTH)) -L $(LISPM_AGENT))

.PHONY: all test test-lisp test-emacs compile bench bench-agents bench-acp pin check-pins check-pins-strict clean

all: $(PROGRAM)

$(PROGRAM): $(SOURCES)
	$(SBCL_RUN) --load scripts/build.lisp

test: test-lisp test-emacs

test-lisp:
	$(SBCL_RUN) --eval '(require :asdf)' --eval '(push (uiop:getcwd) asdf:*central-registry*)' \
	  --eval '(asdf:test-system "lispm-kernel")'

test-emacs: $(PROGRAM)
	LISPM_KERNEL_PROGRAM=$(abspath $(PROGRAM)) $(EMACS_BATCH) \
	  -l test/lispm-kernel-test.el -l test/lispm-kernel-program-test.el -l test/lispm-kernel-package-test.el \
	  -l test/lispm-kernel-exec-test.el -l test/lispm-kernel-agent-test.el \
	  -l test/lispm-kernel-acp-test.el \
	  -l test/lispm-kernel-primitives-test.el -l test/lispm-kernel-plan-test.el \
	  -l test/lispm-kernel-merkle-test.el -l test/lispm-kernel-prolog-test.el \
	  $(if $(AGENTS),-l test/lispm-kernel-desktop-test.el) \
	  -f ert-run-tests-batch-and-exit
	$(if $(AGENTS),,@echo "No lispm-agent at $(LISPM_AGENT): the tests of the agents' sessions were skipped")

compile:
	$(EMACS_BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile lisp/*.el $(if $(AGENTS),bench/*.el)
	/bin/rm -f lisp/*.elc bench/*.elc
	$(if $(AGENTS),,@echo "No lispm-agent at $(LISPM_AGENT): the benchmark was not byte-compiled")

bench: $(PROGRAM)
	python3 scripts/bench-sessions.py --emacs $(EMACS) --make $(MAKE) \
	  --repeats $(BENCH_REPEATS) --terminals $(BENCH_TERMINALS) \
	  --agent $(LISPM_AGENT) --ui $(LISPM_UI) \
	  --desktop $(LISPM_DESKTOP) --output $(BENCH_OUTPUT)

bench-agents: $(PROGRAM)
	python3 scripts/bench-agents.py --emacs $(EMACS) --program $(PROGRAM) \
	  --agent $(LISPM_AGENT) --agent-deps $(LISPM_AGENT_DEPS) \
	  --ui $(LISPM_UI) --auth $(LISPM_AUTH) \
	  --agents $(BENCH_AGENTS) --repeats $(BENCH_REPEATS) \
	  --output $(BENCH_AGENT_OUTPUT)

bench-acp: $(PROGRAM)
	python3 scripts/bench-acp.py --emacs $(EMACS) --program $(PROGRAM) \
	  --agent-shell $(AGENT_SHELL) --acp-el $(ACP_EL) \
	  --shell-maker $(SHELL_MAKER) --lispm-acp $(LISPM_ACP) \
	  --repeats $(BENCH_ACP_REPEATS) --output $(BENCH_ACP_OUTPUT)

pin:
	$(EMACS) -Q --batch -L lisp -l lispm-kernel-program -f lispm-kernel-program-batch-pin

check-pins:
	LISPM_KERNEL_PIN_CHECK=1 $(EMACS) -Q --batch -L lisp -l lispm-kernel-program \
	  -f lispm-kernel-program-batch-pin

check-pins-strict:
	LISPM_KERNEL_PIN_CHECK=1 LISPM_KERNEL_PIN_STRICT=1 $(EMACS) -Q --batch -L lisp -l lispm-kernel-program \
	  -f lispm-kernel-program-batch-pin

clean:
	/bin/rm -rf build
