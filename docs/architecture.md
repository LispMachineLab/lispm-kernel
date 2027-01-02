# Architecture

Emacs runs Lisp, process output and redisplay on one thread. Work that
takes longer than a frame belongs elsewhere, and the kernel is that
elsewhere: a second Lisp, SBCL, in a process of its own. It runs jobs on
native threads, without a global lock, and hands Emacs the results in
pieces Emacs can take in between keystrokes.

```
Emacs                                         kernel (SBCL core: CSP channels, zero domain mutexes)
  lispm-kernel-submit ──(submit ...)──stdin──▶  reader ─▶ control-mbox ─▶ P_scheduler ─▶ workers (:cpu, :io)
                                                                              │               │ emit
  filter ─▶ lines ─▶ frame clock ◀──stdout── P_writer ◀── credit-sink ◀───────┴───────────────┘
              lispm-kernel-dispatch: a slice at a time, giving way to typing
```

## Layering: Core Substrate vs. Optional Domain Subsystems

The kernel binary is split into two architectural layers:

1. **Core kernel substrate** (`src/csp.lisp`, `src/runtime.lisp`,
   `src/reactor.lisp`, `src/wire.lisp`, `src/json.lisp`, `src/files.lisp`,
   plus core worker jobs in `src/jobs.lisp`, `src/exec.lisp`, `src/fetch.lisp`,
   `src/search.lisp`, `src/sse.lisp`, and `src/sessions.lisp`):
   - Single-owner CSP scheduling (`P_scheduler`), credit-bounded output
     (`P_writer`), and non-blocking I/O multiplexing (`reactor`) with zero
     domain mutexes on Unix builds (Windows builds use one internal
     `win32-wakeup` mutex in `src/exec.lisp` for handle wakeup).
   - Pure S-expression wire protocol, RFC 8259 JSON parser, and nanosecond
     filesystem stat/range primitives.

2. **Optional domain subsystems** hosted in the same binary for zero-IPC
   overhead, each behind its own package or actor boundary:
   - **Agent control plane** (`src/agent.lisp`, `src/agent-tools.lisp`):
     single-owner CSP actor coordinator (`P_agents`, zero domain mutexes)
     managing per-session turn state, viewport-aware delta coalescing, editor
     effect RPCs, approvals, and resync logs. Callers may supply `:editor-tools`
     and `:kernel-tools` in `agent-start` or `agent-turn` payloads, falling back
     to `*agent-default-editor-tools*` and `*agent-default-kernel-tools*` only
     when omitted.
   - **ACP multiplexed proxy** (`src/acp-proxy.lisp`, `lisp/lispm-kernel-acp.el`):
     single-owner `P_acp` actor (zero domain mutexes) running local ACP NDJSON
     subprocesses off Emacs's main thread with ordered text/thought coalescing.
   - **Algebraic Plan IR & executor** (`src/plan/`, package `lispm-kernel/plan`):
     typed Plan IR, pure rewrite/compilation passes, stamp/epoch cache,
     algebraic sandbox, and durable continuations. Unlike the core CSP
     substrate, `lispm-kernel/plan` uses explicit mutex boundaries for shared
     worker-pool state:
     - `plan-cache` (`src/plan/plan-exec.lisp`): guards stamp/epoch file cache
       entries and the cache epoch counter.
     - `plan-exec-ctx` (`src/plan/plan-exec.lisp`): guards parallel wave
       execution context and settled result tables.
     - `overlay-cell` (`src/plan/plan-exec.lisp`): per-cell lock guarding
       concurrent writes to staged `:overlay` handlers.
     - `plan-cont-secret` and `plan-resident-continuations`
       (`src/plan/plan-continuation-store.lisp`): guard HMAC secret
       initialization and the resident continuation table.
   - **Content-addressed Merkle store** (`src/merkle*.lisp`, package
     `lispm-kernel/merkle`): pure SBCL SHA-256 CAS, short-chain DAG, 3-way
     merge, and reachability GC. Uses two explicit mutexes in `src/merkle.lisp`:
     - `merkle-store`: serializes per-store CAS object, ref, and GC mutations.
     - `merkle-store-registry`: guards the process-wide open-store registry.

## The wire

Every message is one datum on one line, in Emacs Lisp's syntax. Emacs
reads the kernel's with its own `read`, and prints its own with `prin1`,
newlines and control characters escaped. Only data cross: integers,
strings, symbols, lists and vectors; Emacs strips strings of their text
properties and refuses what the kernel would not read, such as `1+`, a
symbol it would take for a number. The kernel's reader, `src/wire.lisp`,
is not Common Lisp's. It reads Emacs's string escapes, interns nothing
but keywords, and evaluates nothing. A plain symbol from Emacs arrives as
a keyword, `codex` as `:codex`. The kernel prints a keyword as `:name` and
any other symbol as its bare name, so its own words reach Emacs as plain
symbols.

### Core job RPC & lifecycle commands

| Emacs sends | The kernel answers |
|---|---|
| `(submit ID JOB INPUT :owner O :generation G :priority P)` | `(chunk ID DATA)`…, then one `(done ID STATUS VALUE)` |
| `(cancel ID)` | the request's `done`, `cancelled` |
| `(supersede OWNER GENERATION)` | the `done` of the owner's older requests, `cancelled` |
| `(stats)` | `(stats PLIST)` |
| `(ping DATA...)` | `(pong DATA...)` |
| `(clear-caches)`, `(quit)` | nothing |
| a malformed line | `(protocol-error TEXT)`, and `(done ID rejected malformed)` when it was a `submit` |

### Agent control-plane commands (`:agent-actors` feature)

Routed directly to `P_agents` (`src/agent.lisp`) without request-ID job routing:

| Emacs sends | The kernel answers |
|---|---|
| `(agent-start SESSION CONFIG)` | `(turn-event SESSION (:type :session-ready ...))` |
| `(agent-turn SESSION INPUT)` | `(turn-event ...)`, `(editor-effect-request ...)`, `(approval-request ...)` |
| `(agent-cancel SESSION)` | `(turn-event SESSION (:type :turn-cancelled ...))` |
| `(agent-effect-reply SESSION EFFECT-ID STATUS RESULT)` | settles pending editor effect and advances turn |
| `(agent-approval-decision SESSION CALL-ID DECISION &key :reason)` | executes or denies pending tool call |
| `(agent-viewport-subscribe SESSION MODE)` | adjusts coalescing cadence (`:visible` or `:hidden`) |
| `(agent-resync SESSION &key :since-seq)` | `(agent-snapshot SESSION PLIST)` |
| `(agent-list)` | `(agent-list LIST)` |
| `(agent-stop SESSION)` | cancels active turn and removes session actor |

### ACP proxy commands (`:acp-proxy` feature)

Routed directly to `P_acp` (`src/acp-proxy.lisp`):

| Emacs sends | The kernel answers |
|---|---|
| `(acp-start ID SPEC)` | `(acp-event ID (:kind :started ...))`, `:text-chunk`, `:json`, `:stderr`, `:error`, `:exit` |
| `(acp-write ID PAYLOAD)` | writes NDJSON payload to subprocess stdin |
| `(acp-stop ID)` | terminates subprocess (SIGTERM, then SIGKILL fallback) and suppresses `:exit` (unlike spontaneous subprocess exit) |

The kernel says `(hello :protocol 1 :pid … :lisp … :jobs … :features …)` first. Emacs
refuses a kernel of another protocol.

## Mailboxes

Mailboxes use SBCL's CAS FIFO queue directly; they do not use its
mutex-backed mailbox semaphore. A parked receiver registers a private
one-word latch and rechecks the queue before sleeping. Sending publishes
a message before marking and waking registered latches, so a receiver
which starts waiting concurrently either finds the message or sees a
set latch. The send path does not take a mailbox mutex or wait for a
receiver. Wakeup work is proportional to the number of registered
receivers; typical protocol mailboxes have only one.

On SBCL builds with the native futex ABI, waiting uses an OS compare and
park (Linux futex or Darwin ulock, enabled by default on macOS ARM64 in
SBCL 2.6.9). Other builds, including default Intel macOS builds without
that ABI, use receive-side sleep backoff from 1 to 10 ms: this can increase
wake latency and causes some periodic idle wakeups. This describes the
mailbox path, not a global lock-freedom guarantee: cancellation and batch
completion still use SBCL gates, which take internal locks.

## Requests

Emacs chooses each request's ID. Every request gets exactly one `done`,
and its chunks come before it. STATUS is one of:

- `success`, and the job's result;
- `failed`, and why;
- `cancelled`;
- `rejected`, and why: `capacity`, `stale`, `unknown-job`, `duplicate`,
  `closed`, or `malformed` for a submission the kernel could not read.

Admission is bounded: 256 requests at once, 64 of one owner. An owner's
newer generation cancels its older requests, queued or running, and a
request of an older one is rejected as stale. Emacs filters the same way,
so a superseded callback hears nothing more.

Requests are coordinated by a single sequential process (`P_scheduler` in
`src/runtime.lisp`, built on `src/csp.lisp` and `:sb-concurrency`) without
domain mutexes: idle workers of each class (`:cpu` and `:io`) announce
readiness on `control-mbox` and receive the highest effective-priority
request (raised by one for every 50 ms waited, oldest of equals first) on
their private mailbox. Data-parallel batches share a bounded persistent
`subworker` pool with caller work-helping rather than spawning transient OS
threads. Cancelling a queued request answers it at once; cancelling a
running request opens its broadcast `cancel-token` gate, waking `poll`,
subprocess waits, or credit-sink backpressure immediately without polling.
A job that signals an error fails its request, and the worker goes on.

## The outbox

Messages for Emacs wait in the outbox, which one thread writes out.
Chunks count against a limit of 4 M characters. While Emacs reads slower
than jobs emit, an emitting job waits there, until there is room or it is
cancelled. Final and other messages never wait, so a final word is never
lost to a full outbox. A final message longer than the limit, or one
holding what Emacs cannot read, fails its request instead.

## Emacs's side

`lisp/lispm-kernel.el` starts the program, sends requests and takes the
kernel's output in. The process filter only splits lines. `lispm-kernel-dispatch`
handles at least one message per slice. Before each further message it
checks queued Emacs input and the `lispm-kernel-slice-seconds` deadline.
It polls for native input after the first message and then at the next
message boundary after eight more messages or 250 microseconds, whichever
comes first. A running callback cannot be preempted.

`lispm-kernel-scheduler` decides when dispatch runs. It uses a timer
unless a host sets it to a clock of its own. LispM Desktop sets it
to its frame clock, at depth 10, after the terminals
(`lisp/lispm-desktop-kernel.el` in its repository).
Process output requests a timer or a frame, and one timer a second
watches deadlines while requests wait. A request past `lispm-kernel-request-timeout` hears `timeout`, and
the kernel is asked to cancel it. When the kernel exits, every request
waiting hears `lost`.

## Sessions

`src/sessions.lisp` reads the agents' sessions as the editor's agents'
own readers do, which lispm-agent holds since they left LispM Desktop:
`lispm-agents-codex.el`, `lispm-agents-claude.el` and `lispm-agents.el`
are its reference, and `test/lispm-kernel-desktop-test.el` checks it
against them.

- Codex: `rollout-*.jsonl`, any case, below the root; symbolic links to
  directories are not followed. A session is its head's first
  `session_meta`, titled by the first prompt a person typed in its head,
  else in its first MiB, else in its tail, or by its thread name in
  Codex's session index, which wins. Untitled sessions are left out.
  Codex may record tools and instructions over the whole head before
  the first prompt, so the first MiB is read when the head holds none,
  its last line cut left out.
- Claude Code: `PROJECT/*.jsonl`. A session is named by its file and
  titled by the last custom title or summary of its head and tail, else
  by the head's first prompt, or by the `custom-title.json` beside it,
  which wins.

A transcript's head is its first 64 KiB, and its tail its last 16 KiB
after that; a line cut at either end is left out. Lines are JSON as
Emacs's `json-parse-string` takes it: a lone surrogate escape, a number
that rounds to infinity or nesting deeper than 10001 leave the line out,
as in Emacs. One difference remains: where a region is not valid UTF-8,
the kernel reads U+FFFD for each invalid byte, while Emacs may decode the
whole region another way. A file's stamp is its
kind, size, inode, device, and modification and change times in
nanoseconds, from the C library's `stat` (`src/files.lisp`), checked
against sb-posix on first use. Each transcript read is kept with its
stamp, so the next scan reads only those that changed. A complete scan
forgets those it did not see; a scan cut short at 32 levels or a million
entries does not. Transcripts are read on four threads at once, and of the
sessions of one id the newest transcript's is kept. Files that vanish,
are no regular files or cannot be read are counted as skipped. Only a
root that cannot be listed fails a scan, and Emacs then reads it the
agents' own way.

`lisp/lispm-kernel-desktop.el`'s `lispm-kernel-sessions-mode` gives the
editor's agents session readers that answer at once with what the kernel
read last, or `pending`. They have it read again once that is older than
`lispm-kernel-desktop-cache-seconds`, or when the agents' list reads
sessions anew. Each session also says whether its latest turn had ended
(`:turn-ended`), read from the transcript's end as lispm-agent's `:ready`
reads it: its last 16 KiB, or its last 256 KiB when those hold no record
of a turn. The same readings answer three more callers in lispm-agent.
`lispm-agents-session-lookup-functions` looks a session up, for its
transcript and its turn, when the agents bridge asks whether an agent is
free for a message; it never waits and never reads the agents' own way.
`lispm-agents-read-sessions-function` lists every session strictly
asynchronously without ever blocking Emacs: both terminals learning their
session and the session picker answer at once with what the kernel read
last (or `nil` while the initial background scan runs, scheduling a refresh
when stale and notifying `lispm-agents-sessions-arrived` when newer sessions
arrive). Only readings that say whether turns ended are used there: an older
kernel's may lack sessions lispm-agent lists. Single-hop SSH hosts run a
staged remote kernel of their own with isolated cache keys; other remote or
missing roots are read the agents' own way. A kernel that
exits is started again when a reader is next asked, unless it ran shorter
than `lispm-kernel-desktop-restart-seconds`; then it is not started again
until the mode is turned on anew.

## Downloads

`src/fetch.lisp` downloads a URL into a file Emacs names, with curl, which
the kernel runs; SBCL speaks no TLS of its own. Only http and https are
fetched, redirections included. Emacs says which proxy to use, the one
url.el would use for the URL, or none, and curl then uses no proxy of the
environment either. A download that fails fails its request with what curl
said, and one that is cancelled stops curl. Either removes the file.

`lisp/lispm-kernel-package.el` advises `package--with-response-buffer-1`,
through which package.el makes every download. A download package.el makes
in the background, from http or https, goes to the agents' kernel when it
runs and knows the job. Its body then runs on what the kernel wrote, in a
unibyte buffer, as package.el runs it on url.el's response, and package.el
checks the signatures and keeps the archives as always. The others go to
url.el: downloads package.el waits for, files, URLs url.el would reach
through SOCKS or a gateway of its own, and every download while no such
kernel runs.

The mode advises `lispm-prebuilt-fetch-function` too, through which
[lispm-prebuilt](https://github.com/LispMachineLab/lispm-prebuilt)
downloads the native code of LispM's packages in the background: a
module, as lispm-gl's, or a program, as lispm-doom's engine. The kernel
fetches it through the proxy url.el would use, and lispm-prebuilt checks
it against the SHA-256 its package pins. What the kernel cannot fetch
lispm-prebuilt downloads with curl itself.

## Programs

`src/exec.lisp` runs a program Emacs names, a file it found in `exec-path`,
with its arguments, directory and whole environment, and the text for its
standard input. What the program prints on its standard output comes as
chunks as it comes, read as UTF-8, a character cut between two reads kept
for the next; the result is its exit code, or the signal that ended it,
with the last 64 KiB of its standard error. The job ends with the program,
not with what the program left running holding its output, as Emacs
ends a process. Cancelling the request, or a program running past its
timeout, stops the program's process group, SIGTERM and then SIGKILL.

`lisp/lispm-kernel-exec.el` gives Emacs `lispm-kernel-exec`, which calls back
with the exit code and what was printed, and runs the program in Emacs, in
the background, where no kernel knowing the job runs, or the program or
directory is not on this computer. It also exports public low-level entry
points (`lispm-kernel-exec-submit`, `lispm-kernel-exec-runtime`,
`lispm-kernel-exec-sessions-runtime`, `lispm-kernel-exec-environment`,
`lispm-kernel-exec-remote-environment`, `lispm-kernel-exec-finish`,
`lispm-kernel-exec-call`, and `lispm-kernel-exec-enabled-p`) so upper layers
(`lispm-agent`, `lispm-desktop`) do not reach into internal `--` helpers.
lispm-agent runs its programs through `lispm-exec`, whose `lispm-exec-function`
`lispm-kernel-exec-mode` advises; LispM Desktop runs its own, as ps for the
Buffer Manager and git for Software Update, through it too.

## The program

`scripts/build.lisp` compiles the system afresh, failing on any warning,
and saves it with `save-lisp-and-die` as one executable. It needs nothing
but the system's C library. Releases are built with SBCL built from its
pinned source release (`scripts/build-sbcl.sh`), without core
compression, and on macOS for macOS 11 and later. They are gzipped for
download; see the README for how they are pinned and released.

## Limits

- The kernel cannot run Emacs Lisp, touch buffers or preempt Emacs. Emacs
  still applies results on its own thread, a slice at a time.
- SBCL's garbage collector stops the kernel's threads while it runs; it
  never stops Emacs.
- A job's own memory and time are its business: the kernel bounds
  requests and queued output, not what a running job allocates.
