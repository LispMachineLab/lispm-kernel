#!/usr/bin/env python3
"""Isolated, rotated ACP / agent-shell benchmark runner for lispm-kernel."""

import argparse
import json
import os
import platform
import statistics
import subprocess
import sys
import tempfile

MOCK_ACP_SOURCE = r'''#!/usr/bin/env python3
import json
import os
import sys
import time

SESSION_SEQ = 0

def send(obj):
    sys.stdout.write(json.dumps(obj) + "\n")
    sys.stdout.flush()

for line in sys.stdin:
    line = line.strip()
    if not line:
        continue
    try:
        msg = json.loads(line)
    except Exception:
        continue
    method = msg.get("method")
    req_id = msg.get("id")
    params = msg.get("params") or {}

    if method == "initialize":
        send({
            "jsonrpc": "2.0",
            "id": req_id,
            "result": {
                "protocolVersion": 1,
                "agentCapabilities": {"loadSession": False},
                "authMethods": [],
            },
        })
    elif method == "session/new":
        SESSION_SEQ += 1
        send({
            "jsonrpc": "2.0",
            "id": req_id,
            "result": {"sessionId": f"mock-sess-{os.getpid()}-{SESSION_SEQ}"},
        })
    elif method == "session/prompt":
        prompt_text = ""
        for item in params.get("prompt", []):
            if isinstance(item, dict) and item.get("type") == "text":
                prompt_text += item.get("text", "")
        chunks = 50
        delay_ms = 0.0
        for part in prompt_text.split():
            if part.startswith("chunks="):
                chunks = int(part.split("=", 1)[1])
            elif part.startswith("delay_ms="):
                delay_ms = float(part.split("=", 1)[1])
        sid = params.get("sessionId", "mock-sess-1")
        for i in range(max(1, chunks // 5)):
            send({
                "jsonrpc": "2.0",
                "method": "session/update",
                "params": {
                    "sessionId": sid,
                    "update": {
                        "sessionUpdate": "agent_thought_chunk",
                        "content": {"type": "text", "text": f"Analyzing step {i} of the codebase... "},
                    },
                },
            })
            if delay_ms > 0:
                time.sleep(delay_ms / 1000.0)
        send({
            "jsonrpc": "2.0",
            "method": "session/update",
            "params": {
                "sessionId": sid,
                "update": {
                    "sessionUpdate": "tool_call",
                    "toolCallId": "tc-1",
                    "title": "Read src/acp-proxy.lisp",
                    "kind": "read",
                    "status": "in_progress",
                },
            },
        })
        send({
            "jsonrpc": "2.0",
            "method": "session/update",
            "params": {
                "sessionId": sid,
                "update": {
                    "sessionUpdate": "tool_call_update",
                    "toolCallId": "tc-1",
                    "status": "completed",
                },
            },
        })
        md_pieces = [
            "## Summary\n\n",
            "Here is the **analysis** of `lispm-kernel`:\n\n",
            "- Off-thread NDJSON parsing\n",
            "- Ordered delta coalescing\n\n",
            "```lisp\n",
            "(defun acp-fast-p (x) (not (null x)))\n",
            "```\n\n",
        ]
        for i in range(chunks):
            send({
                "jsonrpc": "2.0",
                "method": "session/update",
                "params": {
                    "sessionId": sid,
                    "update": {
                        "sessionUpdate": "agent_message_chunk",
                        "content": {"type": "text", "text": md_pieces[i % len(md_pieces)]},
                    },
                },
            })
            if delay_ms > 0:
                time.sleep(delay_ms / 1000.0)
        send({
            "jsonrpc": "2.0",
            "id": req_id,
            "result": {"stopReason": "end_turn"},
        })
    elif req_id is not None:
        send({"jsonrpc": "2.0", "id": req_id, "result": {}})
'''

SCENARIOS = [
    ("1_shell_500_burst", "1 shell x 500 md (0ms burst)", 1, 500, 0),
    ("8_shells_300_burst", "8 shells x 300 md (0ms burst)", 8, 300, 0),
    ("8_shells_60_cloud_10ms", "8 shells x 60 md (10ms cloud)", 8, 60, 10),
]

ARMS = [
    ("native-acp", "acp"),
    ("kernel-acp-0ms", "acp"),
    ("kernel-acp-16ms", "acp"),
    ("native-agent-shell", "agent-shell"),
    ("kernel-agent-shell-0ms", "agent-shell"),
    ("kernel-agent-shell-16ms", "agent-shell"),
]


def run_arm(args, mock_path, arm, shells, chunks, delay):
    env = os.environ.copy()
    env["BENCH_ARM"] = arm
    env["BENCH_SHELLS"] = str(shells)
    env["BENCH_CHUNKS"] = str(chunks)
    env["BENCH_DELAY"] = str(delay)
    env["BENCH_MOCK_ACP"] = mock_path
    env["LISPM_KERNEL_PROGRAM"] = os.path.abspath(args.program)
    cmd = [
        args.emacs, "--batch", "-Q",
        "-L", "lisp",
        "-L", "bench",
        "-L", os.path.abspath(args.acp_el),
        "-L", os.path.abspath(args.agent_shell),
        "-L", os.path.abspath(args.shell_maker),
    ]
    if args.lispm_acp and os.path.exists(args.lispm_acp):
        cmd.extend(["-L", os.path.abspath(args.lispm_acp)])
    cmd.extend(["-l", "bench/acp-proxy.el", "-f", "lispm-bench-acp-batch"])
    res = subprocess.run(cmd, env=env, capture_output=True, text=True, timeout=90)
    if res.returncode != 0:
        raise RuntimeError(f"Arm {arm} failed ({res.returncode}):\n{res.stderr}\n{res.stdout}")
    for line in res.stdout.splitlines():
        if line.startswith("RESULT_JSON:"):
            return json.loads(line[len("RESULT_JSON:"):])
    raise RuntimeError(f"No RESULT_JSON from {arm}:\n{res.stdout}\n{res.stderr}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--emacs", default="emacs")
    parser.add_argument("--program", default="build/lispm-kernel")
    parser.add_argument("--agent-shell", required=True)
    parser.add_argument("--acp-el", required=True)
    parser.add_argument("--shell-maker", required=True)
    parser.add_argument("--lispm-acp", default=None)
    parser.add_argument("--repeats", type=int, default=3)
    parser.add_argument("--output", default="docs/acp-benchmark.json")
    args = parser.parse_args()

    for label, path in [("program", args.program), ("agent-shell", args.agent_shell),
                        ("acp-el", args.acp_el), ("shell-maker", args.shell_maker)]:
        if not os.path.exists(path):
            sys.exit(f"Missing {label} path: {path}")

    with tempfile.NamedTemporaryFile("w", suffix="-mock-acp.py", delete=False) as tf:
        tf.write(MOCK_ACP_SOURCE)
        mock_path = tf.name
    os.chmod(mock_path, 0o755)

    results = {
        "platform": platform.platform(),
        "machine": platform.machine(),
        "repeats": args.repeats,
        "scenarios": [],
    }
    try:
        arms = list(ARMS)
        if args.lispm_acp and os.path.exists(args.lispm_acp):
            arms.insert(0, ("lispm-acp", "acp"))
        arm_keys = [a for a, _ in arms]
        layer_of = dict(arms)
        for sid, title, shells, chunks, delay in SCENARIOS:
            print(f"=== {title} (medians of {args.repeats} rotated fresh-process runs) ===", flush=True)
            runs = {a: [] for a in arm_keys}
            ref_hashes = {}
            for r in range(args.repeats):
                order = arm_keys[r % len(arm_keys):] + arm_keys[:r % len(arm_keys)]
                for arm in order:
                    row = run_arm(args, mock_path, arm, shells, chunks, delay)
                    if not row["all_hashes_equal"]:
                        raise RuntimeError(f"Buffer SHA-256 mismatch across shells in {arm}")
                    layer = layer_of[arm]
                    if layer not in ref_hashes:
                        ref_hashes[layer] = row["hash"]
                    elif row["hash"] != ref_hashes[layer]:
                        raise RuntimeError(
                            f"Buffer SHA-256 mismatch in {layer}: {arm} got {row['hash']} != {ref_hashes[layer]}"
                        )
                    runs[arm].append(row)
            summary = {}
            for arm in arm_keys:
                rows = runs[arm]
                med = lambda k: round(statistics.median(x[k] for x in rows), 2)
                summary[arm] = {
                    "handshake_ms": med("handshake_ms"),
                    "wall_ms": med("wall_ms"),
                    "p95_ms": med("p95_ms"),
                    "p99_ms": med("p99_ms"),
                    "max_ms": med("max_ms"),
                    "stalls_16ms": med("stalls_16ms"),
                    "gcs": med("gcs"),
                    "gc_ms": med("gc_ms"),
                    "notifs": int(statistics.median(x["notifs"] for x in rows)),
                }
                s = summary[arm]
                print(
                    f"  {arm:24s} | handshake={s['handshake_ms']:5.1f}ms | wall={s['wall_ms']:6.1f}ms"
                    f" | p95={s['p95_ms']:6.2f}ms | max={s['max_ms']:6.2f}ms | gc={s['gc_ms']:4.1f}ms | notifs={s['notifs']:4d}",
                    flush=True,
                )
            print(f"  SHA-256 verified: acp={ref_hashes['acp'][:12]}... agent-shell={ref_hashes['agent-shell'][:12]}...\n", flush=True)
            results["scenarios"].append({
                "id": sid,
                "title": title,
                "shells": shells,
                "chunks": chunks,
                "delay_ms": delay,
                "hashes": ref_hashes,
                "medians": summary,
            })
    finally:
        if os.path.exists(mock_path):
            os.unlink(mock_path)

    os.makedirs(os.path.dirname(os.path.abspath(args.output)), exist_ok=True)
    with open(args.output, "w", encoding="utf-8") as out:
        json.dump(results, out, indent=2)
        out.write("\n")
    print(f"Wrote {args.output}")


if __name__ == "__main__":
    main()
