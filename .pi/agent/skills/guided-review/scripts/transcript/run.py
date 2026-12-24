"""Drive the guided-review skill through canned reviewer messages with `pi -p`, then check the transcript.

Usage: python3 run.py [big|small|both] [--model <pattern>]
Each message is one `pi -p` call in the same session. Costs model calls; reads no network besides pi's own.
"""
import argparse
import json
import subprocess
import sys
import tempfile
import uuid
from pathlib import Path

import build_fixture
import check_transcript

SKILL_DIR = Path(__file__).resolve().parents[2]
QUESTION = "What happens in the repo if the discount is bigger than the total?"
MESSAGES = {
    "big": ["Start a guided review of this branch.", "The plan looks good, begin.", "next", QUESTION,
            "next", "next", "next", "next"],
    "small": ["Start a guided review of this branch."],
}


def allow_skill_dir(repo: Path) -> None:
    """Let the skill's own files be read outside the fixture repo; scoped to this throwaway repo only."""
    config = repo / ".pi" / "extensions" / "pi-permission-system" / "config.json"
    config.parent.mkdir(parents=True)
    grants = {f"{SKILL_DIR}/*": "allow", "~/.pi/agent/skills/guided-review/*": "allow"}
    config.write_text(json.dumps({"permission": {"external_directory": grants}}))


def ask(repo: Path, session_dir: str, session_id: str, message: str, model: str | None) -> str:
    argv = ["pi", "-p", "--no-mcp", "-nc", "-a", "--no-skills", "--skill", str(SKILL_DIR),
            "--session-dir", session_dir, "--session-id", session_id]
    if model:
        argv += ["--model", model]
    done = subprocess.run([*argv, message], cwd=repo, capture_output=True, text=True, timeout=900)
    if done.returncode != 0:
        raise SystemExit(f"pi failed on {message!r}: {done.stderr.strip()}")
    return done.stdout


def run_kind(kind: str, model: str | None) -> int:
    work = Path(tempfile.mkdtemp(prefix=f"guided-review-{kind}-"))
    repo = work / "repo"
    build_fixture.build(repo, kind)
    allow_skill_dir(repo)
    session_id = str(uuid.uuid4())
    transcript = [{"user": m, "assistant": ask(repo, str(work / "sessions"), session_id, m, model)}
                  for m in MESSAGES[kind]]
    out = work / "transcript.json"
    out.write_text(json.dumps(transcript, indent=2))
    problems = check_transcript.run_checks(transcript, kind)
    print(f"[{kind}] transcript: {out}")
    for p in problems:
        print(f"[{kind}] FAIL: {p}")
    print(f"[{kind}] scripted checks: {'FAILED' if problems else 'passed'}")
    answer = next((t for t in transcript if t["user"] == QUESTION), None)
    if answer:
        print(f"\n[{kind}] criterion 4, read against CHECKLIST.md:\n  Q: {QUESTION}\n{answer['assistant']}")
    if kind == "small":
        print(f"\n[{kind}] criterion 7, read against CHECKLIST.md:\n{transcript[0]['assistant']}")
    return 1 if problems else 0


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("kind", nargs="?", default="both", choices=["big", "small", "both"])
    parser.add_argument("--model")
    args = parser.parse_args()
    kinds = ["big", "small"] if args.kind == "both" else [args.kind]
    sys.exit(max(run_kind(k, args.model) for k in kinds))
