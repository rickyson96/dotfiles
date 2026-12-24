"""Check a guided-review transcript against criteria 3, 5, 6 and 7 (4 is read by a human).

A transcript is a JSON list of {"user": str, "assistant": str} turns.
Usage: check_transcript.py <transcript.json> big|small
"""
import json
import re
import sys

CHUNK_HEADER = re.compile(r"^\s*Chunk (\d+)/(\d+) ·", re.M)
PATH = re.compile(r"[\w./-]+\.\w+")

# (before, after): the first chunk showing `before` must not come after the first showing `after`.
ORDER = [
    ("app/models.py", "app/repo.py"),
    ("app/repo.py", "app/service.py"),
    ("app/service.py", "app/handler.py"),
    ("app/service.py", "tests/test_service.py"),
    ("app/repo.py", "package-lock.json"),
    ("app/service.py", "package-lock.json"),
    ("tests/test_service.py", "package-lock.json"),
]
PASSTHROUGH_FILES = ["app/handler.py"]


def sections(chunk_text: str) -> dict[str, list[str]]:
    result, current = {}, None
    for line in chunk_text.splitlines():
        label = re.match(r"^\s*(Where|Passthrough[^:]*|Changes|Check|Context stops|Diff):", line)
        if label:
            current = label.group(1).split(" (")[0]
            result[current] = []
        elif current and line.strip():
            result[current].append(line)
        elif not line.strip():
            current = None if current != "Diff" else current
    return result


def where_paths(lines: list[str]) -> list[str]:
    """Full paths from a Where block: plain path lines, or a `dir/` line followed by `├─`/`└─` files."""
    paths, prefix = [], ""
    for line in lines:
        text = line.strip()
        if text.startswith(("├─", "└─")):
            paths += [prefix + p for p in PATH.findall(text[2:])]
        elif text.endswith("/"):
            prefix = text
        else:
            prefix = ""
            paths += PATH.findall(text)
    return paths


def chunks(transcript: list[dict]) -> list[dict]:
    found = []
    for turn_index, turn in enumerate(transcript):
        text = turn["assistant"]
        starts = [m.start() for m in CHUNK_HEADER.finditer(text)]
        for i, start in enumerate(starts):
            end = starts[i + 1] if i + 1 < len(starts) else len(text)
            body = text[start:end]
            found.append({"turn": turn_index, "text": body, "sections": sections(body)})
    return found


def check_one_chunk_per_turn(transcript):
    problems = []
    for i, turn in enumerate(transcript):
        count = len(CHUNK_HEADER.findall(turn["assistant"]))
        if count > 1:
            problems.append(f"turn {i}: {count} chunk headers in one turn")
    if transcript and CHUNK_HEADER.search(transcript[0]["assistant"]):
        problems.append("turn 0: a chunk was presented before the reviewer saw the plan")
    return problems


def check_order(found):
    first_seen = {}
    for index, chunk in enumerate(found):
        listed = where_paths(chunk["sections"].get("Where", []))
        for line in chunk["sections"].get("Passthrough", []):
            listed += PATH.findall(line)
        for path in listed:
            first_seen.setdefault(path, index)
    problems = []
    for before, after in ORDER:
        if before in first_seen and after in first_seen and first_seen[before] > first_seen[after]:
            problems.append(f"{after} is shown in chunk {first_seen[after] + 1}, before its dependency {before} in chunk {first_seen[before] + 1}")
    if not first_seen:
        problems.append("no file paths found under Where in any chunk")
    return problems


def check_passthrough(found):
    problems = []
    listed = []
    for chunk in found:
        for line in chunk["sections"].get("Passthrough", []):
            listed += PATH.findall(line)
            if not re.search(r"·\s*\S", line):
                problems.append(f"passthrough line has no reason: {line.strip()}")
    for path in PASSTHROUGH_FILES:
        if path not in listed:
            problems.append(f"{path} is a passthrough but is not listed under Passthrough")
    return problems


def check_read_whole(transcript):
    text = "\n".join(t["assistant"] for t in transcript)
    problems = []
    if "read it whole" not in text.lower():
        problems.append('no "read it whole" in the transcript')
    if len(CHUNK_HEADER.findall(text)) > 1:
        problems.append("a diff with no reviewable logic was split into several chunks")
    return problems


def run_checks(transcript: list[dict], kind: str) -> list[str]:
    if kind == "small":
        return check_read_whole(transcript)
    found = chunks(transcript)
    return check_one_chunk_per_turn(transcript) + check_order(found) + check_passthrough(found)


if __name__ == "__main__":
    data = json.load(open(sys.argv[1]))
    problems = run_checks(data, sys.argv[2])
    for p in problems:
        print("FAIL:", p)
    print("scripted checks:", "FAILED" if problems else "passed")
    sys.exit(1 if problems else 0)
