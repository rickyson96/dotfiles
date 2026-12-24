#!/usr/bin/env python3
import argparse
import hashlib
import json
import os
import re
import subprocess
import sys
from collections import Counter

HUNK_HEADER = re.compile(r"^@@ -(\d+)(?:,(\d+))? \+(\d+)(?:,(\d+))? @@")
QUOTED_PATH = re.compile(r'^"((?:[^"\\]|\\.)*)"')
GENERATED_MARKER = re.compile(r"@generated|[Cc]ode generated|DO NOT EDIT")

LOCKFILE_NAMES = {"package-lock.json", "npm-shrinkwrap.json", "pnpm-lock.yaml", "go.sum"}
GENERATED_DIRS = {"dist", "vendor", "node_modules", "__generated__", "generated"}
GENERATED_NAME = re.compile(r"(\.pb\.go|_pb2(_grpc)?\.py|\.min\.(js|css)|\.generated\.[^.]+)$")
TEST_DIRS = {"test", "tests", "__tests__", "spec", "specs"}
TEST_NAME = re.compile(r"(^test_|_test\.|\.test\.|\.spec\.|_spec\.|[a-z0-9]Tests?\.[A-Za-z]+$)")

# Generated headers sit at the top of the file, so only look at the first lines added there.
MARKER_SCAN_LINES = 10


DRAFT_SIDES = {"LEFT", "RIGHT"}
DRAFT_SCOPES = {"line", "file"}


class DiffSourceError(Exception):
    pass


class StateError(Exception):
    pass


class PostRefused(Exception):
    pass


class UnknownHunkError(Exception):
    pass


def hunk_id(file: str, added: list[str], removed: list[str], occurrence: int = 0) -> str:
    body = "\n".join(["+" + l.strip() for l in added] + ["-" + l.strip() for l in removed])
    return hashlib.sha1(f"{file}\0{body}\0{occurrence}".encode()).hexdigest()[:8]


def unquote_path(token: str) -> str:
    match = QUOTED_PATH.match(token)
    if not match:
        return token
    escapes = {b"n": b"\n", b"t": b"\t", b'"': b'"', b"\\": b"\\"}

    def replace(m: re.Match) -> bytes:
        code = m.group(1)
        return bytes([int(code, 8)]) if len(code) == 3 and code.isdigit() else escapes.get(code, code)

    raw = re.sub(rb"\\([0-7]{3}|.)", replace, match.group(1).encode())
    return raw.decode("utf-8", errors="replace")


def split_git_header(rest: str) -> tuple[str, str]:
    quoted = QUOTED_PATH.match(rest)
    if quoted:
        old_token, new_token = rest[: quoted.end()], rest[quoted.end() + 1 :]
    else:
        mid = len(rest) // 2
        if rest[mid : mid + 1] == " " and rest[:mid][2:] == rest[mid + 1 :][2:]:
            old_token, new_token = rest[:mid], rest[mid + 1 :]
        else:
            old_token, _, new_token = rest.partition(" ")
    return strip_prefix(unquote_path(old_token)), strip_prefix(unquote_path(new_token))


def strip_prefix(path: str) -> str:
    return path[2:] if path[:2] in ("a/", "b/") else path


def classify(path: str, generated_by_content: bool) -> str:
    parts = path.split("/")
    name = parts[-1]
    if name in LOCKFILE_NAMES or name.endswith(".lock"):
        return "lockfile"
    if generated_by_content or GENERATED_DIRS & set(parts[:-1]) or GENERATED_NAME.search(name):
        return "generated"
    if TEST_DIRS & set(parts[:-1]) or TEST_NAME.search(name):
        return "test"
    return "code"


def new_file_entry(header: str) -> dict:
    old, new = split_git_header(header)
    return {
        "file": new,
        "old_file": old,
        "status": "modified",
        "old_mode": None,
        "new_mode": None,
        "new_blob": None,
        "binary": False,
        "hunks": [],
        "header_lines": [f"diff --git {header}"],
    }


def read_hunk(lines: list[str], i: int, match: re.Match) -> tuple[dict, int]:
    old_left = int(match.group(2) or 1)
    new_left = int(match.group(4) or 1)
    start = i
    hunk = {
        "header": lines[i],
        "new_start": int(match.group(3)),
        "new_lines": new_left,
        "added": [],
        "removed": [],
    }
    i += 1
    while (old_left > 0 or new_left > 0) and i < len(lines):
        line = lines[i]
        if line.startswith("+"):
            hunk["added"].append(line[1:])
            new_left -= 1
        elif line.startswith("-"):
            hunk["removed"].append(line[1:])
            old_left -= 1
        elif line.startswith("\\"):
            pass
        else:
            old_left -= 1
            new_left -= 1
        i += 1
    while i < len(lines) and lines[i].startswith("\\"):
        i += 1
    hunk["lines"] = lines[start:i]
    return hunk, i


def read_file_header_line(entry: dict, line: str) -> None:
    if line.startswith("new file mode"):
        entry["status"] = "added"
    elif line.startswith("deleted file mode"):
        entry["status"] = "deleted"
    elif line.startswith("old mode "):
        entry["old_mode"] = line[len("old mode ") :]
    elif line.startswith("new mode "):
        entry["new_mode"] = line[len("new mode ") :]
    elif line.startswith("rename from "):
        entry["old_file"] = unquote_path(line[len("rename from ") :])
        entry["status"] = "renamed"
    elif line.startswith("rename to "):
        entry["file"] = unquote_path(line[len("rename to ") :])
        entry["status"] = "renamed"
    elif line.startswith("index "):
        blobs = re.match(r"index \S*\.\.(\w+)", line)
        entry["new_blob"] = blobs.group(1) if blobs else None
    elif line.startswith("Binary files ") or line.startswith("GIT binary patch"):
        entry["binary"] = True


def split_files(text: str) -> list[dict]:
    lines = text.split("\n")
    files: list[dict] = []
    entry = None
    i = 0
    while i < len(lines):
        line = lines[i]
        match = HUNK_HEADER.match(line)
        if line.startswith("diff --git "):
            entry = new_file_entry(line[len("diff --git ") :])
            files.append(entry)
            i += 1
        elif entry is not None and not entry["binary"] and match:
            hunk, i = read_hunk(lines, i, match)
            entry["hunks"].append(hunk)
        else:
            if entry is not None and not entry["hunks"]:
                # Keep the lines up to the binary notice; what follows is payload.
                if line and not entry["binary"]:
                    entry["header_lines"].append(line)
                read_file_header_line(entry, line)
            i += 1
    return files


def file_level_changes(entry: dict) -> list[str]:
    changes = []
    if entry["status"] == "added":
        changes.append("new file")
    if entry["status"] == "deleted":
        changes.append("deleted file")
    if entry["old_file"] != entry["file"]:
        changes.append(f"rename from {entry['old_file']}")
    if entry["new_mode"] and entry["new_mode"] != entry["old_mode"]:
        changes.append(f"mode {entry['old_mode']} {entry['new_mode']}")
    if entry["binary"]:
        changes.append(f"binary {entry['new_blob']}")
    return changes


def entry_to_hunks(entry: dict) -> list[dict]:
    path = entry["file"]
    common = {
        "file": path,
        "old_file": entry["old_file"],
        "status": entry["status"],
    }
    if not entry["hunks"]:
        if entry["binary"]:
            kind = "binary"
        elif entry["status"] == "renamed":
            kind = "rename-only"
        else:
            kind = classify(path, False)
        changes = file_level_changes(entry)
        return [
            {
                "id": hunk_id(path, changes, []),
                **common,
                "new_start": 0,
                "new_lines": 0,
                "header": "",
                "added": 0,
                "removed": 0,
                "kind": kind,
            }
        ]

    generated = any(
        h["new_start"] == 1 and any(GENERATED_MARKER.search(l) for l in h["added"][:MARKER_SCAN_LINES])
        for h in entry["hunks"]
    )
    kind = classify(path, generated)
    seen: Counter = Counter()
    result = []
    for h in entry["hunks"]:
        key = (tuple(l.strip() for l in h["added"]), tuple(l.strip() for l in h["removed"]))
        occurrence = seen[key]
        seen[key] += 1
        result.append(
            {
                "id": hunk_id(path, h["added"], h["removed"], occurrence),
                **common,
                "new_start": h["new_start"],
                "new_lines": h["new_lines"],
                "header": h["header"],
                "added": len(h["added"]),
                "removed": len(h["removed"]),
                "kind": kind,
            }
        )
    return result


def parse_diff(text: str) -> list[dict]:
    return [h for entry in split_files(text) for h in entry_to_hunks(entry)]


def run_source(argv: list[str], stdin: str | None = None) -> str:
    try:
        done = subprocess.run(argv, capture_output=True, input=stdin.encode() if stdin is not None else None)
    except FileNotFoundError as exc:
        raise DiffSourceError(f"{argv[0]} not found") from exc
    if done.returncode != 0:
        detail = done.stderr.decode("utf-8", errors="replace").strip()
        raise DiffSourceError(f"{' '.join(argv[:2])} failed: {detail}")
    return done.stdout.decode("utf-8", errors="replace")


def read_diff(args: argparse.Namespace) -> str:
    if args.stdin:
        return sys.stdin.read()
    if args.pr is not None:
        return run_source(["gh", "pr", "diff", str(args.pr), "--color=never"])
    return run_source(["git", "diff", "--no-color", "--no-ext-diff", "-M", args.range])


def add_diff_source(parser: argparse.ArgumentParser) -> None:
    source = parser.add_mutually_exclusive_group(required=True)
    source.add_argument("--range", help="git revision range, e.g. main...HEAD")
    source.add_argument("--pr", type=int, help="GitHub pull request number")
    source.add_argument("--stdin", action="store_true", help="read a unified diff from stdin")


def run_hunks(args: argparse.Namespace) -> int:
    json.dump(parse_diff(read_diff(args)), sys.stdout, indent=2)
    print()
    return 0


def entry_hunk_pairs(entry: dict) -> list[tuple[dict, dict | None]]:
    """Pair each summary from entry_to_hunks with its parsed hunk (None for a file with no hunks)."""
    return list(zip(entry_to_hunks(entry), entry["hunks"] or [None]))


def numbered_hunk_lines(hunk: dict) -> list[tuple[str, str]]:
    header, *body = hunk["lines"]
    match = HUNK_HEADER.match(header)
    old_number, new_number = int(match.group(1)), int(match.group(3))
    numbered = [("", header)]
    for line in body:
        if line.startswith("-"):
            numbered.append((str(old_number), line))
            old_number += 1
        elif line.startswith("\\"):
            numbered.append(("", line))
        else:
            numbered.append((str(new_number), line))
            new_number += 1
            if not line.startswith("+"):
                old_number += 1
    return numbered


def file_header_lines(entry: dict, has_hunk: bool) -> list[str]:
    if not has_hunk:
        return entry["header_lines"]
    return [l for l in entry["header_lines"] if l.startswith(("--- ", "+++ "))]


def show_hunks(text: str, wanted: list[str], raw: bool = False) -> str:
    """Diff text of the wanted hunks. A code line keeps its marker first, then its number, `|` and the code; header lines stay raw.

    With `raw`, a plain patch.
    """
    by_id = {}
    for index, entry in enumerate(split_files(text)):
        for summary, hunk in entry_hunk_pairs(entry):
            by_id[summary["id"]] = (index, entry, hunk)
    unknown = [i for i in dict.fromkeys(wanted) if i not in by_id]
    if unknown:
        raise UnknownHunkError("unknown hunk " + ", ".join(unknown))
    files: dict[int, tuple[dict, list]] = {}
    for hunk_id_ in dict.fromkeys(wanted):
        index, entry, hunk = by_id[hunk_id_]
        files.setdefault(index, (entry, []))[1].append(hunk)
    if raw:
        return "".join(
            f"{line}\n"
            for entry, entry_hunks in files.values()
            for line in entry["header_lines"] + [l for h in entry_hunks if h is not None for l in h["lines"]]
        )
    rows: list[tuple[str, str]] = []
    for entry, entry_hunks in files.values():
        parsed = [h for h in entry_hunks if h is not None]
        if rows:
            rows.append(("", ""))
        rows += [("", l) for l in file_header_lines(entry, bool(parsed))]
        for hunk in parsed:
            rows += numbered_hunk_lines(hunk)
    width = max((len(label) for label, _ in rows), default=0)
    return "".join(f"{line[0]}{label:>{width}}|{line[1:]}\n" if label else f"{line}\n" for label, line in rows)


def is_int(value: object) -> bool:
    return isinstance(value, int) and not isinstance(value, bool)


def is_str_list(value: object) -> bool:
    return isinstance(value, list) and all(isinstance(v, str) for v in value)


def validate_draft(draft: object, where: str) -> list[str]:
    if not isinstance(draft, dict):
        return [f"{where}: must be an object"]
    problems = []
    for field in ("file", "commit_id", "text", "author"):
        if not isinstance(draft.get(field), str):
            problems.append(f"{where}.{field}: must be a string")
    if not is_int(draft.get("line")):
        problems.append(f"{where}.line: must be an integer")
    if draft.get("side") not in DRAFT_SIDES:
        problems.append(f"{where}.side: must be LEFT or RIGHT")
    if draft.get("scope") not in DRAFT_SCOPES:
        problems.append(f"{where}.scope: must be line or file")
    # A file-scope draft on unchanged code has no hunk to point at.
    hunk = draft.get("hunk_id")
    if not isinstance(hunk, str) and not (hunk is None and draft.get("scope") == "file"):
        problems.append(f"{where}.hunk_id: must be a string (null only with scope file)")
    return problems


def validate_reasoned_entries(entries: object, where: str, key: str, extra: dict) -> list[str]:
    if not isinstance(entries, list):
        return [f"{where}: must be a list"]
    problems = []
    for i, entry in enumerate(entries):
        if not isinstance(entry, dict):
            problems.append(f"{where}[{i}]: must be an object")
            continue
        for field, kind in {key: str, "reason": str, **extra}.items():
            if not isinstance(entry.get(field), kind):
                problems.append(f"{where}[{i}].{field}: must be a {kind.__name__}")
    return problems


def validate_chunk(chunk: object, where: str) -> list[str]:
    if not isinstance(chunk, dict):
        return [f"{where}: must be an object"]
    problems = []
    if not is_int(chunk.get("n")):
        problems.append(f"{where}.n: must be an integer")
    for field in ("title", "status"):
        if not isinstance(chunk.get(field), str):
            problems.append(f"{where}.{field}: must be a string")
    if not is_str_list(chunk.get("hunk_ids")):
        problems.append(f"{where}.hunk_ids: must be a list of strings")
    drafts = chunk.get("drafts")
    if not isinstance(drafts, list):
        problems.append(f"{where}.drafts: must be a list")
    else:
        for i, draft in enumerate(drafts):
            problems += validate_draft(draft, f"{where}.drafts[{i}]")
    for field in ("risk", "order_reason"):
        if field in chunk and not isinstance(chunk[field], str):
            problems.append(f"{where}.{field}: must be a string")
    if "passthrough" in chunk:
        problems += validate_reasoned_entries(chunk["passthrough"], f"{where}.passthrough", "hunk_id", {})
    if "context_stops" in chunk:
        problems += validate_reasoned_entries(
            chunk["context_stops"], f"{where}.context_stops", "location", {"visited": bool}
        )
    return problems


def validate_state(state: object) -> list[str]:
    if not isinstance(state, dict):
        return ["state: must be an object"]
    problems = []
    for field in ("base", "head", "head_sha"):
        if not isinstance(state.get(field), str):
            problems.append(f"{field}: must be a string")
    if "pr" in state and state["pr"] is not None and not is_int(state["pr"]):
        problems.append("pr: must be an integer or null")
    if "posted" in state and not isinstance(state["posted"], bool):
        problems.append("posted: must be a boolean")
    chunks = state.get("chunks")
    if not isinstance(chunks, list):
        problems.append("chunks: must be a list")
    else:
        for i, chunk in enumerate(chunks):
            problems += validate_chunk(chunk, f"chunks[{i}]")
    problems += validate_reasoned_entries(state.get("skipped"), "skipped", "hunk_id", {})
    return problems


def duplicates(ids: list[str]) -> list[str]:
    return [i for i, count in Counter(ids).items() if count > 1]


def check_state(state: dict, current: list[dict]) -> dict:
    problems = validate_state(state)
    if problems:
        return {"problems": problems, "unreviewed": []}
    current_ids = {h["id"] for h in current}
    assigned = [i for chunk in state["chunks"] for i in chunk["hunk_ids"]]
    skipped = [entry["hunk_id"] for entry in state["skipped"]]
    for label, ids in (("chunks", assigned), ("skipped", skipped)):
        problems += [f"duplicate hunk {i} in {label}" for i in duplicates(ids)]
        problems += [f"unknown hunk {i} in {label}" for i in dict.fromkeys(ids) if i not in current_ids]
    problems += [f"missing hunk {h['id']} ({h['file']}) is in no chunk" for h in current if h["id"] not in assigned]
    done = set(skipped)
    done.update(i for chunk in state["chunks"] if chunk["status"] == "reviewed" for i in chunk["hunk_ids"])
    unreviewed = [h for h in current if h["id"] in assigned and h["id"] not in done]
    return {"problems": problems, "unreviewed": unreviewed}


def reconcile_state(state: dict, current: list[dict]) -> dict:
    stored = list(dict.fromkeys(i for chunk in state["chunks"] for i in chunk["hunk_ids"]))
    current_ids = [h["id"] for h in current]
    stored_set, current_set = set(stored), set(current_ids)
    return {
        "head_sha": state["head_sha"],
        "kept": [i for i in stored if i in current_set],
        "new_or_changed": [i for i in current_ids if i not in stored_set],
        "vanished": [i for i in stored if i not in current_set],
    }


def load_state(path: str) -> dict:
    try:
        with open(path) as f:
            return json.load(f)
    except (OSError, json.JSONDecodeError) as exc:
        raise StateError(f"cannot read state {path}: {exc}") from exc


def run_check(args: argparse.Namespace) -> int:
    result = check_state(load_state(args.state), parse_diff(read_diff(args)))
    json.dump(result, sys.stdout, indent=2)
    print()
    return 1 if result["problems"] or result["unreviewed"] else 0


def run_reconcile(args: argparse.Namespace) -> int:
    state = load_state(args.state)
    problems = validate_state(state)
    if problems:
        raise StateError(f"invalid state {args.state}: " + "; ".join(problems))
    json.dump(reconcile_state(state, parse_diff(read_diff(args))), sys.stdout, indent=2)
    print()
    return 0


def run_show(args: argparse.Namespace) -> int:
    sys.stdout.write(show_hunks(read_diff(args), args.hunk_ids, args.raw))
    return 0


ADD_FILE_THREAD = (
    "mutation($review: ID!, $path: String!, $body: String!) {"
    " addPullRequestReviewThread(input: {pullRequestReviewId: $review, path: $path, body: $body,"
    " subjectType: FILE}) { thread { id } } }"
)


ADD_LINE_THREAD = (
    "mutation($review: ID!, $path: String!, $body: String!, $line: Int!, $side: DiffSide!, $commit: String!) {"
    " addPullRequestReviewThread(input: {pullRequestReviewId: $review, path: $path, body: $body, line: $line,"
    " side: $side, subjectType: LINE, linePositioning: {line: $line, path: $path, commitOid: $commit}}) {"
    " thread { id } } }"
)
# Preview flag GitHub requires for a thread on a line outside the diff.
POSITIONING_FLAG = "GraphQL-Features: graphql_pr_comment_positioning"


def hunk_positions(hunk: dict) -> dict[str, set[int]]:
    header, *body = hunk["lines"]
    match = HUNK_HEADER.match(header)
    old_number, new_number = int(match.group(1)), int(match.group(3))
    positions: dict[str, set[int]] = {"LEFT": set(), "RIGHT": set()}
    for line in body:
        if line.startswith("-"):
            positions["LEFT"].add(old_number)
            old_number += 1
        elif line.startswith("+"):
            positions["RIGHT"].add(new_number)
            new_number += 1
        elif not line.startswith("\\"):
            positions["LEFT"].add(old_number)
            positions["RIGHT"].add(new_number)
            old_number += 1
            new_number += 1
    return positions


def diff_positions(text: str) -> dict[str, dict[str, set[int]]]:
    """Lines GitHub accepts a review comment on, per file and side."""
    result: dict[str, dict[str, set[int]]] = {}
    for entry in split_files(text):
        sides = result.setdefault(entry["file"], {"LEFT": set(), "RIGHT": set()})
        for hunk in entry["hunks"]:
            for side, lines in hunk_positions(hunk).items():
                sides[side] |= lines
    return result


def draft_body(draft: dict, lead: str = "") -> str:
    return ("[draft] " if draft["author"] == "agent" else "") + lead + draft["text"]


def build_review(state: dict, positions: dict, head_sha: str) -> dict:
    comments, positioned, threads, problems = [], [], [], []
    for chunk in state["chunks"]:
        for draft in chunk["drafts"]:
            where = f"{draft['file']}:{draft['line']}"
            if draft["commit_id"] != head_sha:
                problems.append(f"draft at {where} is pinned to {draft['commit_id']}, not the PR head {head_sha}")
            elif draft["scope"] == "file":
                threads.append({"path": draft["file"], "body": draft_body(draft, f"{where} "), "where": where})
            elif draft["line"] not in positions.get(draft["file"], {}).get(draft["side"], set()):
                positioned.append({"path": draft["file"], "line": draft["line"], "side": draft["side"],
                                   "body": draft_body(draft), "where": where,
                                   "file_body": draft_body(draft, f"{where} ")})
            else:
                comments.append({"path": draft["file"], "line": draft["line"], "side": draft["side"],
                                 "body": draft_body(draft)})
    return {"comments": comments, "positioned": positioned, "threads": threads, "problems": problems}


def write_state(path: str, state: dict) -> None:
    temp = f"{path}.tmp"
    with open(temp, "w") as f:
        json.dump(state, f, indent=2)
    os.replace(temp, path)


def gh_json(argv: list[str], stdin: str | None = None) -> dict:
    return json.loads(run_source(argv, stdin))


def run_post(args: argparse.Namespace) -> int:
    state = load_state(args.state)
    problems = validate_state(state)
    if problems:
        raise StateError(f"invalid state {args.state}: " + "; ".join(problems))
    if state.get("pr") is None:
        raise PostRefused("state has no PR; a plain range has no post, write the drafts to a markdown file")
    if state["pr"] != args.pr:
        raise PostRefused(f"state belongs to PR {state['pr']}, not PR {args.pr}")
    if state.get("posted"):
        raise PostRefused("already posted; submit or delete the pending review on GitHub first")
    pr = str(args.pr)
    head = gh_json(["gh", "pr", "view", pr, "--json", "headRefOid"])["headRefOid"]
    if head != state["head_sha"]:
        raise PostRefused(f"PR head moved to {head} since {state['head_sha']}; reconcile and re-pin the drafts")
    me = run_source(["gh", "api", "user", "--jq", ".login"]).strip()
    reviews = f"repos/{{owner}}/{{repo}}/pulls/{pr}/reviews"
    pending = run_source(["gh", "api", "--paginate", reviews, "--jq",
                          '.[] | select(.state == "PENDING") | "\\(.id)\\t\\(.user.login)"'])
    if any(line.split("\t")[-1] == me for line in pending.splitlines()):
        raise PostRefused("you already have a pending review on this PR; submit or delete your pending review on GitHub first")
    built = build_review(state, diff_positions(run_source(["gh", "pr", "diff", pr, "--color=never"])), head)
    if built["problems"]:
        raise PostRefused("cannot post:\n  " + "\n  ".join(built["problems"]))
    if not (built["comments"] or built["positioned"] or built["threads"]):
        raise PostRefused("no drafts to post")
    created = gh_json(["gh", "api", "-X", "POST", reviews, "--input", "-"],
                      json.dumps({"commit_id": head, "body": "", "comments": built["comments"]}))
    routes = [{"draft": f"{c['path']}:{c['line']}", "route": "inline"} for c in built["comments"]]
    fallbacks = []

    def add_thread(query: str, *variables: str, flag: bool = False) -> bool:
        argv = ["gh", "api", "graphql", *(["-H", POSITIONING_FLAG] if flag else []), "-f", f"query={query}",
                "-f", f"review={created['node_id']}", *variables]
        try:
            return gh_json(argv)["data"]["addPullRequestReviewThread"]["thread"] is not None
        except (DiffSourceError, KeyError, TypeError):
            return False

    def add_file_thread(path: str, body: str) -> bool:
        return add_thread(ADD_FILE_THREAD, "-f", f"path={path}", "-f", f"body={body}")

    for item in built["positioned"]:
        if add_thread(ADD_LINE_THREAD, "-f", f"path={item['path']}", "-f", f"body={item['body']}",
                      "-F", f"line={item['line']}", "-f", f"side={item['side']}", "-f", f"commit={head}", flag=True):
            routes.append({"draft": item["where"], "route": "positioned"})
        else:
            # Preview API: when it refuses, the draft keeps its place on the file with the line in the text.
            built["threads"].append({"path": item["path"], "body": item["file_body"], "where": item["where"]})
    for thread in built["threads"]:
        # GitHub answers 200 with a null thread when it refuses the file comment.
        if add_file_thread(thread["path"], thread["body"]):
            routes.append({"draft": thread["where"], "route": "file-thread"})
        else:
            fallbacks.append(thread["body"])
            routes.append({"draft": thread["where"], "route": "body-bullet"})
    if fallbacks:
        body = "Outside the diff:\n" + "\n".join(f"- {text}" for text in fallbacks)
        gh_json(["gh", "api", "-X", "PUT", f"{reviews}/{created['id']}", "--input", "-"], json.dumps({"body": body}))
    state["posted"] = True
    write_state(args.state, state)
    json.dump({"review_id": created["id"], "routes": routes, "fallbacks": fallbacks}, sys.stdout, indent=2)
    print()
    return 0


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(prog="hunks.py", description="Guided review hunk tooling")
    commands = parser.add_subparsers(dest="command", required=True)
    hunks_parser = commands.add_parser("hunks", help="list the hunks of a diff as JSON")
    add_diff_source(hunks_parser)
    hunks_parser.set_defaults(handler=run_hunks)
    check_parser = commands.add_parser("check", help="validate a state file against the current diff")
    check_parser.add_argument("state", help="path to the state file")
    add_diff_source(check_parser)
    check_parser.set_defaults(handler=run_check)
    reconcile_parser = commands.add_parser("reconcile", help="sort stored hunk IDs against the current diff")
    reconcile_parser.add_argument("state", help="path to the state file")
    add_diff_source(reconcile_parser)
    reconcile_parser.set_defaults(handler=run_reconcile)
    show_parser = commands.add_parser("show", help="print the diff text of hunks, with a number column")
    add_diff_source(show_parser)
    show_parser.add_argument("--raw", action="store_true", help="plain patch, without the number column")
    show_parser.add_argument("hunk_ids", nargs="+", metavar="hunk_id", help="hunk IDs from `hunks`")
    show_parser.set_defaults(handler=run_show)
    post_parser = commands.add_parser("post", help="post the drafts as one pending GitHub review")
    post_parser.add_argument("state", help="path to the state file")
    post_parser.add_argument("--pr", type=int, required=True, help="GitHub pull request number")
    post_parser.set_defaults(handler=run_post)
    return parser


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    try:
        return args.handler(args)
    except (DiffSourceError, PostRefused, StateError, UnknownHunkError) as exc:
        print(f"hunks.py: {exc}", file=sys.stderr)
        return 1


if __name__ == "__main__":
    sys.exit(main())
