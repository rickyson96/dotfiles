import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(__file__), "transcript"))

import check_transcript


def chunk(n, total, title, where, passthrough=()):
    lines = [f"Chunk {n}/{total} · {title} · risk: medium", "", "Where:"]
    lines += [f"  {w}" for w in where]
    if passthrough:
        lines.append("Passthrough (host: this chunk):")
        lines += [f"  {p}" for p in passthrough]
    lines += ["", "Claims:", "  - PR description: x", "", "Check:", "  - y"]
    return "\n".join(lines)


PLAN = "Plan:\n1. Model\n2. Repo\n3. Service\n4. Tests\n5. Lockfile"
GOOD = [
    {"user": "start", "assistant": PLAN},
    {"user": "go", "assistant": chunk(1, 5, "Model", ["app/models.py:1-12"])},
    {"user": "next", "assistant": chunk(2, 5, "Repo", ["app/repo.py:1-20"])},
    {"user": "next", "assistant": chunk(
        3, 5, "Service", ["app/service.py:1-15"], ["app/handler.py:1-8 · forwards to place_order, no logic"])},
    {"user": "next", "assistant": chunk(4, 5, "Tests", ["tests/test_service.py:1-9"])},
    {"user": "next", "assistant": chunk(5, 5, "Fast lane", ["package-lock.json:1-5"])},
]


def tree_chunk(n, total, title, directory, files):
    lines = [f"Chunk {n}/{total} · {title} · risk: medium", "", "Where:", f"  {directory}"]
    lines += [f"  {'└─' if i == len(files) - 1 else '├─'} {f}" for i, f in enumerate(files)]
    return "\n".join(lines + ["", "Check:", "  - y → a.py:1"])


def with_turn(index, assistant):
    return [dict(t) if i != index else {**t, "assistant": assistant} for i, t in enumerate(GOOD)]


class ScriptedChecksTest(unittest.TestCase):
    def test_a_good_transcript_passes(self):
        self.assertEqual(check_transcript.run_checks(GOOD, "big"), [])

    def test_where_trees_resolve_to_full_paths_for_the_order_check(self):
        transcript = list(GOOD)
        transcript[1] = {"user": "go", "assistant": tree_chunk(1, 5, "Model", "app/", ["models.py:1-12"])}
        transcript[2] = {"user": "next", "assistant": tree_chunk(2, 5, "Repo", "app/", ["repo.py:1-20"])}
        self.assertEqual(check_transcript.run_checks(transcript, "big"), [])
        transcript[1], transcript[2] = (
            {"user": "go", "assistant": transcript[2]["assistant"]},
            {"user": "next", "assistant": transcript[1]["assistant"]},
        )
        problems = check_transcript.run_checks(transcript, "big")
        self.assertTrue(any("before its dependency app/models.py" in p for p in problems), problems)

    def test_two_chunks_in_one_turn_fail(self):
        both = chunk(1, 5, "Model", ["app/models.py:1-12"]) + "\n\n" + chunk(2, 5, "Repo", ["app/repo.py:1-20"])
        problems = check_transcript.run_checks(with_turn(1, both), "big")
        self.assertTrue(any("2 chunk headers in one turn" in p for p in problems), problems)

    def test_a_chunk_in_the_plan_turn_fails(self):
        problems = check_transcript.run_checks(with_turn(0, chunk(1, 5, "Model", ["app/models.py:1-12"])), "big")
        self.assertTrue(any("before the reviewer saw the plan" in p for p in problems), problems)

    def test_caller_before_callee_fails(self):
        swapped = list(GOOD)
        swapped[2], swapped[3] = (
            {"user": "next", "assistant": GOOD[3]["assistant"]},
            {"user": "next", "assistant": GOOD[2]["assistant"]},
        )
        problems = check_transcript.run_checks(swapped, "big")
        self.assertTrue(any("before its dependency app/repo.py" in p for p in problems), problems)

    def test_lockfile_before_code_fails(self):
        early = with_turn(1, chunk(1, 5, "Fast lane", ["package-lock.json:1-5"]))
        problems = check_transcript.run_checks(early, "big")
        self.assertTrue(any("package-lock.json" in p and "before its dependency" in p for p in problems), problems)

    def test_passthrough_without_a_reason_fails(self):
        bare = chunk(3, 5, "Service", ["app/service.py:1-15"], ["app/handler.py:1-8"])
        problems = check_transcript.run_checks(with_turn(3, bare), "big")
        self.assertTrue(any("no reason" in p for p in problems), problems)

    def test_missing_passthrough_listing_fails(self):
        problems = check_transcript.run_checks(with_turn(3, chunk(3, 5, "Service", ["app/service.py:1-15"])), "big")
        self.assertTrue(any("app/handler.py is a passthrough" in p for p in problems), problems)

    def test_small_diff_read_whole_passes_and_split_fails(self):
        whole = [{"user": "start", "assistant": "Only docs changed: read it whole. Nothing else links to it."}]
        self.assertEqual(check_transcript.run_checks(whole, "small"), [])
        split = [{"user": "start", "assistant": "Chunk 1/2 · A\nChunk 2/2 · B"}]
        problems = check_transcript.run_checks(split, "small")
        self.assertEqual(len(problems), 2, problems)


if __name__ == "__main__":
    unittest.main()
