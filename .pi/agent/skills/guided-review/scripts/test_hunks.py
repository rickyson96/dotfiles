import contextlib
import io
import json
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from unittest import mock

import hunks


def modified(path, body, old_start=10, new_start=10, old_len=3, new_len=4, section=""):
    return (
        f"diff --git a/{path} b/{path}\n"
        f"index 1111111..2222222 100644\n"
        f"--- a/{path}\n"
        f"+++ b/{path}\n"
        f"@@ -{old_start},{old_len} +{new_start},{new_len} @@{section}\n"
        f"{body}"
    )


BODY = " keep\n-old line\n+new line\n+  extra line\n tail\n"

NEW_FILE = """\
diff --git a/pkg/new.go b/pkg/new.go
new file mode 100644
index 0000000..3333333
--- /dev/null
+++ b/pkg/new.go
@@ -0,0 +1,2 @@
+package pkg
+var X = 1
"""

DELETED_FILE = """\
diff --git a/pkg/old.go b/pkg/old.go
deleted file mode 100644
index 3333333..0000000
--- a/pkg/old.go
+++ /dev/null
@@ -1,2 +0,0 @@
-package pkg
-var X = 1
"""

PURE_RENAME = """\
diff --git a/pkg/a.go b/pkg/b.go
similarity index 100%
rename from pkg/a.go
rename to pkg/b.go
"""

RENAME_WITH_EDIT = """\
diff --git a/pkg/a.go b/pkg/b.go
similarity index 90%
rename from pkg/a.go
rename to pkg/b.go
index 1111111..2222222 100644
--- a/pkg/a.go
+++ b/pkg/b.go
@@ -1,2 +1,2 @@
-one
+uno
 two
"""

BINARY = """\
diff --git a/img/logo.png b/img/logo.png
index 1111111..2222222 100644
Binary files a/img/logo.png and b/img/logo.png differ
"""

GIT_BINARY_PATCH = """\
diff --git a/img/logo.png b/img/logo.png
index 1111111..2222222 100644
GIT binary patch
literal 12
Tcmeyd#N5q`^G!6Y0RR9100000

literal 0
HcmV?d00001

"""

MODE_ONLY = """\
diff --git a/bin/run.sh b/bin/run.sh
old mode 100644
new mode 100755
"""

EMPTY_NEW_FILE = """\
diff --git a/pkg/__init__.py b/pkg/__init__.py
new file mode 100644
index 0000000..e69de29
"""


def parse(text):
    return hunks.parse_diff(text)


class HunkIdTest(unittest.TestCase):
    def test_id_is_eight_hex_chars(self):
        self.assertRegex(hunks.hunk_id("a.go", ["x"], ["y"]), r"^[0-9a-f]{8}$")

    def test_whitespace_is_trimmed(self):
        self.assertEqual(
            hunks.hunk_id("a.go", ["x"], ["y"]),
            hunks.hunk_id("a.go", ["  x\t"], [" y "]),
        )

    def test_file_content_and_occurrence_change_the_id(self):
        base = hunks.hunk_id("a.go", ["x"], ["y"])
        self.assertNotEqual(base, hunks.hunk_id("b.go", ["x"], ["y"]))
        self.assertNotEqual(base, hunks.hunk_id("a.go", ["x2"], ["y"]))
        self.assertNotEqual(base, hunks.hunk_id("a.go", ["x"], ["y2"]))
        self.assertNotEqual(base, hunks.hunk_id("a.go", ["x"], ["y"], occurrence=1))

    def test_added_and_removed_are_not_interchangeable(self):
        self.assertNotEqual(
            hunks.hunk_id("a.go", ["x"], []), hunks.hunk_id("a.go", [], ["x"])
        )


class ParseModifiedTest(unittest.TestCase):
    def test_fields_of_a_modified_hunk(self):
        [h] = parse(
            modified(
                "internal/client/http.go",
                BODY,
                old_start=118,
                new_start=120,
                old_len=12,
                new_len=49,
                section=" func (c *Client) Do(",
            )
        )
        self.assertEqual(h["file"], "internal/client/http.go")
        self.assertEqual(h["old_file"], "internal/client/http.go")
        self.assertEqual(h["status"], "modified")
        self.assertEqual(h["new_start"], 120)
        self.assertEqual(h["new_lines"], 49)
        self.assertEqual(h["header"], "@@ -118,12 +120,49 @@ func (c *Client) Do(")
        self.assertEqual((h["added"], h["removed"]), (2, 1))
        self.assertEqual(h["kind"], "code")
        self.assertRegex(h["id"], r"^[0-9a-f]{8}$")

    def test_hunk_header_without_counts_means_one_line(self):
        text = (
            "diff --git a/a.py b/a.py\n--- a/a.py\n+++ b/a.py\n"
            "@@ -5 +5 @@\n-x\n+y\n"
        )
        [h] = parse(text)
        self.assertEqual((h["new_start"], h["new_lines"]), (5, 1))

    def test_multiple_hunks_and_files_keep_diff_order(self):
        text = (
            modified("a.py", BODY)
            + "@@ -40,3 +41,4 @@\n"
            + BODY
            + modified("b.py", BODY)
        )
        got = [(h["file"], h["new_start"]) for h in parse(text)]
        self.assertEqual(got, [("a.py", 10), ("a.py", 41), ("b.py", 10)])

    def test_no_newline_marker_is_not_counted(self):
        body = "-old\n\\ No newline at end of file\n+new\n\\ No newline at end of file\n"
        [h] = parse(modified("a.txt", body, old_len=1, new_len=1))
        self.assertEqual((h["added"], h["removed"]), (1, 1))

    def test_removed_line_that_looks_like_a_file_header(self):
        body = "--- not a header\n+++ also not\n+x\n"
        [h] = parse(modified("a.md", body, old_len=1, new_len=2))
        self.assertEqual((h["added"], h["removed"]), (2, 1))

    def test_empty_diff(self):
        self.assertEqual(parse(""), [])

    def test_quoted_path_with_spaces_and_unicode(self):
        text = (
            'diff --git "a/dir/caf\\303\\251 x.txt" "b/dir/caf\\303\\251 x.txt"\n'
            '--- "a/dir/caf\\303\\251 x.txt"\n+++ "b/dir/caf\\303\\251 x.txt"\n'
            "@@ -1 +1 @@\n-a\n+b\n"
        )
        [h] = parse(text)
        self.assertEqual(h["file"], "dir/café x.txt")

    def test_unquoted_path_with_spaces(self):
        text = (
            "diff --git a/my dir/f.txt b/my dir/f.txt\n"
            "--- a/my dir/f.txt\n+++ b/my dir/f.txt\n"
            "@@ -1 +1 @@\n-a\n+b\n"
        )
        [h] = parse(text)
        self.assertEqual(h["file"], "my dir/f.txt")


class IdStabilityTest(unittest.TestCase):
    def test_same_change_on_a_moved_base_keeps_the_id(self):
        before = modified("a.go", BODY, old_start=10, new_start=10)
        after = modified(
            "a.go",
            " different context\n-old line\n+new line\n+  extra line\n other\n",
            old_start=250,
            new_start=262,
            section=" func Moved(",
        )
        self.assertEqual(parse(before)[0]["id"], parse(after)[0]["id"])

    def test_content_change_alters_the_id(self):
        changed = BODY.replace("+new line", "+newer line")
        self.assertNotEqual(
            parse(modified("a.go", BODY))[0]["id"],
            parse(modified("a.go", changed))[0]["id"],
        )

    def test_indentation_only_change_keeps_the_id(self):
        reindented = BODY.replace("+  extra line", "+\t\textra line")
        self.assertEqual(
            parse(modified("a.go", BODY))[0]["id"],
            parse(modified("a.go", reindented))[0]["id"],
        )

    def test_same_hunk_in_two_files_differs(self):
        self.assertNotEqual(
            parse(modified("a.go", BODY))[0]["id"],
            parse(modified("b.go", BODY))[0]["id"],
        )

    def test_identical_hunks_in_one_file_get_different_ids(self):
        text = modified("a.go", BODY) + "@@ -90,3 +91,4 @@\n" + BODY
        first, second = parse(text)
        self.assertNotEqual(first["id"], second["id"])

    def test_occurrence_index_is_stable_when_lines_shift(self):
        a = modified("a.go", BODY, old_start=10, new_start=10) + "@@ -90,3 +91,4 @@\n" + BODY
        b = modified("a.go", BODY, old_start=30, new_start=35) + "@@ -200,3 +205,4 @@\n" + BODY
        self.assertEqual([h["id"] for h in parse(a)], [h["id"] for h in parse(b)])


class FileLevelChangesTest(unittest.TestCase):
    def test_new_file(self):
        [h] = parse(NEW_FILE)
        self.assertEqual(h["status"], "added")
        self.assertEqual(h["file"], "pkg/new.go")
        self.assertEqual((h["new_start"], h["new_lines"]), (1, 2))
        self.assertEqual((h["added"], h["removed"]), (2, 0))

    def test_deleted_file(self):
        [h] = parse(DELETED_FILE)
        self.assertEqual(h["status"], "deleted")
        self.assertEqual(h["file"], "pkg/old.go")
        self.assertEqual((h["new_start"], h["new_lines"]), (0, 0))
        self.assertEqual((h["added"], h["removed"]), (0, 2))

    def test_pure_rename_is_one_rename_only_entry(self):
        [h] = parse(PURE_RENAME)
        self.assertEqual(h["status"], "renamed")
        self.assertEqual(h["file"], "pkg/b.go")
        self.assertEqual(h["old_file"], "pkg/a.go")
        self.assertEqual(h["kind"], "rename-only")
        self.assertEqual(h["header"], "")
        self.assertEqual((h["added"], h["removed"]), (0, 0))

    def test_rename_with_edit_lists_real_hunks_as_code(self):
        [h] = parse(RENAME_WITH_EDIT)
        self.assertEqual(h["status"], "renamed")
        self.assertEqual((h["file"], h["old_file"]), ("pkg/b.go", "pkg/a.go"))
        self.assertEqual(h["kind"], "code")
        self.assertEqual((h["added"], h["removed"]), (1, 1))

    def test_rename_target_is_part_of_the_id(self):
        other = PURE_RENAME.replace("pkg/a.go", "pkg/z.go")
        self.assertNotEqual(parse(PURE_RENAME)[0]["id"], parse(other)[0]["id"])

    def test_binary_file(self):
        [h] = parse(BINARY)
        self.assertEqual(h["kind"], "binary")
        self.assertEqual(h["file"], "img/logo.png")
        self.assertEqual(h["status"], "modified")

    def test_git_binary_patch_is_one_binary_entry(self):
        [h] = parse(GIT_BINARY_PATCH)
        self.assertEqual(h["kind"], "binary")

    def test_binary_content_change_alters_the_id(self):
        changed = BINARY.replace("2222222", "4444444")
        self.assertNotEqual(parse(BINARY)[0]["id"], parse(changed)[0]["id"])

    def test_binary_id_ignores_the_old_blob(self):
        rebased = BINARY.replace("1111111", "5555555")
        self.assertEqual(parse(BINARY)[0]["id"], parse(rebased)[0]["id"])

    def test_mode_change_only(self):
        [h] = parse(MODE_ONLY)
        self.assertEqual(h["file"], "bin/run.sh")
        self.assertEqual(h["status"], "modified")
        self.assertEqual(h["kind"], "code")
        self.assertEqual((h["added"], h["removed"]), (0, 0))

    def test_mode_change_direction_is_part_of_the_id(self):
        reverse = MODE_ONLY.replace("100644", "X").replace("100755", "100644").replace("X", "100755")
        self.assertNotEqual(parse(MODE_ONLY)[0]["id"], parse(reverse)[0]["id"])

    def test_empty_new_file(self):
        [h] = parse(EMPTY_NEW_FILE)
        self.assertEqual(h["status"], "added")
        self.assertEqual(h["file"], "pkg/__init__.py")

    def test_deleting_and_creating_the_same_path_differ(self):
        self.assertNotEqual(
            parse(EMPTY_NEW_FILE)[0]["id"],
            parse(EMPTY_NEW_FILE.replace("new file", "deleted file"))[0]["id"],
        )


class KindTest(unittest.TestCase):
    def kind(self, path, body=BODY, **hunk_position):
        return parse(modified(path, body, **hunk_position))[0]["kind"]

    def test_code(self):
        for path in ["src/app.py", "internal/client/http.go", "lib/testing_utils/core.js"]:
            with self.subTest(path=path):
                self.assertEqual(self.kind(path), "code")

    def test_test_files(self):
        for path in [
            "http_test.go",
            "tests/test_http.py",
            "pkg/test_http.py",
            "pkg/http_test.py",
            "web/app.test.ts",
            "web/app.spec.js",
            "web/__tests__/app.js",
            "src/test/java/FooTest.java",
            "spec/models/user_spec.rb",
        ]:
            with self.subTest(path=path):
                self.assertEqual(self.kind(path), "test")

    def test_lockfiles(self):
        for path in [
            "package-lock.json",
            "web/yarn.lock",
            "pnpm-lock.yaml",
            "go.sum",
            "Cargo.lock",
            "poetry.lock",
            "uv.lock",
            "Gemfile.lock",
            "composer.lock",
        ]:
            with self.subTest(path=path):
                self.assertEqual(self.kind(path), "lockfile")

    def test_generated_by_path(self):
        for path in [
            "api/user.pb.go",
            "api/user_pb2.py",
            "web/app.min.js",
            "web/dist/bundle.js",
            "src/__generated__/types.ts",
            "vendor/lib/x.go",
            "node_modules/x/index.js",
            "src/schema.generated.ts",
        ]:
            with self.subTest(path=path):
                self.assertEqual(self.kind(path), "generated")

    def test_generated_by_marker_in_added_lines(self):
        body = "+// Code generated by protoc-gen-go. DO NOT EDIT.\n+package x\n"
        self.assertEqual(self.kind("api/service.go", body, new_start=1, old_len=0), "generated")

    def test_marker_outside_the_top_of_a_file_is_ignored(self):
        body = "+// DO NOT EDIT this without a review\n+x\n"
        self.assertEqual(self.kind("src/service.go", body, new_start=80, old_len=0), "code")

    def test_marker_applies_to_every_hunk_of_the_file(self):
        text = (
            modified("api/service.go", "+// Code generated by x. DO NOT EDIT.\n+a\n", new_start=1, old_len=0, new_len=2)
            + "@@ -50,1 +51,1 @@\n-b\n+c\n"
        )
        self.assertEqual([h["kind"] for h in parse(text)], ["generated", "generated"])

    def test_lockfile_beats_test_and_generated(self):
        self.assertEqual(self.kind("tests/yarn.lock"), "lockfile")


class CommandLineTest(unittest.TestCase):
    def run_main(self, argv, stdin_text=""):
        out = io.StringIO()
        with mock.patch("sys.stdin", io.StringIO(stdin_text)), contextlib.redirect_stdout(out):
            code = hunks.main(argv)
        return code, out.getvalue()

    def test_parser_has_hunks_subcommand(self):
        args = hunks.build_parser().parse_args(["hunks", "--range", "main...HEAD"])
        self.assertEqual((args.command, args.range), ("hunks", "main...HEAD"))

    def test_parser_accepts_pr_and_stdin(self):
        parser = hunks.build_parser()
        self.assertEqual(parser.parse_args(["hunks", "--pr", "123"]).pr, 123)
        self.assertTrue(parser.parse_args(["hunks", "--stdin"]).stdin)

    def test_parser_rejects_missing_or_multiple_sources(self):
        parser = hunks.build_parser()
        for argv in (["hunks"], ["hunks", "--pr", "1", "--stdin"], ["hunks", "--range", "a..b", "--pr", "1"]):
            with self.subTest(argv=argv), contextlib.redirect_stderr(io.StringIO()):
                with self.assertRaises(SystemExit) as raised:
                    parser.parse_args(argv)
                self.assertNotEqual(raised.exception.code, 0)

    def test_parser_requires_a_subcommand(self):
        with contextlib.redirect_stderr(io.StringIO()), self.assertRaises(SystemExit):
            hunks.build_parser().parse_args([])

    def test_stdin_prints_json_array(self):
        code, out = self.run_main(["hunks", "--stdin"], modified("a.py", BODY) + NEW_FILE)
        self.assertEqual(code, 0)
        data = json.loads(out)
        self.assertEqual([h["file"] for h in data], ["a.py", "pkg/new.go"])
        self.assertEqual(
            set(data[0]),
            {"id", "file", "old_file", "status", "new_start", "new_lines", "header", "added", "removed", "kind"},
        )

    def test_empty_stdin_prints_empty_array(self):
        code, out = self.run_main(["hunks", "--stdin"], "")
        self.assertEqual((code, json.loads(out)), (0, []))

    def test_pr_source_runs_gh_pr_diff(self):
        done = subprocess.CompletedProcess([], 0, stdout=modified("a.py", BODY).encode(), stderr=b"")
        with mock.patch("subprocess.run", return_value=done) as run:
            code, out = self.run_main(["hunks", "--pr", "123"])
        self.assertEqual(code, 0)
        self.assertEqual(run.call_args.args[0][:4], ["gh", "pr", "diff", "123"])
        self.assertEqual(json.loads(out)[0]["file"], "a.py")

    def test_range_source_runs_git_diff(self):
        done = subprocess.CompletedProcess([], 0, stdout=b"", stderr=b"")
        with mock.patch("subprocess.run", return_value=done) as run:
            self.run_main(["hunks", "--range", "main...HEAD"])
        argv = run.call_args.args[0]
        self.assertEqual(argv[:2], ["git", "diff"])
        self.assertEqual(argv[-1], "main...HEAD")

    def test_failing_source_exits_non_zero(self):
        failed = subprocess.CompletedProcess([], 128, stdout=b"", stderr=b"bad revision")
        err = io.StringIO()
        with mock.patch("subprocess.run", return_value=failed), contextlib.redirect_stderr(err):
            code, out = self.run_main(["hunks", "--range", "nope...HEAD"])
        self.assertNotEqual(code, 0)
        self.assertEqual(out, "")
        self.assertIn("bad revision", err.getvalue())


def many_hunk_diff(edits=None, drop=None, extra_files=()):
    """Nine files with three hunks each. `edits` rewrites one hunk's text, `drop` omits one."""
    edits = edits or {}
    text = ""
    for f in range(9):
        path = f"pkg/mod{f}/file{f}.go"
        parts = []
        for n in range(3):
            if (f, n) == drop:
                continue
            word = edits.get((f, n), "old")
            body = f" keep\n-{word} {path} {n}\n+new {path} {n}\n+  extra\n tail\n"
            parts.append((10 + 100 * n, body))
        if not parts:
            continue
        first_start, first_body = parts[0]
        text += modified(path, first_body, old_start=first_start, new_start=first_start)
        for start, body in parts[1:]:
            text += f"@@ -{start},3 +{start},4 @@\n{body}"
    for path in extra_files:
        text += modified(path, BODY)
    return text


def make_state(ids, per_chunk=4, head_sha="abc123", status="reviewed"):
    chunks = [
        {"n": i // per_chunk + 1, "title": f"chunk {i // per_chunk + 1}", "hunk_ids": ids[i : i + per_chunk],
         "status": status, "drafts": []}
        for i in range(0, len(ids), per_chunk)
    ]
    return {"base": "main", "head": "feature", "head_sha": head_sha, "chunks": chunks, "skipped": []}


def line_draft(**overrides):
    draft = {"file": "a.go", "line": 5, "side": "RIGHT", "hunk_id": "a3f9c21e", "commit_id": "abc123",
             "scope": "line", "text": "nit", "author": "user"}
    draft.update(overrides)
    return draft


class FixtureTest(unittest.TestCase):
    def test_fixture_is_big_enough_for_the_coverage_criterion(self):
        found = parse(many_hunk_diff())
        self.assertGreaterEqual(len(found), 20)
        self.assertGreaterEqual(len({h["file"] for h in found}), 8)
        self.assertEqual(len({h["id"] for h in found}), len(found))


class ValidateStateTest(unittest.TestCase):
    def state(self):
        state = make_state(["aaaaaaaa", "bbbbbbbb"])
        state["chunks"][0]["drafts"] = [line_draft()]
        return state

    def test_well_formed_state_has_no_problems(self):
        self.assertEqual(hunks.validate_state(self.state()), [])

    def test_state_must_be_an_object(self):
        self.assertTrue(hunks.validate_state([]))

    def test_missing_top_level_fields_are_reported(self):
        for field in ("base", "head", "head_sha", "chunks", "skipped"):
            state = self.state()
            del state[field]
            with self.subTest(field=field):
                problems = hunks.validate_state(state)
                self.assertTrue(any(field in p for p in problems), problems)

    def test_wrong_types_are_reported(self):
        for field, value in (("head_sha", 5), ("chunks", {}), ("skipped", "x"), ("pr", "12"), ("posted", "no")):
            state = self.state()
            state[field] = value
            with self.subTest(field=field):
                self.assertTrue(hunks.validate_state(state))

    def test_null_pr_is_allowed(self):
        state = self.state()
        state["pr"] = None
        self.assertEqual(hunks.validate_state(state), [])

    def test_chunk_fields_are_validated(self):
        for field, value in (("n", "3"), ("title", 1), ("hunk_ids", "abc"), ("hunk_ids", [1]), ("status", None),
                             ("drafts", {}), ("passthrough", [{"hunk_id": "aaaaaaaa"}]),
                             ("context_stops", [{"location": "x:1", "reason": "r", "visited": "no"}])):
            state = self.state()
            state["chunks"][0][field] = value
            with self.subTest(field=field, value=value):
                self.assertTrue(hunks.validate_state(state))

    def test_chunk_missing_required_field(self):
        state = self.state()
        del state["chunks"][0]["hunk_ids"]
        self.assertTrue(hunks.validate_state(state))

    def test_optional_chunk_fields_may_be_present_and_valid(self):
        state = self.state()
        state["chunks"][0]["risk"] = "medium"
        state["chunks"][0]["order_reason"] = "first"
        state["chunks"][0]["passthrough"] = [{"hunk_id": "aaaaaaaa", "reason": "forwards"}]
        state["chunks"][0]["context_stops"] = [{"location": "w.go:88", "reason": "r", "visited": False}]
        self.assertEqual(hunks.validate_state(state), [])

    def test_skipped_entries_are_validated(self):
        state = self.state()
        state["skipped"] = [{"hunk_id": "aaaaaaaa", "reason": "Generated"}]
        self.assertEqual(hunks.validate_state(state), [])
        for bad in ([{"hunk_id": "aaaaaaaa"}], [{"reason": "r"}], ["aaaaaaaa"]):
            state["skipped"] = bad
            with self.subTest(bad=bad):
                self.assertTrue(hunks.validate_state(state))

    def test_bad_draft_fields_are_reported(self):
        for override in ({"side": "MIDDLE"}, {"scope": "block"}, {"line": "5"}, {"line": True}, {"text": 3},
                         {"author": None}, {"file": None}, {"commit_id": None}, {"hunk_id": 7}):
            state = self.state()
            state["chunks"][0]["drafts"] = [line_draft(**override)]
            with self.subTest(override=override):
                self.assertTrue(hunks.validate_state(state))

    def test_draft_missing_a_field_is_reported(self):
        state = self.state()
        draft = line_draft()
        del draft["author"]
        state["chunks"][0]["drafts"] = [draft]
        self.assertTrue(hunks.validate_state(state))

    def test_line_scope_needs_a_hunk_id(self):
        state = self.state()
        state["chunks"][0]["drafts"] = [line_draft(hunk_id=None)]
        self.assertTrue(hunks.validate_state(state))

    def test_file_scope_allows_a_null_hunk_id(self):
        state = self.state()
        state["chunks"][0]["drafts"] = [line_draft(scope="file", hunk_id=None)]
        self.assertEqual(hunks.validate_state(state), [])


class CheckStateTest(unittest.TestCase):
    def setUp(self):
        self.current = parse(many_hunk_diff())
        self.ids = [h["id"] for h in self.current]

    def check(self, state):
        return hunks.check_state(state, self.current)

    def test_correct_assignment_passes_with_nothing_unreviewed(self):
        result = self.check(make_state(self.ids))
        self.assertEqual(result, {"problems": [], "unreviewed": []})

    def test_id_in_two_chunks_is_a_duplicate(self):
        state = make_state(self.ids)
        state["chunks"][1]["hunk_ids"].append(self.ids[0])
        problems = self.check(state)["problems"]
        self.assertTrue(any("duplicate" in p and self.ids[0] in p for p in problems), problems)

    def test_id_twice_in_one_chunk_is_a_duplicate(self):
        state = make_state(self.ids)
        state["chunks"][0]["hunk_ids"].append(self.ids[0])
        problems = self.check(state)["problems"]
        self.assertTrue(any("duplicate" in p and self.ids[0] in p for p in problems), problems)

    def test_hunk_in_no_chunk_is_missing(self):
        state = make_state(self.ids)
        state["chunks"][2]["hunk_ids"].remove(self.ids[9])
        problems = self.check(state)["problems"]
        self.assertTrue(any("missing" in p and self.ids[9] in p for p in problems), problems)

    def test_id_not_in_the_diff_is_unknown(self):
        state = make_state(self.ids)
        state["chunks"][0]["hunk_ids"].append("deadbeef")
        problems = self.check(state)["problems"]
        self.assertTrue(any("unknown" in p and "deadbeef" in p for p in problems), problems)

    def test_skipped_id_not_in_the_diff_is_unknown(self):
        state = make_state(self.ids)
        state["skipped"] = [{"hunk_id": "deadbeef", "reason": "r"}]
        problems = self.check(state)["problems"]
        self.assertTrue(any("unknown" in p and "deadbeef" in p for p in problems), problems)

    def test_skipped_id_listed_twice_is_a_duplicate(self):
        state = make_state(self.ids)
        state["skipped"] = [{"hunk_id": self.ids[0], "reason": "r"}, {"hunk_id": self.ids[0], "reason": "r"}]
        problems = self.check(state)["problems"]
        self.assertTrue(any("duplicate" in p and self.ids[0] in p for p in problems), problems)

    def test_shape_problems_are_returned_without_checking_assignment(self):
        state = make_state(self.ids)
        del state["head_sha"]
        result = self.check(state)
        self.assertTrue(any("head_sha" in p for p in result["problems"]))

    def test_unreviewed_chunks_list_their_hunks(self):
        state = make_state(self.ids)
        state["chunks"][-1]["status"] = "pending"
        result = self.check(state)
        self.assertEqual(result["problems"], [])
        self.assertEqual([h["id"] for h in result["unreviewed"]], state["chunks"][-1]["hunk_ids"])
        self.assertEqual(result["unreviewed"][0]["file"], self.current[-len(result["unreviewed"])]["file"])

    def test_skipped_hunks_in_unreviewed_chunks_are_not_listed(self):
        state = make_state(self.ids)
        state["chunks"][0]["status"] = "pending"
        skipped = state["chunks"][0]["hunk_ids"][0]
        state["skipped"] = [{"hunk_id": skipped, "reason": "Generated"}]
        listed = [h["id"] for h in self.check(state)["unreviewed"]]
        self.assertNotIn(skipped, listed)
        self.assertEqual(listed, state["chunks"][0]["hunk_ids"][1:])


class CheckCommandTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.tmp)
        self.diff = many_hunk_diff()
        self.ids = [h["id"] for h in parse(self.diff)]

    def run_main(self, argv, stdin_text=""):
        out = io.StringIO()
        err = io.StringIO()
        with mock.patch("sys.stdin", io.StringIO(stdin_text)), contextlib.redirect_stdout(out), \
                contextlib.redirect_stderr(err):
            code = hunks.main(argv)
        return code, out.getvalue(), err.getvalue()

    def write_state(self, state):
        path = os.path.join(self.tmp, "state.json")
        with open(path, "w") as f:
            json.dump(state, f)
        return path

    def test_parser_has_check_and_reconcile_with_a_state_and_a_source(self):
        parser = hunks.build_parser()
        for command in ("check", "reconcile"):
            args = parser.parse_args([command, "s.json", "--range", "main...HEAD"])
            self.assertEqual((args.command, args.state, args.range), (command, "s.json", "main...HEAD"))
            self.assertEqual(parser.parse_args([command, "s.json", "--pr", "4"]).pr, 4)
            self.assertTrue(parser.parse_args([command, "s.json", "--stdin"]).stdin)
            with contextlib.redirect_stderr(io.StringIO()), self.assertRaises(SystemExit):
                parser.parse_args([command, "s.json"])

    def test_fully_reviewed_correct_state_exits_zero(self):
        path = self.write_state(make_state(self.ids))
        code, out, _ = self.run_main(["check", path, "--stdin"], self.diff)
        self.assertEqual(code, 0)
        self.assertEqual(json.loads(out), {"problems": [], "unreviewed": []})

    def test_unreviewed_hunks_fail_wrap_up(self):
        state = make_state(self.ids)
        state["chunks"][-1]["status"] = "pending"
        path = self.write_state(state)
        code, out, _ = self.run_main(["check", path, "--stdin"], self.diff)
        self.assertNotEqual(code, 0)
        self.assertEqual([h["id"] for h in json.loads(out)["unreviewed"]], state["chunks"][-1]["hunk_ids"])

    def test_skipping_the_remaining_hunks_lets_wrap_up_pass(self):
        state = make_state(self.ids)
        left = state["chunks"][-1]["hunk_ids"]
        state["chunks"][-1]["status"] = "pending"
        state["skipped"] = [{"hunk_id": i, "reason": "not worth it"} for i in left]
        code, _, _ = self.run_main(["check", self.write_state(state), "--stdin"], self.diff)
        self.assertEqual(code, 0)

    def test_each_assignment_error_exits_non_zero_and_names_the_problem(self):
        duplicate = make_state(self.ids)
        duplicate["chunks"][1]["hunk_ids"].append(self.ids[0])
        missing = make_state(self.ids)
        missing["chunks"][0]["hunk_ids"].pop(0)
        unknown = make_state(self.ids)
        unknown["chunks"][0]["hunk_ids"].append("deadbeef")
        for name, state, word in (("duplicate", duplicate, "duplicate"), ("missing", missing, "missing"),
                                  ("unknown", unknown, "unknown")):
            with self.subTest(name):
                code, out, _ = self.run_main(["check", self.write_state(state), "--stdin"], self.diff)
                self.assertNotEqual(code, 0)
                self.assertTrue(any(word in p for p in json.loads(out)["problems"]))

    def test_unreadable_or_invalid_state_exits_non_zero(self):
        code, out, err = self.run_main(["check", os.path.join(self.tmp, "nope.json"), "--stdin"], self.diff)
        self.assertNotEqual(code, 0)
        self.assertIn("nope.json", err)
        bad = os.path.join(self.tmp, "bad.json")
        with open(bad, "w") as f:
            f.write("{not json")
        code, _, err = self.run_main(["check", bad, "--stdin"], self.diff)
        self.assertNotEqual(code, 0)
        self.assertIn("bad.json", err)

    def test_pr_source_is_used_for_the_current_diff(self):
        done = subprocess.CompletedProcess([], 0, stdout=self.diff.encode(), stderr=b"")
        with mock.patch("subprocess.run", return_value=done) as run:
            code, _, _ = self.run_main(["check", self.write_state(make_state(self.ids)), "--pr", "7"])
        self.assertEqual(code, 0)
        self.assertEqual(run.call_args.args[0][:4], ["gh", "pr", "diff", "7"])


class ReconcileTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.tmp)
        # Head 1 is the reviewed head. Head 2 edits hunk (1, 1), drops hunk (2, 0) and adds a file.
        self.head1 = many_hunk_diff()
        self.head2 = many_hunk_diff(edits={(1, 1): "changed"}, drop=(2, 0), extra_files=["pkg/added.go"])
        self.ids1 = [h["id"] for h in parse(self.head1)]
        self.ids2 = [h["id"] for h in parse(self.head2)]

    def run_reconcile(self, state):
        path = os.path.join(self.tmp, "state.json")
        with open(path, "w") as f:
            json.dump(state, f)
        out = io.StringIO()
        with mock.patch("sys.stdin", io.StringIO(self.head2)), contextlib.redirect_stdout(out):
            code = hunks.main(["reconcile", path, "--stdin"])
        return code, json.loads(out.getvalue())

    def test_two_head_fixture_sorts_hunks_into_three_groups(self):
        by_key = {(h["file"], h["header"]): h["id"] for h in parse(self.head1)}
        edited_old = by_key[("pkg/mod1/file1.go", "@@ -110,3 +110,4 @@")]
        dropped = by_key[("pkg/mod2/file2.go", "@@ -10,3 +10,4 @@")]
        edited_new = next(i for i in self.ids2 if i not in self.ids1 and i != self.ids2[-1])
        added = self.ids2[-1]

        code, result = self.run_reconcile(make_state(self.ids1, head_sha="head-one"))

        self.assertEqual(code, 0)
        self.assertEqual(result["head_sha"], "head-one")
        self.assertEqual(result["vanished"], [edited_old, dropped])
        self.assertEqual(result["new_or_changed"], [edited_new, added])
        self.assertEqual(result["kept"], [i for i in self.ids1 if i not in (edited_old, dropped)])
        self.assertEqual(len(result["kept"]), len(self.ids1) - 2)

    def test_groups_cover_stored_and_current_ids_exactly(self):
        _, result = self.run_reconcile(make_state(self.ids1))
        self.assertEqual(set(result["kept"]) | set(result["vanished"]), set(self.ids1))
        self.assertEqual(set(result["kept"]) | set(result["new_or_changed"]), set(self.ids2))
        self.assertFalse(set(result["kept"]) & set(result["new_or_changed"]))

    def test_unchanged_diff_keeps_everything(self):
        self.head2 = self.head1
        _, result = self.run_reconcile(make_state(self.ids1))
        self.assertEqual((result["new_or_changed"], result["vanished"]), ([], []))
        self.assertEqual(result["kept"], self.ids1)

    def test_malformed_state_exits_non_zero(self):
        state = make_state(self.ids1)
        del state["chunks"]
        out = io.StringIO()
        path = os.path.join(self.tmp, "state.json")
        with open(path, "w") as f:
            json.dump(state, f)
        with mock.patch("sys.stdin", io.StringIO(self.head2)), contextlib.redirect_stdout(out), \
                contextlib.redirect_stderr(io.StringIO()):
            code = hunks.main(["reconcile", path, "--stdin"])
        self.assertNotEqual(code, 0)


class ShowCommandTest(unittest.TestCase):
    def run_main(self, argv, stdin_text=""):
        out = io.StringIO()
        err = io.StringIO()
        with mock.patch("sys.stdin", io.StringIO(stdin_text)), contextlib.redirect_stdout(out), \
                contextlib.redirect_stderr(err):
            code = hunks.main(argv)
        return code, out.getvalue(), err.getvalue()

    def show(self, diff, *ids):
        code, out, err = self.run_main(["show", "--stdin", *ids], diff)
        self.assertEqual((code, err), (0, ""))
        return out.splitlines()

    CODE_LINE = re.compile(r"^([ +-]) *(\d+)\|(.*)$")

    @classmethod
    def stripped(cls, lines):
        return [m.group(1) + m.group(3) if (m := cls.CODE_LINE.match(l)) else l for l in lines]

    @classmethod
    def numbers(cls, lines):
        return [m.group(2) if (m := cls.CODE_LINE.match(l)) else "" for l in lines]

    def test_parser_takes_a_source_and_hunk_ids(self):
        parser = hunks.build_parser()
        args = parser.parse_args(["show", "--range", "main...HEAD", "aaaa1111", "bbbb2222"])
        self.assertEqual((args.command, args.range, args.hunk_ids), ("show", "main...HEAD", ["aaaa1111", "bbbb2222"]))
        self.assertEqual(parser.parse_args(["show", "--pr", "4", "aaaa1111"]).pr, 4)
        self.assertTrue(parser.parse_args(["show", "--stdin", "aaaa1111"]).stdin)
        for argv in (["show", "aaaa1111"], ["show", "--stdin"]):
            with self.subTest(argv=argv), contextlib.redirect_stderr(io.StringIO()), self.assertRaises(SystemExit):
                parser.parse_args(argv)

    def test_output_minus_the_number_column_is_the_source_text(self):
        diff = modified("a.py", BODY)
        lines = self.show(diff, parse(diff)[0]["id"])
        self.assertEqual(self.stripped(lines), diff.splitlines()[2:])

    def test_raw_is_the_plain_patch(self):
        diff = modified("a.py", BODY)
        self.assertEqual(self.show(diff, "--raw", parse(diff)[0]["id"]), diff.splitlines())

    def test_marker_lines_are_raw_so_the_block_highlights_as_a_diff(self):
        diff = modified("a.py", BODY)
        lines = self.show(diff, parse(diff)[0]["id"])
        self.assertEqual(lines[:3], ["--- a/a.py", "+++ b/a.py", "@@ -10,3 +10,4 @@"])
        self.assertTrue(all(l[0] in " +-@" for l in lines))

    def test_added_and_context_lines_carry_the_new_number_and_deleted_the_old(self):
        diff = modified("a.py", BODY, old_start=30, new_start=40)
        lines = self.show(diff, parse(diff)[0]["id"])
        self.assertEqual(self.numbers(lines), ["", "", "", "40", "31", "41", "42", "43"])
        self.assertEqual(lines[4], "-31|old line")
        self.assertEqual(lines[3], " 40|keep")

    def test_number_column_has_one_width_across_the_whole_output(self):
        body = "".join(f" c{i}\n" for i in range(3)) + "-gone\n+here\n"
        diff = modified("a.py", body, old_start=998, new_start=998, old_len=4, new_len=4)
        lines = self.show(diff, parse(diff)[0]["id"])
        code = [l for l in lines if self.CODE_LINE.match(l)]
        self.assertEqual(len({line.index("|") for line in code}), 1)
        self.assertEqual(self.numbers(lines)[3:], ["998", "999", "1000", "1001", "1001"])

    def test_every_hunk_restarts_its_numbers_from_its_own_header(self):
        diff = modified("a.py", BODY) + "@@ -200,2 +205,2 @@\n x\n-y\n+z\n"
        ids = [h["id"] for h in parse(diff)]
        lines = self.show(diff, *ids)
        self.assertEqual(self.numbers(lines), ["", "", "", "10", "11", "11", "12", "13", "", "205", "201", "206"])

    def test_ids_in_one_file_share_one_header_and_different_files_get_their_own(self):
        diff = many_hunk_diff()
        found = parse(diff)
        same_file = [h["id"] for h in found if h["file"] == "pkg/mod0/file0.go"]
        lines = self.stripped(self.show(diff, *same_file))
        self.assertEqual([l for l in lines if l.startswith(("--- ", "+++ "))],
                         ["--- a/pkg/mod0/file0.go", "+++ b/pkg/mod0/file0.go"])
        self.assertEqual(len([l for l in lines if l.startswith("@@")]), 3)
        two_files = [found[0]["id"], found[3]["id"]]
        lines = self.stripped(self.show(diff, *two_files))
        self.assertEqual([l for l in lines if l.startswith("--- ")],
                         ["--- a/pkg/mod0/file0.go", "--- a/pkg/mod1/file1.go"])

    def test_a_blank_line_separates_files_and_nothing_else(self):
        diff = many_hunk_diff()
        found = parse(diff)
        lines = self.show(diff, found[0]["id"], found[1]["id"], found[3]["id"])
        blanks = [i for i, l in enumerate(lines) if l == ""]
        self.assertEqual(len(blanks), 1)
        self.assertTrue(lines[blanks[0] + 1].startswith("--- a/pkg/mod1/file1.go"))
        self.assertTrue(lines[blanks[0] - 1][0] in " +-")

    def test_hunks_of_one_file_stay_together_when_requested_interleaved(self):
        diff = many_hunk_diff()
        found = parse(diff)
        lines = self.stripped(self.show(diff, found[0]["id"], found[3]["id"], found[1]["id"]))
        self.assertEqual([l for l in lines if l.startswith("--- ")],
                         ["--- a/pkg/mod0/file0.go", "--- a/pkg/mod1/file1.go"])
        self.assertEqual([l for l in lines if l.startswith("@@")],
                         [found[0]["header"], found[1]["header"], found[3]["header"]])

    def test_a_repeated_id_prints_once(self):
        diff = modified("a.py", BODY)
        hunk = parse(diff)[0]["id"]
        self.assertEqual(self.show(diff, hunk, hunk), self.show(diff, hunk))

    def test_unknown_id_exits_non_zero_names_it_and_prints_nothing(self):
        diff = modified("a.py", BODY)
        code, out, err = self.run_main(["show", "--stdin", parse(diff)[0]["id"], "deadbeef"], diff)
        self.assertNotEqual(code, 0)
        self.assertEqual(out, "")
        self.assertIn("deadbeef", err)

    def test_new_file(self):
        lines = self.show(NEW_FILE, parse(NEW_FILE)[0]["id"])
        self.assertEqual(self.stripped(lines), NEW_FILE.splitlines()[3:])
        self.assertEqual(self.numbers(lines), ["", "", "", "1", "2"])

    def test_deleted_file_numbers_every_line_as_old(self):
        lines = self.show(DELETED_FILE, parse(DELETED_FILE)[0]["id"])
        self.assertEqual(self.stripped(lines), DELETED_FILE.splitlines()[3:])
        self.assertEqual(self.numbers(lines), ["", "", "", "1", "2"])

    def test_rename_with_edit_shows_both_paths_in_its_header(self):
        lines = self.show(RENAME_WITH_EDIT, parse(RENAME_WITH_EDIT)[0]["id"])
        self.assertEqual(self.stripped(lines), RENAME_WITH_EDIT.splitlines()[5:])
        self.assertEqual(self.stripped(lines)[:2], ["--- a/pkg/a.go", "+++ b/pkg/b.go"])

    def test_files_without_hunks_print_their_file_level_header_lines(self):
        for diff in (PURE_RENAME, MODE_ONLY, BINARY, EMPTY_NEW_FILE):
            with self.subTest(diff=diff.splitlines()[0]):
                lines = self.show(diff, parse(diff)[0]["id"])
                self.assertEqual(self.stripped(lines), diff.splitlines())
                self.assertEqual(set(self.numbers(lines)), {""})

    def test_binary_prints_the_notice_and_not_the_payload(self):
        lines = self.stripped(self.show(GIT_BINARY_PATCH, parse(GIT_BINARY_PATCH)[0]["id"]))
        self.assertEqual(lines, GIT_BINARY_PATCH.splitlines()[:3])

    def test_no_newline_marker_stays_with_its_hunk(self):
        diff = modified("a.py", " keep\n-old line\n+new line\n\\ No newline at end of file\n",
                        old_len=2, new_len=2)
        lines = self.show(diff, parse(diff)[0]["id"])
        self.assertEqual(self.stripped(lines), diff.splitlines()[2:])
        self.assertEqual(self.numbers(lines)[-1], "")

    def test_a_file_after_a_marker_still_parses(self):
        marked = modified("a.py", "-old\n+new\n\\ No newline at end of file\n", old_len=1, new_len=1)
        diff = marked + modified("b.py", BODY)
        self.assertEqual([h["file"] for h in parse(diff)], ["a.py", "b.py"])

    def test_pr_source_runs_gh_pr_diff(self):
        diff = modified("a.py", BODY)
        done = subprocess.CompletedProcess([], 0, stdout=diff.encode(), stderr=b"")
        with mock.patch("subprocess.run", return_value=done) as run:
            code, out, _ = self.run_main(["show", "--pr", "9", parse(diff)[0]["id"]])
        self.assertEqual(code, 0)
        self.assertEqual(run.call_args.args[0][:4], ["gh", "pr", "diff", "9"])
        self.assertIn("+11|new line", out)

    def test_failing_source_exits_non_zero(self):
        failed = subprocess.CompletedProcess([], 128, stdout=b"", stderr=b"bad revision")
        with mock.patch("subprocess.run", return_value=failed):
            code, out, err = self.run_main(["show", "--range", "nope...HEAD", "deadbeef"])
        self.assertNotEqual(code, 0)
        self.assertIn("bad revision", err)


POST_DIFF = modified("a.go", BODY)


def post_state(drafts, pr=7, head_sha="headsha"):
    ids = [h["id"] for h in hunks.parse_diff(POST_DIFF)]
    state = make_state(ids, head_sha=head_sha)
    state["pr"] = pr
    state["chunks"][0]["drafts"] = drafts
    return state


class DiffPositionsTest(unittest.TestCase):
    def test_right_lines_are_added_and_context_left_lines_are_removed_and_context(self):
        positions = hunks.diff_positions(POST_DIFF)["a.go"]
        self.assertEqual(positions["RIGHT"], {10, 11, 12, 13})
        self.assertEqual(positions["LEFT"], {10, 11, 12})

    def test_deleted_file_has_only_left_lines(self):
        positions = hunks.diff_positions(DELETED_FILE)["pkg/old.go"]
        self.assertEqual(positions["RIGHT"], set())
        self.assertEqual(positions["LEFT"], {1, 2})


class BuildReviewTest(unittest.TestCase):
    def build(self, *drafts, head="headsha"):
        return hunks.build_review(post_state(list(drafts)), hunks.diff_positions(POST_DIFF), head)

    def test_user_draft_has_no_prefix_and_agent_draft_does(self):
        user = line_draft(file="a.go", line=11, commit_id="headsha", text="mine")
        agent = line_draft(file="a.go", line=12, commit_id="headsha", text="theirs", author="agent")
        built = self.build(user, agent)
        self.assertEqual(
            built["comments"],
            [
                {"path": "a.go", "line": 11, "side": "RIGHT", "body": "mine"},
                {"path": "a.go", "line": 12, "side": "RIGHT", "body": "[draft] theirs"},
            ],
        )
        self.assertEqual(built["problems"], [])

    def test_left_side_draft_keeps_its_side(self):
        built = self.build(line_draft(line=11, side="LEFT", commit_id="headsha"))
        self.assertEqual(built["comments"][0]["side"], "LEFT")

    def test_file_scope_draft_becomes_a_thread_with_path_and_line_in_the_text(self):
        draft = line_draft(file="worker.go", line=88, scope="file", hunk_id=None, commit_id="headsha",
                           text="still assumes one attempt", author="agent")
        built = self.build(draft)
        self.assertEqual(built["comments"], [])
        self.assertEqual(
            built["threads"],
            [{"path": "worker.go", "body": "[draft] worker.go:88 still assumes one attempt", "where": "worker.go:88"}],
        )

    def test_line_outside_the_diff_is_positioned_not_refused(self):
        built = self.build(line_draft(line=99, commit_id="headsha", text="far", author="agent"))
        self.assertEqual(built["problems"], [])
        self.assertEqual(built["comments"], [])
        self.assertEqual(
            built["positioned"],
            [{"path": "a.go", "line": 99, "side": "RIGHT", "body": "[draft] far", "where": "a.go:99",
              "file_body": "[draft] a.go:99 far"}],
        )

    def test_draft_on_an_older_commit_is_a_problem(self):
        built = self.build(line_draft(line=11, commit_id="oldsha"))
        self.assertEqual(len(built["problems"]), 1)
        self.assertIn("oldsha", built["problems"][0])


class PostCommandTest(unittest.TestCase):
    def setUp(self):
        self.dir = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.dir)
        self.calls = []
        self.pending = ""
        self.null_thread = False
        self.null_positioned = False
        self.head = "headsha"
        patcher = mock.patch.object(hunks, "run_source", side_effect=self.fake_gh)
        patcher.start()
        self.addCleanup(patcher.stop)

    def fake_gh(self, argv, stdin=None):
        self.calls.append((argv, stdin))
        joined = " ".join(argv)
        if argv[:3] == ["gh", "pr", "view"]:
            return json.dumps({"headRefOid": self.head})
        if argv[:3] == ["gh", "pr", "diff"]:
            return POST_DIFF
        if argv[:3] == ["gh", "api", "user"]:
            return "me\n"
        if "--paginate" in argv:
            return self.pending
        if "graphql" in argv:
            positioned = "linePositioning" in joined
            thread = None if (self.null_positioned if positioned else self.null_thread) else {"id": "T1"}
            return json.dumps({"data": {"addPullRequestReviewThread": {"thread": thread}}})
        if "-X POST" in joined and joined.endswith("--input -"):
            return json.dumps({"id": 55, "node_id": "PRR_55"})
        return "{}"

    def write_state(self, state):
        path = os.path.join(self.dir, "state.json")
        with open(path, "w") as f:
            json.dump(state, f)
        return path

    def post(self, state, pr=7):
        out, err = io.StringIO(), io.StringIO()
        path = self.write_state(state)
        with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
            code = hunks.main(["post", path, "--pr", str(pr)])
        return code, out.getvalue(), err.getvalue(), path

    def mutating(self):
        return [a for a, _ in self.calls if "POST" in a or "PUT" in a or "graphql" in a]

    def test_posts_one_unsubmitted_review_and_marks_the_state_posted(self):
        drafts = [line_draft(line=11, commit_id="headsha", text="mine")]
        code, out, err, path = self.post(post_state(drafts))
        self.assertEqual((code, err), (0, ""))
        creates = [(a, s) for a, s in self.calls if "POST" in a]
        self.assertEqual(len(creates), 1)
        payload = json.loads(creates[0][1])
        self.assertNotIn("event", payload)
        self.assertEqual(payload["commit_id"], "headsha")
        self.assertEqual(payload["comments"], [{"path": "a.go", "line": 11, "side": "RIGHT", "body": "mine"}])
        self.assertTrue(hunks.load_state(path)["posted"])
        self.assertEqual(json.loads(out)["review_id"], 55)
        self.assertEqual(json.loads(out)["routes"], [{"draft": "a.go:11", "route": "inline"}])

    def test_file_scope_draft_is_added_as_a_graphql_file_thread(self):
        drafts = [line_draft(file="w.go", line=88, scope="file", hunk_id=None, commit_id="headsha", text="x")]
        code, _, err, _ = self.post(post_state(drafts))
        self.assertEqual((code, err), (0, ""))
        graphql = [a for a, _ in self.calls if "graphql" in a][0]
        self.assertIn("subjectType: FILE", " ".join(graphql))
        self.assertIn("review=PRR_55", graphql)
        self.assertIn("path=w.go", graphql)
        self.assertIn("body=w.go:88 x", graphql)

    def test_null_thread_falls_back_to_a_body_bullet(self):
        self.null_thread = True
        drafts = [line_draft(file="w.go", line=88, scope="file", hunk_id=None, commit_id="headsha", text="x")]
        code, out, _, _ = self.post(post_state(drafts))
        self.assertEqual(code, 0)
        puts = [(a, s) for a, s in self.calls if "PUT" in a]
        self.assertEqual(len(puts), 1)
        self.assertIn("- w.go:88 x", json.loads(puts[0][1])["body"])
        self.assertEqual(json.loads(out)["fallbacks"], ["w.go:88 x"])
        self.assertEqual(json.loads(out)["routes"], [{"draft": "w.go:88", "route": "body-bullet"}])

    def refused(self, state, expect, pr=7):
        state = json.loads(json.dumps(state))
        code, out, err, path = self.post(state, pr)
        self.assertEqual(code, 1)
        self.assertIn(expect, err)
        self.assertEqual(self.mutating(), [])
        self.assertEqual(hunks.load_state(path).get("posted", False), state.get("posted", False))

    def test_refuses_when_a_pending_review_exists(self):
        self.pending = "999\tme\n"
        self.refused(post_state([line_draft(line=11, commit_id="headsha")]), "submit or delete your pending review")

    def test_a_pending_review_by_someone_else_does_not_block(self):
        self.pending = "999\tsomeone-else\n"
        code, _, err, _ = self.post(post_state([line_draft(line=11, commit_id="headsha")]))
        self.assertEqual((code, err), (0, ""))

    def test_refuses_when_the_pr_head_moved(self):
        self.head = "newsha"
        self.refused(post_state([line_draft(line=11, commit_id="headsha")]), "head moved")

    def test_refuses_a_plain_range_state(self):
        state = post_state([line_draft(line=11, commit_id="headsha")])
        del state["pr"]
        self.refused(state, "no PR")

    def test_refuses_when_the_state_belongs_to_another_pr(self):
        self.refused(post_state([line_draft(line=11, commit_id="headsha")], pr=8), "PR 8")

    def test_refuses_a_second_post_of_the_same_state(self):
        state = post_state([line_draft(line=11, commit_id="headsha")])
        state["posted"] = True
        self.refused(state, "already posted")

    def far_draft(self):
        return line_draft(file="a.go", line=99, commit_id="headsha", text="far", author="agent")

    def test_line_outside_the_diff_goes_through_line_positioning_with_the_preview_flag(self):
        code, out, err, _ = self.post(post_state([self.far_draft()]))
        self.assertEqual((code, err), (0, ""))
        graphql = [a for a, _ in self.calls if "graphql" in a][0]
        self.assertIn("graphql_pr_comment_positioning", " ".join(graphql))
        self.assertIn("line=99", graphql)
        self.assertIn("commit=headsha", graphql)
        self.assertIn("body=[draft] far", graphql)
        self.assertEqual(json.loads(out)["routes"], [{"draft": "a.go:99", "route": "positioned"}])

    def test_refused_positioning_falls_back_to_a_file_thread_with_the_line_in_the_text(self):
        self.null_positioned = True
        code, out, _, _ = self.post(post_state([self.far_draft()]))
        self.assertEqual(code, 0)
        file_call = [a for a, _ in self.calls if "graphql" in a and "subjectType: FILE" in " ".join(a)][0]
        self.assertIn("body=[draft] a.go:99 far", file_call)
        self.assertEqual(json.loads(out)["routes"], [{"draft": "a.go:99", "route": "file-thread"}])

    def test_refused_positioning_and_file_thread_end_as_a_body_bullet(self):
        self.null_positioned = self.null_thread = True
        code, out, _, _ = self.post(post_state([self.far_draft()]))
        self.assertEqual(code, 0)
        puts = [s for a, s in self.calls if "PUT" in a]
        self.assertIn("- [draft] a.go:99 far", json.loads(puts[0])["body"])
        self.assertEqual(json.loads(out)["routes"], [{"draft": "a.go:99", "route": "body-bullet"}])

    def test_refuses_when_there_are_no_drafts(self):
        self.refused(post_state([]), "no drafts")


@unittest.skipUnless(shutil.which("git"), "git not installed")
class RealRebaseTest(unittest.TestCase):
    def git(self, *args):
        env = dict(
            os.environ,
            GIT_AUTHOR_NAME="t",
            GIT_AUTHOR_EMAIL="t@example.com",
            GIT_COMMITTER_NAME="t",
            GIT_COMMITTER_EMAIL="t@example.com",
            GIT_CONFIG_GLOBAL="/dev/null",
            GIT_CONFIG_SYSTEM="/dev/null",
        )
        return subprocess.run(
            ["git", *args], cwd=self.repo, env=env, check=True, capture_output=True, text=True
        ).stdout

    def write(self, name, text):
        with open(os.path.join(self.repo, name), "w") as f:
            f.write(text)

    def ids(self, range_):
        out = io.StringIO()
        cwd = os.getcwd()
        os.chdir(self.repo)
        try:
            with contextlib.redirect_stdout(out):
                hunks.main(["hunks", "--range", range_])
        finally:
            os.chdir(cwd)
        return [h["id"] for h in json.loads(out.getvalue())]

    def test_ids_survive_rebase_onto_a_moved_base(self):
        self.repo = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.repo)
        lines = [f"line {i}\n" for i in range(1, 41)]
        self.git("init", "-q", "-b", "main")
        self.write("f.txt", "".join(lines))
        self.git("add", ".")
        self.git("commit", "-qm", "base")

        self.git("checkout", "-qb", "feature")
        edited = list(lines)
        edited[29] = "line 30 edited\n"
        self.write("f.txt", "".join(edited))
        self.git("commit", "-qam", "feature")
        before = self.ids("main...feature")

        self.git("checkout", "-q", "main")
        self.write("f.txt", "".join(["new top 1\n", "new top 2\n"] + lines))
        self.git("commit", "-qam", "move base")
        self.git("checkout", "-q", "feature")
        self.git("rebase", "-q", "main")
        after = self.ids("main...feature")

        self.assertEqual(len(before), 1)
        self.assertEqual(before, after)


if __name__ == "__main__":
    unittest.main()
