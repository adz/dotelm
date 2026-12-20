import json
import unittest
import tempfile
from pathlib import Path
from corpus import projects, write_project
from bench import (
    parse_answer,
    input_tokens,
    paired,
    keep,
    safe_files,
    official_error,
    model_output,
)
from score import compare
from variants import render, VARIANTS, type_difference, argument_number, distance


class ProtocolTests(unittest.TestCase):
    def test_corpus(self):
        tasks = projects()
        self.assertEqual(42, len(tasks))
        self.assertEqual(14, sum(t["split"] == "holdout" for t in tasks))
        self.assertEqual(set(range(6)), {n % 6 for n in tasks[0]["inputs"]})
        for task in tasks:
            self.assertTrue(4 <= len(task["good"]) <= 10)
            self.assertEqual(set(task["good"]), set(task["bad"]))
            self.assertNotEqual(task["good"], task["bad"])

    def test_unchanged_project_keeps_compiler_cache_inputs(self):
        with tempfile.TemporaryDirectory(prefix="messages-test-") as directory:
            path = Path(directory)
            files = {"Api.elm": "module Api exposing (run)\nrun = 1\n"}
            write_project(path, files)
            original = {
                p: p.stat().st_mtime_ns
                for p in (path / "elm.json", path / "src/Api.elm")
            }
            write_project(path, files, [0])
            for p, timestamp in original.items():
                self.assertEqual(timestamp, p.stat().st_mtime_ns)
            self.assertTrue((path / "src/Harness.elm").exists())
            write_project(path, files)
            self.assertFalse((path / "src/Harness.elm").exists())

    def test_protocol_rejects_oracle_and_escape(self):
        files = {"Api.elm": "module Api exposing (..)"}
        for path in ("../Api.elm", "/tmp/x", "Harness.elm", "elm.json"):
            with self.assertRaises(ValueError):
                safe_files({path: "stolen"}, files)
        self.assertEqual({"Api.elm": "new"}, safe_files({"Api.elm": "new"}, files))
        self.assertEqual(
            {"read": ["Api.elm"]}, parse_answer('```json\n{"read":["Api.elm"]}\n```')
        )
        with self.assertRaises(ValueError):
            parse_answer("not an action")

    def test_pi_retry_success_supersedes_connection_error(self):
        events = [
            {
                "type": "message_end",
                "message": {"role": "assistant", "stopReason": "error", "content": []},
            },
            {
                "type": "message_end",
                "message": {
                    "role": "assistant",
                    "stopReason": "stop",
                    "content": [{"type": "text", "text": '{"read":["Api.elm"]}'}],
                },
            },
        ]
        self.assertEqual('{"read":["Api.elm"]}', model_output(events))
        with self.assertRaises(RuntimeError):
            model_output(events[:1])

    def test_import_cycle_is_repair_feedback_not_infrastructure(self):
        report = {
            "type": "error",
            "path": None,
            "title": "IMPORT CYCLE",
            "message": ["cycle: ", {"string": "Rules -> Data -> Rules"}],
        }
        parsed = official_error(json.dumps(report), Path("/tmp/project"))
        self.assertFalse(parsed["ok"])
        self.assertIn("Rules -> Data -> Rules", parsed["official"])

    def test_provider_usage_not_words_or_duplicate_events(self):
        events = [
            {
                "type": "message_end",
                "message": {
                    "role": "assistant",
                    "usage": {"input": 10, "cacheRead": 40, "output": 3},
                },
            },
            {"type": "agent_end", "messages": [{"usage": {"input": 999}}]},
        ]
        self.assertEqual(50, input_tokens(events))

    def test_paired_and_gate(self):
        a = [
            {"id": str(i), "rep": r, "success": i < 2}
            for r in range(3)
            for i in range(4)
        ]
        b = [{**x, "success": True} for x in a]
        self.assertEqual(0.5, paired(a, b)["difference"])
        self.assertFalse(keep(0.1, 0.1))
        self.assertTrue(keep(0.11, 0.1))
        with self.assertRaises(ValueError):
            paired(a, b[:-1])

    def test_gate_rejects_noise_and_behaviour_regression(self):
        base = [
            {
                "id": str(i),
                "rep": r,
                "success": True,
                "rounds": 1,
                "tokens": 100 + 10 * r,
                "error": None,
            }
            for r in range(3)
            for i in range(4)
        ]
        noise = [{**row, "tokens": row["tokens"] - 5} for row in base]
        self.assertFalse(compare(base, noise)["qualifies"])
        faster = [{**row, "tokens": row["tokens"] - 30} for row in base]
        self.assertTrue(compare(base, faster)["qualifies"])
        wrong = [{**row, "success": False} for row in faster]
        self.assertFalse(compare(base, wrong)["qualifies"])

    def test_nested_type_paths_and_argument_positions(self):
        self.assertEqual(
            [{"path": "$.meta.enabled", "expected": "Bool", "found": "Int"}],
            type_difference(
                "{ x : Int, meta : { enabled : Bool, z : Int } }",
                "{ x : Int, meta : { enabled : Int, z : Int } }",
            ),
        )
        self.assertEqual(1, argument_number(" "))
        self.assertEqual(
            2, argument_number(" (charge + code (Data.phase n) + adjustment) ")
        )
        self.assertEqual(1, distance("Rules.feee", "Rules.fee"))
        self.assertEqual(3, distance("abc", "ca"))

    def test_variants_change_one_dimension(self):
        files = {
            "M.elm": "module M exposing (..)\nfee : Int -> Int\nfee n = n\nx = feee 1\n"
        }
        diagnostics = {
            "version": 1,
            "diagnostics": [
                {
                    "id": "x",
                    "code": "R001",
                    "path": "src/M.elm",
                    "range": {"start": {"line": 4, "column": 5}},
                    "expected": "a value in scope",
                    "found": "feee",
                    "hint": "Define the name",
                    "related": [],
                },
                {
                    "id": "y",
                    "code": "T001",
                    "path": "src/M.elm",
                    "range": {"start": {"line": 4, "column": 5}},
                    "expected": "Int",
                    "found": "Bool",
                    "hint": "Change",
                    "related": [],
                },
            ],
        }
        base = {
            "json": json.dumps(diagnostics),
            "text": "original text",
            "official": "official text",
        }
        self.assertEqual("original text", render("ours_text", base, files))
        self.assertEqual("official text", render("official_text", base, files))
        names = json.loads(render("names", base, files))
        self.assertIn("fee", names["diagnostics"][0]["nearest"])
        self.assertNotIn("nearest", names["diagnostics"][1])
        limit = json.loads(render("limit", base, files, limit=1))
        self.assertEqual(1, len(limit["diagnostics"]))
        self.assertEqual(1, limit["omitted"])
        for variant in VARIANTS:
            self.assertTrue(render(variant, base, files))


if __name__ == "__main__":
    unittest.main()
