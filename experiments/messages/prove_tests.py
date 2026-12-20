"""Deliberately break each guard once; every selected test must fail."""

import io
import unittest
from unittest.mock import patch
import test_messages as tests


def invalidate_cache(path, files, inputs=None):
    tests.write_project_original(path, files, inputs)
    file = path / "elm.json"
    file.touch()


tests.write_project_original = tests.write_project
MUTATIONS = [
    (
        "test_unchanged_project_keeps_compiler_cache_inputs",
        "write_project",
        invalidate_cache,
    ),
    ("test_corpus", "projects", lambda: []),
    (
        "test_protocol_rejects_oracle_and_escape",
        "safe_files",
        lambda changes, files: changes,
    ),
    (
        "test_provider_usage_not_words_or_duplicate_events",
        "input_tokens",
        lambda events: 10,
    ),
    (
        "test_import_cycle_is_repair_feedback_not_infrastructure",
        "official_error",
        lambda raw, path: {"ok": True},
    ),
    (
        "test_pi_retry_success_supersedes_connection_error",
        "model_output",
        lambda events: "",
    ),
    ("test_paired_and_gate", "keep", lambda difference, spread: difference >= spread),
    (
        "test_nested_type_paths_and_argument_positions",
        "type_difference",
        lambda a, b: [],
    ),
    (
        "test_gate_rejects_noise_and_behaviour_regression",
        "compare",
        lambda a, b: {"qualifies": True},
    ),
    (
        "test_variants_change_one_dimension",
        "render",
        lambda v, base, files, **kw: base["json"],
    ),
]

for name, target, broken in MUTATIONS:
    with patch.object(tests, target, broken):
        suite = unittest.TestSuite([tests.ProtocolTests(name)])
        result = unittest.TextTestRunner(stream=io.StringIO()).run(suite)
        if result.wasSuccessful():
            raise SystemExit("SURVIVED: " + name)
        print("caught:", name)
