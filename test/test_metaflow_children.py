"""Regression tests for remote child discovery without service access."""

import importlib.util
import json
from pathlib import Path
import tempfile
import time
import unittest
from unittest.mock import patch

spec = importlib.util.spec_from_file_location(
    "metaflow_children", Path(__file__).resolve().parents[1] / "bin/metaflow_children.py"
)
collector = importlib.util.module_from_spec(spec)
spec.loader.exec_module(collector)


class DiscoveryTests(unittest.TestCase):
    def setUp(self):
        self.config = {
            "roots": ["s3://bucket/children"], "profile": "test", "region": "us-west-2",
            "sjem": "sjem", "environment": "prod",
        }
        self.run = {"flow": "Flow", "run_id": "argo-run", "namespace": "team"}
        self.prefix = "children/Flow/argo-run/"

    def discover(self):
        return collector.discover(self.config, self.run, time.monotonic() + 30)

    def test_remote_only_run_and_exact_prefix(self):
        """Ignore similarly named runs and refresh status from the exact ID."""
        calls = []
        with tempfile.TemporaryDirectory() as directory:
            summary = Path(directory) / "summary.json"
            summary.write_text(json.dumps({"summary": {
                "jobId": "sjob_12", "status": "JOB_STATUS_FAILED",
                "cloudProviderJobUrl": "https://jobs/new", "cloudProviderJobId": "34",
            }}))

            def command(args, _deadline):
                calls.append(args)
                if "list-objects-v2" in args:
                    self.assertEqual(args[args.index("--prefix") + 1], self.prefix)
                    return json.dumps({"Contents": [
                        {"Key": self.prefix + "spark/task/status.json"},
                        {"Key": "children/Flow/argo-run-other/spark/task/status.json"},
                    ]})
                if "cp" in args:
                    return json.dumps({"job_id": "sjob_12", "status": "JOB_STATUS_RUNNING",
                                       "url": "https://jobs/old-attempt"})
                self.assertIn("job_id=sjob_12", args)
                return str(summary) + "\n"

            with patch.object(collector, "command", side_effect=command):
                result = self.discover()
        self.assertIsNone(result["error"])
        self.assertEqual(len(result["children"]), 1)
        child = result["children"][0]
        self.assertEqual(child["spark_state"], "FAILED")
        self.assertEqual(child["url"], "https://jobs/new")
        self.assertFalse(child["stale"])
        self.assertEqual(len(calls), 3)

    def test_auth_loss_preserves_link_but_not_live_status(self):
        self.run["children"] = [{"job_id": "sjob_12", "url": "https://jobs/12",
                                 "spark_state": "RUNNING", "updated": 123}]
        with patch.object(collector, "command", side_effect=RuntimeError("Auth expired")):
            result = self.discover()
        child = result["children"][0]
        self.assertEqual(child["url"], "https://jobs/12")
        self.assertTrue(child["stale"])
        self.assertEqual(child["updated"], 123)
        self.assertIn("Auth expired", result["error"])

    def test_artifact_alone_does_not_claim_running(self):
        def command(args, _deadline):
            if "list-objects-v2" in args:
                return json.dumps({"Contents": [{"Key": self.prefix + "s/t/status.json"}]})
            if "cp" in args:
                return '{"job_id":"sjob_12","status":"JOB_STATUS_RUNNING","url":"https://jobs/12"}'
            raise RuntimeError("SJEM unavailable")
        with patch.object(collector, "command", side_effect=command):
            result = self.discover()
        self.assertEqual(result["children"][0]["spark_state"], "UNKNOWN")
        self.assertTrue(result["children"][0]["stale"])
        self.assertEqual(result["children"][0]["url"], "https://jobs/12")

    def test_retry_keeps_previous_child_and_discovers_replacement(self):
        self.run["children"] = [{"job_id": "sjob_11", "url": "https://jobs/11",
                                 "spark_state": "FAILED", "verified": True}]
        def command(args, _deadline):
            if "list-objects-v2" in args:
                return json.dumps({"Contents": [{"Key": self.prefix + "s/t/status.json"}]})
            if "cp" in args:
                return '{"job_id":"sjob_12","url":"https://jobs/12"}'
            self.assertIn("job_id=sjob_12", args)
            raise RuntimeError("Provisioning")
        with patch.object(collector, "command", side_effect=command):
            result = self.discover()
        self.assertEqual({c["job_id"] for c in result["children"]}, {"sjob_11", "sjob_12"})

    def test_mismatched_summary_is_not_trusted(self):
        self.config["roots"] = []
        self.run["children"] = [{"job_id": "sjob_12"}]
        with tempfile.TemporaryDirectory() as directory:
            summary = Path(directory) / "summary.json"
            summary.write_text('{"summary":{"jobId":"sjob_99","status":"JOB_STATUS_COMPLETED"}}')
            with patch.object(collector, "command", return_value=str(summary)):
                result = self.discover()
        self.assertTrue(result["children"][0]["stale"])
        self.assertEqual(result["children"][0]["spark_state"], "UNKNOWN")

    def test_truncation_is_visible(self):
        with patch.object(collector, "command", return_value='{"IsTruncated":true}'):
            result = self.discover()
        self.assertIn("incomplete", result["error"])

    def test_bad_record_does_not_hide_later_children(self):
        self.config["roots"] = ["s3://bucket"]
        self.run["children"] = [{"job_id": "sjob_12", "url": "https://jobs/current"}]

        def command(args, _deadline):
            if "list-objects-v2" in args:
                self.assertEqual(args[args.index("--prefix") + 1], "Flow/argo-run/")
                return json.dumps({"Contents": [
                    {"Key": "Flow/argo-run/bad/t/status.json"},
                    {"Key": "Flow/argo-run/good/t/status.json"},
                ]})
            if "cp" in args:
                if "/bad/" in args[-2]:
                    return "null"
                return '{"job_id":"sjob_12","url":"https://jobs/older-attempt"}'
            raise RuntimeError("SJEM unavailable")

        with patch.object(collector, "command", side_effect=command):
            result = self.discover()
        self.assertEqual(result["children"][0]["task"], "good/t")
        self.assertEqual(result["children"][0]["url"], "https://jobs/current")
        self.assertIn("bad/t/status.json", result["error"])


if __name__ == "__main__":
    unittest.main()
