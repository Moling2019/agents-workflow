"""Resolve exact Metaflow run children from durable records and SJEM (read-only)."""

import concurrent.futures
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import time
from urllib.parse import urlparse

TERMINAL = {"COMPLETED", "FAILED", "CANCELLED", "CANCELED", "SUCCEEDED"}


def command(args, deadline):
    remaining = deadline - time.monotonic()
    if remaining <= 0:
        raise TimeoutError("Child discovery exceeded its 100-second deadline")
    result = subprocess.run(
        args, capture_output=True, text=True, timeout=min(20, remaining),
        env={**os.environ, "AWS_EC2_METADATA_DISABLED": "true", "AWS_PAGER": ""},
    )
    if result.returncode:
        raise RuntimeError(result.stderr.strip()[:1000] or "Child query failed")
    return result.stdout


def aws_args(config):
    args = ["aws", "--cli-connect-timeout", "5", "--cli-read-timeout", "10"]
    for key in ("profile", "region"):
        if config.get(key):
            args.extend(["--" + key, config[key]])
    return args


def discover(config, run, deadline):
    """Return partial evidence even if a storage or SJEM request fails."""
    result = {key: run.get(key) for key in ("flow", "run_id", "namespace")}
    children = {c["job_id"]: dict(c) for c in run.get("children", []) if c.get("job_id")}
    errors = []
    for root in config["roots"]:
        try:
            parsed = urlparse(root)
            if parsed.scheme != "s3" or not parsed.netloc:
                raise ValueError("Child record roots must be s3:// URLs")
            # Include the trailing slash: run 123 must never match run 1234.
            prefix = "/".join(filter(None, [
                parsed.path.strip("/"), run["flow"], run["run_id"],
            ])) + "/"
            args = aws_args(config)
            listing = json.loads(command(args + [
                "s3api", "list-objects-v2", "--bucket", parsed.netloc,
                "--prefix", prefix, "--max-keys", "1000", "--no-paginate",
                "--output", "json",
            ], deadline))
            if listing.get("IsTruncated"):
                errors.append("Child listing exceeds 1000 objects; discovery is incomplete")
            for item in listing.get("Contents", []):
                key = item["Key"]
                if not key.startswith(prefix) or not key.endswith("/status.json"):
                    continue
                try:
                    record = json.loads(command(args + [
                        "s3", "cp", "s3://" + parsed.netloc + "/" + key, "-",
                    ], deadline))
                    job_id = record.get("job_id", "")
                    if not re.fullmatch(r"sjob_[0-9]+", job_id):
                        raise ValueError("Invalid child ID in " + key)
                    child = children.setdefault(job_id, {"job_id": job_id})
                    child["task"] = key[len(prefix):-len("/status.json")]
                    if record.get("url") and not child.get("url"):
                        child["url"] = record["url"]
                    # Artifact mtime is not a live status observation: the
                    # producer only writes on transitions and may have died.
                except (OSError, ValueError, TypeError, AttributeError,
                        subprocess.SubprocessError, RuntimeError) as exc:
                    errors.append(key + ": " + str(exc))
        except (OSError, ValueError, KeyError, TypeError, AttributeError,
                RuntimeError, subprocess.SubprocessError) as exc:
            errors.append(str(exc))

    for job_id, child in children.items():
        if child.get("verified") and child.get("spark_state") in TERMINAL:
            continue
        try:
            if not re.fullmatch(r"sjob_[0-9]+", job_id):
                raise ValueError("Invalid recorded SJEM job ID")
            output = command([
                config["sjem"], "get-spark-job-summary", "job_id=" + job_id,
                "environment=" + config["environment"],
            ], deadline)
            # The service CLI returns a JSON file path, not the JSON itself.
            summary = json.loads(Path(output.strip()).read_text())["summary"]
            if summary.get("jobId") != job_id or not summary.get("status"):
                raise ValueError("SJEM returned no matching job status")
            child.update(
                spark_state=summary["status"].removeprefix("JOB_STATUS_"),
                stale=False, verified=True, updated=time.time(), error=None,
                databricks_run_id=summary.get("cloudProviderJobId"),
            )
            if summary.get("cloudProviderJobUrl"):
                child["url"] = summary["cloudProviderJobUrl"]
        except (OSError, ValueError, KeyError, TypeError, AttributeError,
                RuntimeError, subprocess.SubprocessError) as exc:
            child.update(stale=True, error=str(exc))
            child.setdefault("spark_state", "UNKNOWN")
            errors.append(job_id + ": " + str(exc))
    result.update(children=list(children.values()), error="; ".join(errors) or None)
    return result


def main():
    config = json.load(sys.stdin)
    deadline = time.monotonic() + 100
    with concurrent.futures.ThreadPoolExecutor(max_workers=4) as pool:
        results = list(pool.map(lambda run: discover(config, run, deadline), config["runs"]))
    json.dump({"runs": results}, sys.stdout)


if __name__ == "__main__":
    main()
