#!/usr/bin/env python3
"""Run fresh full-CPU processes for each translation-latency workload.

Keep DiffTest's retirement/trap instrumentation enabled, but disable the NEMU
comparison at runtime because the reference does not implement research modes.
"""
import argparse
import concurrent.futures
import hashlib
import json
import subprocess
from datetime import datetime, timezone
from pathlib import Path
from revimap_baremetal import PROFILES


def sha256(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def save(path, value):
    temporary = path.with_suffix(path.suffix + '.tmp')
    temporary.write_text(json.dumps(value, indent=2) + '\n')
    temporary.replace(path)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--root", type=Path, default=Path("build-revimap/latency"))
    parser.add_argument("--variant", choices=tuple(PROFILES) + ("revimap64-ecpt",), required=True)
    parser.add_argument("--seed", type=int, default=1)
    parser.add_argument("--case", default="*", help="kind-condition glob, e.g. data-cold")
    parser.add_argument("--timeout", type=int, default=1800)
    parser.add_argument("--jobs", type=int, default=1, help="Concurrent independent simulator processes")
    args = parser.parse_args()
    if args.jobs < 1: parser.error('--jobs must be positive')
    root = args.root.resolve()
    executable = root / args.variant / "emu"
    assert executable.is_file(), executable
    results = root / "runs" / args.variant / f"seed-{args.seed}"
    results.mkdir(parents=True, exist_ok=True)
    images = sorted((root / "images").glob(f"{args.variant}-{args.case}.bin"))
    # Exercise the newly connected completion path first, so integration
    # failures surface before spending time on the larger cold-sample sweep.
    images.sort(key=lambda image: not (any(f'-{region}-' in image.stem for region in ('middle', 'ecpt'))
                                     and image.stem.endswith('warm-caches-l1-evicted')))
    assert images, "No matching workloads"
    def run(image):
        log = results / (image.stem + ".log")
        record = log.with_suffix(".run.json")
        diagnostics = log.with_suffix(".stderr.log")
        if record.exists():
            previous = json.loads(record.read_text())
            if (previous.get("result") == "PASS" and previous.get("image_sha256") == sha256(image)
                    and previous.get("emulator_sha256") == sha256(executable)
                    and previous.get("manifest_sha256") == sha256(image.with_suffix(".json"))
                    and previous.get("log_sha256") == sha256(log)
                    and previous.get("stderr_sha256") == sha256(diagnostics)):
                print("RETAIN", image.stem, flush=True)
                return
            archive = results / 'attempts' / (image.stem + '-' + datetime.now(timezone.utc).strftime('%Y%m%dT%H%M%S%f'))
            archive.mkdir(parents=True)
            for old in (record, log, diagnostics):
                if old.exists(): old.rename(archive / old.name)
            print("RETRY (prior evidence retained)", image.stem, flush=True)
        command = [str(executable), "--no-diff", "--no-snapshot", "--ram-size=256MB",
                   "-s", str(args.seed), "-C", "2000000", "-b", "0", "-e", "0", "-i", str(image)]
        entry = {"command": command, "image_sha256": sha256(image),
                 "manifest_sha256": sha256(image.with_suffix(".json")),
                 "emulator_sha256": sha256(executable), "started": datetime.now(timezone.utc).isoformat(),
                 "result": "RUNNING", "log": str(log), "stderr_log": str(diagnostics),
                 "log_format": "separate-stdout-stderr-v1"}
        save(record, entry)
        print("START", image.stem, flush=True)
        try:
            # Independent C stdio buffers can interleave stdout/stderr in the
            # middle of an RTL trace line when both point at one file.
            with log.open("w") as stream, diagnostics.open("w") as errors:
                result = subprocess.run(command, stdout=stream, stderr=errors, timeout=args.timeout)
            text = log.read_text(errors="replace") + diagnostics.read_text(errors="replace")
            entry["returncode"] = result.returncode
            entry["result"] = "PASS" if result.returncode == 0 and "HIT GOOD TRAP" in text else "FAIL"
        except subprocess.TimeoutExpired:
            entry["result"] = "TIMEOUT"
        entry["finished"] = datetime.now(timezone.utc).isoformat()
        entry["log_sha256"] = sha256(log)
        entry["stderr_sha256"] = sha256(diagnostics)
        save(record, entry)
        print(entry["result"], image.stem, flush=True)
        if entry["result"] != "PASS":
            raise RuntimeError(f"CPU workload did not pass: {log}")

    failures = []
    with concurrent.futures.ThreadPoolExecutor(max_workers=args.jobs) as pool:
        futures = {pool.submit(run, image): image for image in images}
        for future in concurrent.futures.as_completed(futures):
            try:
                future.result()
            except Exception as error:
                failures.append(f'{futures[future].stem}: {error}')
    if failures:
        raise RuntimeError('\n'.join(failures))


if __name__ == "__main__":
    main()
