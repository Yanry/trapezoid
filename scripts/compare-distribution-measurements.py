#!/usr/bin/env python3
"""Compare verified Beneš/crossbar RTL workloads without requiring equal latency."""
import argparse
import csv
import hashlib
import json
from pathlib import Path


def read_cases(path):
    with path.open(newline="") as source:
        reader = csv.DictReader(source)
        rows = list(reader)
    required = {"category", "sample", "mode", "totalCycles", "usefulMacs", "checksum",
                "handshakeTrace", "commands", "aSearches", "bSearches", "prepareCycles"}
    if not rows or not required.issubset(reader.fieldnames or []):
        raise ValueError(f"Empty or incomplete measurements: {path}")
    indexed = {}
    for row in rows:
        key = (row["category"], row["sample"], row["mode"])
        if key in indexed or None in row or any(value is None for value in row.values()):
            raise ValueError(f"Duplicate/malformed case {key} in {path}")
        if int(row["totalCycles"]) <= 0 or len(row["handshakeTrace"]) != 64:
            raise ValueError(f"Invalid cycles/trace for {key} in {path}")
        indexed[key] = row
    return indexed


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--benes", type=Path, required=True)
    parser.add_argument("--crossbar", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    before, after = read_cases(args.benes), read_cases(args.crossbar)
    if before.keys() != after.keys():
        raise ValueError("Workload case sets differ")
    failures, cases = [], []
    for key, old in before.items():
        new = after[key]
        for field in ("usefulMacs", "checksum"):
            if old[field] != new[field]:
                failures.append(f"{key}: {field} differs")
        # Gustavson does not use the replaced distribution path.
        if key[2] in ("TrGt", "TrGs") and old != new:
            failures.append(f"{key}: unchanged Gustavson protocol differs")
        if int(new["totalCycles"]) > int(old["totalCycles"]):
            failures.append(f"{key}: cycle count increased")
        counters = ("commands", "aCacheHits", "bCacheHits", "aFastRoutes", "bFastRoutes",
                    "aSearches", "bSearches", "prepareCycles", "aSearchCycles", "bSearchCycles",
                    "aBacktracks", "bBacktracks")
        if any(int(new[field]) != 0 for field in counters):
            failures.append(f"{key}: crossbar reports Beneš activity")
        cases.append(dict(category=key[0], sample=int(key[1]), mode=key[2],
                          benesCycles=int(old["totalCycles"]), crossbarCycles=int(new["totalCycles"])))
    groups = list(dict.fromkeys((case["category"], case["mode"]) for case in cases))
    averages = []
    for category, mode in groups:
        selected = [case for case in cases if (case["category"], case["mode"]) == (category, mode)]
        old = sum(case["benesCycles"] for case in selected) / len(selected)
        new = sum(case["crossbarCycles"] for case in selected) / len(selected)
        averages.append(dict(category=category, mode=mode, samples=len(selected),
                             benesCycles=old, crossbarCycles=new,
                             reductionPercent=100 * (old - new) / old, speedup=old / new))
    report = dict(passed=not failures, caseCount=len(cases),
                  increasedCycleCases=sum(case["crossbarCycles"] > case["benesCycles"] for case in cases),
                  reducedCycleCases=sum(case["crossbarCycles"] < case["benesCycles"] for case in cases),
                  benesSha256=hashlib.sha256(args.benes.read_bytes()).hexdigest(),
                  crossbarSha256=hashlib.sha256(args.crossbar.read_bytes()).hexdigest(),
                  failures=failures, averages=averages, cases=cases)
    args.output.parent.mkdir(parents=True, exist_ok=True)
    args.output.write_text(json.dumps(report, indent=2) + "\n")
    for row in averages:
        print(f'{row["category"]:8} {row["mode"]:7} {row["benesCycles"]:8.1f} -> '
              f'{row["crossbarCycles"]:8.1f} ({row["reductionPercent"]:.2f}% fewer cycles)')
    print(f'{"PASS" if not failures else "FAIL"}: {len(cases)} cases; report: {args.output}')
    for failure in failures:
        print(failure)
    return 0 if not failures else 1


if __name__ == "__main__":
    raise SystemExit(main())
