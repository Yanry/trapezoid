#!/usr/bin/env python3
"""Require identical per-case cycle counts, counters and public-port traces."""
import argparse
import csv
import hashlib
import json
from pathlib import Path


KEY = ("category", "sample", "mode")


def read_measurements(path):
    with path.open(newline="") as source:
        reader = csv.DictReader(source)
        fields = reader.fieldnames
        if not fields or not set(KEY + ("totalCycles", "handshakeTrace")).issubset(fields):
            raise ValueError(f"Missing case keys, cycles or handshakeTrace in {path}")
        rows = {}
        for row in reader:
            key = tuple(row[field] for field in KEY)
            if key in rows:
                raise ValueError(f"Duplicate case {key} in {path}")
            if (None in row or any(value is None for value in row.values()) or
                    len(row["handshakeTrace"]) != 64 or
                    any(char not in "0123456789abcdef" for char in row["handshakeTrace"])):
                raise ValueError(f"Malformed measurement {key} in {path}")
            rows[key] = row
        if not rows:
            raise ValueError(f"Empty measurements in {path}")
    return fields, rows


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--before", type=Path, required=True)
    parser.add_argument("--after", type=Path, required=True)
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    fields, before = read_measurements(args.before)
    after_fields, after = read_measurements(args.after)
    if fields != after_fields or before.keys() != after.keys():
        raise ValueError("CSV fields or case sets differ")
    differences = [dict(case=dict(zip(KEY, key)), field=field,
                        before=before[key][field], after=after[key][field])
                   for key in before for field in fields
                   if before[key][field] != after[key][field]]
    report = dict(equal=not differences, cases=len(before), fields=len(fields),
                  before=str(args.before), after=str(args.after),
                  beforeSha256=hashlib.sha256(args.before.read_bytes()).hexdigest(),
                  afterSha256=hashlib.sha256(args.after.read_bytes()).hexdigest(),
                  increasedCycleCases=sum(int(after[key]["totalCycles"]) >
                                          int(before[key]["totalCycles"]) for key in before),
                  differences=differences)
    serialized = json.dumps(report, indent=2) + "\n"
    if args.output:
        args.output.parent.mkdir(parents=True, exist_ok=True)
        args.output.write_text(serialized)
    print(serialized, end="")
    return 0 if report["equal"] else 1


if __name__ == "__main__":
    raise SystemExit(main())
