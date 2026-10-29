#!/usr/bin/env python3
"""Scan GERASINAL .SAI outputs for one case, validate, write peaks JSON.

Usage:
    extract_all.py --dir case_run --case NL001 --out peaks_NL001.json [--T 10800]

Scans ELEVACAO.SAI, VENTO.SAI, DESLOCAMENTO.SAI, ESFORCOS_INTERNOS.SAI line by
line (never loads full files into memory), writes a peaks JSON in the same
format as peaks_L001.json plus a _validation block.

Validation (exit code):
    0 = all files present, zero NaN lines, DESLOCAMENTO.SAI reached T
    1 = validation failed (job should be marked failed)
"""
import argparse
import json
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from extract_peaks import scan

FILES = ["ELEVACAO.SAI", "VENTO.SAI", "DESLOCAMENTO.SAI", "ESFORCOS_INTERNOS.SAI"]


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--dir", required=True)
    ap.add_argument("--case", required=True)
    ap.add_argument("--out", required=True)
    ap.add_argument("--T", type=float, default=10800.0)
    args = ap.parse_args()

    results = {}
    ok = True
    problems = []

    for name in FILES:
        path = os.path.join(args.dir, name)
        if not os.path.exists(path):
            ok = False
            problems.append("missing %s" % name)
            results[name] = {"file": name, "error": "missing"}
            continue
        s = scan(path)
        s["file"] = name
        results[name] = s
        if s.get("nan_lines", 0) > 0:
            ok = False
            problems.append("%s: %d NaN lines (first at t=%s)"
                            % (name, s["nan_lines"], s.get("first_nan_time")))

    d = results.get("DESLOCAMENTO.SAI", {})
    lt = d.get("last_time")
    if lt is None or lt < args.T - 0.15:
        ok = False
        problems.append("DESLOCAMENTO.SAI last_time=%s < T=%s" % (lt, args.T))

    results["_case"] = args.case
    results["_validation"] = {"ok": ok, "problems": problems}

    with open(args.out, "w") as f:
        json.dump(results, f, indent=1)
    print(json.dumps(results["_validation"], indent=1))
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())
