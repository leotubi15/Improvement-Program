#!/usr/bin/env python3
"""List case_ids from cases_matrix.csv as JSON (for GitHub Actions matrix).

Usage:
    gen_cases.py --list-json [--filter all|linear|nonlinear|<case_id>]
"""
import argparse, csv, json, os

HERE = os.path.dirname(os.path.abspath(__file__))
MATRIX = os.path.join(HERE, "..", "cases_matrix.csv")

def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--list-json", action="store_true")
    ap.add_argument("--filter", default="all")
    args = ap.parse_args()
    ids = []
    with open(MATRIX, newline="") as f:
        for row in csv.DictReader(f):
            flt = args.filter
            if flt == "all" or row["regime"] == flt or row["case_id"] == flt:
                ids.append(row["case_id"])
    if args.list_json:
        print(json.dumps(ids))
    else:
        print("\n".join(ids))

if __name__ == "__main__":
    main()
