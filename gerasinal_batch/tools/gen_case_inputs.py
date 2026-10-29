#!/usr/bin/env python3
"""Generate GERASINAL input files for one case from cases_matrix.csv.

Usage:
    gen_case_inputs.py --case L001 --outdir case_run [--template-dir DIR]
                       [--T 10800] [--pilot]

Reads ../cases_matrix.csv (relative to this script) for the case parameters and
writes into outdir:
    CASE_<id>_WAVE.DAT, CASE_<id>_WIND.DAT, RUNFILE.SIN, ANEST.DAT

With --pilot, T is forced to 360 s and estado-de-mar to 360 (validation only).
"""
import argparse, csv, os, shutil, sys

HERE = os.path.dirname(os.path.abspath(__file__))
MATRIX = os.path.join(HERE, "..", "cases_matrix.csv")

def load_case(case_id):
    with open(MATRIX, newline="") as f:
        for row in csv.DictReader(f):
            if row["case_id"] == case_id:
                return row
    raise SystemExit(f"case {case_id} not found in {MATRIX}")

def read_latin1(path):
    with open(path, "rb") as f:
        return f.read().decode("latin-1").split("\r\n")

def write_latin1(path, lines):
    with open(path, "wb") as f:
        f.write("\r\n".join(lines).encode("latin-1"))

def build_wave(tpl_lines, T, HS, Tz, seed, mnl):
    L = list(tpl_lines)
    assert L[21].strip().startswith("10800."), L[21]          # T DT NSIMUL IT CD CM
    L[21] = L[21].replace("10800.", f"{int(T)}.".rjust(6), 1)
    assert L[24].strip() == "10800", L[24]                    # estado de mar
    L[24] = L[24].replace("10800", str(int(T)).rjust(5), 1)
    # HS Tz line (1-based line 9 -> idx 8): "  5.5  13.0"
    assert "5.5" in L[8] and "13.0" in L[8], L[8]
    L[8] = f"  {float(HS):.2f}  {float(Tz):.2f}"
    assert L[27].strip() == "11", L[27]                       # SEED
    L[27] = L[27].replace("11", str(int(seed)), 1)
    assert L[42].strip() == "S F", L[42]                      # MNL flag
    L[42] = L[42].replace("S F", mnl, 1)
    return L

def build_wind(tpl_lines, gust, seed):
    L = list(tpl_lines)
    assert L[4].strip() == "10.", L[4]                        # rajada
    L[4] = f"  {float(gust):.1f}"
    assert L[10].strip() == "11", L[10]                       # SEED
    L[10] = L[10].replace("11", str(int(seed)), 1)
    return L

def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--case", required=True)
    ap.add_argument("--outdir", required=True)
    ap.add_argument("--template-dir", default="/tmp/Improvement-Program")
    ap.add_argument("--T", type=float, default=10800.0)
    ap.add_argument("--pilot", action="store_true",
                    help="validation mode: T=360 s")
    args = ap.parse_args()

    row = load_case(args.case)
    T = 360.0 if args.pilot else args.T
    os.makedirs(args.outdir, exist_ok=True)

    wave_tpl = read_latin1(os.path.join(args.template_dir, "TOWER_WAVE_10800._dat"))
    wind_tpl = read_latin1(os.path.join(args.template_dir, "TOWER_WIND_10800._dat"))

    wave_name = f"CASE_{row['case_id']}_WAVE"
    wind_name = f"CASE_{row['case_id']}_WIND"
    mnl = "N X" if row["regime"] == "linear" else "S F"

    write_latin1(os.path.join(args.outdir, wave_name + ".DAT"),
                 build_wave(wave_tpl, T, row["HS_m"], row["Tz_s"], row["seed"], mnl))
    write_latin1(os.path.join(args.outdir, wind_name + ".DAT"),
                 build_wind(wind_tpl, row["gust_ms"], row["seed"]))
    with open(os.path.join(args.outdir, "RUNFILE.SIN"), "w") as f:
        f.write(wave_name + "\n" + wind_name)
    shutil.copy(os.path.join(args.template_dir, "ANEST.dat"),
                os.path.join(args.outdir, "ANEST.DAT"))
    print(f"case {args.case} ({row['regime']}) -> {args.outdir} "
          f"[T={T:g}s HS={row['HS_m']} Tz={row['Tz_s']} gust={row['gust_ms']} "
          f"seed={row['seed']} MNL={mnl}]")

if __name__ == "__main__":
    main()
