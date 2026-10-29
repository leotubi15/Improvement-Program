#!/usr/bin/env python3
"""Extract peaks and basic stats from GERASINAL .SAI files without loading them fully.
Scans line by line; tracks TIME headers, per-column max abs, NaN onset.
Usage: extract_peaks.py <file> [--time-col 0] [--max-lines N]
"""
import sys, math, re

def scan(path, max_lines=None):
    time_re = re.compile(r'TIME\s*=\s*([0-9.Ee+\-]+)')
    cur_time = None
    n_blocks = 0
    n_lines = 0
    n_nan_lines = 0
    first_nan_time = None
    last_time = None
    col_max = {}   # col -> (maxabs, time)
    col_min = {}
    col_sum = {}
    col_n = {}
    try:
        f = open(path, 'r', errors='replace')
    except FileNotFoundError:
        return {"file": path, "error": "not found"}
    for line in f:
        n_lines += 1
        if max_lines and n_lines > max_lines:
            break
        m = time_re.search(line)
        if m:
            try:
                cur_time = float(m.group(1))
                last_time = cur_time
                n_blocks += 1
            except ValueError:
                pass
            continue
        parts = line.split()
        if not parts:
            continue
        nums = []
        has_nan = False
        for p in parts:
            try:
                v = float(p)
                if math.isnan(v):
                    has_nan = True
                    break
                nums.append(v)
            except ValueError:
                nums = None
                break
        if nums is None or not nums:
            continue
        if has_nan:
            n_nan_lines += 1
            if first_nan_time is None:
                first_nan_time = cur_time
            continue
        # first numeric col may be time stamp; treat all cols uniformly but skip col0 if it looks like time
        start = 1 if (len(nums) > 1 and cur_time is not None and abs(nums[0] - cur_time) < 1e-6) else 0
        for i in range(start, len(nums)):
            v = nums[i]
            a = abs(v)
            if i not in col_max or a > col_max[i][0]:
                col_max[i] = (a, cur_time)
            if i not in col_min or v < col_min[i]:
                col_min[i] = v
            col_sum[i] = col_sum.get(i, 0.0) + v
            col_n[i] = col_n.get(i, 0) + 1
    f.close()
    summary = {"file": path, "lines": n_lines, "blocks": n_blocks,
               "last_time": last_time, "nan_lines": n_nan_lines,
               "first_nan_time": first_nan_time}
    for i in sorted(col_max):
        summary[f"col{i}_maxabs"] = col_max[i][0]
        summary[f"col{i}_maxabs_time"] = col_max[i][1]
        summary[f"col{i}_min"] = col_min[i]
        summary[f"col{i}_mean"] = col_sum[i] / col_n[i]
    return summary

if __name__ == "__main__":
    import json
    path = sys.argv[1]
    ml = int(sys.argv[2]) if len(sys.argv) > 2 else None
    print(json.dumps(scan(path, ml), indent=1))
