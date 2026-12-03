"""
check_gates_dss.py

Confirms which GATES.dss series contain current-season (2025/2026) operations.

For every YYYYMMDD week folder under DataExternal, reads GATES.dss and:
  1. Writes the raw DSS catalog (every pathname / D-part block) to gates_catalog_raw.csv
  2. Reads each series with an explicit wide time window (1990-2030) rather than relying
     on the D part returned by the catalog, and writes per-series span and counts by year
     to gates_series_summary.csv
  3. Writes all events from 2025 onward to gates_events_2025on.csv

Paths are resolved relative to the script location (expected in <repo>/input_files):
  week folders: <repo>/DSM2/Model/DataExternal
  outputs:      the folder containing this script

Usage:
    python check_gates_dss.py
    python check_gates_dss.py --weeks 20260512 20260811
"""
import argparse
import os
import re

import pandas as pd
import pyhecdss

# Paths are relative to this script's location:
#   <repo>\input_files\check_gates_dss.py   (this script)
#   <repo>\DSM2\Model\DataExternal         (week folders)
SCRIPT_DIR = os.path.dirname(os.path.abspath(__file__))
REPO_DIR = os.path.dirname(SCRIPT_DIR)
DSM2_DIR = os.path.join(REPO_DIR, "DSM2")
DEFAULT_ROOT = os.path.join(DSM2_DIR, "Model", "DataExternal")
OUT = SCRIPT_DIR
# Window passed to pyhecdss; "2400" is not accepted by its date parser, so use date-only strings
WIN_START, WIN_END = "01JAN1990", "01JAN2031"


def find_gates(folder):
    for f in os.listdir(folder):
        if f.lower() == "gates.dss":
            return os.path.join(folder, f)
    return None


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--root", default=DEFAULT_ROOT)
    ap.add_argument("--weeks", nargs="*")
    args = ap.parse_args()
    if not os.path.isdir(args.root):
        raise SystemExit(f"DataExternal folder not found: {args.root}")
    print(f"Reading week folders from {args.root}")

    weeks = sorted(d for d in os.listdir(args.root)
                   if re.fullmatch(r"\d{8}", d) and os.path.isdir(os.path.join(args.root, d)))
    if args.weeks:
        weeks = [w for w in weeks if w in set(args.weeks)]

    cat_rows, summ_rows, ev_rows = [], [], []
    for wk in weeks:
        p = find_gates(os.path.join(args.root, wk))
        if not p:
            continue
        d = pyhecdss.DSSFile(p)
        try:
            cat = d.read_catalog()
            c = cat.copy()
            c.insert(0, "week", wk)
            cat_rows.append(c)

            # one read per unique series (ignore D part), with an explicit window
            keys = cat[["A", "B", "C", "E", "F"]].drop_duplicates()
            for _, k in keys.iterrows():
                path = f"/{k.A}/{k.B}/{k.C}//{k.E}/{k.F}/"
                try:
                    if str(k.E).upper().startswith("IR-"):
                        df, units, ptype = d.read_its(path, WIN_START, WIN_END)
                    else:
                        df, units, ptype = d.read_rts(path, WIN_START, WIN_END)
                except Exception as ex:
                    summ_rows.append(dict(week=wk, path=path, error=str(ex)))
                    continue
                s = df.iloc[:, 0].dropna()
                if isinstance(s.index, pd.PeriodIndex):
                    s.index = s.index.to_timestamp()
                n_blocks = int(((cat.A == k.A) & (cat.B == k.B) & (cat.C == k.C) &
                                (cat.E == k.E) & (cat.F == k.F)).sum())
                summ_rows.append(dict(
                    week=wk, path=path, catalog_blocks=n_blocks, units=units,
                    first=s.index.min() if len(s) else None,
                    last=s.index.max() if len(s) else None,
                    n_total=len(s),
                    n_2024=int((s.index.year == 2024).sum()),
                    n_2025=int((s.index.year == 2025).sum()),
                    n_2026=int((s.index.year == 2026).sum())))
                recent = s[s.index >= "2025-01-01"]
                for t, v in recent.items():
                    ev_rows.append(dict(week=wk, path=path, datetime=t, value=v))
        finally:
            d.close()
        print(f"{wk}: {len(keys)} series")

    pd.concat(cat_rows).to_csv(os.path.join(OUT, "gates_catalog_raw.csv"), index=False)
    pd.DataFrame(summ_rows).to_csv(os.path.join(OUT, "gates_series_summary.csv"), index=False)
    pd.DataFrame(ev_rows, columns=["week", "path", "datetime", "value"]).to_csv(os.path.join(OUT, "gates_events_2025on.csv"), index=False)
    print(f"Done. Outputs in {OUT}")


if __name__ == "__main__":
    main()
