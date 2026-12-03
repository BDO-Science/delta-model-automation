"""
export_week_folders_to_csv.py

Inventories and exports the contents of every YYYYMMDD week folder under DataExternal,
including subfolders (e.g. 'archive'). No file is excluded based on its origin.

What is done with each file type:
    .dss                  Every series exported to CSV (catalog + values)
    .csv .txt .inp        Copied as-is into the mirrored output tree
    .xlsx .xlsm .xls      Each sheet written to its own CSV (values only; formulas/macros not exported)
    everything else       Listed in the manifest only (.msg, .pdf, .png, .dsc/.dsd/.dsk, etc.)

Requires: pandas, pyhecdss, openpyxl (for Excel)

Usage:
    python export_week_folders_to_csv.py
    python export_week_folders_to_csv.py --weeks 20260106 20260113
    python export_week_folders_to_csv.py --days-before 60
    python export_week_folders_to_csv.py --full
    python export_week_folders_to_csv.py --skip-excel
    python export_week_folders_to_csv.py --skip-duplicate-dss
    python export_week_folders_to_csv.py --no-upload-set

Outputs (in --out; default is the folder containing this script):
    file_manifest.csv        Every file in every week folder (recursive): relative path, extension,
                             size, md5, modified time, how it was handled, and which earlier file
                             it is byte-identical to (identical_to).
    dss_catalog.csv          One row per DSS series per file per week, covering the FULL record
                             (span, count, missing, units, type, min, max), even when values are windowed.
    dss_native_catalog.csv   Each DSS file's own catalog (one row per pathname/D-part block), written
                             independently of the value reads. Used to confirm reads are complete.
    dss_read_check.csv       For each series: blocks in the native catalog, first/last block date,
                             first/last value read, and a flag where values stop before the last block.
    <flat-dir>/<week>_configuration_forecast.inp
    <flat-dir>/<week>_DICU.dss.csv
                             Default flat-dir: <repo>/input_files (resolved relative to this script)
                             Config copies and DICU values are written here (not to files/<week>/ or dss_values/).
    dss_values/<week>_<file name>.csv
                             Long-format values: week, rel_path, A, B, C, E, F, F_norm, datetime, value
                             (e.g. dss_values/20260203_hydro.dss.csv; DSS files in subfolders are
                             named <week>_<subfolder>__<file name>.csv)
    files/<week>/<relative path>
                             Copies of text files and per-sheet CSVs of Excel workbooks
                             (named <workbook>__<sheet>.csv).
    export_log.csv           Errors, warnings, and skipped exports (with reason).

Upload set (upload/ folder; skip with --no-upload-set):
    A small set of plain CSV files that together cover every week, for uploading without zip files.
        all_weeks_forecast.dss.csv   forecast.dss values for all weeks
        all_weeks_GATES.dss.csv      GATES.dss values for all weeks
        all_weeks_config.csv         every entry of every configuration_forecast.inp (week, name, value)
        dicu_base_<week>.csv         full DICU.dss values for the latest week
        dicu_diffs_all_weeks.csv     only the DICU values that differ from the base week, for all weeks
        dicu_diff_summary.csv        number of differing DICU values per week
        file_manifest.csv, export_log.csv, dss_catalog.csv, dss_native_catalog.csv, dss_read_check.csv
    hydro.dss values are not combined (about 8 MB per week); upload dss_values/<week>_hydro.dss.csv
    files separately as needed.

Value window for DSS:
    Hourly and sub-hourly series (1HOUR, 15MIN, etc.) are windowed by default to
    (FORE_START_DATE - days_before) through END_DATE + 1 day, using that week's
    configuration_forecast.inp. hydro.dss holds hourly history back many years, so full exports
    for every week are very large. Daily, monthly, yearly, and irregular series are always exported
    in full. Use --full to export every series in full. If no config file is found in a week folder,
    all series in that week are exported in full.

Irregular series (IR-DAY, IR-MONTH, IR-YEAR, IR-DECADE):
    Read with an explicit window (01JAN1900 to 01JAN2101) so every stored block is returned.
    Without a window, pyhecdss may return only the first block of a series (this caused the
    GATES.dss barrier and Suisun Marsh series to appear to end in 2019).

Duplicate DSS files:
    Values are exported for every week, including byte-identical files, so each week can be
    compared directly. Use --skip-duplicate-dss to export catalog rows only for duplicates.

Timestamps:
    For PER-AVER / PER-CUM data, pyhecdss returns periods; these are written as the period START and
    flagged in dss_catalog.csv 'time_convention'. HEC-DSSVue displays these at period END.
"""
import argparse
import hashlib
import os
import re
import shutil
from collections import defaultdict
from datetime import datetime, timedelta

import pandas as pd
import pyhecdss

# Paths are relative to this script's location:
#   <repo>\input_files\export_week_folders_to_csv.py   (this script)
#   <repo>\DSM2\Model\DataExternal                    (week folders)
SCRIPT_DIR = os.path.dirname(os.path.abspath(__file__))
REPO_DIR = os.path.dirname(SCRIPT_DIR)
DSM2_DIR = os.path.join(REPO_DIR, "DSM2")
DEFAULT_ROOT = os.path.join(DSM2_DIR, "Model", "DataExternal")
# Outputs are written to the folder containing this script
DEFAULT_OUT = SCRIPT_DIR
# configuration_forecast.inp copies and DICU.dss value CSVs are written here, flat, with week prefix
DEFAULT_FLAT_DIR = os.path.join(REPO_DIR, "input_files")
FLAT_DSS_NAMES = {"dicu.dss"}

TEXT_EXT = {".csv", ".txt", ".inp"}
EXCEL_EXT = {".xlsx", ".xlsm", ".xls"}
CONFIG_NAME = "configuration_forecast.inp"
WINDOWED_E = re.compile(r"^(\d+)(MIN|HOUR)$", re.IGNORECASE)
# Explicit window for irregular series (date-only strings; pyhecdss does not accept "2400")
IRR_START, IRR_END = "01JAN1900", "01JAN2101"

# Per-week value CSVs written this run, keyed by lower-case DSS file name (top-level files only)
VALUE_FILES = defaultdict(list)
CONFIG_FILES = []


def md5(path, block=1 << 20):
    h = hashlib.md5()
    with open(path, "rb") as f:
        for chunk in iter(lambda: f.read(block), b""):
            h.update(chunk)
    return h.hexdigest()


def parse_config_dates(path):
    vals = {}
    with open(path, "r", errors="replace") as f:
        for line in f:
            parts = line.split()
            if len(parts) >= 2 and parts[0] in ("FORE_START_DATE", "END_DATE"):
                try:
                    vals[parts[0]] = datetime.strptime(parts[1], "%d%b%Y")
                except ValueError:
                    pass
    return vals


def normalize_f(fpart):
    """Remove the weekly run label so forecast series line up across weeks."""
    return re.sub(r"DSM2-\d{8}-\d+[A-Z]*", "DSM2-<week>", fpart)


def safe_name(s):
    return re.sub(r'[<>:"/\\|?*]', "_", s)


def read_series(dssfile, path, epart):
    if epart.upper().startswith("IR-"):
        df, units, ptype = dssfile.read_its(path, IRR_START, IRR_END)
    else:
        df, units, ptype = dssfile.read_rts(path)
    s = df.iloc[:, 0]
    convention = "instant"
    if isinstance(s.index, pd.PeriodIndex):
        s.index = s.index.to_timestamp(how="start")
        convention = "period_start"
    return s, units, ptype, convention


def flat_name(wk, rel):
    """<week>_<relative path>, with subfolder separators replaced by '__'."""
    return f"{wk}_" + rel.replace(os.sep, "__").replace("/", "__")


def block_dates(dpart):
    """Parse a catalog D part ('01JAN1990' or '01JAN1990 - 01JAN2020') into (first, last) dates."""
    dates = []
    for f in re.findall(r"\d{2}[A-Za-z]{3}\d{4}", str(dpart)):
        try:
            dates.append(datetime.strptime(f.upper(), "%d%b%Y"))
        except ValueError:
            pass
    return (min(dates), max(dates)) if dates else (None, None)


def export_dss(p, rel, wk, out_root, window, catalog_rows, log_rows, flat_dir,
               native_rows, check_rows):
    try:
        d = pyhecdss.DSSFile(p)
    except Exception as ex:
        log_rows.append(dict(week=wk, rel_path=rel, status="error", message=f"open failed: {ex}"))
        return 0
    # Week ID prefixed to the file name; subfolder separators (e.g. archive) replaced with "__".
    # DICU.dss values go to flat_dir; all other DSS values go to dss_values.
    if os.path.basename(rel).lower() in FLAT_DSS_NAMES:
        out_csv = os.path.join(flat_dir, flat_name(wk, rel) + ".csv")
    else:
        out_csv = os.path.join(out_root, "dss_values", flat_name(wk, rel) + ".csv")
    os.makedirs(os.path.dirname(out_csv), exist_ok=True)
    header_written = False
    n = 0
    try:
        cat = d.read_catalog()
        nc = cat.copy()
        nc.insert(0, "rel_path", rel)
        nc.insert(0, "week", wk)
        native_rows.append(nc)
        cols = [c for c in ["A", "B", "C", "E", "F"] if c in cat.columns]
        for path in d.get_pathnames(cat):
            parts = path.split("/")
            A, B, C, E, F = parts[1], parts[2], parts[3], parts[5], parts[6]
            try:
                s, units, ptype, conv = read_series(d, path, E)
            except Exception as ex:
                log_rows.append(dict(week=wk, rel_path=rel, status="error", message=f"{path}: {ex}"))
                continue
            valid = s.dropna()
            # read-completeness check against the native catalog
            m = pd.Series(True, index=cat.index)
            for c, v in zip(["A", "B", "C", "E", "F"], [A, B, C, E, F]):
                if c in cols:
                    m &= cat[c].astype(str) == v
            firsts, lasts = [], []
            for dp in (cat.loc[m, "D"] if "D" in cat.columns else []):
                f0, f1 = block_dates(dp)
                if f0 is not None:
                    firsts.append(f0)
                    lasts.append(f1)
            last_block = max(lasts) if lasts else None
            last_val = valid.index.max() if len(valid) else None
            check_rows.append(dict(
                week=wk, rel_path=rel, path=path, n_catalog_rows=int(m.sum()),
                first_block=min(firsts) if firsts else None, last_block=last_block,
                first_value=valid.index.min() if len(valid) else None, last_value=last_val,
                values_end_before_last_block=bool(last_block is not None and last_val is not None
                                                  and pd.Timestamp(last_val) < pd.Timestamp(last_block))))
            catalog_rows.append(dict(
                week=wk, rel_path=rel, path=path, A=A, B=B, C=C, E=E, F=F, F_norm=normalize_f(F),
                units=units, type=ptype, time_convention=conv,
                record_start=s.index.min(), record_end=s.index.max(),
                n_total=len(s), n_missing=int(s.isna().sum()),
                first_valid=valid.index.min() if len(valid) else None,
                last_valid=valid.index.max() if len(valid) else None,
                min=valid.min() if len(valid) else None,
                max=valid.max() if len(valid) else None))
            n += 1
            if window is None:
                continue  # duplicate file with --skip-duplicate-dss: catalog only
            sw = s
            if window != "full" and WINDOWED_E.match(E):
                sw = s[(s.index >= window[0]) & (s.index <= window[1])]
            if sw.empty:
                continue
            pd.DataFrame({"week": wk, "rel_path": rel, "A": A, "B": B, "C": C, "E": E, "F": F,
                          "F_norm": normalize_f(F), "datetime": sw.index, "value": sw.values}
                         ).to_csv(out_csv, mode="a" if header_written else "w",
                                  header=not header_written, index=False)
            header_written = True
    finally:
        d.close()
    if header_written and os.sep not in rel and "/" not in rel:
        VALUE_FILES[rel.lower()].append((wk, out_csv))
    return n


def parse_config_all(path):
    """Every 'NAME VALUE' entry in a configuration file (comments and section keywords skipped)."""
    rows = []
    with open(path, "r", errors="replace") as f:
        for line in f:
            body = line.split("#", 1)[0].strip()
            parts = body.split()
            if len(parts) >= 2:
                rows.append((parts[0], " ".join(parts[1:])))
    return rows


def build_upload_set(out_dir, summary_files):
    up = os.path.join(out_dir, "upload")
    os.makedirs(up, exist_ok=True)

    # forecast and GATES: concatenate all weeks
    for key, name in [("forecast.dss", "all_weeks_forecast.dss.csv"),
                      ("gates.dss", "all_weeks_GATES.dss.csv")]:
        files = sorted(VALUE_FILES.get(key, []))
        if files:
            dest = os.path.join(up, name)
            for i, (_, f) in enumerate(files):
                pd.read_csv(f, dtype={"B": str}).to_csv(dest, mode="w" if i == 0 else "a",
                                                        header=(i == 0), index=False)
            print(f"   upload/{name}: {len(files)} weeks")

    # configuration files: one long table
    if CONFIG_FILES:
        rows = []
        for wk, f in sorted(CONFIG_FILES):
            rows += [(wk, k, v) for k, v in parse_config_all(f)]
        pd.DataFrame(rows, columns=["week", "name", "value"]).to_csv(
            os.path.join(up, "all_weeks_config.csv"), index=False)
        print(f"   upload/all_weeks_config.csv: {len(CONFIG_FILES)} weeks")

    # DICU: latest week in full, plus only the values that differ from it for every other week
    files = sorted(VALUE_FILES.get("dicu.dss", []))
    if files:
        keys = ["A", "B", "C", "E", "F", "datetime"]
        base_wk, base_f = files[-1]
        base = pd.read_csv(base_f, dtype={"B": str})
        base.to_csv(os.path.join(up, f"dicu_base_{base_wk}.csv"), index=False)
        b = base[keys + ["value"]].rename(columns={"value": "base_value"})
        diff_path = os.path.join(up, "dicu_diffs_all_weeks.csv")
        summary, first = [], True
        for wk, f in files:
            if wk == base_wk:
                summary.append(dict(week=wk, n_values=len(base), n_differ_from_base=0, is_base=True))
                continue
            cur = pd.read_csv(f, dtype={"B": str})[keys + ["value"]]
            m = cur.merge(b, on=keys, how="outer", indicator=True)
            dif = m[(m["_merge"] != "both") | ((m["value"] - m["base_value"]).abs() > 1e-6)].copy()
            dif.insert(0, "week", wk)
            dif = dif.rename(columns={"_merge": "present_in"})
            dif["present_in"] = dif["present_in"].astype(str).replace(
                {"left_only": "week_only", "right_only": "base_only"})
            if len(dif):
                dif.to_csv(diff_path, mode="w" if first else "a", header=first, index=False)
                first = False
            summary.append(dict(week=wk, n_values=len(cur), n_differ_from_base=len(dif), is_base=False))
        if first:
            pd.DataFrame(columns=["week"] + keys + ["value", "base_value", "present_in"]).to_csv(
                diff_path, index=False)
        pd.DataFrame(summary).to_csv(os.path.join(up, "dicu_diff_summary.csv"), index=False)
        print(f"   upload/dicu_base_{base_wk}.csv + dicu_diffs_all_weeks.csv: {len(files)} weeks")

    for f in summary_files:
        if os.path.isfile(f):
            shutil.copy2(f, os.path.join(up, os.path.basename(f)))
    print(f"   Upload set written to {up}")


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--root", default=DEFAULT_ROOT)
    ap.add_argument("--out", default=DEFAULT_OUT)
    ap.add_argument("--flat-dir", default=DEFAULT_FLAT_DIR,
                    help="Folder for <week>_configuration_forecast.inp and <week>_DICU.dss.csv")
    ap.add_argument("--weeks", nargs="*")
    ap.add_argument("--days-before", type=int, default=120)
    ap.add_argument("--full", action="store_true", help="Export all DSS values with no window")
    ap.add_argument("--skip-excel", action="store_true", help="Do not convert Excel workbooks")
    ap.add_argument("--skip-duplicate-dss", action="store_true",
                    help="For byte-identical DSS files, write catalog rows only (no values)")
    ap.add_argument("--no-upload-set", action="store_true", help="Do not build the upload/ folder")
    args = ap.parse_args()

    if not os.path.isdir(args.root):
        raise SystemExit(f"DataExternal folder not found: {args.root}")
    os.makedirs(args.out, exist_ok=True)
    os.makedirs(args.flat_dir, exist_ok=True)
    weeks = sorted(d for d in os.listdir(args.root)
                   if re.fullmatch(r"\d{8}", d) and os.path.isdir(os.path.join(args.root, d)))
    if args.weeks:
        weeks = [w for w in weeks if w in set(args.weeks)]
    print(f"Processing {len(weeks)} week folders from {args.root}")

    manifest, catalog_rows, log_rows, native_rows, check_rows = [], [], [], [], []
    dss_seen = {}  # md5 -> "week/rel_path" first exported

    for wk in weeks:
        wdir = os.path.join(args.root, wk)
        print(f"\n== {wk}")

        # DSS value window from the top-level config file, if present
        window = "full"
        cfg = os.path.join(wdir, CONFIG_NAME)
        if not args.full:
            if os.path.isfile(cfg):
                v = parse_config_dates(cfg)
                if "FORE_START_DATE" in v and "END_DATE" in v:
                    window = (v["FORE_START_DATE"] - timedelta(days=args.days_before),
                              v["END_DATE"] + timedelta(days=1))
                else:
                    log_rows.append(dict(week=wk, rel_path=CONFIG_NAME, status="warning",
                                         message="dates not parsed; DSS exported in full"))
            else:
                log_rows.append(dict(week=wk, rel_path=CONFIG_NAME, status="warning",
                                     message="no top-level config file; DSS exported in full"))

        for dirpath, _, files in os.walk(wdir):
            for fn in sorted(files):
                p = os.path.join(dirpath, fn)
                rel = os.path.relpath(p, wdir)
                ext = os.path.splitext(fn)[1].lower()
                h = md5(p)
                row = dict(week=wk, rel_path=rel, extension=ext, size_bytes=os.path.getsize(p), md5=h,
                           modified=datetime.fromtimestamp(os.path.getmtime(p)).isoformat(),
                           handling="manifest_only", identical_to="")
                try:
                    if ext == ".dss":
                        if h in dss_seen:
                            row["identical_to"] = dss_seen[h]
                        if h in dss_seen and args.skip_duplicate_dss:
                            log_rows.append(dict(week=wk, rel_path=rel, status="values_skipped",
                                                 message=f"identical to {dss_seen[h]}; catalog written"))
                            n = export_dss(p, rel, wk, args.out, None, catalog_rows, log_rows,
                                           args.flat_dir, native_rows, check_rows)
                            row["handling"] = f"dss_catalog_only ({n} series)"
                        else:
                            n = export_dss(p, rel, wk, args.out, window, catalog_rows, log_rows,
                                           args.flat_dir, native_rows, check_rows)
                            dss_seen.setdefault(h, f"{wk}/{rel}")
                            row["handling"] = f"dss_exported ({n} series)"
                        print(f"   {rel}: {row['handling']}")
                    elif fn.lower() == CONFIG_NAME:
                        dest = os.path.join(args.flat_dir, flat_name(wk, rel))
                        shutil.copy2(p, dest)
                        if os.sep not in rel and "/" not in rel:
                            CONFIG_FILES.append((wk, dest))
                        row["handling"] = "copied_flat"
                    elif ext in TEXT_EXT:
                        dest = os.path.join(args.out, "files", wk, rel)
                        os.makedirs(os.path.dirname(dest), exist_ok=True)
                        shutil.copy2(p, dest)
                        row["handling"] = "copied"
                    elif ext in EXCEL_EXT and not args.skip_excel:
                        sheets = pd.read_excel(p, sheet_name=None, header=None)
                        base = os.path.join(args.out, "files", wk, rel)
                        os.makedirs(os.path.dirname(base), exist_ok=True)
                        for sh, df in sheets.items():
                            df.to_csv(f"{base}__{safe_name(sh)}.csv", index=False, header=False)
                        row["handling"] = f"excel_to_csv ({len(sheets)} sheets)"
                        print(f"   {rel}: {row['handling']}")
                except Exception as ex:
                    row["handling"] = "error"
                    log_rows.append(dict(week=wk, rel_path=rel, status="error", message=str(ex)))
                manifest.append(row)

    man = pd.DataFrame(manifest)
    if not man.empty:
        # how many distinct versions of each file name exist across weeks
        man["n_versions_across_weeks"] = man.groupby(man.rel_path.str.lower())["md5"].transform("nunique")
        man["n_weeks_present"] = man.groupby(man.rel_path.str.lower())["week"].transform("nunique")
    f_man = os.path.join(args.out, "file_manifest.csv")
    f_cat = os.path.join(args.out, "dss_catalog.csv")
    f_nat = os.path.join(args.out, "dss_native_catalog.csv")
    f_chk = os.path.join(args.out, "dss_read_check.csv")
    f_log = os.path.join(args.out, "export_log.csv")
    man.to_csv(f_man, index=False)
    pd.DataFrame(catalog_rows).to_csv(f_cat, index=False)
    if native_rows:
        pd.concat(native_rows, ignore_index=True).to_csv(f_nat, index=False)
    chk = pd.DataFrame(check_rows)
    chk.to_csv(f_chk, index=False)
    if not chk.empty:
        n_flag = int(chk.values_end_before_last_block.sum())
        print(f"\nRead check: {n_flag} series with values ending before their last catalog block "
              f"(see dss_read_check.csv)")
    pd.DataFrame(log_rows, columns=["week", "rel_path", "status", "message"]).to_csv(f_log, index=False)

    if not args.no_upload_set:
        print("\nBuilding upload set")
        build_upload_set(args.out, [f_man, f_cat, f_nat, f_chk, f_log])
    print(f"\nDone. Outputs written to {args.out}")


if __name__ == "__main__":
    main()
