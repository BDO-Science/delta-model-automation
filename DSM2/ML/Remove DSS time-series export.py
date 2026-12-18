"""One-time edit to DSM2_ML_compare.py: stop writing dss_export_timeseries.csv.
Place alongside DSM2_ML_compare.py and run once. All other outputs remain.
"""
from pathlib import Path
import ast
import shutil

path=Path(__file__).resolve().with_name('DSM2_ML_compare.py')
if not path.exists():
    raise SystemExit(f'File not found: {path}')
s=path.read_text(encoding='utf-8')
lines=s.splitlines(keepends=True)
selected=[i for i,line in enumerate(lines) if "to_csv(out/'dss_export_timeseries.csv'" in line]
if len(selected)!=1:
    raise SystemExit(f'Expected one timeseries export statement; found {len(selected)}. No changes made.')
i=selected[0]
# The known implementation writes the concatenated traces on a single line.
if 'pd.concat(traces' not in lines[i]:
    raise SystemExit('Unexpected export implementation; no changes made.')
lines.pop(i)
updated=''.join(lines)
ast.parse(updated)
backup=path.with_name('DSM2_ML_compare_before_timeseries_export_removal.py')
if not backup.exists():shutil.copy2(path,backup)
path.write_text(updated,encoding='utf-8')
print('Updated:',path)
print('Removed dss_export_timeseries.csv write; raw DSS reading and comparison remain unchanged.')
print('Previously generated CSV files are not deleted.')
