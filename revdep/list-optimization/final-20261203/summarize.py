"""Summarize the frozen final-run SQLite database without modifying it."""
import csv
import json
import pathlib
import sqlite3
import re
import sys

if len(sys.argv) != 3:
    raise SystemExit('Usage: summarize.py REVDEP_DATABASE_DIRECTORY NEW_REPORT_DIRECTORY')
root = pathlib.Path(sys.argv[1])
out = pathlib.Path(sys.argv[2])
out.mkdir(parents=True, exist_ok=True)
db = sqlite3.connect('file:' + str(root / 'data.sqlite') + '?mode=ro', uri=True)
rows = list(db.execute('select package,version,which,status,result,summary from revdeps order by package,which'))
paired = {}
with (out / 'bulk-summary.csv').open('w', newline='') as f:
    w = csv.writer(f, lineterminator='\n')
    w.writerow(['package', 'version', 'units', 'status', 'errors', 'warnings', 'notes'])
    for package, version, which, status, result, summary in rows:
        counts = json.loads(summary)['object'] if summary else {}
        w.writerow([package, version, 'released' if which == 'old' else 'candidate', status,
                    *[counts.get(k, [''])[0] for k in ['errors', 'warnings', 'notes']]])
        paired.setdefault(package, {})[which] = json.loads(result)['object']
with (out / 'diagnostic-comparison.csv').open('w', newline='') as f:
    w = csv.writer(f, lineterminator='\n')
    w.writerow(['package', 'errors_identical', 'warnings_identical', 'notes_identical'])
    for package, versions in sorted(paired.items()):
        if set(versions) == {'old', 'new'}:
            w.writerow([package, *[versions['old'][k] == versions['new'][k] for k in ['errors', 'warnings', 'notes']]])
with (out / 'bulk-test-skips.csv').open('w', newline='') as f:
    w = csv.writer(f, lineterminator='\n')
    w.writerow(['package', 'units', 'log', 'reported_testthat_skips'])
    for path in sorted(root.glob('checks/*/*/*.Rcheck/tests/*.Rout*')):
        counts = re.findall(r'SKIP\s+(\d+)', path.read_text(errors='replace'))
        if counts and max(map(int, counts)):
            package, which = path.parts[-5:-3]
            w.writerow([package, 'released' if which == 'old' else 'candidate', path.name, max(map(int, counts))])
print('Paired packages:', sum(set(v) == {'old', 'new'} for v in paired.values()))
