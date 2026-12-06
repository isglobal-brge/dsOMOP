"""Refresh checksums of reviewed package assets; preserve upstream provenance."""
from pathlib import Path
import csv
import hashlib

root = Path(__file__).resolve().parents[1] / 'inst'
manifest = root / 'REFERENCE_DATA_LICENSES.csv'
with manifest.open(newline='') as stream:
    reviewed = {row['path']: row for row in csv.DictReader(stream)}
rows = []
for path in sorted(root.rglob('*')):
    if not path.is_file():
        continue
    relative = str(path.relative_to(root))
    row = reviewed.get(relative)
    if row is None:
        if relative not in {'disclosure-inventory.csv', 'queries/summary_registry.json',
                            'doc/ohdsi-summaries.md', 'doc/administration.md'}:
            raise ValueError(f'Asset needs explicit provenance review: {relative}')
        row = dict(path=relative, license='MIT', provenance='project', sha256='')
    row['sha256'] = '' if path == manifest else hashlib.sha256(path.read_bytes()).hexdigest()
    rows.append(row)
with manifest.open('w', newline='') as stream:
    writer = csv.DictWriter(stream, fieldnames=['path', 'license', 'provenance', 'sha256'], lineterminator='\n')
    writer.writeheader()
    writer.writerows(rows)
