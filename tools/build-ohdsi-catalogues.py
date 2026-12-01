#!/usr/bin/env python3
"""Rebuild pinned public OHDSI inventories; no patient SQL is executed.

Usage: python3 tools/build-ohdsi-catalogues.py /path/to/upstream
The directory contains Achilles-v1.7.2 and *-pin.json downloaded from the
official release API. The release commit, source path and SHA256 are retained.
"""
import csv
import hashlib
import json
from pathlib import Path
import sys

root = Path(__file__).resolve().parents[1]
source = Path(sys.argv[1])
dest = root / "inst" / "catalogues"
dest.mkdir(exist_ok=True)
pins = {p.name[:-9]: json.loads(p.read_text()) for p in sorted(source.glob("*-pin.json"))}
achilles = source / "Achilles-v1.7.2"
path = "inst/csv/achilles/achilles_analysis_details.csv"
rows = [{k.lower(): v for k, v in r.items()}
        for r in csv.DictReader((achilles / path).open())]
for row in rows:
    sqlpath = "inst/sql/sql_server/analyses/" + row["analysis_id"] + ".sql"
    sql = achilles / sqlpath
    row.update(source_path=sqlpath, sha256=hashlib.sha256(sql.read_bytes()).hexdigest()
               if sql.exists() else "", source_commit=pins["Achilles"]["commit"])
with (dest / "achilles.csv").open("w") as f:
    writer = csv.DictWriter(f, fieldnames=list(rows[0]))
    writer.writeheader()
    writer.writerows(rows)
(dest / "upstream.json").write_text(json.dumps({
    "schema_version": 1, "checked_on": "2026-12-01", "sources": pins,
    "achilles": {"definition_path": path, "analyses": len(rows),
                 "definition_sha256": hashlib.sha256((achilles/path).read_bytes()).hexdigest()},
    "scope": "Release inventories. New interoperability adapters are tracked separately."
}, indent=2) + "\n")
