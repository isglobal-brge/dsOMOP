#!/usr/bin/env python3
"""Rebuild pinned public OHDSI inventories; no patient SQL is executed.

Usage: python3 tools/build-ohdsi-catalogues.py /path/to/upstream
The directory contains Achilles-v1.7.2 and *-pin.json downloaded from the
official release API. The release commit, source path and SHA256 are retained.
"""
import csv
import hashlib
import json
import re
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
with (dest / "achilles.csv").open("w", newline="") as f:
    writer = csv.DictWriter(f, fieldnames=list(rows[0]), lineterminator="\n")
    writer.writeheader()
    writer.writerows(rows)
(dest / "upstream.json").write_text(json.dumps({
    "schema_version": 1, "checked_on": "2026-12-01", "sources": pins,
    "achilles": {"definition_path": path, "analyses": len(rows),
                 "definition_sha256": hashlib.sha256((achilles/path).read_bytes()).hexdigest()},
    "scope": "Release inventories. New interoperability adapters are tracked separately."
}, indent=2) + "\n")

# HADES has no single analysis-ID registry: packages publish result models,
# and FeatureExtraction publishes four distinct covariate-ID namespaces.
models = []
for folder in sorted(source.glob("*-schemas")):
    package = folder.name[:-8]
    for path in sorted(folder.rglob("*DataModelSpecification.csv")):
        tables = {}
        for column in csv.DictReader(path.open(encoding="utf-8-sig")):
            tables.setdefault(column["table_name"], []).append(column)
        for table, columns in tables.items():
            models.append(dict(package=package, table=table, columns=columns,
                source_path=str(path.relative_to(folder)),
                source_sha256=hashlib.sha256(path.read_bytes()).hexdigest(),
                **pins[package]))
    # TreatmentPatterns publishes a semicolon-delimited camelCase model.
    for path in folder.glob("inst/resultsDataModelSpecifications.csv"):
        tables = {}
        for column in csv.DictReader(path.open(encoding="utf-8-sig"), delimiter=";"):
            column = {re.sub(r"(?<!^)(?=[A-Z])", "_", k).lower(): v
                      for k, v in column.items()}
            tables.setdefault(column["table_name"], []).append(column)
        for table, columns in tables.items():
            models.append(dict(package=package, table=table, columns=columns,
                source_path=str(path.relative_to(folder)),
                source_sha256=hashlib.sha256(path.read_bytes()).hexdigest(), **pins[package]))
    # CohortIncidence specifies its six returned data frames in roxygen tables,
    # rather than a DataModelSpecification.csv. Preserve that exact definition
    # (including upstream spelling) without inventing a physical adapter.
    path = folder / "R/CohortIncidence.R"
    if path.exists():
        current = None
        tables = {}
        for line in path.read_text().splitlines():
            m = re.match(r"#' (incidence_summary|target_def|outcome_def|tar_def|age_group_def|subgroup_def):", line)
            if m:
                current = m[1]
                tables[current] = []
            m = re.match(r"#' \|([A-Z_]+)\|([^|]*)", line)
            if m and current:
                tables[current].append(dict(column_name=m[1].lower(), description=m[2].strip()))
        for table, columns in tables.items():
            models.append(dict(package=package, table=table, columns=columns,
                source_path=str(path.relative_to(folder)),
                source_sha256=hashlib.sha256(path.read_bytes()).hexdigest(), **pins[package]))
(dest / "hades-result-models.json").write_text(json.dumps(models, indent=2) + "\n")
analyses = []
folder = source / "FeatureExtraction-schemas"
for path in sorted(folder.glob("inst/csv/Prespec*.csv")):
    for row in csv.DictReader(path.open(encoding="utf-8-sig")):
        analyses.append(dict(namespace=path.stem, definition=row,
            source_path=str(path.relative_to(folder)),
            source_sha256=hashlib.sha256(path.read_bytes()).hexdigest(),
            **pins["FeatureExtraction"]))
(dest / "feature-extraction.json").write_text(json.dumps(analyses, indent=2) + "\n")
