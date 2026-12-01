#!/usr/bin/env python3
"""Fetch only the pinned public inputs needed by build-ohdsi-catalogues.py.

Usage: python3 tools/fetch-ohdsi-upstream.py /path/to/empty-scratch-directory
       python3 tools/build-ohdsi-catalogues.py /path/to/empty-scratch-directory
No package installation, database access, or mutable branch references.
"""
import io
import json
from pathlib import Path
import sys
import tarfile
import urllib.request

root = Path(__file__).resolve().parents[1]
dest = Path(sys.argv[1])
dest.mkdir(parents=True, exist_ok=True)
pins = json.loads((root / "inst/catalogues/upstream.json").read_text())["sources"]
for package, pin in pins.items():
    (dest / (package + "-pin.json")).write_text(json.dumps(pin, indent=2) + "\n")
    if package in ("Hades", "EvidenceSynthesis"):
        continue  # provenance for native comparisons; no generated result model
    repository = pin["repository"].removeprefix("https://github.com/")
    url = f'https://codeload.github.com/{repository}/tar.gz/{pin["commit"]}'
    request = urllib.request.Request(url, headers={"User-Agent": "dsOMOP-catalogue-builder"})
    with urllib.request.urlopen(request, timeout=90) as response:
        archive = tarfile.open(fileobj=io.BytesIO(response.read()), mode="r:gz")
    folder = dest / ("Achilles-v1.7.2" if package == "Achilles" else package + "-schemas")
    for member in archive.getmembers():
        path = Path(*Path(member.name).parts[1:])
        name = path.as_posix()
        allowed = (name == "DESCRIPTION" or name == "R/CohortIncidence.R" or
            "DataModelSpecification.csv" in name or
            name == "inst/resultsDataModelSpecifications.csv" or
            (name.startswith("inst/csv/Prespec") and name.endswith(".csv")) or
            name == "inst/csv/achilles/achilles_analysis_details.csv" or
            (package == "Achilles" and name.startswith("inst/sql/sql_server/analyses/") and name.endswith(".sql")))
        if member.isfile() and allowed and not path.is_absolute() and ".." not in path.parts:
            target = folder / path
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_bytes(archive.extractfile(member).read())
    print(package, pin["release"], pin["commit"])
