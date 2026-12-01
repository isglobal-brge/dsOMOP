# WHO growth reference data

Unmodified numeric LMS tables distributed by the World Health Organization in
its official `anthro` (WHO 2006) and `anthroplus` (WHO 2007) R repositories.
`SOURCES.json` pins each original file, upstream commit and SHA-256 checksum.
Retrieved 2026-12-01. The upstream packages license these files under GPL-3;
that licence is reproduced in `GPL-3.txt` and applies to these data files.
They are separately attributed third-party reference data; the dsOMOP code is
independently implemented. No WHO logo or endorsement is implied.

Official documentation:
- https://www.who.int/tools/child-growth-standards/software
- https://www.who.int/tools/growth-reference-data-for-5to19-years/application-tools
- https://github.com/WorldHealthOrganization/anthro
- https://github.com/WorldHealthOrganization/anthroplus

WHO 2006 age tables use days; weight-for-length/height use centimetres.
WHO 2007 age tables use months. Weight-for-age is defined only through age 10;
there is no WHO 2007 weight-for-height reference. Data include adjacent knots
needed by the reference interpolation. Out-of-domain inputs are never extrapolated.
