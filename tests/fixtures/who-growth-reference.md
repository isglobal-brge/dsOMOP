# Frozen WHO known answers

`who-growth-reference.csv` was produced on 2026-12-01 by the official
WorldHealthOrganization/anthro `anthro_zscores` function at commit
b776d8a12b1c97369c748b561159fd2ec4f4db58 and
WorldHealthOrganization/anthroplus `anthroplus_zscores` at commit
7cfcdb39026e9a55de55732bc3cf14c82261bcf7. Their original R source was loaded
locally with its `sysdata.rda`; no dsOMOP function generated the answers.

For WHO 2006 call `anthro_zscores(sex, age, is_age_in_month=FALSE, weight,
lenhei=height, measure=substr(measure,1,1), oedema="n")`; extract
zlen/zwei/zwfl/zbmi and flen/fwei/fwfl/fbmi. For WHO 2007 convert recorded
recumbent length to standing height by subtracting 0.7 cm, then call
`anthroplus_zscores(sex, age_in_months=age, height_in_cm=height,
weight_in_kg=weight, oedema="n")`; extract zhfa/zwfa/zbfa and fhfa/fwfa/fbfa.

Inputs exercise both sexes, daily and fractional monthly references,
length/height conversion, length interpolation, the 731-day boundary,
5/10/19-year boundaries, missing out-of-range results, tails beyond +/-3 SD,
and implausibility flags. These synthetic input/output observations are test
results, not copies of WHO reference tables or implementation code. dsOMOP now
calls the exported functions from the imported CRAN packages `anthro` and
`anthroplus`; the frozen expected values remain unchanged.
