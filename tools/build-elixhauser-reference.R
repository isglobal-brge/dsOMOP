# Independent transcription of clinical coding/weight facts, MIT (dsOMOP).
# Quan et al. 2005, Table 2, ICD-10 column, pp. 1134-1135:
# https://doi.org/10.1097/01.mlr.0000182534.19832.83
# van Walraven et al. 2009, comorbidity point table:
# https://doi.org/10.1097/MLR.0b013e31819432e5
# See inst/clinical/README.md for the consulted copies and conventions.
# Run from the dsOMOP package root. No package data or external code is read.

# Each row records a category, its points, and the published ICD-10 ranges.
# The two Quan hypertension categories share van Walraven's zero weight.
rows <- c(
  "chf;7;I09.9 I11.0 I13.0 I13.2 I25.5 I42.0 I42.5-I42.9 I43 I50 P29.0",
  "carit;5;I44.1-I44.3 I45.6 I45.9 I47-I49 R00.0 R00.1 R00.8 T82.1 Z45.0 Z95.0",
  "valv;-1;A52.0 I05-I08 I09.1 I09.8 I34-I39 Q23.0-Q23.3 Z95.2-Z95.4",
  "pcd;4;I26 I27 I28.0 I28.8 I28.9",
  "pvd;2;I70 I71 I73.1 I73.8 I73.9 I77.1 I79.0 I79.2 K55.1 K55.8 K55.9 Z95.8 Z95.9",
  "hypunc;0;I10",
  "hypc;0;I11-I13 I15",
  "para;7;G04.1 G11.4 G80.1 G80.2 G81 G82 G83.0-G83.4 G83.9",
  "ond;6;G10-G13 G20-G22 G25.4 G25.5 G31.2 G31.8 G31.9 G32 G35-G37 G40 G41 G93.1 G93.4 R47.0 R56",
  "cpd;3;I27.8 I27.9 J40-J47 J60-J67 J68.4 J70.1 J70.3",
  "diabunc;0;E10.0 E10.1 E10.9 E11.0 E11.1 E11.9 E12.0 E12.1 E12.9 E13.0 E13.1 E13.9 E14.0 E14.1 E14.9",
  "diabc;0;E10.2-E10.8 E11.2-E11.8 E12.2-E12.8 E13.2-E13.8 E14.2-E14.8",
  "hypothy;0;E00-E03 E89.0",
  "rf;5;I12.0 I13.1 N18 N19 N25.0 Z49.0-Z49.2 Z94.0 Z99.2",
  "ld;11;B18 I85 I86.4 I98.2 K70 K71.1 K71.3-K71.5 K71.7 K72-K74 K76.0 K76.2-K76.9 Z94.4",
  "pud;0;K25.7 K25.9 K26.7 K26.9 K27.7 K27.9 K28.7 K28.9",
  "aids;0;B20-B22 B24",
  "lymph;9;C81-C85 C88 C96 C90.0 C90.2",
  "metacanc;12;C77-C80",
  "solidtum;4;C00-C26 C30-C34 C37-C41 C43 C45-C58 C60-C76 C97",
  "rheumd;0;L94.0 L94.1 L94.3 M05 M06 M08 M12.0 M12.3 M30 M31.0-M31.3 M32-M35 M45 M46.1 M46.8 M46.9",
  "coag;3;D65-D68 D69.1 D69.3-D69.6",
  "obes;-4;E66",
  "wloss;6;E40-E46 R63.4 R64",
  "fed;5;E22.2 E86 E87",
  "blane;-2;D50.0",
  "dane;-2;D50.8 D50.9 D51-D53",
  "alcohol;0;F10 E52 G62.1 I42.6 K29.2 K70.0 K70.3 K70.9 T51 Z50.2 Z71.4 Z72.1",
  "drug;-7;F11-F16 F18 F19 Z71.5 Z72.2",
  "psycho;0;F20 F22-F25 F28 F29 F30.2 F31.2 F31.5",
  "depre;-3;F20.4 F31.3-F31.5 F32 F33 F34.1 F41.2 F43.2"
)

expand_range <- function(code) {
  endpoints <- strsplit(gsub(".", "", code, fixed = TRUE), "-", fixed = TRUE)[[1L]]
  if(length(endpoints) == 1L) return(endpoints)
  stopifnot(length(endpoints) == 2L, nchar(endpoints[1L]) == nchar(endpoints[2L]),
            substr(endpoints[1L], 1L, 1L) == substr(endpoints[2L], 1L, 1L))
  paste0(substr(endpoints[1L], 1L, 1L),
         formatC(seq.int(as.integer(substring(endpoints[1L], 2L)),
                         as.integer(substring(endpoints[2L], 2L))),
                 width = nchar(endpoints[1L]) - 1L, flag = "0", format = "d"))
}
parts <- strsplit(rows, ";", fixed = TRUE)
table <- data.frame(
  category = vapply(parts, `[`, "", 1L),
  weight = as.integer(vapply(parts, `[`, "", 2L)),
  icd10_prefixes = vapply(parts, function(row) {
    codes <- unlist(lapply(strsplit(row[3L], " ", fixed = TRUE)[[1L]], expand_range))
    paste(sort(unique(codes)), collapse = "|")
  }, ""),
  exclude_if = ""
)
# dsOMOP condition-history hierarchy; this is not inpatient DRG/POA logic.
table$exclude_if[match(c("hypunc", "diabunc", "solidtum"), table$category)] <-
  c("hypc", "diabc", "metacanc")
utils::write.table(table, "inst/clinical/elixhauser.csv", sep = ",",
                   quote = FALSE, row.names = FALSE, na = "", eol = "\n")
