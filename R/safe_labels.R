# Labels that every dsBase function carries on Opal (dsOMOP 2.10.9). Opal's
# DataSHIELD expression parser rejects spaces, accented letters and most
# punctuation inside strings, and dsBase's ds.table() splits its level list at
# commas. Published factor labels therefore keep ASCII letters, digits, ".",
# "_", "-" and "+" (measured on a real Opal): common Latin letters are
# transliterated with a fixed table (not iconv, whose result depends on each
# server's locale), any other run of characters becomes "_", a label left
# empty (another script) takes its fallback (an identity), and a collision gets
# the level's position as a suffix. The transformation is a pure function of
# the shared levels, so every site gets the same labels. The client keeps an
# identical copy of .safeLabels().
.SAFE_LABEL_FROM <- paste0(
  "\u00c0\u00c1\u00c2\u00c3\u00c4\u00c5\u00c7\u00c8\u00c9\u00ca\u00cb\u00cc\u00cd\u00ce\u00cf\u00d1",
  "\u00d2\u00d3\u00d4\u00d5\u00d6\u00d9\u00da\u00db\u00dc\u00dd\u00e0\u00e1\u00e2\u00e3\u00e4\u00e5",
  "\u00e7\u00e8\u00e9\u00ea\u00eb\u00ec\u00ed\u00ee\u00ef\u00f1\u00f2\u00f3\u00f4\u00f5\u00f6\u00f9",
  "\u00fa\u00fb\u00fc\u00fd\u00ff")
.SAFE_LABEL_TO <- "AAAAAACEEEEIIIINOOOOOUUUUYaaaaaaceeeeiiiinooooouuuuyy"
.SAFE_LABEL_PAIRS <- c("\u00df" = "ss", "\u00c6" = "AE", "\u00e6" = "ae", "\u0152" = "OE", "\u0153" = "oe",
                       "\u00d8" = "O", "\u00f8" = "o", "\u0110" = "D", "\u0111" = "d", "\u0141" = "L",
                       "\u0142" = "l", "\u00de" = "TH", "\u00fe" = "th", "\u00d0" = "D", "\u00f0" = "d")

.safeLabels <- function(x, fallback = NULL) {
  x <- enc2utf8(as.character(x))
  clean <- function(v) {
    v <- chartr(.SAFE_LABEL_FROM, .SAFE_LABEL_TO, v)
    for (from in names(.SAFE_LABEL_PAIRS)) v <- gsub(from, .SAFE_LABEL_PAIRS[[from]], v, fixed = TRUE)
    v <- gsub("[^A-Za-z0-9._+-]+", "_", v, perl = TRUE)
    gsub("^_+|_+$", "", v, perl = TRUE)
  }
  out <- clean(x)
  out[is.na(x)] <- NA_character_
  empty <- !is.na(out) & !nzchar(out)
  if (any(empty) && length(fallback) == length(x)) out[empty] <- clean(as.character(fallback[empty]))
  out[!is.na(out) & !nzchar(out)] <- "level"
  # A collision keeps the first label and numbers the others by position.
  repeat {
    clash <- !is.na(out) & duplicated(out)
    if (!any(clash)) break
    out[clash] <- paste0(out[clash], "_", which(clash))
  }
  out
}

# The shared resolution with safe labels and levels (after its validation, so
# declared user labels are checked as declared).
.conceptSafeShared <- function(shared) {
  levels <- as.character(unlist(shared$levels, use.names = FALSE))
  # A label in another script falls back to the first identity it holds.
  ids <- as.character(unlist(shared$ids %||% shared$keys, use.names = FALSE))
  labels <- unname(.categoryNullableStrings(shared$labels))
  first <- if (length(ids) == length(labels)) ids[match(levels, labels)] else NULL
  safe <- .safeLabels(levels, first)
  shared$safe_labels <- TRUE
  if (identical(safe, levels)) return(shared)
  map <- stats::setNames(safe, levels)
  relabel <- function(x) {
    values <- unname(.categoryNullableStrings(x))
    out <- unname(map[values])
    out[is.na(values)] <- NA_character_
    out
  }
  shared$labels <- relabel(shared$labels)
  shared$levels <- safe
  shared
}
