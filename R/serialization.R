# Shared exact serialization and identifier helpers. No release state.
.isPlanV2 <- function(ir) {
  is.list(ir) && (identical(ir$version, 2L) || identical(ir$version, 2))
}

.dsomopCanonicalValue <- function(value) {
  if (is.null(value)) return(NULL)
  if (inherits(value, "Date")) {
    if (anyNA(value)) {
      stop("A canonical value cannot contain missing dates.", call. = FALSE)
    }
    return(format(value, "%Y-%m-%d"))
  }
  if (is.object(value)) {
    stop("A canonical value contains an unsupported value type.",
         call. = FALSE)
  }
  if (is.list(value)) {
    fields <- names(value)
    if (!is.null(fields)) {
      if (anyNA(fields) || any(!nzchar(fields)) || anyDuplicated(fields)) {
        stop("A canonical value contains invalid object fields.",
             call. = FALSE)
      }
      value <- value[order(fields, method = "radix")]
    }
    return(lapply(value, .dsomopCanonicalValue))
  }
  if (!typeof(value) %in% c("logical", "integer", "double", "character")) {
    stop("A canonical value contains an unsupported value type.",
         call. = FALSE)
  }
  if (!is.null(names(value))) {
    stop("Canonical value vectors must be unnamed.", call. = FALSE)
  }
  if (anyNA(value) || (is.numeric(value) && any(!is.finite(value)))) {
    stop("A canonical value contains a missing or non-finite value.",
         call. = FALSE)
  }
  if (is.character(value)) return(enc2utf8(unname(value)))
  if (is.numeric(value)) {
    value <- unname(as.numeric(value))
    value[value == 0] <- 0
    return(value)
  }
  unname(value)
}

.dsomopCanonicalJson <- function(value) {
  value <- .dsomopCanonicalValue(value)
  as.character(jsonlite::toJSON(
    value, auto_unbox = TRUE, null = "null", na = "null", digits = 17,
    POSIXt = "ISO8601", UTC = TRUE, pretty = FALSE
  ))
}

.omopPersonIdText <- function(ids) {
  if (inherits(ids, "integer64")) return(as.character(ids))
  if (is.numeric(ids)) {
    if (any(!is.finite(ids[!is.na(ids)])) ||
        any(ids[!is.na(ids)] != floor(ids[!is.na(ids)]))) {
      stop("Person identifiers must be integers.", call. = FALSE)
    }
    out <- sprintf("%.0f", ids)
    out[is.na(ids)] <- NA_character_
    return(out)
  }
  out <- enc2utf8(trimws(as.character(ids)))
  out[is.na(ids)] <- NA_character_
  out
}

.dsomopFrame <- function(...) {
  encode <- function(v) {
    if (is.null(v)) return("N;")
    if (is.list(v)) {
      inner <- vapply(v, encode, character(1L))
      keys <- names(v)
      if (!is.null(keys)) {
        inner <- paste0(vapply(as.list(keys), encode, character(1L)), inner)
        return(paste0("D", length(v), "{", paste(inner, collapse = ""), "}"))
      }
      return(paste0("L", length(v), "{", paste(inner, collapse = ""), "}"))
    }
    if (is.factor(v)) v <- as.character(v)
    if (inherits(v, "integer64")) v <- as.character(v)
    if (is.character(v)) {
      v <- enc2utf8(v)
      el <- ifelse(is.na(v), "a;",
                   paste0("s", nchar(v, type = "bytes"), ":", v))
      return(paste0("C", length(v), "{", paste(el, collapse = ""), "}"))
    }
    if (is.logical(v)) {
      el <- ifelse(is.na(v), "a;", ifelse(v, "t;", "f;"))
      return(paste0("B", length(v), "{", paste(el, collapse = ""), "}"))
    }
    if (is.numeric(v)) {
      txt <- sprintf("%.17g", v)
      el <- ifelse(is.na(v), "a;",
                   paste0("n", nchar(txt, type = "bytes"), ":", txt))
      return(paste0("R", length(v), "{", paste(el, collapse = ""), "}"))
    }
    stop("An identity element has an unsupported type.", call. = FALSE)
  }
  paste(vapply(list(...), encode, character(1L)), collapse = "")
}

.omopReleaseFetch <- function(handle, sql) {
  raw <- .executeQuery(handle, .sql_translate(sql, handle$target_dialect))
  if (!is.data.frame(raw)) raw <- data.frame()
  names(raw) <- tolower(names(raw))
  raw
}
