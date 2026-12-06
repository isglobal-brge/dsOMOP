# Resolve raw projections against the checked source schemas. SQL bindings and
# positions matter; a field called "value", "id" or "n_persons" has no special
# meaning. This is deliberately separate from checking source storage: inputs
# used only in WHERE/HAVING/aggregates must still be checked before a read.
.sqliteReadTypes <- function(t, sources) {
  n <- nrow(t)
  if (!n) return(character())
  uncertified <- function() stop("Cannot certify SQLite source-column bindings for this read.", call. = FALSE)
  depth <- integer(n); closing <- integer(n); stack <- integer()
  for (i in seq_len(n)) {
    depth[i] <- length(stack)
    if (t$syntax[i] == "(") stack <- c(stack, i)
    if (t$syntax[i] == ")") {
      closing[tail(stack, 1L)] <- i
      stack <- head(stack, -1L)
      depth[i] <- length(stack)
    }
  }
  indexes <- function(lo, hi) if (lo <= hi) seq.int(lo, hi) else integer()
  incompatible <- function(construct, columns) stop(
    construct, " has incompatible SQLite category representations across sources",
    if (length(columns)) paste0(" (columns ", paste(sQuote(columns), collapse = ", "), ")") else "",
    "; ",
    "normalize the whole source columns to one lossless representation.", call. = FALSE)
  combine <- function(kinds, construct, columns) {
    kinds <- unique(kinds[nzchar(kinds) & kinds != "null"])
    # Proven int32 expressions can promote exactly in either numeric family.
    if (length(kinds) > 1L && "integer32" %in% kinds &&
        all(kinds %in% c("integer32", "integer64", "numeric")))
      kinds <- setdiff(kinds, "integer32")
    if (length(kinds) > 1L) incompatible(construct, columns)
    if (length(kinds)) kinds else ""
  }
  force_kind <- function(x) if (is.function(x)) x() else x
  relation_keys <- function(qualifier, relations) {
    keys <- names(relations)
    if (qualifier %in% keys) qualifier else keys[endsWith(keys, paste0(".", qualifier))]
  }
  lookup <- function(parts, relations) {
    column <- tail(parts, 1L)
    candidates <- if (length(parts) > 1L) {
      qualifier <- paste(head(parts, -1L), collapse = ".")
      relations[relation_keys(qualifier, relations)]
    } else {
      local <- relations[attr(relations, "local") %||% names(relations)]
      if (any(vapply(local, function(fields) column %in% names(fields), logical(1)))) local else relations
    }
    unlist(lapply(candidates, function(fields)
      vapply(fields[intersect(column, names(fields))], force_kind, "")), use.names = FALSE)
  }
  # Diagnostic identifiers only: never include literals, storage values, row
  # counts or scope predicate values. This is evaluated only on refusal
  # and never forces the lazy whole-column checks or issues another query.
  source_columns <- function(idx, relations) {
    fields <- unique(unlist(lapply(relations, names), use.names = FALSE))
    columns <- character(); at <- 1L
    while (at <= length(idx)) {
      i <- idx[at]
      if (t$id[i] && !(i < n && t$syntax[i + 1L] == "(") &&
          !(i > 1L && t$word[i - 1L] == "AS")) {
        parts <- tolower(t$value[i])
        while (at + 2L <= length(idx) && t$syntax[idx[at + 1L]] == "." && t$id[idx[at + 2L]]) {
          parts <- c(parts, tolower(t$value[idx[at + 2L]])); at <- at + 2L
        }
        if (tail(parts, 1L) %in% fields) columns <- c(columns, paste(parts, collapse = "."))
      }
      at <- at + 1L
    }
    unique(columns)
  }
  # Walk executable references, excluding strings, function names and output
  # aliases. This covers inputs to counts, predicates and grouping as well as
  # raw projections. Nested subqueries bind their own sources; correlated
  # references retain the enclosing bindings.
  references <- function(idx, relations, ctes, aliases = character()) {
    at <- 1L
    while (at <= length(idx)) {
      i <- idx[at]
      if (t$syntax[i] == "(" && i < n && t$word[i + 1L] %in% c("SELECT", "WITH")) {
        query(i + 1L, closing[i] - 1L, ctes, relations)
        at <- at + sum(idx >= i & idx <= closing[i]); next
      }
      if (t$id[i] && !(i < n && t$syntax[i + 1L] == "(") &&
          !t$word[i] %in% c("SELECT", "FROM", "JOIN", "LEFT", "RIGHT", "INNER", "OUTER",
            "FULL", "CROSS", "NATURAL", "ON", "USING", "WHERE", "GROUP", "ORDER", "BY",
            "HAVING", "LIMIT", "OFFSET", "AS", "AND", "OR", "NOT", "IS", "NULL",
            "CASE", "WHEN", "THEN", "ELSE", "END", "DISTINCT", "ALL", "ASC", "DESC")) {
        parts <- tolower(t$value[i])
        while (at + 2L <= length(idx) && t$syntax[idx[at + 1L]] == "." && t$id[idx[at + 2L]]) {
          parts <- c(parts, tolower(t$value[idx[at + 2L]])); at <- at + 2L
        }
        if (length(parts) != 1L || !parts %in% aliases) lookup(parts, relations)
      }
      at <- at + 1L
    }
    invisible(NULL)
  }
  # Resolve one raw expression. Fixed SQL constructors already have their own
  # type contract; aliases cannot turn a computed count into a raw field.
  expression <- function(idx, relations) {
    if (!length(idx)) return("")
    while (length(idx) > 2L && t$syntax[idx[1L]] == "(" &&
           closing[idx[1L]] == tail(idx, 1L)) idx <- idx[-c(1L, length(idx))]
    raw <- all(t$id[idx] | t$syntax[idx] == ".") && all(t$id[idx[seq(1L, length(idx), 2L)]])
    if (raw) {
      parts <- tolower(t$value[idx[t$id[idx]]])
      kinds <- lookup(parts, relations)
      if (length(kinds)) return(combine(kinds, "Column reference", source_columns(idx, relations)))
    }
    first <- idx[1L]
    if (length(idx) == 1L && t$word[first] == "NULL") return("null")
    if (length(idx) == 1L && startsWith(t$value[first], "'")) return("text")
    if (all(grepl("^[0-9.eE+-]+$", t$value[idx]))) {
      literal <- paste(t$value[idx], collapse = "")
      if (grepl("^[+-]?[0-9]+$", literal)) {
        if (abs(as.numeric(literal)) <= 2147483647) return("integer32")
        digits <- sub("^[+-]?0*", "", literal)
        bound <- if (startsWith(literal, "-")) "9223372036854775808" else "9223372036854775807"
        if (nchar(digits) < 19L || (nchar(digits) == 19L && digits <= bound)) return("integer64")
      }
      return("numeric")
    }
    if (t$word[first] == "COUNT") return("numeric")
    # Value-selecting expressions retain the whole-column decision as well.
    # Conditions and COALESCE fallbacks must not make driver typing depend on
    # which rows survived a scope. Incompatible branches are refused up front.
    if (t$word[first] == "CASE") {
      nesting <- 0L; begin <- NULL; kinds <- character()
      for (j in idx) {
        word <- t$word[j]
        if (word == "CASE") nesting <- nesting + 1L
        if (nesting == 1L && word %in% c("WHEN", "ELSE", "END") && !is.null(begin)) {
          kinds <- c(kinds, expression(indexes(begin, j - 1L), relations)); begin <- NULL
        }
        if (nesting == 1L && word %in% c("THEN", "ELSE")) begin <- j + 1L
        if (word == "END") nesting <- nesting - 1L
      }
      return(combine(kinds, "CASE", source_columns(idx, relations)))
    }
    if (t$word[first] %in% c("COALESCE", "IFNULL", "NULLIF", "IIF") && length(idx) > 3L) {
      commas <- idx[depth[idx] == depth[first] + 1L & t$syntax[idx] == ","]
      begins <- c(first + 2L, commas + 1L); ends <- c(commas - 1L, tail(idx, 1L) - 1L)
      args <- lapply(seq_along(begins), function(i) indexes(begins[i], ends[i]))
      if (t$word[first] == "NULLIF") args <- args[1L]
      if (t$word[first] == "IIF") args <- args[-1L]
      return(combine(vapply(args, expression, "", relations), t$word[first],
                     source_columns(idx, relations)))
    }
    if (t$word[first] %in% c("CAST", "MIN", "MAX")) {
      inside <- idx[depth[idx] == depth[first] + 1L]
      as <- inside[t$word[inside] == "AS"]
      # A typed NULL contributes no stored value to a UNION or CASE. Its cast
      # must not force a numeric column into the integer64 or text family.
      if (length(as) && identical(expression(indexes(first + 2L, as[1L] - 1L), relations), "null"))
        return("null")
      if (length(as) && t$word[as[1L] + 1L] %in% c("TEXT", "CHAR", "VARCHAR")) return("text")
      # SQLite INTEGER casts can span the full int64 domain, even when the
      # first chunk contains only small constants. Use exact text for all of
      # them rather than recognizing an identifier-shaped output alias.
      if (length(as) && grepl("INT", t$word[as[1L] + 1L], fixed = TRUE)) {
        value <- indexes(first + 2L, as[1L] - 1L)
        # SQLite calendar parts and differences between two Julian dates are
        # bounded int32 values. Keep their numeric contract (survival times
        # must never become lexicographically ordered strings).
        call_is <- function(ii, name) length(ii) > 2L && t$word[ii[1L]] == name &&
          t$syntax[ii[2L]] == "(" && closing[ii[2L]] == tail(ii, 1L)
        minus <- value[depth[value] == depth[first] + 1L & t$syntax[value] == "-"]
        if (length(minus) == 1L && call_is(value[value < minus], "JULIANDAY") &&
            call_is(value[value > minus], "JULIANDAY")) return("integer32")
        if (call_is(value, "STRFTIME") && t$value[value[3L]] %in%
            c("'%Y'", "'%m'", "'%d'", "'%j'", "'%H'", "'%M'", "'%S'", "'%w'", "'%W'")) return("integer32")
        kind <- expression(value, relations)
        if (kind == "integer32") return(kind)
        return("integer64")
      }
      if (length(as) && t$word[as[1L] + 1L] %in% c("REAL", "FLOAT", "DOUBLE")) return("numeric")
      if (!length(as) && length(idx) > 3L) return(expression(idx[-c(1L, 2L, length(idx))], relations))
    }
    ""
  }
  query <- function(lo, hi, ctes = list(), outer = list()) {
    idx <- indexes(lo, hi)
    if (!length(idx)) return(character())
    top <- idx[depth[idx] == depth[lo]]
    if (t$word[lo] == "WITH") {
      j <- lo + 1L
      if (t$word[j] == "RECURSIVE") j <- j + 1L
      repeat {
        name <- tolower(t$value[j]); j <- j + 1L; labels <- NULL
        if (t$syntax[j] == "(") {
          cols <- indexes(j + 1L, closing[j] - 1L)
          labels <- tolower(t$value[cols[t$id[cols]]]); j <- closing[j] + 1L
        }
        j <- j + 1L # AS
        if (t$word[j] == "NOT") j <- j + 1L
        if (t$word[j] == "MATERIALIZED") j <- j + 1L
        if (t$syntax[j] != "(" || !closing[j]) uncertified()
        fields <- query(j + 1L, closing[j] - 1L, ctes, outer)
        if (length(labels) == length(fields)) names(fields) <- labels
        ctes[[name]] <- fields
        j <- closing[j] + 1L
        if (j > hi || t$syntax[j] != ",") break
        j <- j + 1L
      }
      return(query(j, hi, ctes, outer))
    }
    sets <- top[t$word[top] %in% c("UNION", "EXCEPT", "INTERSECT")]
    if (length(sets)) {
      starts <- c(lo, sets + 1L); ends <- c(sets - 1L, hi)
      arms <- lapply(seq_along(starts), function(i) {
        start <- starts[i]
        if (t$word[start] %in% c("ALL", "DISTINCT")) start <- start + 1L
        query(start, ends[i], ctes, outer)
      })
      if (length(unique(lengths(arms))) != 1L) uncertified()
      out <- arms[[1L]]
      for (i in seq_along(out)) out[i] <- combine(vapply(arms, `[`, "", i),
        paste(unique(t$word[sets]), collapse = "/"), source_columns(idx, c(sources, ctes, outer)))
      return(out)
    }
    if (t$word[lo] != "SELECT") return(character())
    from <- top[t$word[top] == "FROM"]
    end <- if (length(from)) from[1L] - 1L else hi
    relations <- list()
    source_inputs <- integer()
    if (length(from)) {
      stops <- top[top > from[1L] & t$word[top] %in% c("WHERE", "GROUP", "HAVING", "ORDER", "LIMIT", "WINDOW")]
      source_end <- if (length(stops)) stops[1L] - 1L else hi
      source_inputs <- indexes(from[1L], source_end)
      markers <- top[top >= from[1L] & top <= source_end &
        (t$word[top] %in% c("FROM", "JOIN") | t$syntax[top] == ",")]
      for (marker in markers) {
        j <- marker + 1L
        if (t$syntax[j] == "(") {
          if (!t$word[j + 1L] %in% c("SELECT", "WITH")) uncertified()
          fields <- query(j + 1L, closing[j] - 1L, ctes, outer)
          j <- closing[j] + 1L; name <- paste0("@", marker)
        } else {
          parts <- tolower(t$value[j]); j <- j + 1L
          while (j + 1L <= hi && t$syntax[j] == ".") {
            parts <- c(parts, tolower(t$value[j + 1L])); j <- j + 2L
          }
          qualified <- paste(parts, collapse = ".")
          name <- qualified
          fields <- if (length(parts) == 1L && name %in% names(ctes)) ctes[[name]] else
            sources[[if (length(parts) == 1L) paste0(".", name) else qualified]]
        }
        if (is.null(fields)) uncertified()
        if (j <= hi && t$word[j] == "AS") j <- j + 1L
        if (j <= source_end && t$id[j] && !t$word[j] %in%
            c("ON", "USING", "JOIN", "LEFT", "RIGHT", "INNER", "OUTER", "CROSS", "FULL", "NATURAL", "INDEXED", "NOT"))
          { name <- tolower(t$value[j]); j <- j + 1L }
        relations[[name]] <- fields %||% character()
        source_inputs <- setdiff(source_inputs, indexes(marker, j - 1L))
      }
    }
    bindings <- c(relations, outer[setdiff(names(outer), names(relations))])
    attr(bindings, "local") <- names(relations)
    references(source_inputs, bindings, ctes)
    begin <- lo + 1L
    if (t$word[begin] %in% c("DISTINCT", "ALL")) begin <- begin + 1L
    commas <- top[top >= begin & top <= end & t$syntax[top] == ","]
    starts <- c(begin, commas + 1L); ends <- c(commas - 1L, end)
    out <- character()
    for (k in seq_along(starts)) {
      ii <- indexes(starts[k], ends[k])
      if (!length(ii)) next
      if (t$syntax[tail(ii, 1L)] == "*") {
        qualifier <- paste(tolower(t$value[ii[t$id[ii]]]), collapse = ".")
        selected <- if (length(ii) == 1L) relations else relations[relation_keys(qualifier, relations)]
        fields <- unlist(lapply(selected, function(fields) vapply(fields, force_kind, "")), use.names = FALSE)
        names(fields) <- unlist(lapply(selected, names), use.names = FALSE)
        out <- c(out, fields); next
      }
      at <- ii[depth[ii] == depth[lo] & t$word[ii] == "AS"]
      label <- ""
      if (length(at)) {
        label <- tolower(t$value[tail(at, 1L) + 1L]); ii <- ii[ii < tail(at, 1L)]
      } else if (length(ii) > 1L && t$id[tail(ii, 1L)] &&
                 t$syntax[ii[length(ii) - 1L]] != "." &&
                 !t$word[tail(ii, 1L)] %in% c("END", "NULL", "TRUE", "FALSE")) {
        label <- tolower(t$value[tail(ii, 1L)]); ii <- head(ii, -1L)
      } else if (all(t$id[ii] | t$syntax[ii] == ".")) label <- tolower(t$value[tail(ii, 1L)])
      references(ii, bindings, ctes)
      out <- c(out, setNames(expression(ii, bindings), label))
    }
    if (length(from)) {
      # SQLite ORDER BY prefers output aliases over same-named source fields;
      # predicates and GROUP BY prefer the actual source field when present.
      order <- top[top > source_end & t$word[top] == "ORDER"]
      tail_end <- if (length(order)) order[1L] - 1L else hi
      references(indexes(source_end + 1L, tail_end), bindings, ctes)
      if (length(order)) references(indexes(order[1L], hi), bindings, ctes, names(out))
    }
    out
  }
  query(1L, n)
}
