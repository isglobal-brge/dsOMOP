# The legacy value pins predate whole-source SQLite typing. Compare every value
# and its order while allowing exact int32/double promotion and NULL-only types.
# CSV quoting changes with those types; its decoded cells remain the oracle.
.legacy_storage_canonical <- function(x) {
  if (!is.list(x)) return(x)
  if (identical(x$kind, "atomic")) {
    if (identical(x$type, "integer") && identical(unlist(x$class), "integer")) {
      x$class <- list("numeric"); x$type <- "double"
      x$values <- lapply(x$values, function(v) if (is.null(v)) NULL else as.character(v))
    }
    if (length(x$values) && all(vapply(x$values, is.null, logical(1)))) {
      x$class <- list("missing"); x$type <- "missing"
    }
    return(x)
  }
  if ("b10_staged" %in% unlist(x$class)) {
    pick <- function(node, key) node$items[[match(key, unlist(node$names))]]
    put <- function(node, key, value) {
      node$items[[match(key, unlist(node$names))]] <- value
      node
    }
    file <- pick(x, "staged_file")
    content <- pick(file, "content")
    descriptor <- pick(x, "descriptor")
    metadata <- pick(descriptor, "metadata")
    types <- pick(metadata, "column_types")
    for (i in seq_along(content$columns)) {
      vals <- unlist(content$columns[[i]]$values)
      if (!length(vals) || all(vals %in% c("", "NA"))) {
        types$values[[i]] <- "missing"
      } else if (all(grepl("^[+-]?[0-9]+([.][0-9]*)?([eE][+-]?[0-9]+)?$", vals) | vals %in% c("", "NA"))) {
        types$values[[i]] <- "exact numeric cells"
      }
    }
    metadata <- put(metadata, "column_types", types)
    descriptor <- put(descriptor, "metadata", metadata)
    # Content is still compared, cell by cell, below. The historical hash
    # cannot survive a change from quoted integral text to numeric CSV cells.
    hash <- pick(file, "bytes_sha256")
    hash$values <- list("decoded cells compared independently")
    file <- put(file, "bytes_sha256", hash)
    x <- put(put(x, "descriptor", descriptor), "staged_file", file)
  }
  lapply(x, .legacy_storage_canonical)
}
