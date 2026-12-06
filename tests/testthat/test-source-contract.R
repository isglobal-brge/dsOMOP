# Guard the authored package tree and installed namespace against retired APIs.
test_that("the package contains only the current disclosure contract", {
  root <- normalizePath(test_path('..', '..'), mustWork = TRUE)
  package <- if (file.exists(file.path(root, 'DESCRIPTION')))
    read.dcf(file.path(root, 'DESCRIPTION'))[1L, 'Package'] else 'dsOMOP'
  patterns <- c('\\b[Dd][Pp]\\b', '[Dd]ifferential[ -]privacy',
    '[Ee]psilon', '\u03b5', '\u03b4', '[Ll]aplace[ _-]noise', '[Gg]aussian[ _-]noise',
    '[Ss]ampler', paste0('dsomop', '[Dd][Pp]'), '[Ss]ticky[_. -](seed|noise|release|privacy|catalog)',
    '[Rr]ealised[_. -]sticky', '[Ff]ixed[_. -]synopsis',
    '[Nn]oise[_. -]root', '[Dd][Pp][_. -]noise', '[Pp][Rr][Ff][_. -]noise',
    '[Pp]rivacy[_. -](budget|accountant|allocation|guarantee)',
    paste0('DSOMOP_HAVE_', 'OPENSSL'), paste0('release_', 'hmac'), paste0('\\.band', 'Count'),
    'nfilter[_.]band', paste0('count_', 'band_width'), paste0('protected_', 'release'), paste0('protection_', 'level'), paste0('[Pp]rotected[ -]', 'releases?'),
    paste0('[Pp]rotection[ -]', 'labels?'), paste0('[Cc]ount[ -]', paste0('(bands?|band', 'ing)')),
    paste0('[Bb]and', '(ed|ing)'))
  patterns <- c(patterns, '[Nn]oise[_. -](keys?|identit(ies|y)|draws?)',
    '[Cc]ontribution[_. -]caps?', '[$]protection')
  forbidden <- paste(patterns, collapse = '|')
  paths <- list.files(root, recursive = TRUE, full.names = TRUE, all.files = TRUE)
  paths <- paths[!grepl('/[.]git(/|$)|/00LOCK', paths)]
  relative <- substring(paths, nchar(root) + 2L)
  hits <- relative[grepl(forbidden, relative, perl = TRUE)]
  paths <- paths[!grepl("[.](png|jpe?g|gif|webp|ico|pdf|woff2?|ttf|otf|pyc)$", paths, ignore.case = TRUE)]
  for (path in paths) {
    lines <- if (grepl('[.]rds$', path, ignore.case = TRUE)) capture.output(dput(readRDS(path))) else
      suppressWarnings(readLines(path, warn = FALSE, encoding = 'UTF-8'))
    lines <- iconv(lines, from = 'UTF-8', to = 'UTF-8', sub = '')
    if (basename(path) == 'NEWS.md' || grepl('/docs/news/index[.](html|md)$', path)) {
      historical <- grep('^#{1,2} .*2[.]10[.]|<h2[^>]*pkg-version[^>]*2[.]10[.]', lines)
      if (length(historical)) lines <- head(lines, historical[1L] - 1L)
    }
    # The sole migration filename is needed to unlink an existing old file.
    if (basename(path) == 'state_secrets.R')
      lines <- lines[!grepl('Sole upgrade filename; never created[.]', lines)]
    joined <- gsub('[[:space:]]+', ' ', paste(sub("^#'?[[:space:]]*", '', lines), collapse = ' '))
    if (grepl(forbidden, joined, perl = TRUE))
      hits <- c(hits, paste0(sub(paste0(root, '/'), '', path, fixed = TRUE), ':wrapped text'))
    bad <- grep(forbidden, lines, perl = TRUE)
    if (length(bad)) hits <- c(hits, paste0(sub(paste0(root, '/'), '', path, fixed = TRUE), ':', bad))
  }
  ns <- asNamespace(package)
  definitions <- vapply(ls(ns, all.names = TRUE), function(n) {
    value <- get(n, ns)
    if (is.function(value) && n != '.dsomopRemoveObsoleteState') paste(deparse(value), collapse = '\n') else ''
  }, character(1))
  hits <- c(hits, names(definitions)[grepl(forbidden, definitions, perl = TRUE)])
  expect_identical(hits, character())
  tests <- list.files(file.path(root, "tests", "testthat"),
                      pattern = "^test-.*[.]R$", full.names = TRUE)
  empty <- tests[vapply(tests, function(path) length(parse(path)) == 0L, logical(1))]
  expect_length(empty, 0L)
})
