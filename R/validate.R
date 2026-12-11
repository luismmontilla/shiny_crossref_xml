.schema_cache <- new.env(parent = emptyenv())


compat_schema_text <- function(txt, rewrite_urls = FALSE) {
  txt <- sub('^<\\?xml version="1\\.1"', '<?xml version="1.0"', txt)
  txt <- gsub('[[:space:]]+vc:minVersion="1\\.1"', '', txt, fixed = FALSE)
  txt <- gsub('<xsd:assert\\b[^>]*>.*?</xsd:assert>', '', txt, perl = TRUE)
  txt <- gsub('<xsd:assert\\b[^>]*/>', '', txt, perl = TRUE)
  if (rewrite_urls) {
    txt <- gsub('schemaLocation="http://www\\.w3\\.org/2009/01/xml\\.xsd"',
                'schemaLocation="standard-modules/xml.xsd"', txt)
    txt <- gsub('schemaLocation="http://www\\.w3\\.org/Math/XMLSchema/mathml3/mathml3\\.xsd"',
                'schemaLocation="standard-modules/mathml3/mathml3.xsd"', txt)
  }
  txt
}


prepare_schema <- function(schema_dir, cache_dir = file.path(tempdir(), "crossref-5.5.0-libxml2")) {
  entry <- file.path(cache_dir, "crossref5.5.0.xsd")
  stamp <- file.path(cache_dir, "STAMP")

  if (!dir.exists(schema_dir)) {
    stop(sprintf("Schema directory '%s' not found.", schema_dir), call. = FALSE)
  }
  files <- list.files(schema_dir, pattern = "\\.xsd$", full.names = TRUE)
  if (length(files) == 0L) {
    stop(sprintf("No .xsd files found in '%s'.", schema_dir), call. = FALSE)
  }
  mtimes <- file.info(files)$mtime
  stamp <- if (length(mtimes) && any(!is.na(mtimes))) {
    format(max(mtimes, na.rm = TRUE))
  } else {
    "0"
  }
  key <- paste(schema_dir, stamp, sep = "|")
  if (file.exists(entry) && file.exists(stamp) &&
      identical(paste(readLines(stamp, warn = FALSE), collapse = ""), key)) {
    return(entry)
  }

  unlink(cache_dir, recursive = TRUE)
  dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)

  for (f in files) {
    txt <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    txt <- compat_schema_text(txt, rewrite_urls = basename(f) %in%
                                c("crossref5.5.0.xsd", "common5.5.0.xsd", "unixref1.1.xsd"))
    writeLines(txt, file.path(cache_dir, basename(f)), useBytes = TRUE)
  }

  src_sub <- file.path(schema_dir, "standard-modules")
  if (dir.exists(src_sub)) {
    dest_sub <- file.path(cache_dir, "standard-modules")
    dir.create(dest_sub, showWarnings = FALSE, recursive = TRUE)
    sub_files <- list.files(src_sub, pattern = "\\.xsd$", recursive = TRUE, full.names = TRUE)
    for (f in sub_files) {
      rel <- substring(f, nchar(src_sub) + 2L)
      dest <- file.path(dest_sub, rel)
      dir.create(dirname(dest), showWarnings = FALSE, recursive = TRUE)
      txt <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
      writeLines(compat_schema_text(txt), dest, useBytes = TRUE)
    }
  }

  if (!file.exists(entry)) {
    stop("Failed to prepare the Crossref schema for validation.", call. = FALSE)
  }
  writeLines(key, stamp, useBytes = TRUE)
  rm(list = ls(envir = .schema_cache), envir = .schema_cache)
  entry
}


get_schema <- function(schema_dir) {
  entry <- prepare_schema(schema_dir)
  key <- paste0("schema:", entry, ":", file.info(entry)$mtime)
  if (!is.null(.schema_cache[[key]])) return(.schema_cache[[key]])
  sch <- suppressWarnings(read_xml(entry))
  .schema_cache[[key]] <- sch
  sch
}


validate_xml <- function(xml_text, schema_dir) {
  result <- tryCatch({
    doc <- read_xml(xml_text)
    sch <- get_schema(schema_dir)
    v <- suppressWarnings(xml_validate(doc, sch))
    errs <- attr(v, "errors")
    list(valid = isTRUE(v), errors = if (is.null(errs)) character() else errs)
  }, error = function(e) {
    list(valid = FALSE, errors = paste("XML could not be parsed or validated:",
                                        conditionMessage(e)))
  })
  result
}
