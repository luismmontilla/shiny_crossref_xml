FM_START <- "^(---|\\.\\.\\.)[[:space:]]*$"
FM_END <- "^(---|\\.\\.\\.)[[:space:]]*$"


find_front_matter <- function(lines) {
  if (length(lines) == 0L) return(NULL)
  first <- which(grepl(FM_START, lines))[1]
  if (is.na(first)) return(NULL)
  rest <- seq_len(length(lines))
  rest <- rest[rest > first]
  if (length(rest) == 0L) return(NULL)
  last <- rest[grepl(FM_END, lines[rest])][1]
  if (is.na(last)) return(NULL)
  if (last <= first + 1L) {
    list(first = first, last = last, body = character(), empty = TRUE)
  } else {
    list(
      first = first,
      last = last,
      body = lines[(first + 1L):(last - 1L)],
      empty = FALSE
    )
  }
}


read_document <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  lines <- sub("\r$", "", lines)
  fm <- find_front_matter(lines)
  if (is.null(fm)) {
    stop(sprintf(
      "No YAML front matter found in '%s'. The file must start with a '---' line, then the metadata, then a closing '---' line.",
      basename(path)
    ), call. = FALSE)
  }
  list(
    path = path,
    lines = lines,
    fm_first = fm$first,
    fm_last = fm$last,
    yaml_text = paste(fm$body, collapse = "\n")
  )
}


parse_yaml_text <- function(text) {
  if (is_blank(text)) stop("The YAML block is empty.", call. = FALSE)
  parsed <- tryCatch(
    yaml::yaml.load(text),
    error = function(e) {
      stop("YAML syntax error: ", conditionMessage(e), call. = FALSE)
    }
  )
  if (is.null(parsed)) stop("The YAML block is empty.", call. = FALSE)
  if (!is.list(parsed)) stop("The YAML block must contain key: value pairs.", call. = FALSE)
  if (is.null(names(parsed)) || any(!nzchar(names(parsed)))) {
    stop("Every YAML entry must be a 'key: value' pair.", call. = FALSE)
  }
  parsed
}


load_document <- function(path) {
  doc <- read_document(path)
  doc$data <- parse_yaml_text(doc$yaml_text)
  doc
}
