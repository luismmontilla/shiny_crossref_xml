.known_bib_entry_types <- c(
  article = "journal_article",
  book = "book",
  inbook = "book_chapter",
  incollection = "book_chapter",
  inproceedings = "conference_paper",
  conference = "conference_paper",
  proceedings = "conference_proceedings",
  phdthesis = "dissertation",
  mastersthesis = "dissertation",
  techreport = "report",
  report = "report",
  manual = "book",
  unpublished = "other",
  misc = "other",
  preprint = "preprint",
  online = "web_resource",
  www = "web_resource",
  dataset = "dataset",
  software = "software",
  standard = "standard",
  patent = "patent"
)

.bib_latex_escapes <- c(
  "\\&" = "&", "\\%" = "%", "\\$" = "$", "\\#" = "#",
  "\\_" = "_", "\\{" = "{", "\\}" = "}", "\\~" = " ", "\\\\" = ""
)

.bib_unicode_accents <- c(
  '\\"a' = "\u00e4", '\\"e' = "\u00eb", '\\"i' = "\u00ef", '\\"o' = "\u00f6",
  '\\"u' = "\u00fc", '\\"A' = "\u00c4", '\\"E' = "\u00cb", '\\"O' = "\u00d6",
  '\\"U' = "\u00dc", '\\"y' = "\u00ff",
  "\\'a" = "\u00e1", "\\'e" = "\u00e9", "\\'i" = "\u00ed", "\\'o" = "\u00f3",
  "\\'u" = "\u00fa", "\\'A" = "\u00c1", "\\'E" = "\u00c9", "\\'I" = "\u00cd",
  "\\'O" = "\u00d3", "\\'U" = "\u00da",
  "\\`a" = "\u00e0", "\\`e" = "\u00e8", "\\`i" = "\u00ec", "\\`o" = "\u00f2",
  "\\`u" = "\u00f9",
  "\\^a" = "\u00e2", "\\^e" = "\u00ea", "\\^i" = "\u00ee", "\\^o" = "\u00f4",
  "\\^u" = "\u00fb",
  "\\~n" = "\u00f1", "\\~o" = "\u00f5", "\\~a" = "\u00e3",
  "\\c{c}" = "\u00e7", "\\c c" = "\u00e7"
)

.bib_skip_types <- c("string", "preamble", "comment")


bib_type_entry <- function(bib_type) {
  .known_bib_entry_types[[tolower(trimws(bib_type))]] %||% "other"
}


match_brace <- function(text, open) {
  n <- nchar(text)
  depth <- 0L
  for (i in open:n) {
    ch <- substr(text, i, i)
    if (ch == "{") {
      depth <- depth + 1L
    } else if (ch == "}") {
      depth <- depth - 1L
      if (depth == 0L) return(i)
    }
  }
  NA_integer_
}


match_brace_open <- function(text, pos) {
  r <- regexpr("\\s*\\{", substring(text, pos))
  if (r[[1]] == -1L) return(NA_integer_)
  pos + r[[1]] + attr(r, "match.length")[[1]] - 2L
}


split_bib_key <- function(inner) {
  stop_at <- regexpr("[,}]", inner)
  idx <- stop_at[[1]]
  if (idx == -1L) {
    return(list(key = trimws(substring(inner, 1L)), rest = ""))
  }
  key <- trimws(substring(inner, 1L, idx - 1L))
  rest <- if (idx < nchar(inner) && substring(inner, idx, idx) == ",") {
    substring(inner, idx + 1L)
  } else {
    ""
  }
  list(key = gsub("[{}]", "", key), rest = rest)
}


read_bib_value <- function(s, i) {
  n <- nchar(s)
  parts <- character()
  repeat {
    while (i <= n && substr(s, i, i) %in% c(" ", "\t", "\r", "\n")) i <- i + 1L
    if (i > n) return(list(value = NULL, nxt = i))
    ch <- substr(s, i, i)
    if (ch == "{") {
      close <- match_brace(s, i)
      if (is.na(close)) return(list(value = NULL, nxt = n + 1L))
      parts <- c(parts, substring(s, i + 1L, close - 1L))
      i <- close + 1L
    } else if (ch == "\"") {
      end <- i + 1L
      while (end <= n && substr(s, end, end) != "\"") end <- end + 1L
      if (end > n) return(list(value = NULL, nxt = n + 1L))
      parts <- c(parts, substring(s, i + 1L, end - 1L))
      i <- end + 1L
    } else {
      stop_at <- regexpr("[,}#]", substring(s, i))
      if (stop_at[[1]] == -1L) return(list(value = NULL, nxt = n + 1L))
      parts <- c(parts, trimws(substring(s, i, i + stop_at[[1]] - 2L)))
      i <- i + stop_at[[1]] - 1L
    }
    k <- i
    while (k <= n && substr(s, k, k) %in% c(" ", "\t", "\r", "\n")) k <- k + 1L
    if (k <= n && substr(s, k, k) == "#") {
      i <- k + 1L
      next
    }
    break
  }
  list(value = paste(parts, collapse = ""), nxt = i)
}


parse_bib_fields <- function(s) {
  out <- list()
  i <- 1L
  n <- nchar(s)
  if (n == 0L) return(out)
  repeat {
    while (i <= n && substr(s, i, i) %in% c(" ", "\t", "\r", "\n", ",")) i <- i + 1L
    if (i > n) break
    name_end <- regexpr("=", substring(s, i))
    if (name_end[[1]] == -1L) break
    nm <- trimws(substring(s, i, i + name_end[[1]] - 2L))
    i <- i + name_end[[1]]
    val <- read_bib_value(s, i)
    if (!is.null(val$value)) out[[nm]] <- val$value
    i <- val$nxt
    if (i > n) break
  }
  out
}


parse_bibtex_text <- function(text) {
  if (is_blank(text)) return(list())
  if (!is.character(text)) text <- paste(text, collapse = "\n")
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  lines <- sub("%.*$", "", lines)
  text <- paste(lines, collapse = "\n")

  hits <- gregexpr("@[A-Za-z]+", text)[[1]]
  if (length(hits) == 1L && hits[[1]] == -1L) return(list())

  entries <- list()
  for (k in seq_along(hits)) {
    typ <- substring(text, hits[[k]] + 1L, hits[[k]] + attr(hits, "match.length")[k] - 1L)
    if (tolower(trimws(typ)) %in% .bib_skip_types) next
    pos <- hits[[k]] + attr(hits, "match.length")[k]
    open <- match_brace_open(text, pos)
    if (is.na(open)) next
    close <- match_brace(text, open)
    if (is.na(close)) next
    inner <- substring(text, open + 1L, close - 1L)
    kv <- split_bib_key(inner)
    if (!nzchar(kv$key)) next
    entries[[length(entries) + 1L]] <- list(
      type = tolower(trimws(typ)),
      key = kv$key,
      fields = parse_bib_fields(kv$rest)
    )
  }
  entries
}


strip_bib_braces <- function(v) {
  if (is.null(v)) return(NULL)
  if (length(v) > 1L) v <- paste(v, collapse = " ")
  repeat {
    t <- trimws(v)
    if (!(nchar(t) >= 2L && substr(t, 1L, 1L) == "{" &&
          substr(t, nchar(t), nchar(t)) == "}")) break
    t <- substring(t, 2L, nchar(t) - 1L)
    v <- t
  }
  trimws(v)
}


clean_bib_value <- function(v) {
  v <- strip_bib_braces(v)
  if (is.null(v)) return(v)
  for (nm in names(.bib_latex_escapes)) {
    v <- gsub(nm, .bib_latex_escapes[[nm]], v, fixed = TRUE)
  }
  for (nm in names(.bib_unicode_accents)) {
    v <- gsub(paste0("{", nm, "}"), .bib_unicode_accents[[nm]], v, fixed = TRUE)
    v <- gsub(nm, .bib_unicode_accents[[nm]], v, fixed = TRUE)
  }
  v <- gsub("([^-])--([^-])", "\\1\u2013\\2", v)
  v <- gsub("~", " ", v, fixed = TRUE)
  v <- gsub("[{}]", "", v)
  trimws(v)
}


bib_year <- function(f) {
  yr <- clean_bib_value(scalar_chr(pick(f, c("year", "date", "sortyear"))))
  if (is.null(yr)) return(NULL)
  m <- regmatches(yr, regexpr("[0-9]{4}", yr))
  if (length(m)) m[[1]] else NULL
}


bib_first_page <- function(pages) {
  p <- clean_bib_value(pages)
  if (is.null(p)) return(NULL)
  m <- regmatches(p, regexpr("[0-9]+", p))
  if (length(m)) m[[1]] else NULL
}


format_bib_unstructured <- function(f) {
  parts <- character()
  a <- clean_bib_value(scalar_chr(pick(f, c("author", "editor"))))
  yr <- bib_year(f)
  t <- clean_bib_value(scalar_chr(pick(f, c("title"))))
  j <- clean_bib_value(scalar_chr(pick(f, c("journal", "journaltitle", "booktitle", "container", "howpublished"))))
  vol <- clean_bib_value(scalar_chr(pick(f, c("volume"))))
  num <- clean_bib_value(scalar_chr(pick(f, c("number", "issue"))))
  pg <- clean_bib_value(scalar_chr(pick(f, c("pages"))))
  if (!is.null(a)) parts <- c(parts, paste0(a, "."))
  if (!is.null(yr)) parts <- c(parts, paste0("(", yr, ")."))
  if (!is.null(t)) parts <- c(parts, paste0(t, "."))
  body <- if (!is.null(j)) {
    b <- j
    if (!is.null(vol)) b <- paste0(b, ", ", vol)
    if (!is.null(num)) b <- paste0(b, "(", num, ")")
    if (!is.null(pg)) b <- paste0(b, ", ", pg)
    paste0(b, ".")
  } else character()
  if (length(body)) parts <- c(parts, body)
  paste(parts, collapse = " ")
}


bib_entry_to_reference <- function(entry) {
  f <- entry$fields %||% list()
  rec <- list(
    key = if (nzchar(entry$key %||% "")) entry$key else NULL,
    type = bib_type_entry(entry$type)
  )

  doi <- clean_bib_value(scalar_chr(pick(f, c("doi"))))
  if (!is_blank(doi)) rec$doi <- doi

  isbn <- clean_bib_value(scalar_chr(pick(f, c("isbn"))))
  if (!is_blank(isbn)) rec$isbn <- isbn

  issn <- clean_bib_value(scalar_chr(pick(f, c("issn"))))
  if (!is_blank(issn)) rec$issn <- issn

  author <- clean_bib_value(scalar_chr(pick(f, c("author", "editor"))))
  year <- bib_year(f)
  title <- clean_bib_value(scalar_chr(pick(f, c("title"))))

  if (!is.null(author)) rec$author <- author
  if (!is.null(year)) rec$cYear <- year
  if (!is.null(title)) rec$article_title <- title

  journal <- clean_bib_value(scalar_chr(pick(f, c("journal", "journaltitle", "booktitle", "container"))))
  if (!is.null(journal)) rec$journal_title <- journal

  volume <- clean_bib_value(scalar_chr(pick(f, c("volume"))))
  if (!is.null(volume)) rec$volume <- volume

  number <- clean_bib_value(scalar_chr(pick(f, c("number", "issue"))))
  if (!is.null(number)) rec$issue <- number

  first_page <- bib_first_page(scalar_chr(pick(f, c("pages", "eid"))))
  if (!is.null(first_page)) rec$first_page <- first_page

  edition <- clean_bib_value(scalar_chr(pick(f, c("edition"))))
  if (!is.null(edition)) rec$edition_number <- edition

  series <- clean_bib_value(scalar_chr(pick(f, c("series"))))
  if (!is.null(series)) rec$series_title <- series

  content <- setdiff(names(rec), c("key", "type"))
  if (length(content) == 0L) {
    rec$unstructured <- format_bib_unstructured(f)
  }
  rec
}


read_bibtex <- function(path) {
  txt <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  lapply(parse_bibtex_text(txt), bib_entry_to_reference)
}