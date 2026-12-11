`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L) y else x
}

is_blank <- function(x) {
  if (is.null(x) || length(x) == 0L) return(TRUE)
  if (is.list(x)) return(FALSE)
  all(is.na(x) | !nzchar(trimws(as.character(x))))
}

scalar_chr <- function(x) {
  if (is.null(x) || length(x) == 0L) return(NULL)
  if (is.list(x)) x <- unlist(x, use.names = FALSE)
  v <- trimws(as.character(x))
  v <- v[!is.na(v) & nzchar(v)]
  if (length(v) == 0L) return(NULL)
  v[[1]]
}

as_chr_list <- function(x) {
  if (is.null(x) || length(x) == 0L) return(character())
  if (is.list(x)) x <- unlist(x, use.names = FALSE)
  v <- trimws(as.character(x))
  v[!is.na(v) & nzchar(v)]
}

norm_key <- function(x) tolower(gsub("[^a-z0-9]", "", x))

is_named_list <- function(x) {
  is.list(x) && !is.null(names(x)) && any(nzchar(names(x)))
}

as_record_list <- function(x) {
  if (is.null(x) || length(x) == 0L) return(list())
  if (is.character(x)) {
    return(lapply(x, function(v) list(name = v)))
  }
  if (is_named_list(x)) return(list(x))
  if (is.list(x)) {
    return(lapply(x, function(el) {
      if (is.character(el) && length(el) == 1L) list(name = el) else el
    }))
  }
  as.list(x)
}

pick <- function(x, keys) {
  if (!is_named_list(x)) return(NULL)
  n <- norm_key(names(x))
  for (k in keys) {
    i <- which(n == norm_key(k))
    if (length(i)) return(x[[i[[1]]]])
  }
  NULL
}

drop_null <- function(x) {
  x[!vapply(x, is.null, logical(1))]
}

has_key <- function(x, key) {
  is_named_list(x) && any(norm_key(names(x)) == norm_key(key))
}


split_name <- function(full) {
  full <- trimws(as.character(full))
  if (!nzchar(full)) return(list(given_name = NULL, surname = NULL))
  parts <- strsplit(full, "[[:space:]]+")[[1]]
  if (length(parts) == 1L) return(list(given_name = NULL, surname = parts))
  list(
    given_name = paste(parts[-length(parts)], collapse = " "),
    surname = parts[[length(parts)]]
  )
}


parse_date_parts <- function(x, label = "date") {
  if (is.null(x) || length(x) == 0L || is_blank(x)) return(NULL)
  if (inherits(x, "Date")) {
    return(list(
      year = format(x, "%Y"),
      month = format(x, "%m"),
      day = format(x, "%d")
    ))
  }
  if (inherits(x, "POSIXt")) {
    return(list(
      year = format(x, "%Y"),
      month = format(x, "%m"),
      day = format(x, "%d")
    ))
  }
  s <- trimws(as.character(x[[1]]))
  if (grepl("^[0-9]{4}$", s)) return(list(year = s))
  if (grepl("^[0-9]{4}-[0-9]{1,2}$", s)) {
    p <- strsplit(s, "-")[[1]]
    return(list(year = p[[1]], month = sprintf("%02d", as.integer(p[[2]]))))
  }
  if (grepl("^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}$", s)) {
    p <- strsplit(s, "-")[[1]]
    return(list(
      year = p[[1]],
      month = sprintf("%02d", as.integer(p[[2]])),
      day = sprintf("%02d", as.integer(p[[3]]))
    ))
  }
  stop(sprintf("Could not parse %s value '%s'. Use YYYY, YYYY-MM or YYYY-MM-DD.",
               label, s), call. = FALSE)
}


add_date <- function(parent, name, parts, media_type = NULL) {
  if (is.null(parts)) return(invisible(NULL))
  node <- xml_add_child(parent, name)
  if (!is.null(media_type)) xml_attr(node, "media_type") <- media_type
  if (!is.null(parts$month)) xml_add_child(node, "month", parts$month)
  if (!is.null(parts$day)) xml_add_child(node, "day", parts$day)
  if (!is.null(parts$year)) xml_add_child(node, "year", parts$year)
  invisible(node)
}


add_text <- function(parent, name, value, ...) {
  v <- scalar_chr(value)
  if (is.null(v)) return(invisible(NULL))
  xml_add_child(parent, name, v, ...)
}


normalize_orcid <- function(x) {
  v <- scalar_chr(x)
  if (is.null(v)) return(NULL)
  v <- sub("^orcid:", "", v, ignore.case = TRUE)
  v <- sub("^//orcid\\.org/", "", v)
  v <- sub("^orcid\\.org/", "", v, ignore.case = TRUE)
  if (!grepl("^https?://orcid\\.org/", v)) {
    v <- paste0("https://orcid.org/", sub("^/", "", v))
  }
  v
}
