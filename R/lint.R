DOI_RE <- "^10\\.[0-9]{4,9}/.{1,200}$"
RESOURCE_RE <- "^(https?|ftp)://.+"
ISSN_RE <- "^[0-9]{4}-?[0-9]{3}[0-9X]$"


lint_meta <- function(meta, envelope) {
  out <- list()
  add <- function(level, msg) out[[length(out) + 1L]] <<- issue(level, msg)

  if (is_blank(envelope$depositor_name)) {
    add("error", "Missing depositor name — add `crossref: depositor_name:` to the YAML or fill it in the sidebar.")
  }
  if (is_blank(envelope$email)) {
    add("error", "Missing depositor e-mail — add `crossref: email:` to the YAML or fill it in the sidebar.")
  }
  if (is_blank(envelope$registrant)) {
    add("error", "Missing registrant — add `crossref: registrant:` to the YAML or fill it in the sidebar.")
  }
  if (!is_blank(envelope$batch_id) && nchar(envelope$batch_id) < 4L) {
    add("error", "crossref: batch_id must be at least 4 characters.")
  }

  if (is_blank(meta$title)) add("error", "`title` is required.")

  if (is_blank(meta$doi)) {
    add("error", "`doi` is required, e.g. doi: 10.1234/my.article.001")
  } else if (!grepl(DOI_RE, meta$doi)) {
    add("error", sprintf("`doi` value '%s' is not a valid DOI (expected 10.NNNN/suffix).", meta$doi))
  }

  if (is_blank(meta$url)) {
    add("error", "`url` is required — the landing page for the DOI.")
  } else if (!grepl(RESOURCE_RE, meta$url)) {
    add("error", sprintf("`url` must start with http://, https:// or ftp:// (got '%s').", meta$url))
  }

  if (!is.null(meta$date)) {
    # already parsed, nothing to do
  } else {
    add("error", "`date` is required (YYYY, YYYY-MM or YYYY-MM-DD).")
  }

  if (is.null(meta$authors) || length(meta$authors) == 0L) {
    add("warning", "No `author:` entries — Crossref recommends contributors on every record.")
  }

  for (i in seq_along(meta$authors)) {
    a <- meta$authors[[i]]
    label <- if (a$kind == "organization") {
      sprintf("organisation #%d", i)
    } else if (a$kind == "anonymous") {
      sprintf("anonymous contributor #%d", i)
    } else {
      sprintf("author #%d (%s)", i, trimws(paste(c(a$given_name, a$surname), collapse = " ")))
    }

    if (a$kind == "person") {
      if (is_blank(a$surname)) add("error", sprintf("%s has no `surname`.", label))
      bad <- setdiff(a$roles, CROSSREF_ROLES)
      if (length(bad)) {
        add("error", sprintf(
          "%s: role value(s) %s not in the Crossref vocabulary (%s).",
          label, paste0("'", bad, "'", collapse = ", "),
          paste(CROSSREF_ROLES, collapse = ", ")
        ))
      }
      badc <- setdiff(a$credit, CREDIT_ROLES)
      if (length(badc)) {
        add("error", sprintf(
          "%s: CRediT value(s) %s not in the CRediT vocabulary (%s).",
          label, paste0("'", badc, "'", collapse = ", "),
          paste(CREDIT_ROLES, collapse = ", ")
        ))
      }
      if (is_blank(a$orcid)) {
        add("warning", sprintf("%s has no ORCID iD.", label))
      }
      for (aff in a$affiliations) {
        check_affiliation(aff, label, add)
      }
    }
    if (a$kind == "organization" && is_blank(a$name)) {
      add("error", sprintf("%s has no name.", label))
    }
  }

  if (identical(meta$type, "journal_article")) {
    if (is.null(meta$journal) || is_blank(meta$journal$title)) {
      add("error", "Journal articles need `journal: title:` (the container/journal title).")
    } else {
      has_issn <- length(meta$journal$issn) > 0L
      has_issn <- has_issn && all(vapply(meta$journal$issn, function(s) {
        !is_blank(s$value) && grepl(ISSN_RE, s$value)
      }, logical(1)))
      has_title_doi <- !is_blank(meta$journal$doi) && !is_blank(meta$journal$url)
      if (!has_issn && !has_title_doi) {
        add("error", paste(
          "Crossref requires an ISSN on the journal, or a title-level DOI plus URL.",
          "Add `journal: issn:` or `journal: doi:` together with `journal: url:`."
        ))
      }
      for (s in meta$journal$issn) {
        if (!is_blank(s$value) && !grepl(ISSN_RE, s$value)) {
          add("error", sprintf("ISSN '%s' is malformed (expected 1234-5678).", s$value))
        }
        if (!tolower(s$type) %in% c("print", "electronic")) {
          add("error", sprintf("ISSN media type '%s' must be 'print' or 'electronic'.", s$type))
        }
      }
    }
    if (!meta$publication_type %in% PUBLICATION_TYPES) {
      add("error", sprintf(
        "`publication_type` '%s' must be one of: %s.",
        meta$publication_type, paste(PUBLICATION_TYPES, collapse = ", ")
      ))
    }
  }

  if (identical(meta$type, "preprint")) {
    if (!meta$posted_type %in% POSTED_TYPES) {
      add("error", sprintf(
        "`posted_type` '%s' must be one of: %s.",
        meta$posted_type, paste(POSTED_TYPES, collapse = ", ")
      ))
    }
    if (is_blank(meta$group_title)) {
      add("warning", "`group_title` (subject/category grouping) is recommended for posted content.")
    }
  }

  for (lic in meta$license) {
    if (is_blank(lic$url)) {
      add("error", "A `license` entry has no `url`.")
    } else if (!grepl(RESOURCE_RE, lic$url)) {
      add("error", sprintf("License URL '%s' must start with http://, https:// or ftp://.", lic$url))
    }
    ap <- scalar_chr(lic$applies_to)
    if (!is.null(ap) && !ap %in% LICENSE_APPLIES_TO) {
      add("error", sprintf(
        "License `applies_to` '%s' must be one of: %s.",
        ap, paste(LICENSE_APPLIES_TO, collapse = ", ")
      ))
    }
    sd <- scalar_chr(lic$start_date)
    if (!is.null(sd) && !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", sd)) {
      add("error", sprintf("License `start_date` '%s' must be YYYY-MM-DD.", sd))
    }
  }
  if (length(meta$license) == 0L) {
    add("warning", "No `license:` — Crossref recommends licence metadata on every record.")
  }

  if (length(meta$archive)) {
    bad <- setdiff(meta$archive, ARCHIVE_NAMES)
    if (length(bad)) {
      add("error", sprintf(
        "Unknown archive name(s): %s. Allowed: %s.",
        paste0("'", bad, "'", collapse = ", "),
        paste(ARCHIVE_NAMES, collapse = ", ")
      ))
    }
  }

  for (r in meta$relations) {
    rel <- scalar_chr(pick(r, c("relationship", "relationship_type", "type", "rel")))
    tgt <- scalar_chr(pick(r, c("target", "doi", "value")))
    if (is_blank(rel) || is_blank(tgt)) {
      add("error", "Each `relations:` entry needs both `relationship:` and `target:`.")
      next
    }
    if (!rel %in% INTRA_RELATIONS && !rel %in% INTER_RELATIONS) {
      add("error", sprintf(
        "Unknown relationship '%s'. Examples: %s.",
        rel, paste(c("isPreprintOf", "isVersionOf", "isReviewOf", "hasPart"), collapse = ", ")
      ))
    }
    if (!grepl(DOI_RE, tgt) && !grepl(RESOURCE_RE, tgt)) {
      add("error", sprintf("Relation `target` '%s' must be a DOI or a URL.", tgt))
    }
  }

  if (is_blank(meta$abstract)) {
    add("warning", "No `abstract:` — JATS abstracts are strongly recommended.")
  }
  if (length(meta$references) == 0L) {
    add("warning", "No `references:` — reference lists improve citation linking.")
  }
  if (identical(meta$type, "journal_article") && is_blank(meta$volume) && is_blank(meta$issue)) {
    add("warning", "Neither `volume` nor `issue` is set.")
  }
  if (is_blank(meta$language)) {
    add("warning", "`language` is not set (ISO 639 code such as `eng`, `spa`, `fra`).")
  }

  out
}


check_affiliation <- function(aff, label, add) {
  if (is_blank(aff$name)) {
    add("error", sprintf("%s has an affiliation with no `name`.", label))
  }
  for (field in c("ror", "isni", "wikidata")) {
    v <- scalar_chr(pick(aff, field))
    if (is.null(v)) next
    if (!grepl("^https://.{1,50}$", v)) {
      add("error", sprintf(
        "%s: %s identifier '%s' must be an https:// URI.", label, toupper(field), v
      ))
    }
  }
  invisible(NULL)
}
