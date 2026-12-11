CROSSREF_ROLES <- c(
  "author", "editor", "chair", "reviewer", "review-assistant",
  "stats-reviewer", "reviewer-external", "reader", "translator",
  "corresponding-author", "other"
)

CREDIT_ROLES <- c(
  "conceptualization", "data-curation", "formal-analysis", "funding-acquisition",
  "investigation", "methodology", "project-administration", "resources",
  "software", "supervision", "validation", "visualization",
  "writing-original-draft", "writing-review-editing"
)

POSTED_TYPES <- c("preprint", "blog", "letter", "other", "poster", "review")
PUBLICATION_TYPES <- c("abstract_only", "full_text", "bibliographic_record")
ARCHIVE_NAMES <- c(
  "ADS", "BL", "Cariniana Network", "CINES", "CLOCKSS", "DWT", "HathiTrust",
  "Internet Archive", "KB", "LOCKSS", "LOC", "NAA", "NARA", "NDPP", "NSK",
  "PKP PN", "Portico", "PSNC", "Scholars Portal", "TNA"
)
LICENSE_APPLIES_TO <- c("vor", "am", "tdm", "stm-asf")
INSTITUTION_ID_TYPES <- c("ror", "isni", "wikidata")
INTRA_RELATIONS <- c(
  "isTranslationOf", "hasTranslation", "isPreprintOf", "hasPreprint",
  "isManuscriptOf", "hasManuscript", "isExpressionOf", "hasExpression",
  "isManifestationOf", "hasManifestation", "isReplacedBy", "replaces",
  "isSameAs", "isIdenticalTo", "isVariantFormOf", "isOriginalFormOf",
  "isVersionOf", "hasVersion", "isFormatOf", "hasFormat"
)
INTER_RELATIONS <- c(
  "isDerivedFrom", "hasDerivation", "isReviewOf", "hasReview", "isCommentOn",
  "hasComment", "isReplyTo", "hasReply", "basedOnData", "isDataBasisFor",
  "hasRelatedMaterial", "isRelatedMaterial", "isCompiledBy", "compiles",
  "isDocumentedBy", "documents", "isSupplementTo", "isSupplementedBy",
  "isContinuedBy", "continues", "isPartOf", "hasPart", "references",
  "isReferencedBy", "isBasedOn", "isBasisFor", "requires", "isRequiredBy",
  "finances", "isFinancedBy"
)

issue <- function(level, message) list(level = level, message = message)


normalize_type <- function(raw) {
  t <- scalar_chr(raw)
  if (is.null(t)) return(NULL)
  k <- tolower(gsub("[^a-z]", "", t))
  if (k %in% c("journalarticle", "article", "journal", "jats")) return("journal_article")
  if (k %in% c("preprint", "postedcontent", "posted", "blog")) return("preprint")
  stop(sprintf("Unknown record type '%s'. Use 'journal_article' or 'preprint'.", t),
       call. = FALSE)
}


normalize_affiliations <- function(x) {
  if (is.null(x) || length(x) == 0L) return(list())
  if (is.character(x)) return(lapply(x, function(v) list(name = v)))
  if (is_named_list(x)) return(list(x))
  if (is.list(x)) {
    return(lapply(x, function(el) {
      if (is.character(el)) list(name = el) else el
    }))
  }
  list()
}


normalize_license <- function(x) {
  if (is.null(x) || length(x) == 0L) return(list())
  if (is.character(x)) {
    return(lapply(x, function(v) list(url = v)))
  }
  items <- if (is_named_list(x)) list(x) else x
  lapply(items, function(el) {
    if (is.character(el)) return(list(url = el))
    el
  })
}


normalize_references <- function(x) {
  if (is.null(x) || length(x) == 0L) return(list())
  if (is.character(x)) return(lapply(x, function(v) list(unstructured = v)))
  lapply(seq_along(x), function(i) {
    el <- x[[i]]
    if (is.character(el)) return(list(unstructured = el))
    el$key <- pick(el, c("key")) %||% paste0("ref", i)
    el
  })
}


normalize_funding <- function(x) {
  if (is.null(x) || length(x) == 0L) return(list())
  items <- if (is_named_list(x)) list(x) else x
  lapply(items, function(el) {
    if (is.character(el)) return(list(funder = el))
    el
  })
}


normalize_relations <- function(x) {
  if (is.null(x) || length(x) == 0L) return(list())
  items <- if (is_named_list(x)) list(x) else x
  lapply(items, function(el) {
    if (is.character(el)) {
      stop("Each entry under `relations:` needs a `relationship:` and a `target:`.",
           call. = FALSE)
    }
    el
  })
}


normalize_author <- function(a) {
  if (is.character(a)) a <- list(name = a)
  if (!is.list(a)) stop("Each entry under `author:` must be a mapping or a name.", call. = FALSE)

  org <- pick(a, c("organization", "organisation", "group"))
  if (!is.null(org)) {
    return(list(kind = "organization", name = scalar_chr(org)))
  }

  given <- scalar_chr(pick(a, c("given_name", "given", "first_name", "first")))
  surname <- scalar_chr(pick(a, c("surname", "family_name", "family", "last_name", "last")))
  full <- scalar_chr(pick(a, c("name", "full_name")))
  if (is.null(surname) && !is.null(full)) {
    parts <- split_name(full)
    given <- given %||% parts$given_name
    surname <- parts$surname
  }
  if (is.null(surname) && !is.null(given)) {
    surname <- given
    given <- NULL
  }

  roles <- as_chr_list(pick(a, c("roles", "role", "crossref_roles")))
  credit <- as_chr_list(pick(a, c("credit", "credit_roles", "contributions")))
  corresponding <- isTRUE(pick(a, c("corresponding", "corresponding_author", "contact")))
  anonymous <- isTRUE(pick(a, c("anonymous")))

  affs <- pick(a, c("affiliation", "affiliations", "aff"))
  if (is.null(affs)) affs <- pick(a, c("institution"))

  list(
    kind = if (anonymous) "anonymous" else "person",
    given_name = given,
    surname = surname,
    prefix = scalar_chr(pick(a, c("prefix"))),
    suffix = scalar_chr(pick(a, c("suffix"))),
    orcid = normalize_orcid(pick(a, c("orcid", "orcid_id"))),
    authenticated_orcid = isTRUE(pick(a, c("authenticated_orcid", "authenticated"))),
    name_style = scalar_chr(pick(a, c("name_style", "name-style"))),
    roles = roles,
    credit = credit,
    corresponding = corresponding,
    affiliations = normalize_affiliations(affs)
  )
}


normalize_meta <- function(raw) {
  errs <- list()
  warns <- list()

  type <- tryCatch(normalize_type(pick(raw, c("type", "record_type", "crossref_type"))),
                   error = function(e) {
                     errs[[length(errs) + 1L]] <<- issue("error", conditionMessage(e))
                     NULL
                   })
  if (is.null(type)) {
    type <- if (!is.null(pick(raw, c("journal")))) "journal_article" else "preprint"
  }

  date_raw <- pick(raw, c("date", "publication_date", "published", "posted_date"))
  date_parts <- tryCatch(parse_date_parts(date_raw, "date"),
                         error = function(e) {
                           errs[[length(errs) + 1L]] <<- issue("error", conditionMessage(e))
                           NULL
                         })
  date_online_parts <- tryCatch(
    parse_date_parts(pick(raw, c("date_online", "online_date")), "date_online"),
    error = function(e) {
      errs[[length(errs) + 1L]] <<- issue("error", conditionMessage(e))
      NULL
    })
  date_print_parts <- tryCatch(
    parse_date_parts(pick(raw, c("date_print", "print_date", "issue_date")), "date_print"),
    error = function(e) {
      errs[[length(errs) + 1L]] <<- issue("error", conditionMessage(e))
      NULL
    })
  acceptance_parts <- tryCatch(
    parse_date_parts(pick(raw, c("acceptance_date", "accepted")), "acceptance_date"),
    error = function(e) {
      errs[[length(errs) + 1L]] <<- issue("error", conditionMessage(e))
      NULL
    })

  authors_raw <- pick(raw, c("author", "authors", "creator", "contributors"))
  authors <- tryCatch(
    lapply(as_record_list(authors_raw), normalize_author),
    error = function(e) {
      errs[[length(errs) + 1L]] <<- issue("error", conditionMessage(e))
      list()
    })

  journal_raw <- pick(raw, c("journal", "container", "container_title", "journal_title"))
  journal <- NULL
  if (!is.null(journal_raw)) {
    if (is.character(journal_raw)) {
      journal <- list(title = journal_raw)
    } else {
      journal <- list(
        title = scalar_chr(pick(journal_raw, c("title", "full_title", "name"))),
        abbrev_title = scalar_chr(pick(journal_raw, c("abbrev_title", "abbrev", "abbreviation"))),
        issn = normalize_issn(pick(journal_raw, c("issn", "eissn", "print_issn"))),
        doi = scalar_chr(pick(journal_raw, c("doi"))),
        url = scalar_chr(pick(journal_raw, c("url", "homepage", "resource")))
      )
    }
  }

  issn_top <- normalize_issn(pick(raw, c("issn")))
  if (!is.null(journal) && length(issn_top) && length(journal$issn) == 0L) {
    journal$issn <- issn_top
  }
  if (is.null(journal)) {
    top_doi <- scalar_chr(pick(raw, c("container_doi", "journal_doi")))
    top_url <- scalar_chr(pick(raw, c("container_url", "journal_url")))
    if (!is.null(top_doi) || !is.null(top_url) || !is.null(issn_top)) {
      journal <- list(title = NULL, issn = issn_top, doi = top_doi, url = top_url)
    }
  }

  pages_raw <- pick(raw, c("pages", "page", "pagination"))
  pages <- normalize_pages(pages_raw)

  meta <- list(
    type = type,
    title = scalar_chr(pick(raw, c("title"))),
    subtitle = scalar_chr(pick(raw, c("subtitle", "sub_title"))),
    language = scalar_chr(pick(raw, c("language", "lang"))),
    date = date_parts,
    date_online = date_online_parts,
    date_print = date_print_parts,
    acceptance_date = acceptance_parts,
    doi = scalar_chr(pick(raw, c("doi"))),
    url = scalar_chr(pick(raw, c("url", "resource", "landing_page", "primary_url"))),
    authors = authors,
    abstract = scalar_chr(pick(raw, c("abstract", "summary"))),
    license = normalize_license(pick(raw, c("license", "licence", "licenses"))),
    free_to_read = normalize_free_to_read(pick(raw, c("free_to_read", "free_to_read_date"))),
    funding = normalize_funding(pick(raw, c("funding", "funder", "grants"))),
    relations = normalize_relations(pick(raw, c("relations", "relation", "related"))),
    references = normalize_references(pick(raw, c("references", "citation", "citations", "bibliography"))),
    archive = as_chr_list(pick(raw, c("archive", "archive_locations"))),
    version = scalar_chr(pick(raw, c("version", "item_version"))),
    journal = journal,
    volume = scalar_chr(pick(raw, c("volume", "vol"))),
    issue = scalar_chr(pick(raw, c("issue", "number", "part"))),
    pages = pages,
    article_number = scalar_chr(pick(raw, c("article_number", "elocation_id", "article_no"))),
    publication_type = scalar_chr(pick(raw, c("publication_type"))) %||% "full_text",
    posted_type = scalar_chr(pick(raw, c("posted_type", "subtype", "preprint_type"))) %||% "preprint",
    group_title = scalar_chr(pick(raw, c("group_title", "category", "subject"))),
    institution = normalize_institution(pick(raw, c("institution", "repository", "server"))),
    item_number = scalar_chr(pick(raw, c("item_number", "report_number")))
  )

  list(meta = meta, issues = c(errs, warns))
}


normalize_issn <- function(x) {
  if (is.null(x) || length(x) == 0L) return(list())
  items <- if (is.character(x)) as.list(x) else if (is_named_list(x)) list(x) else x
  lapply(items, function(el) {
    if (is.character(el)) return(list(value = el, type = "electronic"))
    list(
      value = scalar_chr(pick(el, c("value", "issn", "id"))),
      type = tolower(scalar_chr(pick(el, c("type", "media_type"))) %||% "electronic")
    )
  })
}


normalize_pages <- function(x) {
  if (is.null(x) || length(x) == 0L) return(NULL)
  if (is.list(x) && !is.character(x)) {
    first <- scalar_chr(pick(x, c("first", "first_page", "start")))
    last <- scalar_chr(pick(x, c("last", "last_page", "end")))
    if (is.null(first)) return(NULL)
    return(list(first = first, last = last))
  }
  s <- scalar_chr(x)
  if (is.null(s)) return(NULL)
  if (grepl("^[^-]+-[^-]+$", s)) {
    p <- strsplit(s, "-", fixed = TRUE)[[1]]
    return(list(first = trimws(p[[1]]), last = trimws(p[[2]])))
  }
  list(first = s, last = NULL)
}


normalize_free_to_read <- function(x) {
  if (is.null(x) || length(x) == 0L) return(NULL)
  if (is.logical(x)) return(if (isTRUE(x)) list() else NULL)
  if (is.character(x)) return(list(start_date = x))
  list(
    start_date = scalar_chr(pick(x, c("start_date", "start"))),
    end_date = scalar_chr(pick(x, c("end_date", "end")))
  )
}


normalize_institution <- function(x) {
  if (is.null(x) || length(x) == 0L) return(list())
  if (is.character(x)) return(list(list(name = scalar_chr(x))))
  items <- if (is_named_list(x)) list(x) else x
  lapply(items, function(el) {
    if (is.character(el)) return(list(name = scalar_chr(el)))
    list(
      name = scalar_chr(pick(el, c("name", "institution_name", "title"))),
      place = scalar_chr(pick(el, c("place", "location", "city"))),
      acronym = scalar_chr(pick(el, c("acronym"))),
      department = scalar_chr(pick(el, c("department", "dept"))),
      ids = normalize_institution_ids(
        pick(el, c("institution_id", "ids", "identifiers"))
      )
    )
  })
}


normalize_institution_ids <- function(x) {
  if (is.null(x) || length(x) == 0L) return(list())
  if (is.character(x)) return(list(list(value = x[[1]], type = "ror")))
  items <- if (is_named_list(x)) list(x) else x
  lapply(items, function(el) {
    list(
      value = scalar_chr(pick(el, c("value", "id", "identifier"))),
      type = tolower(scalar_chr(pick(el, c("type"))) %||% "ror")
    )
  })
}


resolve_envelope <- function(raw, override = list()) {
  cr <- pick(raw, c("crossref", "deposit", "crossref_deposit"))
  if (is.null(cr)) cr <- list()
  if (!is.list(cr)) cr <- list(depositor_name = cr)

  get <- function(keys, ov) {
    ov <- scalar_chr(ov)
    if (!is.null(ov) && nzchar(ov)) return(ov)
    scalar_chr(pick(cr, keys))
  }

  ts <- scalar_chr(pick(cr, c("timestamp")))
  if (is.null(ts) || !grepl("^[0-9]{14}$", ts)) {
    ts <- format(Sys.time(), "%Y%m%d%H%M%S")
  }
  bid <- scalar_chr(pick(cr, c("batch_id", "doi_batch_id", "id")))

  list(
    depositor_name = get(c("depositor_name", "depositor", "name"), override$depositor_name),
    email = get(c("email", "email_address", "depositor_email"), override$email),
    registrant = get(c("registrant", "organization", "organisation"), override$registrant),
    batch_id = get(c("batch_id", "doi_batch_id", "id"), override$batch_id),
    timestamp = get(c("timestamp"), override$timestamp) %||% ts
  )
}
