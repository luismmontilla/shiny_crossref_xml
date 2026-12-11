CROSSREF_NS <- "http://www.crossref.org/schema/5.5.0"
JATS_NS <- "http://www.ncbi.nlm.nih.gov/JATS1"
FUNDREF_NS <- "http://www.crossref.org/fundref.xsd"
ACCESS_NS <- "http://www.crossref.org/AccessIndicators.xsd"
REL_NS <- "http://www.crossref.org/relations.xsd"
XSI_NS <- "http://www.w3.org/2001/XMLSchema-instance"


build_xml <- function(meta, envelope) {
  doc <- xml_new_root(
    "doi_batch",
    xmlns = CROSSREF_NS,
    "xmlns:xsi" = XSI_NS,
    "xmlns:jats" = JATS_NS,
    "xmlns:fr" = FUNDREF_NS,
    "xmlns:ai" = ACCESS_NS,
    "xmlns:rel" = REL_NS,
    version = "5.5.0",
    "xsi:schemaLocation" = paste(
      CROSSREF_NS,
      "https://www.crossref.org/schemas/crossref5.5.0.xsd"
    )
  )

  head <- xml_add_child(doc, "head")
  xml_add_child(head, "doi_batch_id", envelope$batch_id)
  xml_add_child(head, "timestamp", envelope$timestamp)
  depositor <- xml_add_child(head, "depositor")
  xml_add_child(depositor, "depositor_name", envelope$depositor_name)
  xml_add_child(depositor, "email_address", envelope$email)
  xml_add_child(head, "registrant", envelope$registrant)

  body <- xml_add_child(doc, "body")

  if (identical(meta$type, "journal_article")) {
    build_journal(body, meta)
  } else {
    build_posted_content(body, meta)
  }

  serialize_doc(doc)
}


serialize_doc <- function(doc) {
  txt <- as.character(doc)
  parsed <- read_xml(txt)
  as.character(parsed)
}


build_journal <- function(body, meta) {
  journal <- xml_add_child(body, "journal")

  jm <- xml_add_child(journal, "journal_metadata")
  if (!is_blank(meta$language)) xml_attr(jm, "language") <- meta$language
  xml_add_child(jm, "full_title", meta$journal$title)
  add_text(jm, "abbrev_title", meta$journal$abbrev_title)

  for (s in meta$journal$issn) {
    if (is_blank(s$value)) next
    node <- xml_add_child(jm, "issn", s$value)
    xml_attr(node, "media_type") <- s$type %||% "electronic"
  }

  if (!is_blank(meta$journal$doi) && !is_blank(meta$journal$url)) {
    add_doi_data(jm, meta$journal$doi, meta$journal$url)
  }

  emit_issue <- !is_blank(meta$volume) || !is_blank(meta$issue) || !is.null(meta$date_print)
  if (emit_issue) {
    ji <- xml_add_child(journal, "journal_issue")
    issue_parts <- meta$date_print %||% meta$date
    add_date(ji, "publication_date", issue_parts,
             media_type = if (!is.null(meta$date_print)) "print" else "online")
    if (!is_blank(meta$volume)) {
      jv <- xml_add_child(ji, "journal_volume")
      xml_add_child(jv, "volume", meta$volume)
    }
    add_text(ji, "issue", meta$issue)
  }

  ja <- xml_add_child(journal, "journal_article",
                      publication_type = meta$publication_type)
  if (!is_blank(meta$language)) xml_attr(ja, "language") <- meta$language

  add_titles(ja, meta)
  add_contributors(ja, meta$authors)
  add_abstract(ja, meta$abstract)

  online <- meta$date_online %||% meta$date
  add_date(ja, "publication_date", online, media_type = "online")
  if (!is.null(meta$date_print) && !identical(meta$date_print, online)) {
    add_date(ja, "publication_date", meta$date_print, media_type = "print")
  }
  add_date(ja, "acceptance_date", meta$acceptance_date)

  add_pages(ja, meta)

  if (!is_blank(meta$article_number)) {
    pi <- xml_add_child(ja, "publisher_item")
    xml_add_child(pi, "item_number", meta$article_number,
                  item_number_type = "article_number")
  }

  add_funding(ja, meta$funding)
  add_license(ja, meta$license, meta$free_to_read)
  add_relations(ja, meta$relations)
  add_archive(ja, meta$archive)
  add_version(ja, meta$version)
  add_doi_data(ja, meta$doi, meta$url)
  add_citations(ja, meta$references)

  invisible(ja)
}


build_posted_content <- function(body, meta) {
  pc <- xml_add_child(body, "posted_content", type = meta$posted_type)
  if (!is_blank(meta$language)) xml_attr(pc, "language") <- meta$language

  add_text(pc, "group_title", meta$group_title)
  add_contributors(pc, meta$authors)
  add_titles(pc, meta)
  add_date(pc, "posted_date", meta$date)
  add_date(pc, "acceptance_date", meta$acceptance_date)

  for (inst in meta$institution) {
    if (is_blank(inst$name) && length(inst$ids) == 0L) next
    node <- xml_add_child(pc, "institution")
    add_text(node, "institution_name", inst$name)
    for (id in inst$ids) {
      if (is_blank(id$value)) next
      xml_add_child(node, "institution_id", id$value, type = id$type %||% "ror")
    }
    add_text(node, "institution_acronym", inst$acronym)
    add_text(node, "institution_place", inst$place)
    add_text(node, "institution_department", inst$department)
  }

  add_text(pc, "item_number", meta$item_number)
  add_abstract(pc, meta$abstract)
  add_funding(pc, meta$funding)
  add_license(pc, meta$license, meta$free_to_read)
  add_relations(pc, meta$relations)
  add_archive(pc, meta$archive)
  add_version(pc, meta$version)
  add_doi_data(pc, meta$doi, meta$url)
  add_citations(pc, meta$references)

  invisible(pc)
}


add_titles <- function(parent, meta) {
  titles <- xml_add_child(parent, "titles")
  xml_add_child(titles, "title", meta$title)
  add_text(titles, "subtitle", meta$subtitle)
  invisible(titles)
}


add_contributors <- function(parent, authors) {
  if (length(authors) == 0L) return(invisible(NULL))
  cl <- xml_add_child(parent, "contributors")

  for (i in seq_along(authors)) {
    a <- authors[[i]]
    seq_val <- if (i == 1L) "first" else "additional"

    if (identical(a$kind, "organization")) {
      xml_add_child(cl, "organization", a$name,
                    sequence = seq_val, contributor_role = "author")
      next
    }

    if (identical(a$kind, "anonymous")) {
      node <- xml_add_child(cl, "anonymous",
                            sequence = seq_val, contributor_role = "author")
      add_role_elements(node, a)
      add_affiliations(node, a$affiliations)
      next
    }

    node <- xml_add_child(cl, "person_name", sequence = seq_val)
    add_text(node, "given_name", a$given_name)
    xml_add_child(node, "surname", a$surname %||% "")
    add_text(node, "suffix", a$suffix)
    if (!is_blank(a$name_style)) xml_attr(node, "name-style") <- a$name_style
    add_role_elements(node, a)
    add_affiliations(node, a$affiliations)
    if (!is_blank(a$orcid)) {
      orcid <- xml_add_child(node, "ORCID", a$orcid)
      if (isTRUE(a$authenticated_orcid)) xml_attr(orcid, "authenticated") <- "true"
    }
  }

  invisible(cl)
}


add_role_elements <- function(node, a) {
  crossref_roles <- a$roles
  if (length(crossref_roles) == 0L) crossref_roles <- "author"
  if (isTRUE(a$corresponding) && !"corresponding-author" %in% crossref_roles) {
    crossref_roles <- c(crossref_roles, "corresponding-author")
  }
  for (r in crossref_roles) {
    xml_add_child(node, "role", type = r, vocab = "crossref")
  }
  for (r in a$credit) {
    xml_add_child(node, "role", type = r, vocab = "credit")
  }
  invisible(NULL)
}


add_affiliations <- function(node, affiliations) {
  if (length(affiliations) == 0L) return(invisible(NULL))
  wrapper <- xml_add_child(node, "affiliations")
  for (aff in affiliations) {
    inst <- xml_add_child(wrapper, "institution")
    add_text(inst, "institution_name", aff$name)
    for (t in INSTITUTION_ID_TYPES) {
      v <- scalar_chr(pick(aff, t))
      if (is.null(v)) next
      xml_add_child(inst, "institution_id", v, type = t)
    }
    add_text(inst, "institution_acronym", pick(aff, c("acronym")))
    add_text(inst, "institution_place", pick(aff, c("place", "location")))
    add_text(inst, "institution_department", pick(aff, c("department", "dept")))
  }
  invisible(wrapper)
}


add_abstract <- function(parent, abstract) {
  if (is_blank(abstract)) return(invisible(NULL))
  ab <- xml_add_child(parent, "jats:abstract")
  paras <- strsplit(abstract, "\\n[[:space:]]*\\n")[[1]]
  paras <- trimws(paras)
  paras <- paras[nzchar(paras)]
  if (length(paras) == 0L) paras <- trimws(abstract)
  for (p in paras) xml_add_child(ab, "jats:p", p)
  invisible(ab)
}


add_pages <- function(parent, meta) {
  if (is.null(meta$pages) || is_blank(meta$pages$first)) return(invisible(NULL))
  pg <- xml_add_child(parent, "pages")
  xml_add_child(pg, "first_page", meta$pages$first)
  add_text(pg, "last_page", meta$pages$last)
  invisible(pg)
}


add_doi_data <- function(parent, doi, url) {
  dd <- xml_add_child(parent, "doi_data")
  xml_add_child(dd, "doi", doi)
  xml_add_child(dd, "resource", url)
  invisible(dd)
}


add_funding <- function(parent, funding) {
  if (length(funding) == 0L) return(invisible(NULL))
  prog <- xml_add_child(parent, "fr:program", name = "fundref")
  for (f in funding) {
    funder <- scalar_chr(pick(f, c("funder", "funder_name", "name", "organisation", "organization")))
    award <- scalar_chr(pick(f, c("award", "award_number", "grant", "grant_number")))
    fid <- scalar_chr(pick(f, c("id", "funder_identifier", "identifier", "doi")))
    ror <- scalar_chr(pick(f, c("ror", "funder_ror")))
    gdoi <- scalar_chr(pick(f, c("grant_doi", "award_doi")))

    if (is_blank(funder) && is_blank(fid)) next
    fg <- xml_add_child(prog, "fr:assertion", name = "fundgroup")
    if (!is_blank(funder)) {
      fn <- xml_add_child(fg, "fr:assertion", funder, name = "funder_name")
      if (!is_blank(fid)) {
        xml_add_child(fn, "fr:assertion", fid, name = "funder_identifier")
      }
      if (!is_blank(ror)) {
        xml_add_child(fn, "fr:assertion", ror, name = "ror")
      }
    } else if (!is_blank(fid)) {
      xml_add_child(fg, "fr:assertion", fid, name = "funder_identifier")
    }
    if (!is_blank(award)) {
      xml_add_child(fg, "fr:assertion", award, name = "award_number")
    }
    if (!is_blank(gdoi)) {
      xml_add_child(fg, "fr:assertion", gdoi, name = "grant_doi")
    }
  }
  invisible(prog)
}


add_license <- function(parent, license, free_to_read) {
  if (length(license) == 0L && is.null(free_to_read)) return(invisible(NULL))
  prog <- xml_add_child(parent, "ai:program", name = "AccessIndicators")
  if (!is.null(free_to_read)) {
    ftr <- xml_add_child(prog, "ai:free_to_read")
    if (!is_blank(free_to_read$start_date)) {
      xml_attr(ftr, "start_date") <- free_to_read$start_date
    }
    if (!is_blank(free_to_read$end_date)) {
      xml_attr(ftr, "end_date") <- free_to_read$end_date
    }
  }
  for (lic in license) {
    node <- xml_add_child(prog, "ai:license_ref", lic$url)
    if (!is_blank(lic$applies_to)) xml_attr(node, "applies_to") <- lic$applies_to
    if (!is_blank(lic$start_date)) xml_attr(node, "start_date") <- lic$start_date
    if (!is_blank(lic$end_date)) xml_attr(node, "end_date") <- lic$end_date
  }
  invisible(prog)
}


relation_identifier_type <- function(target) {
  if (grepl(DOI_RE, target)) return("doi")
  if (grepl("^[0-9]{4}-?[0-9]{3}[0-9X]$", target)) return("issn")
  if (grepl("^[hH][tT][tT][pP][sS]?://hdl\\.handle\\.net/")) return("handle")
  if (grepl("^[hH][tT][tT][pP][sS]?://", target)) return("uri")
  if (grepl("^[aA][rR][xX][iI][vV][:.]", target)) return("arxiv")
  "other"
}


add_relations <- function(parent, relations) {
  if (length(relations) == 0L) return(invisible(NULL))
  prog <- xml_add_child(parent, "rel:program", name = "relations")
  for (r in relations) {
    rel <- scalar_chr(pick(r, c("relationship", "relationship_type", "type", "rel")))
    tgt <- scalar_chr(pick(r, c("target", "doi", "value")))
    if (is_blank(rel) || is_blank(tgt)) next
    item <- xml_add_child(prog, "rel:related_item")
    desc <- scalar_chr(pick(r, c("description", "note")))
    if (!is_blank(desc)) xml_add_child(item, "rel:description", desc)
    id_type <- relation_identifier_type(tgt)
    if (rel %in% INTRA_RELATIONS) {
      xml_add_child(item, "rel:intra_work_relation", tgt,
                    "relationship-type" = rel, "identifier-type" = id_type)
    } else {
      xml_add_child(item, "rel:inter_work_relation", tgt,
                    "relationship-type" = rel, "identifier-type" = id_type)
    }
  }
  invisible(prog)
}


add_archive <- function(parent, archive) {
  if (length(archive) == 0L) return(invisible(NULL))
  al <- xml_add_child(parent, "archive_locations")
  for (a in archive) xml_add_child(al, "archive", name = a)
  invisible(al)
}


add_version <- function(parent, version) {
  if (is_blank(version)) return(invisible(NULL))
  vi <- xml_add_child(parent, "version_info")
  xml_add_child(vi, "version", version)
  invisible(vi)
}


CITATION_FIELDS <- c(
  unstructured = "unstructured_citation",
  unstructured_citation = "unstructured_citation",
  text = "unstructured_citation",
  doi = "doi",
  issn = "issn",
  journal_title = "journal_title",
  author = "author",
  volume = "volume",
  issue = "issue",
  first_page = "first_page",
  year = "cYear",
  cYear = "cYear",
  article_title = "article_title",
  isbn = "isbn",
  series_title = "series_title",
  volume_title = "volume_title",
  edition_number = "edition_number",
  component_number = "component_number",
  elocation_id = "elocation_id"
)


add_citations <- function(parent, references) {
  if (length(references) == 0L) return(invisible(NULL))
  cl <- xml_add_child(parent, "citation_list")
  for (i in seq_along(references)) {
    r <- references[[i]]
    key <- scalar_chr(r$key) %||% paste0("ref", i)
    cit <- xml_add_child(cl, "citation", key = key)
    ctype <- scalar_chr(pick(r, c("type", "citation_type")))
    if (!is_blank(ctype)) xml_attr(cit, "type") <- ctype

    emitted <- FALSE
    if (is_named_list(r)) {
      for (nm in names(r)) {
        if (!nm %in% names(CITATION_FIELDS) || nm %in% c("key", "type", "citation_type")) next
        target <- CITATION_FIELDS[[nm]]
        val <- scalar_chr(r[[nm]])
        if (is_blank(val)) next
        xml_add_child(cit, target, val)
        emitted <- TRUE
      }
    }
    if (!emitted) {
      stop(sprintf("Reference #%d has no usable fields.", i), call. = FALSE)
    }
  }
  invisible(cl)
}
