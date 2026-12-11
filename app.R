library(shiny)
library(bslib)

source(file.path("R", "load.R"))

# Shinylive runs the app inside a Chromium-based browser. The `download`
# attribute on the button makes Chromium ignore the server-provided filename,
# so drop it and let the Content-Disposition header name the file. This is a
# no-op for a normal Shiny server.
download_button <- function(...) {
  tag <- shiny::downloadButton(...)
  tag$attribs$download <- NULL
  tag
}

# Preload a bundled example so the app (and especially the static GitHub Pages
# build) has something to show on first load. The file is resolved relative to
# the app directory, which is also the working directory in Shinylive.
example_yaml <- local({
  candidates <- c(
    file.path("examples", "journal-article.qmd"),
    file.path("examples", "preprint.qmd"),
    "test.qmd"
  )
  for (path in candidates) {
    if (file.exists(path)) {
      return(tryCatch(read_document(path)$yaml_text, error = function(e) ""))
    }
  }
  ""
})

ui <- page_sidebar(
  title = tags$span(
    "Crossref Deposit XML Generator",
    tags$span(class = "text-muted fs-6", "schema 5.5.0")
  ),
  sidebar = sidebar(
    width = 340,
    card(
      card_header("1. Source document"),
      fileInput("yaml_file", "Upload .qmd / .Rmd",
                accept = c(".qmd", ".Rmd", ".rmd", ".txt")),
      helpText("The YAML front matter is loaded automatically. Editing the",
               "YAML tab and pressing Apply updates the deposit from text.")
    ),
    card(
      card_header("2. Deposit envelope (overrides)"),
      textInput("depositor_name", "Depositor name",
                placeholder = "Defaults to YAML crossref: depositor_name"),
      textInput("depositor_email", "Depositor email",
                placeholder = "you@institution.org"),
      textInput("registrant", "Registrant",
                placeholder = "Defaults to YAML crossref: registrant"),
      textInput("batch_id", "Batch ID (min 4 chars)",
                placeholder = "Defaults to YAML crossref: batch_id"),
      textInput("timestamp", "Timestamp (YYYYMMDDHHMMSS)",
                placeholder = "Defaults to now")
    ),
    actionButton("generate", "Generate / refresh XML",
                 class = "btn-primary w-100"),
    download_button("download", "Download XML", class = "btn-success w-100 mt-2"),
    card(
      card_header("3. References"),
      radioButtons("ref_source", "Reference source",
                   choices = c("YAML references" = "yaml",
                               "BibTeX file" = "bibtex",
                               "YAML + BibTeX" = "both"),
                   selected = "yaml"),
      fileInput("bib_file", "Upload .bib",
                accept = c(".bib", ".bibtex", "text/plain")),
      helpText("BibTeX entries map onto Crossref citation fields (author,",
               "cYear, journal_title, article_title, volume, issue, first_page,",
               "doi, isbn …). Entries with no citable fields are emitted as an",
               "unstructured_citation.")
    )
  ),
  navset_card_tab(
    id = "tabs",
    nav_panel(
      "Validation",
      card(
        card_header("Generated deposit"),
        layout_columns(
          value_box(
            title = "XSD validation",
            value = textOutput("valid_title"),
            theme = "primary",
            showcase = icon("circle-check")
          ),
          value_box(
            title = "Record type",
            value = textOutput("type_title"),
            theme = "info",
            showcase = icon("file-lines")
          )
        ),
        card(
          card_header("Issues found (your checks first, then schema errors)"),
          verbatimTextOutput("issues")
        )
      )
    ),
    nav_panel(
      "XML Output",
      card(
        card_header("Deposit XML"),
        verbatimTextOutput("xml_output")
      )
    ),
    nav_panel(
      "YAML",
      card(
        card_header("Editable YAML front matter"),
        textAreaInput("yaml_editor", NULL,
                      value = example_yaml,
                      rows = 28, width = "100%",
                      resize = "both"),
        actionButton("apply_yaml", "Apply YAML", class = "btn-outline-primary")
      )
    ),
    nav_panel(
      "Instructions",
      card(
        card_header("How this maps to Crossref 5.5.0"),
        markdown("
The generator turns YAML front matter into a single-record `doi_batch`
prepared for [Crossref direct deposit](https://www.crossref.org/documentation/register-maintain-records/direct-deposit-xml/).

**Crossref deposit envelope** — put under a `crossref:` key, or use the
sidebar overrides:

```yaml
crossref:
  depositor_name: Jane Doe
  email: jane.doe@example.org
  registrant: Example University Press
  batch_id: EXUP-2026-0001
```

**Record type**

- `type: journal_article` → `<journal_article>` (needs a `journal:` with an ISSN, or a title-level DOI plus URL).
- `type: preprint` (or `posted_content`) → `<posted_content type=\"preprint\">`.

**Common fields**

| YAML | Maps to |
|---|---|
| `title`, `subtitle` | `<titles>` |
| `author:` (name / given_name+surname, orcid, roles, credit, affiliation) | `<contributors>` |
| `doi`, `url` | `<doi_data>` |
| `date`, `date_online`, `date_print`, `acceptance_date` | `<publication_date>` / `<acceptance_date>` |
| `volume`, `issue`, `pages`, `article_number` | issue/volume/pages/item_number |
| `abstract:` (multi-paragraph) | `<jats:abstract>` |
| `license:` list | `<ai:program>` license_ref |
| `free_to_read:` | `<ai:program>` free_to_read |
| `funding:` list | `<fr:program>` fundref |
| `relations:` (relationship + target) | `<rel:program>` |
| `archive:` | `<archive_locations>` |
| `references:` | `<citation_list>` |

**Structured references**

`references:` entries are turned into `<citation>` records. Use either a
free-form `unstructured:` string or any of the structured fields that
Crossref's `citation_t` accepts: `doi`, `issn`, `journal_title`, `author`,
`volume`, `issue`, `first_page`, `cYear`, `article_title`, `isbn`,
`series_title`, `volume_title`, `edition_number`, `component_number`,
`elocation_id`, plus `type:` (a Crossref citation type such as
`journal_article` or `book_chapter`).

**BibTeX references**

Upload a `.bib` file and pick a reference source. Entries are parsed and
mapped onto those same citation fields (BibTeX `year` → `cYear`, `number`
→ `issue`, `pages` → `first_page`, `journal` → `journal_title`,
`title` → `article_title`, …). Entries with nothing citable fall back to an
`unstructured_citation`. Choose *YAML + BibTeX* to append BibTeX entries to
the document's own `references:`.

**Validation** is done offline against the bundled Crossref 5.5.0 XSD
(with libxml2-compatible asserts relaxed — the three asserted business
rules are re-implemented as the checks you see on the Validation tab).
")
      )
    )
  )
)

server <- function(input, output, session) {

  yaml_text <- reactiveVal(if (nzchar(example_yaml)) example_yaml else NULL)

  observeEvent(input$yaml_file, {
    req(input$yaml_file)
    tryCatch({
      doc <- read_document(input$yaml_file$datapath)
      yaml_text(doc$yaml_text)
      updateTextAreaInput(session, "yaml_editor", value = doc$yaml_text)
      showNotification("YAML front matter loaded", type = "message")
    }, error = function(e) {
      showNotification(conditionMessage(e), type = "error")
    })
  })

  observeEvent(input$apply_yaml, {
    txt <- input$yaml_editor
    if (is_blank(txt)) {
      showNotification("No YAML text to apply.", type = "error")
      return(NULL)
    }
    tryCatch(
      parse_yaml_text(txt),
      error = function(e) {
        showNotification(conditionMessage(e), type = "error")
      }
    )
    yaml_text(txt)
  })

  parsed <- reactive({
    txt <- yaml_text()
    req(txt)
    validate(need(!is_blank(txt), "No YAML front matter yet."))
    tryCatch(parse_yaml_text(txt), error = function(e) {
      showNotification(conditionMessage(e), type = "error")
      NULL
    })
  })

  bib_refs <- reactive({
    if (is.null(input$bib_file)) return(list())
    tryCatch(
      read_bibtex(input$bib_file$datapath),
      error = function(e) {
        showNotification(conditionMessage(e), type = "error")
        list()
      }
    )
  })

  payload <- reactive({
    req(parsed())
    data <- parsed()
    input$generate
    nm <- normalize_meta(data)
    meta <- nm$meta
    src <- input$ref_source %||% "yaml"
    if (src %in% c("bibtex", "both")) {
      br <- bib_refs()
      if (length(br)) {
        meta$references <- if (identical(src, "both")) {
          c(meta$references, normalize_references(br))
        } else {
          normalize_references(br)
        }
      }
    }
    overrides <- list(
      depositor_name = input$depositor_name,
      email = input$depositor_email,
      registrant = input$registrant,
      batch_id = input$batch_id,
      timestamp = input$timestamp
    )
    envelope <- resolve_envelope(data, overrides)
    issues <- c(nm$issues, lint_meta(meta, envelope))
    built <- tryCatch(
      list(xml = build_xml(meta, envelope)),
      error = function(e) list(xml = NULL, err = conditionMessage(e))
    )
    validation <- if (is.null(built$xml)) {
      list(valid = FALSE, errors = built$err %||% "XML could not be generated.")
    } else {
      validate_xml(built$xml, xml_gen_path("schemas"))
    }
    list(
      meta = meta,
      envelope = envelope,
      issues = issues,
      xml = built$xml,
      validation = validation
    )
  })

  output$valid_title <- renderText({
    p <- payload()
    req(p)
    if (is.null(p$xml)) "n/a"
    else if (isTRUE(p$validation$valid)) "PASS" else "FAIL"
  })

  output$type_title <- renderText({
    p <- payload()
    req(p)
    p$meta$type %||% "unknown"
  })

  output$issues <- renderPrint({
    p <- payload()
    req(p)
    if (is.null(p$xml)) {
      cat("XML could not be generated.\n")
      return(invisible())
    }
    if (length(p$issues) == 0L && length(p$validation$errors) == 0L) {
      cat("No issues — deposit ready.\n")
      return(invisible())
    }
    for (i in p$issues) cat(sprintf("[%s] %s\n", toupper(i$level), i$message))
    if (!isTRUE(p$validation$valid)) {
      errs <- unique(p$validation$errors)
      errs <- errs[!grepl("Unsupported version", errs)]
      for (e in head(errs, 40)) cat(sprintf("[XSD] %s\n", e))
    }
  })

  output$xml_output <- renderPrint({
    p <- payload()
    req(p$xml)
    cat(p$xml)
  })

  output$download <- downloadHandler(
    filename = function() {
      p <- payload()
      req(p$xml)
      if (is_blank(p$meta$doi)) "crossref-deposit.xml"
      else paste0("crossref-deposit-", sub("/", "_", p$meta$doi), ".xml")
    },
    content = function(file) {
      p <- payload()
      req(p$xml)
      writeLines(p$xml, file, useBytes = TRUE)
    }
  )

  observeEvent(input$generate, {
    showNotification("Deposit regenerated (summary updated).", type = "message")
  })
}

shinyApp(ui, server)