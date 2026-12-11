xml_gen_root <- local({
  root <- NULL
  if (sys.nframe() >= 1L) {
    for (i in rev(seq_len(sys.nframe()))) {
      ofile <- get0("ofile", envir = sys.frame(i), inherits = FALSE)
      if (!is.null(ofile)) { root <- ofile; break }
    }
  }
  if (is.null(root)) root <- file.path(getwd(), "R", "load.R")
  root <- dirname(dirname(normalizePath(root, mustWork = FALSE)))
  # In Shinylive the app files live in a virtual filesystem; fall back to the
  # working directory (which is the app directory) if the source path did not
  # resolve to a tree containing the schemas.
  if (!dir.exists(file.path(root, "schemas"))) {
    wd <- normalizePath(getwd(), mustWork = FALSE)
    if (dir.exists(file.path(wd, "schemas"))) root <- wd
  }
  root
})

xml_gen_path <- function(...) file.path(xml_gen_root, ...)

suppressPackageStartupMessages({
  library(xml2)
  library(yaml)
})

for (m in c("helpers", "parse", "bibtex", "meta", "lint", "build", "validate")) {
  source(xml_gen_path("R", paste0(m, ".R")), local = FALSE)
}
rm(m)
