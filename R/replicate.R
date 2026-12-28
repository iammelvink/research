# Repeats the biblioshiny session in code: import, merge, then one filter at a time.
# The filter rules are those of biblioshiny's `DTfiltered` (server.R), including its subject-category step.

import_exports <- function(cfg, year = max(rounds(cfg))) {
  files <- raw_dir(cfg, "exports", paste0(c("wos_", "scopus_"), year, c(".txt.xz", ".csv.xz")))
  key <- digest::digest(c(tools::md5sum(files), as.character(packageVersion("bibliometrix")), deparse(read_exports)))
  cache <- file.path(".cache", paste0(key, ".rds")); if (file.exists(cache)) return(readRDS(cache))
  x <- read_exports(cfg, year); dir.create(".cache", FALSE); saveRDS(x, cache); x
}

read_exports <- function(cfg, year) {
  open_xz <- function(name, ext) {
    tmp <- tempfile(fileext = paste0(".", ext)); con <- xzfile(raw_dir(cfg, "exports", paste0(name, "_", year, ".", ext, ".xz")), "rb"); on.exit(close(con))
    writeBin(readBin(con, "raw", 5e8), tmp); tmp
  }
  quiet <- function(e) { utils::capture.output(v <- suppressWarnings(suppressMessages(e))); v }
  wos <- quiet(bibliometrix::convert2df(open_xz("wos", "txt"), dbsource = "wos", format = "plaintext", remove.duplicates = FALSE))
  scopus <- quiet(bibliometrix::convert2df(open_xz("scopus", "csv"), dbsource = "scopus", format = "csv", remove.duplicates = FALSE))
  list(wos = as.data.frame(wos), scopus = as.data.frame(scopus))
}

merge_exports <- function(x) {
  utils::capture.output(m <- suppressWarnings(bibliometrix::mergeDbSources(x$wos, x$scopus, remove.duplicated = TRUE)))
  m <- as.data.frame(m); m$source_db <- m$DB_Original; m
}

has_category <- function(m) !is.na(m$WC) & nzchar(trimws(m$WC))

apply_filters <- function(m, years) {
  keep <- list(
    retraction_type_deselected = !grepl("RETRACT", m$DT),
    biblioshiny_filter = has_category(m),
    document_type_article_only = m$DT == "ARTICLE",
    publication_years = !is.na(m$PY) & m$PY >= years[1] & m$PY <= years[2])
  removed_at <- rep(NA_character_, nrow(m))
  for (s in names(keep)) removed_at[is.na(removed_at) & !keep[[s]]] <- s
  removed_at
}

is_review_by_script <- function(m) grepl("review", m$TI, ignore.case = TRUE) | grepl("review", m$DT, ignore.case = TRUE)

record_id <- function(m) trimws(ifelse(m$DB == "SCOPUS" | grepl("^2-S2|^2-s2", m$UT), tolower(m$UT), m$UT))
