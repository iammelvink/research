# Fills papers/<name>/data from the original research folder: Rscript R/ingest.R <research-root> <zotero-dir> [paper ...]
# Needs papers/<name>/config/source.yml, which stays out of the repository.
# Originals are only read. E-mail addresses are removed and reviewers become codes.
suppressMessages({library(xml2); library(stringi)})
for (f in c("R/util.R", "R/docx.R")) source(f, encoding = "UTF-8")
args <- commandArgs(TRUE); root <- args[1]; zotero <- args[2]
only <- if (length(args) > 2) args[-(1:2)] else paper_ids()

one <- function(...) { f <- Sys.glob(file.path(...)); stopifnot(length(f) == 1); f }
sha <- function(f) digest::digest(file = f, algo = "sha256")

copy_redacted <- function(from, to) {
  raw <- readChar(from, file.size(from), useBytes = TRUE)
  dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
  con <- xzfile(to, "wb", compression = -9); on.exit(close(con))
  writeBin(charToRaw(redact_email(raw)), con)
}

read_zip <- function(zip, name) {
  con <- unz(zip, name, "rb"); on.exit(close(con))
  stri_replace_first_regex(paste(readLines(con, encoding = "UTF-8", warn = FALSE), collapse = "\n"), "^\\x{FEFF}", "")
}
csv_text <- function(x) read.csv(text = x, colClasses = "character", encoding = "UTF-8", check.names = TRUE)

ingest_rayyan <- function(cfg, users) {
  zips <- Sys.glob(file.path(root, cfg$source$dir, "Phase1-*", "Rayyan-Exports", "All", "*.zip"))
  names_in <- lapply(zips, function(z) unzip(z, list = TRUE)$Name)
  z25 <- zips[!startsWith(basename(zips), "2026") & vapply(names_in, function(n) "articles.csv" %in% n, NA)]
  z26 <- zips[startsWith(basename(zips), "2026")]
  a25 <- csv_text(read_zip(z25, "articles.csv"))
  note <- function(x) { m <- stri_match_all_regex(x, "\\[\"(.*?)\"\\]"); vapply(m, function(k) paste(na.omit(k[, 2]), collapse = "; "), "") }
  a25 <- data.frame(article_id = sub("rayyan-", "", a25$key), title = a25$title, doi = "", year = "",
                    reason = trimws(paste(gsub("__EXR__", "", gsub("__SYSTEM[^,]*", "", a25$labels)), note(a25$notes))))
  r <- stri_split_regex(read_zip(z26, "articles.ris"), "(?m)^ER  -.*$")[[1]]; r <- r[stri_detect_fixed(r, "AN  - ")]
  tag <- function(t) { x <- stri_match_first_regex(r, paste0("(?m)^", t, "  - (.*)$"))[, 2]; x[is.na(x)] <- ""; x }
  a26 <- data.frame(article_id = sub("rayyan-", "", tag("AN")), title = tag("TI"), doi = tag("DO"), year = tag("Y1"),
                    reason = note(stri_extract_first_regex(tag("N1"), "USER-NOTES.*")))
  for (y in c(2025, 2026)) {
    log <- csv_text(read_zip(if (y == 2025) z25 else z26, "customizations_log.csv"))
    log$reviewer <- users[log$user_id]
    log <- log[order(log$created_at), c("created_at", "reviewer", "article_id", "key", "value")]
    write_table(log, raw_dir(cfg, "rayyan", sprintf("log_%d.csv", y)))
    write_table(if (y == 2025) a25 else a26, raw_dir(cfg, "rayyan", sprintf("articles_%d.csv", y)))
  }
}

# Every table row with its label text. Batches differ in layout, so the file and row are kept for tracing.
ingest_fulltext <- function(cfg) {
  files <- Sys.glob(file.path(root, cfg$source$dir, "Phase2-*", "#Work-package", "Reviewed", "*.docx"))
  rows <- do.call(rbind, lapply(files, function(f) {
    batch <- sub(".*(Batch[0-9]+).*", "\\1", basename(f))
    t <- docx_tables(f)[[1]]
    do.call(rbind, lapply(seq_along(t), function(i) {
      cells <- trimws(t[[i]])
      data.frame(batch = batch, row = i, cell = seq_along(cells), text = cells)
    }))
  }))
  # Column 4 holds long generated article summaries, not decisions.
  keep <- nzchar(rows$text) & (nchar(rows$text) < 1500 | grepl("Relevance:", rows$text))
  write_table(rows[keep, ], raw_dir(cfg, "fulltext", "cells.csv"))
}

ingest_manuscript <- function(cfg) {
  f <- file.path(root, cfg$source$clean, cfg$source$manuscript) # accepted text; the tracked copy also holds deleted tables
  stopifnot(file.exists(f)) # the clean manuscript folder is not in the repository; supply it before ingesting
  tabs <- docx_tables(f)
  for (i in seq_along(tabs)) {
    w <- max(lengths(tabs[[i]]))
    m <- do.call(rbind, lapply(tabs[[i]], function(r) trimws(c(r, rep("", w - length(r))))))
    colnames(m) <- m[1, ]; write_table(as.data.frame(m[-1, , drop = FALSE], check.names = FALSE), raw_dir(cfg, "manuscript", sprintf("word_table_%d.csv", i)))
  }
  write_table(docx_charts(f), raw_dir(cfg, "manuscript", "charts.csv"))
  p <- docx_paragraphs(f); ref <- which(tolower(p) == "references")[1]
  from <- which(grepl("^(1\\.? )?introduction$", tolower(p)))[1]; if (is.na(from)) from <- 1
  keep <- seq(from, ref - 1); keep <- keep[nzchar(p[keep]) & !grepl("https?://github|@", p[keep])]
  write_table(data.frame(paragraph = keep, text = p[keep]), raw_dir(cfg, "manuscript", "text.csv"))
  r <- p[seq(ref + 1, length(p))]; r <- r[grepl("(19|20)[0-9]{2}[a-z]?\\.", r)]
  write_table(data.frame(reference = r), raw_dir(cfg, "manuscript", "references.csv"))
}

ingest_zotero <- function(cfg) {
  tmp <- tempfile(fileext = ".sqlite"); file.copy(file.path(zotero, "zotero.sqlite"), tmp)
  db <- DBI::dbConnect(RSQLite::SQLite(), tmp, flags = RSQLite::SQLITE_RO); on.exit({DBI::dbDisconnect(db); unlink(tmp)})
  q <- "select ci.itemID as item_id, max(case f.fieldName when 'title' then v.value end) title,
        max(case f.fieldName when 'DOI' then lower(v.value) end) doi, max(case f.fieldName when 'date' then substr(v.value,1,10) end) date,
        max(case f.fieldName when 'publicationTitle' then v.value end) journal, max(case f.fieldName when 'abstractNote' then v.value end) abstract
        from collections c join collectionItems ci using(collectionID) join itemData d on d.itemID=ci.itemID join fields f using(fieldID)
        join itemDataValues v using(valueID) where c.key=? and ci.itemID not in (select itemID from deletedItems) group by ci.itemID order by ci.itemID"
  main <- DBI::dbGetQuery(db, q, params = list(cfg$source$collection)); inn <- DBI::dbGetQuery(db, q, params = list(cfg$source$included_collection))
  main$included <- main$item_id %in% inn$item_id
  au <- DBI::dbGetQuery(db, "select ic.itemID item_id, c.lastName ln from itemCreators ic join creators c using(creatorID) join creatorTypes t using(creatorTypeID) where t.creatorType='author' order by ic.itemID, ic.orderIndex")
  main$authors <- vapply(split(au$ln, factor(au$item_id, main$item_id)), function(a) paste(head(a, 3), collapse = "; "), "")[as.character(main$item_id)]
  main$abstract <- redact_email(main$abstract)
  write_table(main[names(main) != "item_id"], raw_dir(cfg, "zotero", "items.csv"))
}

users <- local({
  ids <- sort(unique(unlist(lapply(Sys.glob(file.path(root, vapply(paper_ids(), function(i) read_config(i)$source$dir, ""), "Phase1-*", "Rayyan-Exports", "All", "*.zip")), function(z)
    unique(csv_text(read_zip(z, "customizations_log.csv"))$user_id)))))
  setNames(sprintf("R%d", seq_along(ids)), ids)
})

for (id in only) {
  cfg <- read_config(id); base <- file.path(root, cfg$source$dir, cfg$source$project)
  src <- list(wos_2025 = one(base, "data_raw", "wos_2025*.txt"), wos_2026 = one(base, "data_raw", "wos_2026*.txt"),
              scopus_2025 = one(base, "data_raw", "scopus_2025*.csv"), scopus_2026 = one(base, "data_raw", "scopus_2026*.csv"))
  ext <- tools::file_ext(unlist(src)); dst <- raw_dir(cfg, "exports", paste0(names(src), ".", ext, ".xz"))
  hashes <- vapply(src, sha, ""); log <- raw_dir(cfg, "exports", "checksums.csv")
  current <- file.exists(log) && identical(read_table(log)$original_sha256, unname(hashes))
  if (!current) for (i in seq_along(src)) copy_redacted(src[[i]], dst[i])
  write_table(data.frame(file = basename(dst), original_name = basename(unlist(src)), original_bytes = file.size(unlist(src)),
                         original_sha256 = hashes, unpacked_sha256 = vapply(dst, function(f) { con <- xzfile(f, "rb"); on.exit(close(con)); digest::digest(readBin(con, "raw", 5e8), "sha256", serialize = FALSE) }, "")), log)
  file.copy(file.path(dirname(base), "01_search_logs", "exact-searches.txt"), raw_dir(cfg, "search-strings.txt"), overwrite = TRUE)
  ingest_rayyan(cfg, users); ingest_fulltext(cfg); ingest_manuscript(cfg); ingest_zotero(cfg)
  message(id, " ingested")
}
