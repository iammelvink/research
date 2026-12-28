# Claims with citations: synthesis-table rows and every cited sentence of the text.

CLAIM_COLUMNS <- c("item", "place", "claim", "citation", "reference_row", "study", "doi", "page", "shared_terms", "coverage", "passage")
drop_citations <- function(x) trimws(gsub("\\s+", " ", gsub("\\([^()]*(19|20)[0-9]{2}[a-z]?[^()]*\\)", "", x)))

table_claims <- function(cfg, tables, refs) {
  do.call(rbind, lapply(names(tables), function(k) {
    t <- read_table(raw_dir(cfg, "manuscript", sprintf("word_table_%s.csv", k)))
    if (k == cfg$study_table && "Rating" %in% names(t)) t <- t[is.na(t$Rating) | t$Rating == "", "Study", drop = FALSE] # only the tradition rows hold claims
    do.call(rbind, lapply(seq_len(nrow(t)), function(i) {
      row <- unlist(t[i, ]); row[is.na(row)] <- ""; cites <- split_citations(paste(row, collapse = " "))
      if (is.null(cites) || (length(row) > 1 && length(unique(row)) == 1)) return(NULL)
      data.frame(item = tables[[k]], place = sprintf("%s, row %d", tables[[k]], i), claim = drop_citations(paste(row[nzchar(row)], collapse = " | ")), cites)
    }))
  }))
}

text_claims <- function(cfg, refs) {
  t <- read_table(raw_dir(cfg, "manuscript", "text.csv"))
  do.call(rbind, lapply(seq_len(nrow(t)), function(i) {
    s <- strsplit(t$text[i], "(?<=[.])\\s+(?=[A-Z])", perl = TRUE)[[1]]
    do.call(rbind, lapply(seq_along(s), function(j) {
      c <- split_citations(s[j]); if (is.null(c) || nchar(drop_citations(s[j])) < 25) return(NULL)
      data.frame(item = "Text", place = sprintf("paragraph %s, sentence %d", t$paragraph[i], j), claim = drop_citations(s[j]), c)
    }))
  }))
}

resolve_claims <- function(claims, refs, reports) {
  hit <- Map(resolve_citation, claims$who, claims$year, MoreArgs = list(refs = refs))
  row <- vapply(hit, function(h) if (length(h) == 1) h else NA_integer_, 1L)
  i <- match(row, reports$reference_row[reports$included]); r <- reports[reports$included, ]
  data.frame(claims[c("item", "place", "claim", "citation")], reference_row = row, study = r$study[i], title = r$title[i], doi = r$doi[i])
}
