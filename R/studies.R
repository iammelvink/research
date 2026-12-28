# One row per included study: reference, Zotero item, manuscript table row, export record, screening and full-text row.

ref_authors <- function(ref) {
  a <- sub("\\s*(19|20)[0-9]{2}[a-z]?\\..*$", "", ref)
  a <- gsub("\\s*\\([^)]*\\)\\.?", "", a)
  a <- strsplit(gsub("\\s*&\\s*", ", ", a), ",\\s*")[[1]]
  initials <- grepl("^(\\p{Lu}[.\\-]?\\s?(\\p{Ll}\\.)?)+$", a, perl = TRUE) & grepl("\\.", a)
  a[!initials & nzchar(a)]
}
ref_year <- function(ref) regmatches(ref, regexpr("(19|20)[0-9]{2}[a-z]?(?=\\.)", ref, perl = TRUE))

parse_references <- function(cfg) {
  r <- read_table(raw_dir(cfg, "manuscript", "references.csv"))$reference
  data.frame(reference = r, year = vapply(r, ref_year, "", USE.NAMES = FALSE), key = norm_text(r),
             surnames = vapply(r, function(x) paste(norm_text(ref_authors(x)), collapse = "|"), "", USE.NAMES = FALSE))
}

link_by_doi_or_title <- function(doi, title_key, to_doi, to_title) {
  d <- norm_text(doi); i <- match(d, ifelse(to_doi == "", NA, to_doi)); i[d == ""] <- NA
  ifelse(is.na(i), link_titles(title_key, to_title), i)
}

# A file title contains the start of the paper title, sometimes behind an author and year prefix. The longest shared start wins.
link_fulltext <- function(title_key, file_title) {
  f <- norm_text(file_title)
  vapply(title_key, function(k) {
    for (n in seq(90, 20, by = -5)) {
      if (nchar(k) < n - 4) next
      hit <- which(grepl(substr(k, 1, n), f, fixed = TRUE)); if (length(hit)) return(hit[1])
    }
    d <- stringdist::stringdist(substr(k, 1, 45), sub("^(19|20)[0-9]{2}", "", substr(f, 1, 49)), method = "lv")
    if (min(d) <= 6) which.min(d) else NA_integer_
  }, 1L, USE.NAMES = FALSE)
}

build_reports <- function(cfg, records, screened, fulltext) {
  z <- read_table(raw_dir(cfg, "zotero", "items.csv")); z$title_key <- norm_text(z$title)
  refs <- parse_references(cfg)
  z$doi[is.na(z$doi)] <- ""
  r <- vapply(seq_len(nrow(z)), function(i) {
    d <- norm_text(z$doi[i]); hit <- if (nchar(d) > 8) which(endsWith(refs$key, d)) else integer()
    if (!length(hit)) hit <- which(grepl(substr(z$title_key[i], 1, 45), refs$key, fixed = TRUE)); if (length(hit)) hit[1] else NA_integer_
  }, 1L)
  z$reference_row <- r
  records <- records[!records$removed_at %in% "duplicate", ]
  rec <- link_by_doi_or_title(z$doi, z$title_key, records$doi_key, records$title_key)
  s <- link_titles(z$title_key, screened$title_key)
  ft <- link_fulltext(z$title_key, fulltext$file_title)
  data.frame(included = z$included == "TRUE", title = z$title, doi = z$doi, date = z$date, journal = z$journal, authors = z$authors,
             title_key = z$title_key, reference_row = r, record_id = records$record_id[rec], record_step = records$removed_at[rec], record_database = records$database[rec],
             rayyan_id = screened$article_id[s], rayyan_round = screened$round[s], ta_decision = screened$decision[s], ta_reason = screened$reason[s],
             ft_batch = fulltext$batch[ft], ft_row = fulltext$row[ft], ft_decision = fulltext$decision[ft],
             ft_domain = fulltext$domain[ft], ft_type = fulltext$research_type[ft], ft_dimensions = fulltext$dimensions[ft])
}

# A table may list its studies under a shaded row per evidence tradition; that row becomes the study's type.
ungroup_study_table <- function(t) {
  band <- is.na(t$Rating) | t$Rating == ""; if (!any(band)) return(t)
  head <- gsub("\n", " ", t$Study[band]); name <- sub(" \\(n = .*", "", head); stated <- as.integer(sub(".*?\\(n = (\\d+)\\).*", "\\1", head, perl = TRUE))
  type <- c("Primary conceptual and theoretical" = "Conceptual", "Primary empirical and quantitative" = "Quantitative", "Primary qualitative" = "Qualitative", "Primary case study" = "Case study", "Review and review qualitative" = "Review")
  g <- cumsum(band)[!band]; stopifnot(name %in% names(type), identical(stated, tabulate(g, sum(band))))
  data.frame(Study = t$Study[!band], Type = unname(type[name])[g], t[!band, setdiff(names(t), "Study")], check.names = FALSE, row.names = NULL)
}

# Links each row of the manuscript's study table to one included study. Same-author, same-year rows cannot be told apart
# from their labels; they are paired in reference order and flagged.
link_study_table <- function(cfg, reports, refs) {
  if (is.null(cfg$study_table)) return(data.frame(table_row = integer(), study = character(), Study = character()))
  t <- ungroup_study_table(read_table(raw_dir(cfg, "manuscript", sprintf("word_table_%d.csv", cfg$study_table))))
  label <- gsub("^\\(|\\)$", "", t$Study); year <- regmatches(label, gregexpr("(19|20)[0-9]{2}", label)); year <- vapply(year, function(y) if (length(y)) tail(y, 1) else "", "")
  who <- norm_text(sub(",.*", "", trimws(sub("\\s*(et al\\.?|&).*", "", sub("[,(]?\\s*\\(?(19|20)[0-9]{2}.*", "", label)))))
  inc <- which(reports$included); r <- reports[inc, ]
  au <- lapply(seq_along(inc), function(i) norm_text(c(strsplit(r$authors[i], "; ")[[1]], strsplit(refs$surnames[r$reference_row[i]], "|", fixed = TRUE)[[1]])))
  yrs <- lapply(seq_along(inc), function(i) c(substr(refs$year[r$reference_row[i]], 1, 4), substr(r$date[i], 1, 4)))
  score <- function(i, j) {
    a <- au[[j]]; first <- strsplit(r$authors[j], "; ")[[1]][1]
    s <- if (who[i] %in% c(norm_text(first), a[length(strsplit(r$authors[j], "; ")[[1]]) + 1])) 4 else if (any(endsWith(who[i], a[nchar(a) > 3])) || any(endsWith(a, who[i]))) 2 else 0
    if (!s) return(0)
    s + if (year[i] %in% yrs[[j]]) 2 else if (nzchar(year[i]) && min(abs(as.integer(year[i]) - as.integer(yrs[[j]])), na.rm = TRUE) == 1) 1 else 0
  }
  m <- outer(seq_along(label), seq_along(inc), Vectorize(score)); m0 <- m; hit <- rep(NA_integer_, length(label))
  exact <- vapply(t$Study, function(l) { c <- split_citations(l); h <- if (is.null(c)) integer() else resolve_citation(c$who[1], c$year[1], refs); if (length(h) == 1) match(h, r$reference_row) else NA_integer_ }, 1L, USE.NAMES = FALSE)
  exact[duplicated(exact) | duplicated(exact, fromLast = TRUE)] <- NA; ok <- !is.na(exact); hit[ok] <- exact[ok]; m[ok, ] <- 0; m[, exact[ok]] <- 0
  while (any(m > 2)) {
    top <- which(m == max(m), arr.ind = TRUE); top <- top[order(top[, 1], top[, 2]), , drop = FALSE][1, ]
    hit[top[1]] <- top[2]; m[top[1], ] <- 0; m[, top[2]] <- 0
  }
  left <- setdiff(seq_along(inc), hit); miss <- which(is.na(hit)); if (length(left) == 1 && length(miss) == 1) hit[miss] <- left
  tie <- vapply(seq_along(label), function(i) !is.na(hit[i]) && is.na(exact[i]) && sum(m0[i, ] == m0[i, hit[i]]) > 1, NA)
  data.frame(table_row = seq_along(label), study = r$study[hit], label_ambiguous = tie, t, check.names = FALSE)
}
