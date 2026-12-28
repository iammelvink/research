# Full-text decisions from the reviewed batch tables.

LABELS <- c("Relevance", "Domain/Sector", "Research type", "Dimensions discussed")

clean_label <- function(x) {
  x <- tolower(trimws(gsub("[\"\u201c\u201d\u00a0]", " ", x)))
  if (grepl("^irrelevant|^not relevant", x)) "irrelevant" else if (grepl("^[rf]elevant", x)) "relevant" else NA_character_
}

field <- function(text, label) {
  others <- paste(setdiff(LABELS, label), collapse = "|")
  m <- stringi::stri_match_all_regex(text, sprintf("(?s)%s:\\s*(.*?)(?=(?:%s|Relevance|Justification):|INCLUDE ONLY|$)", label, others))[[1]][, 2]
  trimws(gsub("\\s+", " ", m))
}

parse_batch_rows <- function(cells) {
  key <- paste(cells$batch, cells$row)
  do.call(rbind, lapply(split(cells, factor(key, unique(key))), function(r) {
    text <- paste(r$text, collapse = "\n")
    raw <- field(text, "Relevance"); labels <- vapply(raw, clean_label, "", USE.NAMES = FALSE)
    if (!any(!is.na(labels))) return(NULL)
    good <- which(!is.na(labels)); last <- tail(good, 1); final_cell <- r$text[tail(grep("Relevance:", r$text), 1)]
    pick <- function(l) { v <- field(final_cell, l); v <- v[nzchar(v)]; if (length(v)) tail(v, 1) else "" }
    data.frame(batch = r$batch[1], row = as.integer(r$row[1]), file_title = trimws(r$text[1]), decision = labels[last],
               comparative_only = grepl("comparative", final_cell), labels_in_order = paste(labels[good], collapse = " > "),
               conflict = length(unique(labels[good])) > 1, raw_label = substr(raw[last], 1, 80), domain = pick("Domain/Sector"),
               research_type = pick("Research type"), dimensions = pick("Dimensions discussed"))
  }))
}

apply_link_overrides <- function(cfg, reports, fulltext, screened) {
  for (o in cfg$links) {
    i <- which(startsWith(reports$title_key, norm_text(o$title))); stopifnot(length(i) == 1)
    if (!is.null(o$screened_as)) {
      k <- which(startsWith(screened$title_key, norm_text(o$screened_as)))[1]
      reports[i, c("rayyan_id", "rayyan_round", "ta_decision", "ta_reason")] <- screened[k, c("article_id", "round", "decision", "reason")]
    }
    if (is.null(o$batch)) next
    j <- if (o$batch == "none") NA_integer_ else which(fulltext$batch == o$batch & grepl(o$file, fulltext$file_title, fixed = TRUE)); stopifnot(length(j) == 1)
    reports[i, c("ft_batch", "ft_row", "ft_decision", "ft_domain", "ft_type", "ft_dimensions")] <- fulltext[j, c("batch", "row", "decision", "domain", "research_type", "dimensions")]
  }
  reports
}

# Reports that were read at full text but are missing from the reference manager.
add_missing_reports <- function(reports, screened, fulltext) {
  passed <- screened[screened$decision %in% "include" & !duplicated(screened$title_key), ]
  new <- passed[!passed$article_id %in% reports$rayyan_id & is.na(link_titles(passed$title_key, reports$title_key)), ]
  if (!nrow(new)) return(reports)
  j <- link_fulltext(new$title_key, fulltext$file_title)
  add <- reports[rep(NA_integer_, nrow(new)), ]
  add$included <- FALSE; add$title <- new$title; add$title_key <- new$title_key
  add$rayyan_id <- new$article_id; add$rayyan_round <- new$round; add$ta_decision <- new$decision; add$ta_reason <- new$reason
  add[c("ft_batch", "ft_row", "ft_decision", "ft_domain", "ft_type", "ft_dimensions")] <- fulltext[j, c("batch", "row", "decision", "domain", "research_type", "dimensions")]
  rbind(reports, add)
}

report_reasons <- function(cfg, reports) {
  extra <- cfg$reasons
  key <- vapply(extra, function(e) norm_text(e$title), "")
  do.call(rbind, lapply(seq_len(nrow(reports)), function(i) {
    r <- reports[i, ]; e <- extra[startsWith(r$title_key, key)]
    if (length(e)) { e <- e[[1]]; type <- "recorded"; outcome <- e$outcome
    } else { type <- "recorded"; outcome <- if (r$included) "included" else "excluded"; e <- list(criterion = r$ft_dimensions, basis = paste0(r$ft_batch, ", row ", r$ft_row), page = "", passage = "", note = "") }
    data.frame(study = r$study, title = r$title, outcome = outcome, reason = e$criterion, reason_type = type, source = e$basis, page = as.character(e$page), passage = e$passage, note = e$note)
  }))
}
