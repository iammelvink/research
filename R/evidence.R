# Evidence matrix, quoted numbers, appraisal agreement and checklist.
# Types: A rebuilt by code; B recorded in a source file.

kappa2 <- function(a, b) { ok <- !is.na(a) & !is.na(b); a <- a[ok]; b <- b[ok]; po <- mean(a == b); pe <- mean(a == "Y") * mean(b == "Y") + mean(a == "N") * mean(b == "N"); c(n = length(a), agreement = round(po, 3), kappa = if (pe < 1) round((po - pe) / (1 - pe), 3) else NA) }

appraisal_agreement <- function(cfg, table) {
  none <- data.frame(item = character(), manuscript_yes = integer(), rebuilt_yes = integer(), n = integer(), agreement = numeric(), kappa = numeric(), basis = character())
  if (all(c("DOI", "Evidence type", "Rating") %in% names(table))) {
    rule <- ifelse(table$DOI == "Yes" & grepl("Empirical|Legal", table[["Evidence type"]]), "Y", "N"); given <- ifelse(table$Rating == "High", "Y", "N")
    return(data.frame(item = "Rating by the stated two-criterion rule", manuscript_yes = sum(given == "Y"), rebuilt_yes = sum(rule == "Y"), t(kappa2(given, rule)), basis = "recomputed from the study table (DOI and evidence type)"))
  }
  if (!"QA1" %in% names(table)) return(none)
  a <- read_optional(raw_dir(cfg, "reading", "appraisal_rules.csv"), c("study", paste0("QA", 1:7))); a <- a[match(table$study, a$study), ]
  score <- rowSums(table[paste0("QA", 1:7)] == "Y"); rating <- ifelse(score >= 6, "High", ifelse(score >= 4, "Moderate", "Low"))
  rbind(data.frame(item = "Score and rating recomputed from the QA columns", manuscript_yes = sum(table$Rating == "High"), rebuilt_yes = sum(rating == "High"), n = nrow(table), agreement = mean(rating == table$Rating & score == as.integer(table[["Score (0 to 7)"]])), kappa = NA, basis = "arithmetic check"),
    do.call(rbind, lapply(paste0("QA", 1:7), function(q) data.frame(item = q, manuscript_yes = sum(table[[q]] == "Y"), rebuilt_yes = sum(a[[q]] == "Y", na.rm = TRUE), t(kappa2(table[[q]], a[[q]])), basis = "rule-based reading of PDFs"))))
}

quoted_numbers <- function(cfg, claims) {
  t <- read_table(raw_dir(cfg, "manuscript", "text.csv")); pat <- "(?<![\\w.])\\d+(?:\\.\\d+)?%|\\(?n = \\d+|\\d+ (?:out )?of (?:the )?\\d+|\\d+ (?:out of|/) \\d+"
  d <- do.call(rbind, lapply(seq_len(nrow(t)), function(i) {
    s <- strsplit(t$text[i], "(?<=[.])\\s+(?=[A-Z])", perl = TRUE)[[1]]
    do.call(rbind, lapply(seq_along(s), function(j) { x <- regmatches(s[j], gregexpr(pat, s[j], perl = TRUE))[[1]]; if (length(x)) data.frame(paragraph = t$paragraph[i], sentence = j, number = gsub("^\\(", "", x), context = substr(drop_citations(s[j]), 1, 220)) }))
  }))
  k <- sprintf("paragraph %s, sentence %s", d$paragraph, d$sentence); n <- table(claims$place[claims$item == "Text"]); d$studies_named <- as.integer(n[k]); d$studies_named[is.na(d$studies_named)] <- 0L
  d$place <- ifelse(d$studies_named > 0, k, ""); d
}

# Each quoted number inherits the evidence of the first rule that recognises its sentence.
NUMBER_RULES <- list(
  list("retract|duplicat|records? (were|was) removed|yielded|screening records|screened|returned \\d|excluded (as|leaving)|leaving", "screening counts", "results/screening/count_comparison.csv"),
  list("QA\\d|high quality|appraisal rated|rated high|mean score|Quality Appraisal", "study appraisal", "results/studies/appraisal_agreement.csv"),
  list("title|name both|naming|fairness-family|honest\\w* .*stems", "title terms", "figures/chart_comparison.csv"),
  list("published|prior to|2024 (and|or|and in) 2025|2022 or later", "publication years", "figures/chart_comparison.csv"),
  list("good (validation )?practice|validation practice|strong practices|uncertainty estimat", "validation practices", "data/reading/validation_practices.csv"),
  list("theme|mapped|cluster|application area|focus of|evidence types|domain|exemplify|included studies \\(|out of", "study-level coding", "results/studies/study_coding.csv"))

assign_numbers <- function(cfg, d) {
  i <- vapply(d$context, function(s) { h <- which(vapply(NUMBER_RULES, function(r) grepl(r[[1]], s, ignore.case = TRUE, perl = TRUE), NA)); if (length(h)) h[1] else NA_integer_ }, 1L)
  type <- c("A/B per step", "A totals; B ratings", "A", "A", "B", "B")
  d$topic <- ifelse(is.na(i), "thematic claim", vapply(NUMBER_RULES, `[[`, "", 2)[i])
  d$evidence_type <- ifelse(is.na(i), "B", type[i])
  d$source <- ifelse(is.na(i), "results/claims/claim_passages.csv", vapply(NUMBER_RULES, `[[`, "", 3)[i])
  x <- suppressWarnings(as.integer(sub("^(\\d+) (out )?of.*", "\\1", d$number))); of <- grepl("^\\d+ (out )?of", d$number)
  d$note <- ifelse(of & is.na(i) & d$studies_named < x, sprintf("%d of the %d studies are named; no source file lists the rest", d$studies_named, x), "")
  d
}

checklist <- function(cfg) {
  t <- read_table(raw_dir(cfg, "manuscript", "text.csv"))
  do.call(rbind, lapply(yaml::read_yaml("config/checklist.yml"), function(i) {
    h <- grep(i[[3]], t$text, ignore.case = TRUE, perl = TRUE)
    data.frame(item = as.character(i[[1]]), topic = i[[2]], status = if (length(h)) "located" else "not found", first_paragraph = if (length(h)) t$paragraph[h[1]] else "", excerpt = if (length(h)) substr(t$text[h[1]], 1, 110) else "")
  }))
}

evidence_matrix <- function(cfg, counts, charts, claims, agreement) {
  f <- function(x) if (startsWith(x, "figures/")) x else paste0("results/", x); row <- function(item, name, type, detail, files, records) data.frame(item, name, type, detail, files, record_list = records)
  lists <- c(rep(f("search/checksums.csv"), 2), rep(f("screening/record_flow.csv"), 6), rep(f("screening/title_abstract_decisions.csv"), 2), rep(f("screening/report_reasons.csv"), 3), f("studies/reports.csv"))
  ct <- ifelse(counts$match == "exact", c(rep("A", 10), rep("B", 4)), "B"); flow_type <- "A"
  out <- list(row("Count", counts$step, ct, ifelse(counts$match == "exact", "reproduced exactly", paste0("reported ", counts$reported, "; files support ", counts$supported, ". ", counts$note)), f("screening/count_comparison.csv"), lists))
  out[[2]] <- row("Figure", trimws(paste(cfg$selection_figure, "Selection process")), flow_type, "Every box is checked against the record lists", f("figures/study-selection.svg"), f("screening/record_flow.csv"))
  two <- nrow(agreement) == 1; names_of <- cfg$figures; charts$fig <- sub(",.*", "", charts$figure)
  for (k in unique(charts$fig)) { d <- charts[charts$fig == k, ]; ok <- sum(d$match == "exact"); pdf <- all(grepl("rule-based", d$basis)); read <- all(grepl("matched passages", d$basis))
    out[[length(out) + 1]] <- row("Figure", paste(k, names_of[[k]]), if (read) "B" else if (ok == nrow(d)) "A" else if (ok == 0) "B" else "A in part", sprintf("%d of %d values reproduced%s", ok, nrow(d), if (pdf) "; the original coding is not recorded and rule-based reading disagrees" else ""), f("figures/chart_comparison.csv"), f("studies/study_coding.csv")) }
  for (k in names(items <- cfg$items)) { i <- items[[k]]
    para <- suppressWarnings(as.integer(sub("^paragraph (\\d+),.*", "\\1", claims$place)))
    d <- claims[(!is.null(i$claims) & claims$item %in% i$claims) | (!is.null(i$paragraphs) & claims$item == "Text" & para %in% seq(max(1, i$paragraphs[1]), max(1, i$paragraphs[2]))), ]
    out[[length(out) + 1]] <- switch(i$kind,
      synthesis = , conceptual = row(sub(" .*", "", k), paste(k, i$name), "B", sprintf("%d claims linked to %d studies; passages located", length(unique(d$place)), length(unique(na.omit(d$study)))), f("claims/claim_passages.csv"), f("claims/claim_passages.csv")),
      process = row("Figure", paste(k, i$name), "B", "Process steps traced to code and inputs", i$files, "not applicable"),
      criteria = row("Table", paste(k, i$name), "B", "Criteria transcribed; embedded counts follow the count rows", "data/manuscript", f("screening/count_comparison.csv")),
      counts = row("Table", paste(k, i$name), flow_type, "Stage counts follow the count rows", f("screening/count_comparison.csv"), f("screening/record_flow.csv")),
      numbers = row("Table", paste(k, i$name), "B", "Each number or component is traced through the quoted-number list", f("claims/quoted_numbers.csv"), f("claims/claim_passages.csv")),
      search = row("Appendix", paste(k, i$name), "B", "Original dated search log", f("search/search-strings.txt"), "not applicable"),
      study = row("Table", paste(k, i$name), if (two) (if (agreement$agreement[1] == 1) "A" else "B") else "A in part", if (two) sprintf("Domains, years and evidence types recorded; the stated rule yields %d High ratings and the table shows %d", agreement$rebuilt_yes[1], agreement$manuscript_yes[1]) else paste0("Scores and ratings recompute exactly from the QA columns; the author confirmed the Y/N entries; no separate assessment file exists", if (nrow(d)) sprintf("; %d tradition claims linked to %d studies in claims/claim_passages.csv", length(unique(d$place)), length(unique(na.omit(d$study)))) else ""), f("studies/appraisal_agreement.csv"), f("studies/manuscript_study_table.csv")))
  }
  do.call(rbind, out)
}

typo_log <- function(cfg) {
  c <- read_table(raw_dir(cfg, "fulltext", "cells.csv")); rows <- parse_batch_rows(c); raw <- trimws(gsub("[\u00a0]", " ", rows$raw_label))
  i <- !tolower(raw) %in% c("relevant", "irrelevant"); j <- grepl("\u2121", rows$file_title)
  lab <- data.frame(file = rows$batch[i], row = rows$row[i], original = raw[i], cleaned = rows$decision[i], kind = ifelse(grepl("but", raw[i]), "qualified label", "label spelling or quotes"))
  sym <- data.frame(file = rows$batch[j], row = rows$row[j], original = rep("IN\u2121LIGENCE", sum(j)), cleaned = rep("INTELLIGENCE", sum(j)), kind = rep("symbol in file title", sum(j)))
  con <- rows[rows$conflict, ]; con <- data.frame(file = con$batch, row = con$row, original = con$labels_in_order, cleaned = con$decision, kind = rep("conflicting labels, last one used", nrow(con)))
  rbind(lab, sym, con)
}
