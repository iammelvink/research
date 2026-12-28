# Registers for one paper: every exported record, every screened title, every full-text report and every included study.

# Included studies are named as the manuscript cites them, other reports by title.
study_labels <- function(reports, table) {
  l <- gsub("^\\(|\\)$", "", table$Study)[match(reports$study, table$study)]
  l[is.na(l)] <- reports$title[is.na(l)]; make.unique(l, sep = " ")
}

build_registers <- function(cfg) {
  x <- import_exports(cfg); m <- merge_exports(x); removed <- apply_filters(m, cfg$years)
  screened <- do.call(rbind, lapply(rounds(cfg), function(y) read_round(cfg, y)))
  records <- add_screening(build_records(cfg, x, m, removed), screened)
  fulltext <- parse_batch_rows(read_table(raw_dir(cfg, "fulltext", "cells.csv")))
  reports <- add_missing_reports(apply_link_overrides(cfg, build_reports(cfg, records, screened, fulltext), fulltext, screened), screened, fulltext)
  reports <- reports[order(!reports$included, reports$reference_row, reports$title_key), ]
  reports <- cbind(study = as.character(seq_len(nrow(reports))), reports)
  table <- link_study_table(cfg, reports, parse_references(cfg)); label <- study_labels(reports, table)
  table$study <- label[match(table$study, reports$study)]; reports$study <- label
  records$abstract <- c(x$wos$AB, x$scopus$AB)[match(records$record_id, c(record_id(x$wos), record_id(x$scopus)))]
  records$passed_gate <- lexical_gate(records$title, records$abstract); judged <- !is.na(records$ta_decision)
  gate <- gate_performance(records$passed_gate[judged], records$ta_decision[judged])
  s <- read_optional(raw_dir(cfg, "supplementary_decisions.csv"), c("record_id", "decision", "reason")); i <- match(records$record_id, s$record_id)
  records$supplementary_decision <- s$decision[i]; records$supplementary_reason <- s$reason[i]
  list(gate = gate, table = table, reasons = report_reasons(cfg, reports), records = records, screened = screened, fulltext = fulltext, reports = reports, earlier = earlier_export(cfg, records))
}

save_registers <- function(cfg, r) {
  drop <- function(d) d[setdiff(names(d), c("title_key", "doi_key", "abstract", "item_id", "article_id", "rayyan_id"))]
  write_table(drop(r$records), out_dir(cfg, "screening", "record_flow.csv")); write_table(drop(r$screened), out_dir(cfg, "screening", "title_abstract_decisions.csv"))
  write_table(r$fulltext, out_dir(cfg, "screening", "full_text_decisions.csv")); write_table(drop(r$reports), out_dir(cfg, "studies", "reports.csv"))
  write_table(r$reasons, out_dir(cfg, "screening", "report_reasons.csv")); write_table(r$table, out_dir(cfg, "studies", "manuscript_study_table.csv"))
  write_table(r$earlier, out_dir(cfg, "search", "records_2025_in_2026.csv"))
}
