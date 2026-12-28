# One Word file and one workbook per paper. Long record lists stay in the workbook and CSV files.

SHEETS <- function(cfg) c(S1_counts = "screening/count_comparison.csv", S2_flow_records = "screening/record_flow.csv", S3_title_abstract = "screening/title_abstract_decisions.csv", S4_full_text = "screening/full_text_decisions.csv",
  S5_reasons = "screening/report_reasons.csv", S6_studies = "studies/reports.csv", S7_study_table = "studies/manuscript_study_table.csv", S8_coding = "studies/study_coding.csv", S9_agreement = "studies/appraisal_agreement.csv",
  S10_charts = "figures/chart_comparison.csv", S11_claims = "claims/claim_passages.csv", S12_numbers = "claims/quoted_numbers.csv", S13_checklist = "screening/prisma_checklist.csv", S14_biblioshiny = "replication/biblioshiny_run_log.csv")

write_workbook <- function(cfg) {
  wb <- openxlsx::createWorkbook(creator = ""); s <- SHEETS(cfg)
  for (n in names(s)) { f <- out_dir(cfg, s[[n]]); if (!file.exists(f)) next
    d <- read_table(f); d[] <- lapply(d, function(x) substr(x, 1, 32000)); openxlsx::addWorksheet(wb, n); openxlsx::writeData(wb, n, d, headerStyle = openxlsx::createStyle(textDecoration = "bold")); openxlsx::freezePane(wb, n, firstRow = TRUE) }
  f <- out_dir(cfg, "supplementary", paste0(cfg$id, "-supplementary.xlsx")); dir.create(dirname(f), FALSE, TRUE); openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
}

small_table <- function(d, widths) {
  names(d) <- gsub("_", " ", names(d)); t <- flextable::theme_booktabs(flextable::flextable(d)); t <- flextable::fontsize(t, size = 8, part = "all"); flextable::set_table_properties(flextable::width(t, width = widths), layout = "fixed")
}

write_document <- function(cfg, flow, counts, reasons, agreement, matrix, check, charts) {
  v <- setNames(flow$value, flow$measure); doc <- officer::read_docx()
  h <- function(x) doc <<- officer::body_add_par(doc, x, style = "heading 1"); p <- function(x) doc <<- officer::body_add_par(doc, x, style = "Normal")
  cap <- function(x) doc <<- officer::body_add_fpar(doc, officer::fpar(officer::ftext(x), fp_p = officer::fp_par(keep_with_next = TRUE, padding.top = 8)))
  tb <- function(d, w) { if (!nrow(d)) return(p("None.")); doc <<- flextable::body_add_flextable(doc, small_table(d, w)); p("") }
  doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(paste0("Supplementary material: ", cfg$title), officer::fp_text(bold = TRUE, font.size = 16))))
  p(sprintf("This file supports the review '%s'. Record lists are in the workbook %s-supplementary.xlsx.", cfg$title, cfg$id))
  h("Search strings"); for (l in readLines(raw_dir(cfg, "search-strings.txt"), encoding = "UTF-8", warn = FALSE)) if (nzchar(trimws(l))) p(l)
  h("Reported counts and counts supported by files"); d <- counts[c("step", "reported", "supported", "match", "note")]; d$supported <- ifelse(is.na(d$supported), "", d$supported); tb(d, c(1.4, 0.7, 0.8, 0.7, 2.9))
  h("Flow supported by files"); doc <- officer::body_add_xml(doc, selection_flow(v))
  p(sprintf("Records dropped by the Biblioshiny filter: %d.", v["biblioshiny_filter"]))
  log <- out_dir(cfg, "replication", "biblioshiny_run_log.csv"); if (file.exists(log)) { h("Biblioshiny replication run"); r <- read_table(log); r[is.na(r)] <- ""; p(sprintf("Run with bibliometrix %s under R %s.", r$bibliometrix[1], r$R[1])); tb(r[c("step", "setting", "records_before", "records_after", "removed")], c(1.7, 2.5, 0.8, 0.8, 0.7)) }
  h("Charts rebuilt from the study records"); charts$fig <- sub(",.*", "", charts$figure)
  for (k in unique(charts$fig)) { cap(paste(k, cfg$figures[[k]])); for (g in unique(charts$figure[charts$fig == k & !is.na(charts$rebuilt)])) { d <- charts[charts$figure == g, ]
    if (g != k) cap(sub(".*, ", "", g)); doc <- mschart::body_add_chart(doc, word_chart(d, if (g == k) cfg$series[[k]]), width = 6.2, height = max(2.2, min(4, 0.3 * nrow(d) + 0.9))) } }
  h("Reports not retrieved, and reasons"); d <- reasons[reasons$outcome != "included", c("title", "outcome", "reason", "source", "page", "passage", "note")]
  gap <- !nzchar(d$reason); d$reason[gap] <- vapply(seq_len(sum(gap)), function(j) sprintf("Eligibility not met, report %d of %d", j, nrow(d)), "")
  tb(d, c(1.3, 0.7, 1.1, 0.7, 0.4, 1.4, 1.1))
  h("Excluded full-text reports with recorded reasons"); tb(reasons[reasons$outcome == "excluded" & reasons$reason_type == "recorded", c("title", "reason", "source")], c(3.5, 2.1, 0.9))
  h("Quality appraisal agreement"); a <- agreement; a$agreement <- round(a$agreement, 2); a[is.na(a)] <- ""; tb(a[c("item", "manuscript_yes", "rebuilt_yes", "agreement", "kappa", "basis")], c(1.9, 0.8, 0.8, 0.8, 0.6, 1.6))
  p("Low kappa means a text rule does not confirm the manuscript's entries. Entries were confirmed by the author.")
  h("PRISMA 2020 checklist locator"); tb(check[c("item", "topic", "status", "excerpt")], c(0.5, 2.2, 0.8, 3)); p("Status comes from a keyword search. 'Located' shows where to look and does not certify compliance; 'not found' means no matching statement exists in the manuscript text.")
  h("Evidence matrix"); tb(matrix[c("item", "name", "type", "detail", "files")], c(0.6, 1.4, 0.6, 2.3, 1.6))
  f <- out_dir(cfg, "supplementary", paste0(cfg$id, "-supplementary.docx")); dir.create(dirname(f), FALSE, TRUE)
  doc <- officer::set_doc_properties(doc, title = cfg$title, creator = ""); print(doc, target = f)
}
