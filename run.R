# Rebuilds every paper found in papers/, or only those named: Rscript run.R [paper ...]
MODULES <- c("util", "replicate", "screening", "supplementary", "fulltext", "records", "studies", "citations", "claims", "build", "flow", "charts", "evidence", "native", "supplement")

run_paper <- function(id) {
  for (f in MODULES) source(sprintf("R/%s.R", f), encoding = "UTF-8")
  cfg <- read_config(id); r <- build_registers(cfg); save_registers(cfg, r); put <- function(d, f) write_table(d, out_dir(cfg, f))
  for (f in c("search-strings.txt", "exports/checksums.csv")) if (file.exists(raw_dir(cfg, f))) file.copy(raw_dir(cfg, f), out_dir(cfg, "search", basename(f)), overwrite = TRUE)

  flow <- flow_counts(cfg, r); counts <- compare_counts(cfg, flow); put(flow, "screening/flow_counts.csv"); put(counts, "screening/count_comparison.csv"); draw_prisma(cfg, flow, out_dir(cfg, "figures", "study-selection"))

  coding <- study_coding(cfg, r$reports, r$table); tags <- read_optional(raw_dir(cfg, "reading", "term_tags.csv"), c("study", "category", "supported"))
  charts <- compare_charts(cfg, rebuild_charts(cfg, r$reports, coding, tags)); put(coding, "studies/study_coding.csv"); put(charts, "figures/chart_comparison.csv")
  for (k in unique(sub(",.*", "", charts$figure))) draw_chart(charts[sub(",.*", "", charts$figure) == k, ], out_dir(cfg, "figures", chart_file(cfg, k)), cfg$series[[k]])

  claims <- read_optional(raw_dir(cfg, "reading", "claim_passages.csv"), CLAIM_COLUMNS); numbers <- assign_numbers(cfg, quoted_numbers(cfg, claims)); agreement <- appraisal_agreement(cfg, r$table)
  put(claims, "claims/claim_passages.csv"); put(numbers, "claims/quoted_numbers.csv"); put(agreement, "studies/appraisal_agreement.csv")
  check <- checklist(cfg); put(check, "screening/prisma_checklist.csv"); matrix <- evidence_matrix(cfg, counts, charts, claims, agreement)
  put(matrix, "evidence/evidence_matrix.csv"); put(typo_log(cfg), "evidence/typos.csv"); put(r$gate, "evidence/screening_gate_performance.csv")
  write_workbook(cfg); write_document(cfg, flow, counts, r$reasons, agreement, matrix, check, charts)
  id
}

source("R/util.R"); ids <- commandArgs(TRUE); if (!length(ids)) ids <- paper_ids(); if (!length(ids)) stop("papers/ holds no paper")
unknown <- setdiff(ids, paper_ids()); if (length(unknown)) stop("no such paper: ", paste(unknown, collapse = ", "))
cl <- parallel::makeCluster(min(length(ids), max(1, parallel::detectCores() %/% 2))); parallel::clusterExport(cl, "MODULES")
done <- tryCatch(parallel::parLapplyLB(cl, ids, run_paper), finally = parallel::stopCluster(cl))
cat("Built:", unlist(done), sep = "\n")
