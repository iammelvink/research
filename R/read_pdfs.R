# Writes the reading results that need the PDFs: Rscript R/read_pdfs.R <cache-dir> <paper>
for (f in c("util", "screening", "studies", "citations", "claims", "reading")) source(sprintf("R/%s.R", f), encoding = "UTF-8")
a <- commandArgs(TRUE); cfg <- read_config(a[2]); pages <- readRDS(file.path(a[1], "pages.rds"))
s <- read_table(out_dir(cfg, "studies", "reports.csv")); s$included <- s$included == "TRUE"; s$reference_row <- as.integer(s$reference_row); inc <- s[s$included, ]
has <- function(i) length(pages[[i]]) > 0 && sum(nchar(pages[[i]])) > 2000
ap <- do.call(rbind, lapply(seq_len(nrow(inc)), function(k) { i <- inc$title[k]; r <- if (has(i)) appraise(pages[[i]]) else setNames(rep(NA, 14), c(paste0("QA", 1:7), paste0("QA", 1:7, "_page"))); data.frame(study = inc$study[k], as.list(r)) }))
write_table(ap, raw_dir(cfg, "reading", "appraisal_rules.csv"))
rules <- cfg$read_rules
if (!is.null(rules)) write_table(do.call(rbind, lapply(which(vapply(inc$title, has, NA)), function(k) data.frame(study = inc$study[k], tag_terms(pages[[inc$title[k]]], get(rules$set), rules$min_hits)))), raw_dir(cfg, "reading", "term_tags.csv"))
refs <- parse_references(cfg); tables <- cfg$claims
cl <- resolve_claims(rbind(table_claims(cfg, tables, refs), text_claims(cfg, refs)), refs, s)
out <- vector("list", nrow(cl))
for (i in unique(na.omit(cl$title))) if (has(i)) {
  sn <- sentences_of(body_pages(pages[[i]])); st <- stems(sn$text); df <- table(unlist(st))
  for (k in which(cl$title %in% i)) out[[k]] <- best_passage(cl$claim[k], sn, st, df)
}
blank <- data.frame(page = NA, shared_terms = NA, coverage = NA, passage = NA)
cl <- cbind(cl, do.call(rbind, lapply(out, function(o) if (is.null(o)) blank else o)))
write_table(cl[setdiff(names(cl), "title")], raw_dir(cfg, "reading", "claim_passages.csv"))
cat(cfg$id, "claims", length(unique(cl$place)), "links", nrow(cl), "unresolved citations", sum(is.na(cl$reference_row)), "cited but not included", sum(!is.na(cl$reference_row) & is.na(cl$study)), "without passage", sum(!is.na(cl$study) & is.na(cl$page)), "\n")
