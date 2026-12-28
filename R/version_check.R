# Merge and filter counts under the bibliometrix version found first on the library path.
suppressMessages(library(bibliometrix)); for (f in c("R/util.R", "R/replicate.R")) source(f)
cfg <- read_config(commandArgs(TRUE)[1]); x <- import_exports(cfg); m <- merge_exports(x); r <- apply_filters(m, cfg$years)
n <- function(s) sum(r %in% s)
write_table(data.frame(bibliometrix = as.character(packageVersion("bibliometrix")), duplicates = nrow(x$wos) + nrow(x$scopus) - nrow(m),
  retraction_step = n("retraction_type_deselected") + n("biblioshiny_filter"), non_article = n("document_type_article_only"),
  out_of_range = n("publication_years"), remaining = sum(is.na(r))),
  raw_dir(cfg, "bibliometrix_versions", paste0(packageVersion("bibliometrix"), ".csv")))
