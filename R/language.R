# Language of each full text from function words on pages 2 to 4: Rscript R/language.R <cache-dir>
source("R/util.R"); library(stringi); pages <- readRDS(file.path(commandArgs(TRUE)[1], "pages.rds"))
WORDS <- list(English = c("the", "and", "of", "is", "that", "with"), Spanish = c("el", "los", "las", "que", "una", "para"), German = c("der", "und", "die", "das", "nicht"), French = c("les", "des", "est", "une", "dans"), Italian = c("di", "che", "della", "sono", "per"))
share <- t(vapply(pages, function(p) { w <- stri_extract_all_words(stri_trans_tolower(paste(head(p[-1], 3), collapse = " ")))[[1]]; vapply(WORDS, function(k) mean(w %in% k), 1) }, numeric(5)))
for (id in paper_ids()) {
  cfg <- read_config(id); r <- read_table(out_dir(cfg, "studies", "reports.csv")); s <- share[match(r$title, rownames(share)), ]
  write_table(data.frame(study = r$study, included = r$included, language = ifelse(is.na(s[, 1]), "no PDF text", colnames(s)[max.col(replace(s, is.na(s), 0), "first")]), english_share = round(s[, "English"], 3)), raw_dir(cfg, "reading", "language.csv"))
}
