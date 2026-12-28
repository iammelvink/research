# Checks every paper found in papers/. Expected counts are the ones its manuscript reports (config/paper.yml).
for (id in paper_ids()) local({
  cfg <- read_config(id); out <- function(...) out_dir(cfg, file.path(...)); want <- function(...) unname(unlist(cfg$reported[c(...)])); has <- function(...) file.exists(raw_dir(cfg, ...))
  studies <- function() { s <- read_table(out("studies/reports.csv")); s$study[s$included == "TRUE"] }
  test_that(paste(id, "- the flow reproduces the reported counts"), {
    f <- read_table(out("screening/flow_counts.csv")); v <- setNames(as.integer(f$value), f$measure)
    expect_equal(unname(v[c("web_of_science", "scopus", "duplicates", "biblioshiny_filter", "non_article", "out_of_range", "rayyan_unique_titles", "reports_sought", "reports_excluded", "included")]),
      as.integer(want("wos", "scopus", "duplicates", "filter_dropped", "non_article", "out_of_range", "screened", "full_text", "ft_excluded", "included")))
  })
  test_that(paste(id, "- every record has one fate and every study one name"), {
    r <- read_table(out("screening/record_flow.csv")); expect_false(anyDuplicated(r$record_id) > 0); expect_false(any(r$removed_at %in% "duplicate" & is.na(r$duplicate_of)))
    expect_false(anyDuplicated(read_table(out("studies/reports.csv"))$study) > 0)
    open <- (is.na(r$removed_at) | r$removed_at == "biblioshiny_filter") & is.na(r$ta_decision); expect_true(all(r$passed_gate[open] == "FALSE" | !is.na(r$supplementary_decision[open])))
  })
  test_that(paste(id, "- code and biblioshiny agree record by record"), {
    f <- out("replication/exports/5_publication_years.csv"); skip_if_not(file.exists(f)); r <- read_table(out("screening/record_flow.csv")); expect_setequal(r$record_id[is.na(r$removed_at)], read_table(f)$record_id)
  })
  test_that(paste(id, "- every excluded report has a reason"), {
    w <- read_table(out("screening/report_reasons.csv")); w <- w[w$outcome %in% c("excluded", "not retrieved"), ]; expect_true(all(!is.na(w$reason)))
  })
  test_that(paste(id, "- tables and claims point to included studies"), {
    skip_if(is.null(cfg$study_table)); expect_setequal(read_table(out("studies/manuscript_study_table.csv"))$study, studies())
    c <- read_table(out("claims/claim_passages.csv")); expect_true(all(c$item %in% c("Text", unlist(cfg$claims)))); expect_true(all(na.omit(c$study) %in% studies()))
  })
  test_that(paste(id, "- every included study is cited in a body paragraph"), {
    skip_if_not(has("manuscript", "body_citations.csv")); b <- read_table(raw_dir(cfg, "manuscript", "body_citations.csv")); expect_equal(nrow(b), want("included")); expect_setequal(b$study, studies()); expect_true(all(as.integer(b$body_paragraphs) > 0))
  })
  test_that(paste(id, "- the manuscript keeps to its table limit"), { skip_if(is.null(cfg$max_tables)); expect_lte(length(Sys.glob(raw_dir(cfg, "manuscript", "word_table_*.csv"))), cfg$max_tables) })
  test_that(paste(id, "- the evidence matrix is complete"), { m <- read_table(out("evidence/evidence_matrix.csv")); expect_true(all(m$type %in% c("A", "A in part", "B"))); expect_false(any(is.na(m$files))) })
  test_that(paste(id, "- figures are vector, screenshots at least 3840 pixels wide, Word files free of pictures"), {
    f <- list.files(paper_dir(cfg), recursive = TRUE, full.names = TRUE); expect_length(grep("\\.(png|jpe?g|gif|tiff?|bmp)$", f, value = TRUE), 0); expect_true(all(grepl("\\.(svg|csv)$", grep("/figures/", f, value = TRUE))))
    for (s in grep("\\.webp$", f, value = TRUE)) expect_gte(webp_width(s), 3840)
    for (d in grep("\\.docx$", f, value = TRUE)) expect_length(grep("^word/media/", unzip(d, list = TRUE)$Name), 0)
  })
})

files <- function(pattern = "\\.(csv|md|R|yml|txt|cff|svg|ps1)$") { f <- list.files(root, recursive = TRUE, full.names = TRUE, pattern = pattern); f[!grepl("/(renv|\\.cache)/|/config/source\\.yml$", f)] }
lines_of <- function(f) readLines(f, warn = FALSE, encoding = "UTF-8")
test_that("no working label or study ID is left", {
  text <- files(); own <- text[!grepl("/(data|results|replication)/|/testthat/", text)]
  expect_equal(basename(own[vapply(own, function(f) any(grepl("\\bP[0-9]\\b", lines_of(f), perl = TRUE, useBytes = TRUE)), NA)]), character())
  expect_equal(basename(text[vapply(text, function(f) any(grepl("\\bP[0-9]-([SX][0-9]{3}|p[0-9]|Table)|\"P[0-9]\"", lines_of(f), perl = TRUE, useBytes = TRUE)), NA)]), character())
})
test_that("shared code names no paper", {
  code <- files(); code <- code[!startsWith(code, file.path(root, "papers"))]
  for (id in paper_ids()) expect_false(any(vapply(code, function(f) any(grepl(id, lines_of(f), fixed = TRUE, useBytes = TRUE)), NA)))
})
test_that("no e-mail address or local path is in any text file", {
  f <- files(); f <- f[!grepl("tests/testthat|R/util\\.R", f)]; expect_equal(basename(f[vapply(f, function(p) any(grepl(paste0(EMAIL, "|[A-Z]:[/\\\\]Users"), lines_of(p), perl = TRUE, useBytes = TRUE)), NA)]), character())
})
