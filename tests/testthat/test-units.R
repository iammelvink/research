test_that("text keys ignore case, accents, punctuation and the TEL symbol", {
  expect_equal(norm_text("Álvarez: ARTIFICIAL IN\u2121LIGENCE!"), "alvarezartificialintelligence")
  expect_equal(norm_text(NA), "")
})
test_that("e-mail addresses are removed", expect_equal(redact_email("write to a.b@uni.ac.za; ok"), "write to <email removed>; ok"))

test_that("filters remove each record at the first step that applies", {
  m <- data.frame(DT = c("ARTICLE", "ARTICLE; RETRACTED PUBLICATION", "ARTICLE", "ARTICLE; EARLY ACCESS", "ARTICLE"), WC = c("LAW", "LAW", NA, "LAW", "LAW"), PY = c(2020, 2020, 2020, 2026, 2026))
  expect_equal(apply_filters(m, c(1999, 2025)), c(NA, "retraction_type_deselected", "biblioshiny_filter", "document_type_article_only", "publication_years"))
})
test_that("the last Rayyan decision wins", {
  log <- data.frame(created_at = c("2", "1", "3"), article_id = c("a", "a", "b"), key = "included", value = c("1", "-1", "-1"))
  expect_equal(latest_decision(log)[c("a", "b")], c(a = "include", b = "exclude"))
})
test_that("full-text labels survive typos, quotes and conflicts", {
  expect_equal(vapply(c("Felevant ", "\u201cIrrelevant\u201d", "Relevant but include for comparative analysis"), clean_label, "", USE.NAMES = FALSE), c("relevant", "irrelevant", "relevant"))
  cells <- data.frame(batch = "Batch1", row = 2, text = c("Paper.pdf", "Relevance: \u201cRelevant\u201d", "Relevance: Irrelevant\nDomain/Sector:\nLaw\nResearch type:\nPrimary\nDimensions discussed:\nLacks focus"))
  r <- parse_batch_rows(cells); expect_equal(r$decision, "irrelevant"); expect_true(r$conflict); expect_equal(r$domain, "Law"); expect_equal(r$dimensions, "Lacks focus")
})
test_that("citations split into author and year, including repeated years", {
  c <- split_citations("shown before (Stanley et al., 2022, 2024; Roy et al., 2024a,b) and (n = 3)")
  expect_equal(c$year, c("2022", "2024", "2024a", "2024b"))
})
test_that("et al. never matches a two-author reference", {
  refs <- data.frame(surnames = c("li|li", "li|yang|fang"), year = "2025")
  expect_equal(resolve_citation("Li et al.", "2025", refs), 2L); expect_equal(resolve_citation("Li & Li", "2025", refs), 1L)
})
test_that("reference surnames drop initials and nicknames", {
  expect_equal(ref_authors("Shin, D. (Don). 2019. Toward fair algorithms."), "Shin"); expect_equal(ref_authors("Dutta, A. & Van Zyl, B.C. 2021. Title."), c("Dutta", "Van Zyl"))
})
test_that("the screening gate needs AI and an explanation or value term", {
  expect_true(lexical_gate("Fairness in machine learning", "")); expect_false(lexical_gate("Fairness in tax law", "")); expect_false(lexical_gate("Deep learning for crops", NA))
})
test_that("agreement matches a hand-worked kappa", {
  a <- rep(c("Y", "N"), c(5, 5)); b <- c("Y", "Y", "Y", "Y", "N", "N", "N", "N", "N", "Y"); expect_equal(unname(kappa2(a, b)[2:3]), c(0.8, 0.6))
})
