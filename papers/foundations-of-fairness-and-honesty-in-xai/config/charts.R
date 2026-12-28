# Chart definitions of this paper. `charts()` sees: s (included studies), year, hits(), cats(), get(), tags, m and cfg.
TERMS <- c("Fairness family" = "fair|bias|discriminat|equit|parity|justice|dispar", "Explanation family" = "explain|explic|interpret|transparen|xai|black.?box",
         "Ethics and trust family" = "ethic|trust|responsib|account", "Counterfactual" = "counterfact", "Deception-related" = "decepti|misinform", "Honesty family" = "honest|truth|faithful|fidelity")

charts <- function() {
  th <- get("cross_theme"); theme_year <- year[match(th$study, s$study)]; T <- lapply(TERMS, hits)
  c5 <- cats(2); n5 <- tally(th$category, c5); n5[c5 == "Not mapped to any theme"] <- nrow(s) - length(unique(th$study))
  key <- c("Public accountability", "Healthcare trust and safety", "Ethics and governance reviews", "Bias detection and technical fairness", "Stakeholder-centred explainability", "Domain-specific predictive risk", "Recourse and causality", "Finance, work and allocation")
  any <- Reduce(`|`, T[1:3]); c8 <- cats(5)
  v8 <- c(sum(T[[6]]), sum(T[[5]]), sum(T[[4]]), sum(T[[1]] & T[[2]]), sum(!any), sum(T[[2]]), sum(T[[1]]), sum(T[[3]]))
  band <- cut(year, c(2016, 2019, 2021, 2022, 2023, 2024, 2025)); pct <- function(k) round(100 * tapply(T[[k]], band, mean))
  rbind(row("Figure 4", 1, 1, cats(1), tally(year, cats(1)), "reference list"), row("Figure 5", 2, 1, c5, n5, recorded),
    row("Figure 6", 3, 1, cats(3), vapply(key, function(k) median(theme_year[th$category == k]), 1), recorded),
    row("Figure 7", 4, 1, cats(4), tally(year, cats(4)), "reference list"), row("Figure 7", 4, 2, cats(4, 2), tally(year[s$study %in% th$study], cats(4, 2)), recorded),
    row("Figure 8", 5, 1, c8, v8, "title terms"), row("Figure 9, fairness panel", 6, 1, cats(6), pct(1), "title terms"),
    row("Figure 9, explanation panel", 7, 1, cats(7), pct(2), "title terms"), row("Figure 9, ethics panel", 8, 1, cats(8), pct(3), "title terms"))
}
