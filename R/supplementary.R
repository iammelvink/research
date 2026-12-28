# Supplementary screening of records that no Rayyan round covered.
# Stage 1 is a lexical gate whose recall is measured on the 2025-2026 reviewer decisions. Stage 2 is a recorded reading of what passes.

CORE <- list(
  ai = "artificial|machine-learning|learning model|algorithm|artificial intelligence|machine learning|deep learning|algorithmic|\\bai\\b|neural network|\\bllms?\\b|language model|classifier|automated decision|predictive (model|analytic|algorithm)|\\bxai\\b|data-driven",
  explain = "explain|explainab|interpretab|\\bxai\\b|transparen|counterfactual|black[- ]box|\\bshap\\b|\\blime\\b|explanation|accountab",
  value = "fairness|\\bfair\\b|unfair|algorithmic bias|discriminat(ion|ory) |discriminat(ion|ory)[.,;]|\\bbias(es|ed)?\\b|equit(y|able)|ethic|trustworth|honest|truthful|faithful|fidelity|justice|disparit")
# A record passes when it concerns AI and names explanation or a value term.
lexical_gate <- function(title, abstract) {
  t <- tolower(paste(title, ifelse(is.na(abstract), "", abstract)))
  has <- lapply(CORE, function(p) grepl(p, t, perl = TRUE))
  has$ai & (has$explain | has$value)
}

gate_performance <- function(passed, decision) {
  inc <- decision == "include"
  data.frame(screened = length(passed), reviewer_included = sum(inc), gate_kept_included = sum(passed & inc),
             recall = round(mean(passed[inc]), 3), gate_kept_excluded = sum(passed & !inc), specificity = round(mean(!passed[!inc]), 3))
}
