# Rule-based reading of page text. The rules below were fixed before any comparison with the manuscripts' ratings.

FAIR <- "fairness|\\bunfair|\\bfair\\b|discriminat|\\bbias(es|ed)?\\b|\\bequit(y|able)|dispar"
HONEST <- "honest|truthful|faithful|fidelity|mislead|decepti"
XAI <- "explainab|interpretab|\\bxai\\b|transparen|explanation|\\bshap\\b|\\blime\\b|counterfactual"

APPRAISAL <- list(
  QA1 = list(p = "(aim|objective|purpose|goal)s? (of|is|was|are|were)|(this|the) (paper|study|article|work|review|research|survey)( \\w+)? (aims?|examines?|investigates?|proposes?|presents?|explores?|discusses|argues?|introduces?|analy[sz]es|evaluates|provides|seeks|develops|considers|offers)|\\bwe (propose|present|introduce|investigate|argue|examine|aim|explore|develop|study|analy[sz]e|discuss|show)|research questions?", min = 1),
  QA2 = list(p = "\\bmethod(s|ology)?\\b|materials and methods|we (conducted|collected|trained|interviewed|surveyed|searched|used)|dataset|experiment|framework|semi-structured|doctrinal|systematic(ally)? (review|search)", min = 3),
  QA3 = list(p = "health|clinic|patient|medic|financ|credit|bank|lending|court|legal|judic|criminal|police|student|education|hiring|recruit|employ|public sector|government|insurance|welfare|social media|network|image|speech|language", min = 5),
  QA4 = list(p = "demographic parity|statistical parity|equali[sz]ed odds|equal opportunity|disparate (impact|treatment)|counterfactual(ly)? fair|(fairness|bias|honesty|fidelity|faithfulness|justice)( \\w+)? (is|are|as|means|refers|can be|was) |defin(e|ition)s? (of )?(fairness|bias|honesty|justice|fidelity|faithfulness)|(fairness|bias|fidelity|faithfulness) (metric|measure|criteri|definition)", min = 2),
  QA5 = list(p = "\\bresults?\\b|findings|table \\d|figure \\d|fig\\. ?\\d|we (find|found|show)|evidence|argu(e|ment)", min = 5),
  QA6 = list(p = "limitations? (of|in|to|is|are|include)|(study|work|paper|approach|review|research|analysis)( has| have|'s|’s)?( \\w+){0,2} limitations?|\\blimitations\\b\\W+(this|our|the|first|although|while|there|despite)|(our|this) (study|work|approach|method) (is|was) limited|threats to validity", min = 1))

count_hits <- function(t, p) sum(lengths(regmatches(t, gregexpr(p, t, ignore.case = TRUE, perl = TRUE))))
body_pages <- function(pages) { r <- grep("\\bReferences\\b|\\bREFERENCES\\b|\\bBibliography\\b", pages); last <- if (length(r) && max(r) > length(pages) / 2) min(r[r > length(pages) / 2]) else length(pages); pages[seq_len(last)] }
first_page <- function(pages, p) { h <- grep(p, pages, ignore.case = TRUE, perl = TRUE); if (length(h)) h[1] else NA_integer_ }

appraise <- function(pages) {
  b <- body_pages(pages); t <- b
  yes <- vapply(APPRAISAL, function(q) count_hits(t, q$p) >= q$min, NA)
  value <- count_hits(t, FAIR) + count_hits(t, HONEST); xai <- count_hits(t, XAI)
  yes <- c(yes, QA7 = value >= 8 && xai >= 8)
  at <- c(vapply(APPRAISAL, function(q) first_page(b, q$p), 1L), QA7 = first_page(b, XAI))
  c(setNames(ifelse(yes, "Y", "N"), names(yes)), setNames(at, paste0(names(at), "_page")))
}

PRACTICES <- c(
  "Protocol, code or data reporting" = "github\\.com|gitlab|zenodo|osf\\.io|(code|data|protocol)( \\w+){0,4} (is|are) (publicly |openly |freely )?available",
  "External validation" = "external(ly)? validat|external (test|cohort|dataset|data set)",
  "Explanation validation" = "(evaluat|validat|assess)\\w*( \\w+){0,4} (explanations?|explainability|attributions?|saliency|faithfulness|fidelity)",
  "Metric formula reporting" = "(demographic parity|statistical parity|equali[sz]ed odds|equal opportunity|disparate impact)( \\w+){0,8} ?(=|:=|defined as)",
  "Statistical uncertainty" = "confidence intervals?|bootstrap|95% ?CI|standard error")

MECHANISMS <- c(
  "Impact assessment and documentation" = "impact assessment|model cards?|datasheets? for",
  "Audit" = "\\baudit(s|ing|or|ors|ed)?\\b", "Public participation" = "public (participation|consultation)|stakeholder (participation|engagement|consultation)|participatory",
  "Human oversight" = "human oversight|human[- ]in[- ]the[- ]loop", "Governance checklists" = "checklists?|\\bALTAI\\b", "Certification or conformity" = "certification|conformity assessment")

tag_terms <- function(pages, rules, min_hits) {
  b <- body_pages(pages); n <- vapply(rules, function(p) count_hits(b, p), 1)
  data.frame(category = names(rules), hits = n, supported = n >= min_hits, first_page = vapply(rules, function(p) first_page(b, p), 1L), row.names = NULL)
}

sentences_of <- function(pages) {
  s <- lapply(seq_along(pages), function(i) { x <- strsplit(pages[i], "(?<=[.!?])\\s+(?=[A-Z])", perl = TRUE)[[1]]; data.frame(page = rep(i, length(x)), text = x) })
  s <- do.call(rbind, s); s[nchar(s$text) > 50 & nchar(s$text) < 700, ]
}
stems <- function(x) lapply(strsplit(tolower(gsub("[^A-Za-z ]", " ", x)), "\\s+"), function(w) unique(SnowballC::wordStem(w[nchar(w) > 3])))

# The closest sentence by inverse-document-frequency weighted overlap with the claim.
best_passage <- function(claim, s, s_stems, df) {
  q <- stems(claim)[[1]]; w <- log(1 + length(s_stems) / df[q]); w[is.na(w)] <- 0
  if (!any(w > 0)) return(NULL)
  score <- vapply(s_stems, function(d) sum(w[q %in% d]) / sqrt(length(d) + 5), 1); i <- which.max(score)
  words <- strsplit(trimws(s$text[i]), "\\s+")[[1]]
  data.frame(page = s$page[i], shared_terms = paste(q[q %in% s_stems[[i]]], collapse = " "), coverage = round(sum(w[q %in% s_stems[[i]]]) / sum(w), 2),
             passage = paste0(paste(head(words, 25), collapse = " "), if (length(words) > 25) " ..." else ""))
}
