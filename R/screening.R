# Title/abstract decisions from both Rayyan rounds. The last `included` value per record applies.

latest_decision <- function(log) {
  d <- log[log$key == "included", ]; d <- d[order(d$created_at), ]
  d <- d[!duplicated(d$article_id, fromLast = TRUE), ]
  setNames(c("1" = "include", "-1" = "exclude", "0" = "undecided")[d$value], d$article_id)
}

read_round <- function(cfg, round) {
  a <- read_table(raw_dir(cfg, "rayyan", sprintf("articles_%d.csv", round)))
  log <- read_table(raw_dir(cfg, "rayyan", sprintf("log_%d.csv", round)))
  d <- log[log$key == "included", ]; d <- d[order(d$created_at), ]; d <- d[!duplicated(d$article_id, fromLast = TRUE), ]
  i <- match(a$article_id, d$article_id)
  data.frame(round = round, article_id = a$article_id, title = a$title, title_key = norm_text(a$title),
             decision = unname(latest_decision(log)[a$article_id]), decided_at = d$created_at[i], reviewer = d$reviewer[i],
             reason = ifelse(is.na(a$reason), "", a$reason))
}

# Links screened titles to export records: exact normalised title first, then a long shared prefix, then a small edit distance.
link_titles <- function(keys, record_keys) {
  i <- match(keys, record_keys)
  for (k in which(is.na(i) & nchar(keys) >= 40)) {
    hit <- which(startsWith(record_keys, substr(keys[k], 1, 40)))
    if (length(hit) == 1) i[k] <- hit else {
      d <- stringdist::stringdist(keys[k], record_keys, method = "lv") / nchar(keys[k])
      if (min(d) <= 0.12) i[k] <- which.min(d)
    }
  }
  i
}
