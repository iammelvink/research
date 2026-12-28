# Turns in-text citations into study identifiers.

split_citations <- function(text) {
  groups <- regmatches(text, gregexpr("\\([^()]*(19|20)[0-9]{2}[a-z]?[^()]*\\)", text))[[1]]
  parts <- trimws(unlist(strsplit(gsub("^\\(|\\)$|for examples see ", "", groups), ";")))
  out <- lapply(parts, function(p) {
    y <- regmatches(p, gregexpr("(19|20)[0-9]{2}[a-z]?(,[a-z]\\b)?", p))[[1]]; if (!length(y)) return(NULL)
    y <- unlist(lapply(y, function(v) if (grepl(",", v)) paste0(substr(v, 1, 4), c(substr(v, 5, 5), sub(".*,", "", v))) else v))
    who <- trimws(sub(",?\\s*(19|20)[0-9]{2}.*$", "", p)); if (!grepl("^\\p{Lu}", who, perl = TRUE)) return(NULL)
    data.frame(citation = paste0(who, ", ", y), who = who, year = y)
  })
  do.call(rbind, out)
}

resolve_citation <- function(who, year, refs) {
  et_al <- grepl("et al", who)
  names <- norm_text(trimws(strsplit(sub(",?\\s*et al\\.?,?", "", gsub("\\s*&\\s*", ",", who)), ",")[[1]])); names <- names[nzchar(names)]
  s <- strsplit(refs$surnames, "|", fixed = TRUE)
  ok <- vapply(s, function(a) length(a) >= length(names) && all(a[seq_along(names)] == names) && (if (et_al) length(a) >= max(3, length(names) + 1) else length(a) == length(names)), NA)
  hit <- which(ok & refs$year == year)
  if (!length(hit) && !grepl("[a-z]$", year)) hit <- which(ok & substr(refs$year, 1, 4) == year)
  hit
}

# Citations in the first bracketed list after `anchor`; `span` limits the search to the same clause.
cited_after <- function(text, anchor, refs, until = NULL) {
  p <- grep(anchor, text, perl = TRUE)[1]; if (is.na(p)) stop("anchor not found: ", anchor)
  t <- substring(text[p], regexpr(anchor, text[p], perl = TRUE))
  if (!is.null(until) && grepl(until, t, perl = TRUE)) t <- substr(t, 1, regexpr(until, t, perl = TRUE) - 1) else if (is.null(until)) {
    g <- gregexpr("\\([^()]*(19|20)[0-9]{2}[a-z]?[^()]*\\)", t)[[1]]; t <- substr(t, g[1], g[1] + attr(g, "match.length")[1])
  }
  c <- split_citations(t); hits <- Map(resolve_citation, c$who, c$year, MoreArgs = list(refs = refs))
  data.frame(citation = c$citation, reference_row = vapply(hits, function(h) if (length(h) == 1) h else NA_integer_, 1L), candidates = lengths(hits))
}
