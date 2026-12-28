norm_text <- function(x) {
  x[is.na(x)] <- ""
  gsub("[^a-z0-9]", "", tolower(stringi::stri_trans_general(stringi::stri_trans_nfkc(x), "Latin-ASCII")))
}

EMAIL <- "[A-Za-z0-9._%+'-]+@[A-Za-z0-9-]+(\\.[A-Za-z0-9-]+)+"
redact_email <- function(x) gsub(EMAIL, "<email removed>", x, perl = TRUE, useBytes = TRUE)

write_table <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  con <- file(path, "wb"); on.exit(close(con))
  write.csv(x, con, row.names = FALSE, na = "", fileEncoding = "UTF-8", eol = "\n")
  invisible(x)
}
read_table <- function(path) read.csv(path, colClasses = "character", na.strings = "", encoding = "UTF-8", check.names = FALSE)

# Every folder with papers/<name>/config/paper.yml is a paper. Nothing else needs to know its name.
paper_ids <- function() sort(basename(dirname(dirname(Sys.glob("papers/*/config/paper.yml")))))
paper_dir <- function(cfg, ...) file.path("papers", cfg$id, ...)
raw_dir <- function(cfg, ...) paper_dir(cfg, "data", ...)
out_dir <- function(cfg, first, ...) if (sub("/.*", "", first) %in% c("figures", "replication", "supplementary")) paper_dir(cfg, first, ...) else paper_dir(cfg, "results", first, ...)
read_config <- function(id) {
  f <- file.path("papers", id, "config", "paper.yml"); if (!file.exists(f)) stop("no such paper: ", id)
  cfg <- yaml::read_yaml(f); cfg$id <- id
  for (k in c("source", "claims", "coding", "items", "links", "reasons")) { f <- paper_dir(cfg, "config", paste0(k, ".yml")); if (file.exists(f)) cfg[[k]] <- yaml::read_yaml(f) }
  cfg
}
# Search rounds are read from the export names (wos_<year>.txt.xz); the latest export feeds the flow.
rounds <- function(cfg) sort(as.integer(sub("^wos_(\\d+)\\..*", "\\1", basename(Sys.glob(raw_dir(cfg, "exports", "wos_*.txt.xz"))))))
# An optional input: the table when the file exists, otherwise no rows with the same columns.
read_optional <- function(path, cols) if (file.exists(path)) read_table(path) else as.data.frame(setNames(rep(list(character()), length(cols)), cols))
slug <- function(x) gsub("^-|-$", "", gsub("[^a-z0-9]+", "-", tolower(x)))
