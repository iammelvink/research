root <- normalizePath(file.path(testthat::test_path(), "..", ".."), winslash = "/"); setwd(root); assign("ROOT", root, globalenv())
runs <- "commandArgs\\(" # step scripts, which act when sourced
for (f in list.files("R", full.names = TRUE)) if (!any(grepl(runs, readLines(f, warn = FALSE)))) source(f, encoding = "UTF-8")
# testthat runs in its own folder, so paths start from the root. The code sits in the global environment.
local({
  f <- read_config; paper_ids <<- function() sort(basename(dirname(dirname(Sys.glob(file.path(ROOT, "papers/*/config/paper.yml"))))))
  paper_dir <<- function(cfg, ...) file.path(ROOT, "papers", cfg$id, ...); read_config <<- function(id) withr::with_dir(ROOT, f(id))
}, envir = new.env(parent = globalenv()))
# Width of a WebP image, lossless (VP8L) or extended (VP8X).
webp_width <- function(f) { b <- as.integer(readBin(f, "raw", 40)); if (b[16] == 76) 1 + b[22] + 256 * bitwAnd(b[23], 63) else if (b[16] == 88) 1 + b[25] + 256 * b[26] + 65536 * b[27] else bitwAnd(b[27] + 256 * b[28], 16383) }
