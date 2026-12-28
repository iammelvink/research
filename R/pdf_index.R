# Page text of the included studies' PDFs, for the reading steps. PDFs stay outside the repository.
# Usage: Rscript R/pdf_index.R <zotero-dir> <cache-dir>
for (f in c("R/util.R", "R/screening.R", "R/studies.R")) source(f, encoding = "UTF-8")
a <- commandArgs(TRUE); zotero <- a[1]; cache <- a[2]; dir.create(cache, recursive = TRUE, showWarnings = FALSE)
tmp <- tempfile(fileext = ".sqlite"); file.copy(file.path(zotero, "zotero.sqlite"), tmp)
db <- DBI::dbConnect(RSQLite::SQLite(), tmp, flags = RSQLite::SQLITE_RO)
att <- DBI::dbGetQuery(db, paste0("select c.collectionName paper, a.parentItemID item_id, (select v.value from itemData d join fields f using(fieldID) join itemDataValues v using(valueID) where d.itemID=a.parentItemID and f.fieldName='title') title, i.key, a.path from itemAttachments a join items i on i.itemID=a.itemID
  join collectionItems ci on ci.itemID=a.parentItemID join collections c using(collectionID) where a.contentType='application/pdf' and c.key in (", paste0("'", vapply(paper_ids(), function(i) read_config(i)$source$collection, ""), "'", collapse = ","), ")"))
DBI::dbDisconnect(db); unlink(tmp)
att$file <- ifelse(grepl("^storage:", att$path), file.path(zotero, "storage", att$key, sub("^storage:", "", att$path)), att$path)
att <- att[file.exists(att$file), ]; u <- att[!duplicated(att$item_id), ]
# Two of the PDFs make the text library loop, so every file is read in its own process with a time limit.
read_pages <- function(f) tryCatch(
  gsub("\\s+", " ", gsub("-\\s*\n\\s*", "", callr::r(function(f) suppressMessages(pdftools::pdf_text(f)), list(f), timeout = 20))), error = function(e) character())
cl <- parallel::makeCluster(max(2, parallel::detectCores() %/% 2)); on.exit(parallel::stopCluster(cl))
pages <- parallel::parLapplyLB(cl, u$file, read_pages); names(pages) <- u$title
saveRDS(pages, file.path(cache, "pages.rds"))
cat(length(pages), "PDFs;", sum(lengths(pages) == 0), "unreadable;", sum(vapply(pages, function(p) sum(nchar(p)), 1) < 2000), "without a text layer\n")
cat("unreadable:", paste(names(pages)[lengths(pages) == 0], collapse = " "), "\n"); print(table(att$paper))
