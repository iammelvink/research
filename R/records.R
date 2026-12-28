# Record-level flow: every record of the latest export gets one row and, if it left the flow, the step at which it left.

build_records <- function(cfg, x, merged, removed_at) {
  one <- function(m, db) data.frame(record_id = record_id(m), database = db, doi = m$DI, title = m$TI, year = m$PY, type = m$DT)
  all <- rbind(one(x$wos, "WOS"), one(x$scopus, "SCOPUS"))
  all$doi[is.na(all$doi)] <- ""; all$title_key <- norm_text(all$title); all$doi_key <- norm_text(all$doi)
  kept <- match(all$record_id, record_id(merged))
  all$removed_at <- ifelse(is.na(kept), "duplicate", removed_at[kept])
  k <- all[all$removed_at != "duplicate" | is.na(all$removed_at), ]
  # The surviving copy of a duplicate shares its DOI or its title.
  i <- match(all$doi_key, ifelse(k$doi_key == "", NA, k$doi_key)); i <- ifelse(is.na(i) | all$doi_key == "", match(all$title_key, k$title_key), i)
  all$duplicate_of <- ifelse(all$removed_at %in% "duplicate", k$record_id[i], NA)
  all
}

earlier_export <- function(cfg, records) {
  y <- rounds(cfg); if (length(y) < 2) return(data.frame(record_id = character(), database = character(), doi = character(), title = character(), match = character()))
  x <- lapply(c(wos = "wos", scopus = "scopus"), function(k) do.call(rbind, lapply(head(y, -1), function(i) import_exports(cfg, i)[[k]][c("DB", "UT", "DI", "TI")])))
  old <- rbind(data.frame(record_id = record_id(x$wos), database = "WOS", doi = x$wos$DI, title = x$wos$TI),
               data.frame(record_id = record_id(x$scopus), database = "SCOPUS", doi = x$scopus$DI, title = x$scopus$TI))
  old$in_latest <- old$record_id %in% records$record_id
  later <- !old$in_latest & (norm_text(old$title) %in% records$title_key)
  old$match <- ifelse(old$in_latest, "same accession number", ifelse(later, "same title, other record", sprintf("absent from the %d export", max(y))))
  old[c("record_id", "database", "doi", "title", "match")]
}

add_screening <- function(records, screened) {
  i <- match(records$title_key, screened$title_key)
  j <- link_titles(screened$title_key, records$title_key); back <- match(seq_len(nrow(records)), j); i <- ifelse(is.na(i), back, i)
  i[records$removed_at %in% "duplicate"] <- NA
  records$rayyan_round <- screened$round[i]; records$ta_decision <- screened$decision[i]; records$ta_reason <- screened$reason[i]; records$ta_reviewer <- screened$reviewer[i]
  records
}
