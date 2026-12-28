# Counts that the files support, next to the counts the manuscript reports.

flow_counts <- function(cfg, r) {
  rec <- r$records; left <- function(s) sum(rec$removed_at %in% s); s <- r$screened; rep <- r$reports; why <- r$reasons
  open <- is.na(rec$removed_at) | rec$removed_at == "biblioshiny_filter"
  titles <- !duplicated(s$title_key); inc_titles <- unique(s$title_key[s$decision == "include"])
  linked <- unique(rec$record_id[!is.na(rec$ta_decision)])
  data.frame(measure = c(
    "web_of_science", "scopus", "identified", "duplicates", "retracted_by_database_label", "biblioshiny_filter", "non_article", "out_of_range",
    "eligible_for_screening", "eligible_screened_in_rayyan", "eligible_missed_by_rayyan", "supplementary_screened_out_by_gate", "supplementary_excluded", "supplementary_awaiting_full_text",
    "rayyan_unique_titles", "rayyan_titles_outside_2026_flow", "title_abstract_excluded", "title_abstract_included", "reports_sought", "reports_not_retrieved", "reports_assessed", "reports_excluded", "included", "included_among_biblioshiny_filter"),
    value = c(sum(rec$database == "WOS"), sum(rec$database == "SCOPUS"), nrow(rec), left("duplicate"), left("retraction_type_deselected"), left("biblioshiny_filter"),
      left("document_type_article_only"), left("publication_years"), sum(open), sum(open & !is.na(rec$ta_decision)), sum(open & is.na(rec$ta_decision)),
      sum(open & is.na(rec$ta_decision) & is.na(rec$supplementary_decision)), sum(open & is.na(rec$ta_decision) & rec$supplementary_decision %in% "exclude"), sum(open & is.na(rec$ta_decision) & rec$supplementary_decision %in% "eligible for full text"),
      sum(titles), sum(titles) - length(linked), sum(titles) - length(inc_titles), length(inc_titles), nrow(rep), sum(why$outcome == "not retrieved"),
      nrow(rep) - sum(why$outcome == "not retrieved"), sum(why$outcome == "excluded"), sum(rep$included), sum(rep$included & rep$record_step %in% "biblioshiny_filter")))
}

compare_counts <- function(cfg, flow) {
  v <- setNames(flow$value, flow$measure); p <- cfg$reported
  d <- data.frame(step = c("Web of Science records", "Scopus records", "Total records", "Duplicates removed", "Labelled retracted, removed", "Dropped by Biblioshiny filter", "Non-article removed", "Outside the year range removed",
      "Title/abstract screened", "Title/abstract excluded", "Reports sought", "Reports not retrieved", "Full text excluded", "Included"),
    reported = unlist(p[c("wos", "scopus", "total", "duplicates", "retracted", "filter_dropped", "non_article", "out_of_range", "screened", "ta_excluded", "full_text", "not_retrieved", "ft_excluded", "included")]),
    supported = v[c("web_of_science", "scopus", "identified", "duplicates", "retracted_by_database_label", "biblioshiny_filter", "non_article", "out_of_range", "rayyan_unique_titles", "title_abstract_excluded", "reports_sought", "reports_not_retrieved", "reports_excluded", "included")])
  d$match <- ifelse(d$reported == d$supported, "exact", "differs"); d$note <- ""
  d$note[6] <- "Biblioshiny filter"
  d$note[9] <- sprintf("%d of %d eligible records were not screened due to overlap.", v["eligible_missed_by_rayyan"], v["eligible_for_screening"])
  rownames(d) <- NULL; d
}

draw_prisma <- function(cfg, flow, path) {
  v <- setNames(flow$value, flow$measure); f <- function(...) paste0(..., collapse = "\n")
  main <- data.frame(y = c(6, 5, 4, 3, 2, 1), text = c(
    f("Records identified: ", v["identified"], "\nWeb of Science ", v["web_of_science"], "; Scopus ", v["scopus"]),
    f("Unique eligible records: ", v["eligible_for_screening"]),
    f(sprintf("Titles screened in Rayyan (%s): ", paste(rounds(cfg), collapse = ", ")), v["rayyan_unique_titles"], "\n", v["rayyan_titles_outside_2026_flow"], " of them outside the latest eligible set"),
    f("Reports sought for retrieval: ", v["reports_sought"]), f("Reports assessed for eligibility: ", v["reports_assessed"]), f("Studies included: ", v["included"])))
  side <- data.frame(y = c(5.5, 4.5, 3.5, 2.5, 1.5), text = c(
    f("Removed before screening\nDuplicates ", v["duplicates"], "; labelled retracted ", v["retracted_by_database_label"], "\nNon-article ", v["non_article"], "; outside years: ", v["out_of_range"]),
    f("Missed by every Rayyan round: ", v["eligible_missed_by_rayyan"], "\nScreened: ", v["supplementary_screened_out_by_gate"] + v["supplementary_excluded"], " excluded\n", v["supplementary_awaiting_full_text"], " flagged, not added"),
    f("Titles excluded: ", v["title_abstract_excluded"]), f("Reports not retrieved: ", v["reports_not_retrieved"]), f("Reports excluded: ", v["reports_excluded"])))
  g <- ggplot2::ggplot() +
    ggplot2::geom_segment(data = main[-6, ], ggplot2::aes(x = 0, xend = 0, y = y - 0.3, yend = y - 0.68), arrow = grid::arrow(length = grid::unit(2, "mm"), type = "closed"), colour = "grey30") +
    ggplot2::geom_segment(data = side, ggplot2::aes(x = 0, xend = 1.02, y = y, yend = y), arrow = grid::arrow(length = grid::unit(2, "mm"), type = "closed"), colour = "grey30") +
    ggplot2::geom_tile(data = main, ggplot2::aes(0, y), width = 1.7, height = 0.6, fill = "#E8F0F8", colour = "#2F5D8A") + ggplot2::geom_text(data = main, ggplot2::aes(0, y, label = text), size = 3.1, lineheight = 0.95) +
    ggplot2::geom_tile(data = side, ggplot2::aes(1.9, y), width = 1.7, height = 0.66, fill = "white", colour = "grey45") + ggplot2::geom_text(data = side, ggplot2::aes(1.9, y, label = text), size = 2.9, lineheight = 0.95) +
    ggplot2::coord_cartesian(xlim = c(-0.9, 2.8), ylim = c(0.6, 6.4)) + ggplot2::theme_void()
  save_plot(g, path, 7.6, 7.6)
}

save_plot <- function(g, path, w, h) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  svglite::svglite(paste0(path, ".svg"), width = w, height = h, fix_text_size = FALSE); print(g); grDevices::dev.off()
}
