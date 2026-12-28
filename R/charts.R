# Rebuilds every data chart from study-level rows and compares it with the values embedded in the manuscript.

study_coding <- function(cfg, reports, table) {
  s <- reports[reports$included, ]; refs <- parse_references(cfg); text <- read_table(raw_dir(cfg, "manuscript", "text.csv"))$text
  spec <- cfg$coding; hook <- chart_hook(cfg)
  long <- do.call(rbind, lapply(names(spec), function(d) do.call(rbind, lapply(names(spec[[d]]), function(k) {
    c <- cited_after(text, spec[[d]][[k]]$anchor, refs, spec[[d]][[k]]$until)
    data.frame(dimension = d, category = k, study = s$study[match(c$reference_row, s$reference_row)], citation = c$citation, source = "citation list in the manuscript text")
  }))))
  if (!is.null(hook$adjust_coding)) long <- hook$adjust_coding(long, s)
  t <- table[match(s$study, table$study), ]
  add <- function(d, v, src) data.frame(dimension = d, category = v, study = s$study, citation = "", source = src)
  from <- "manuscript study table"; for (k in intersect(c("Type", "Domain", "Evidence type"), names(t))) long <- rbind(long, add(c(Type = "study_type", Domain = "domain", "Evidence type" = "evidence_type")[[k]], t[[k]], from))
  listed <- "Year" %in% names(t); rbind(long, add("year", if (listed) t$Year else ifelse(is.na(s$reference_row), substr(s$date, 1, 4), substr(refs$year[s$reference_row], 1, 4)), if (listed) from else "reference list"),
        add("full_text_domain", s$ft_domain, "full-text table"), add("full_text_research_type", s$ft_type, "full-text table"))
}

row <- function(figure, chart, series, category, rebuilt, basis) data.frame(figure, chart = as.integer(chart), series = as.integer(series), category, rebuilt = as.numeric(rebuilt), basis)
tally <- function(x, levels) as.integer(table(factor(x, levels)))

MANUSCRIPT_CHARTS <- c("chart", "series", "series_name", "position", "category", "value")
chart_hook <- function(cfg, env = list()) { e <- list2env(env, parent = globalenv()); f <- paper_dir(cfg, "config", "charts.R"); if (file.exists(f)) sys.source(f, e); e }

rebuild_charts <- function(cfg, reports, coding, tags) {
  m <- read_optional(raw_dir(cfg, "manuscript", "charts.csv"), MANUSCRIPT_CHARTS); m$chart <- as.integer(m$chart); m$series <- as.integer(m$series)
  cats <- function(c, s = 1) m$category[m$chart == c & m$series == s]
  get <- function(d) { x <- coding[coding$dimension == d, ]; x[!is.na(x$study), ] }
  s <- reports[reports$included, ]; yr <- get("year"); year <- as.integer(yr$category[match(s$study, yr$study)])
  hits <- function(p) grepl(p, s$title, ignore.case = TRUE, perl = TRUE)
  hook <- chart_hook(cfg, list(cfg = cfg, m = m, cats = cats, get = get, s = s, year = year, hits = hits, tags = tags, recorded = "recorded coding"))
  if (!is.null(hook$charts)) return(hook$charts())
  span <- seq(min(year, na.rm = TRUE), max(year, na.rm = TRUE)); row("Studies per year", 1, 1, span, tally(year, span), "reference list")
}

compare_charts <- function(cfg, rebuilt) {
  m <- read_optional(raw_dir(cfg, "manuscript", "charts.csv"), MANUSCRIPT_CHARTS); m$value <- as.numeric(m$value)
  # Word stores some category lists shorter than the axis, so values are paired by position within a series.
  rebuilt$position <- ave(seq_len(nrow(rebuilt)), rebuilt$chart, rebuilt$series, FUN = seq_along)
  hook <- chart_hook(cfg); if (!is.null(hook$adjust_charts)) m <- hook$adjust_charts(m)
  k <- match(paste(rebuilt$chart, rebuilt$series, rebuilt$position), paste(m$chart, m$series, m$position))
  rebuilt$manuscript <- m$value[k]; wide <- cfg$chart_tolerance[sub(",.*", "", rebuilt$figure)]; tol <- vapply(wide, function(w) if (is.null(w)) 0.11 else as.numeric(w), 1); if (!length(tol)) tol <- 0.11
  rebuilt$match <- ifelse(is.na(rebuilt$rebuilt), "not listed in the text", ifelse(is.na(rebuilt$manuscript), "not in chart", ifelse(abs(rebuilt$rebuilt - rebuilt$manuscript) < tol, "exact", "differs")))
  data.frame(rebuilt[c("figure", "chart", "series", "category", "manuscript", "rebuilt", "match", "basis")])
}
INK <- "#191919"; HUES <- c("#257de0", "#f47230")
# File name without extension, such as figure-04-studies-per-year.
chart_file <- function(cfg, figure) { n <- suppressWarnings(as.integer(sub("^Figure (\\d+)$", "\\1", figure))); slug(if (is.na(n)) figure else sprintf("figure-%02d %s", n, paste(cfg$figures[[figure]], collapse = ""))) }

draw_chart <- function(d, path, names = NULL) {
  names <- c(unlist(names), as.character(seq_len(max(d$series))))[seq_len(max(d$series, length(names)))]
  d <- d[!is.na(d$rebuilt), ]; d$category <- factor(d$category, unique(d$category)); d$s <- factor(names[d$series], names); panels <- length(unique(d$figure))
  years <- all(grepl("^(19|20)[0-9]{2}$", d$category)); medians <- min(d$rebuilt) > 1900; two <- panels == 1 && length(unique(d$series)) > 1; gap <- ggplot2::position_dodge(0.72)
  g <- if (years) ggplot2::ggplot(d, ggplot2::aes(category, rebuilt, fill = s)) + ggplot2::geom_col(width = 0.62, position = gap) + ggplot2::geom_text(ggplot2::aes(label = rebuilt), vjust = -0.4, size = 2.9, colour = INK, position = gap)
    else if (medians) ggplot2::ggplot(d, ggplot2::aes(rebuilt, category)) + ggplot2::geom_point(size = 3, colour = HUES[1]) + ggplot2::geom_text(ggplot2::aes(label = rebuilt), hjust = -0.35, size = 2.9, colour = INK) + ggplot2::scale_x_continuous(limits = range(d$rebuilt) + c(-1, 1.5), breaks = scales::breaks_width(2))
    else ggplot2::ggplot(d, ggplot2::aes(rebuilt, category, fill = s)) + ggplot2::geom_col(width = 0.62, position = gap) + ggplot2::geom_text(ggplot2::aes(label = rebuilt), hjust = -0.2, size = 2.9, colour = INK, position = gap) + ggplot2::scale_x_continuous(expand = ggplot2::expansion(c(0, 0.2)))
  if (years) g <- g + ggplot2::scale_y_continuous(expand = ggplot2::expansion(c(0, 0.12)))
  if (panels > 1) g <- g + ggplot2::facet_wrap(~figure, scales = "free_y", ncol = 2)
  g <- g + ggplot2::scale_fill_manual(values = grDevices::colorRampPalette(HUES)(max(2, length(names)))) + ggplot2::labs(x = NULL, y = NULL, fill = NULL) + ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(text = ggplot2::element_text(colour = INK), panel.grid.minor = ggplot2::element_blank(), legend.position = if (two) "top" else "none")
  save_plot(g, path, 7.2, if (panels > 1) 2.1 * ceiling(panels / 2) + 0.8 else if (years) 3.4 else 0.34 * nrow(d) + 1)
}
