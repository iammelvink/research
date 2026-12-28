# Word content that stays editable: shapes for the selection diagram, charts with their own worksheet.

EMU <- 12700
word_box <- function(id, name, x, y, w, h, fill, line, lines = character(), shape = "rect") {
  esc <- function(t) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", t)))
  p <- sprintf('<w:p><w:pPr><w:spacing w:before="0" w:after="0" w:line="240" w:lineRule="auto"/></w:pPr><w:r><w:rPr>%s<w:sz w:val="18"/></w:rPr><w:t>%s</w:t></w:r></w:p>', ifelse(seq_along(lines) == 1, "<w:b/>", ""), esc(lines))
  sprintf('<wps:wsp><wps:cNvPr id="%d" name="%s"/><wps:cNvSpPr/><wps:spPr><a:xfrm><a:off x="%.0f" y="%.0f"/><a:ext cx="%.0f" cy="%.0f"/></a:xfrm><a:prstGeom prst="%s"><a:avLst/></a:prstGeom><a:solidFill><a:srgbClr val="%s"/></a:solidFill><a:ln w="6350"><a:solidFill><a:srgbClr val="%s"/></a:solidFill></a:ln></wps:spPr>%s<wps:bodyPr lIns="72000" tIns="36000" rIns="72000" bIns="36000" anchor="ctr"/></wps:wsp>',
    id, name, x * EMU, y * EMU, w * EMU, h * EMU, shape, fill, line, if (length(lines)) paste0("<wps:txbx><w:txbxContent>", paste(p, collapse = ""), "</w:txbxContent></wps:txbx>") else "")
}

# `main` boxes run down the left; `side[i]` leaves the flow after `main[i]`.
word_flow <- function(main, side, alt, w = c(225, 200), h = 66, gap = 18) {
  id <- 100; box <- function(...) { id <<- id + 1; word_box(id, ...) }; top <- (seq_along(main) - 1) * (h + gap); right <- w[1] + 32
  s <- unlist(lapply(seq_along(main), function(i) c(box(paste("Step", i), 0, top[i], w[1], h, "E8F0F8", "2F5D8A", main[[i]]),
    if (i < length(main)) box(paste("Arrow", i), w[1] / 2 - 6, top[i] + h + 2, 12, gap - 4, "404040", "404040", shape = "downArrow"),
    if (i <= length(side)) c(box(paste("Side arrow", i), w[1] + 3, top[i] + h / 2 - 6, 26, 12, "404040", "404040", shape = "rightArrow"), box(paste("Removed", i), right, top[i], w[2], h, "FFFFFF", "7F7F7F", side[[i]])))))
  size <- c(right + w[2], max(top) + h) * EMU
  sprintf('<w:p xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main" xmlns:mc="http://schemas.openxmlformats.org/markup-compatibility/2006" xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing" xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" xmlns:wpg="http://schemas.microsoft.com/office/word/2010/wordprocessingGroup" xmlns:wps="http://schemas.microsoft.com/office/word/2010/wordprocessingShape"><w:r><mc:AlternateContent><mc:Choice Requires="wpg"><w:drawing><wp:inline distT="0" distB="0" distL="0" distR="0"><wp:extent cx="%.0f" cy="%.0f"/><wp:docPr id="100" name="Study selection" descr="%s"/><wp:cNvGraphicFramePr/><a:graphic><a:graphicData uri="http://schemas.microsoft.com/office/word/2010/wordprocessingGroup"><wpg:wgp><wpg:cNvGrpSpPr/><wpg:grpSpPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="%.0f" cy="%.0f"/><a:chOff x="0" y="0"/><a:chExt cx="%.0f" cy="%.0f"/></a:xfrm></wpg:grpSpPr>%s</wpg:wgp></a:graphicData></a:graphic></wp:inline></w:drawing></mc:Choice></mc:AlternateContent></w:r></w:p>',
    size[1], size[2], alt, size[1], size[2], size[1], size[2], paste(s, collapse = ""))
}

selection_flow <- function(v) word_flow(
  list(c(paste("Records identified:", v["identified"]), paste0("Web of Science ", v["web_of_science"], "; Scopus ", v["scopus"])), c("Titles screened", v["rayyan_unique_titles"]),
       c(paste("Reports sought:", v["reports_sought"]), paste("Assessed in full text:", v["reports_assessed"])), c("Studies included", v["included"])),
  list(c(paste("Duplicates:", v["duplicates"]), paste("Labelled retracted:", v["retracted_by_database_label"]), paste("Dropped by Biblioshiny filter:", v["biblioshiny_filter"]), paste0("Non-article ", v["non_article"], "; outside years ", v["out_of_range"])),
       c("Excluded by title and abstract", v["title_abstract_excluded"]), c(paste("Not retrieved:", v["reports_not_retrieved"]), paste("Excluded at full text:", v["reports_excluded"]))),
  sprintf("Study selection from %s records to %s included studies", v["identified"], v["included"]))

word_chart <- function(d, names = NULL) {
  d <- d[!is.na(d$rebuilt), ]; d$series <- match(d$series, sort(unique(d$series))); k <- max(d$series, length(names)); names <- c(unlist(names), if (k == 1) "Studies" else paste("Series", seq_len(k)))[seq_len(k)]
  years <- all(grepl("^(19|20)[0-9]{2}$", d$category)); keep <- unique(d$category); d$category <- factor(d$category, if (years) keep else rev(keep)); d$name <- factor(names[d$series], names)
  if (min(d$rebuilt) > 1900) { # median years: points, because a bar would need a zero baseline
    g <- mschart::chart_settings(mschart::ms_linechart(d, x = "category", y = "rebuilt", group = "name"), style = "marker"); g <- mschart::chart_ax_x(g, rotation = -45); at <- "t"
  } else { g <- mschart::chart_settings(mschart::ms_barchart(d, x = "category", y = "rebuilt", group = "name"), dir = if (years) "vertical" else "horizontal", gap_width = 60); at <- "outEnd" }
  g <- mschart::chart_labels_text(mschart::chart_data_labels(g, show_val = TRUE, position = at), officer::fp_text(font.size = 9)); g <- mschart::chart_labels(g, title = NULL, xlab = "", ylab = "")
  mschart::chart_theme(g, legend_position = if (k > 1) "t" else "n", grid_major_line_x = officer::fp_border(width = 0), grid_major_line_y = officer::fp_border(color = "#E0E0E0", width = 0.5))
}
