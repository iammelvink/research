W <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main",
       c = "http://schemas.openxmlformats.org/drawingml/2006/chart",
       r = "http://schemas.openxmlformats.org/officeDocument/2006/relationships")

docx_part <- function(path, part) xml2::read_xml(unz(path, part, "rb"))

# Text of a node, keeping paragraph and line breaks; `Fallback` copies of drawn text are skipped.
node_text <- function(node) {
  n <- xml2::xml_find_all(node, ".//w:p | .//w:br | .//w:t[not(ancestor::mc:Fallback)]",
                          c(W, mc = "http://schemas.openxmlformats.org/markup-compatibility/2006"))
  if (!length(n)) return("")
  paste(ifelse(xml2::xml_name(n) == "t", xml2::xml_text(n), "\n"), collapse = "")
}

docx_tables <- function(path) {
  body <- docx_part(path, "word/document.xml")
  lapply(xml2::xml_find_all(body, "/w:document/w:body/w:tbl", W), function(tbl) {
    lapply(xml2::xml_find_all(tbl, "./w:tr", W), function(tr)
      vapply(xml2::xml_find_all(tr, "./w:tc", W), node_text, ""))
  })
}

docx_charts <- function(path) {
  parts <- grep("^word/charts/chart[0-9]+\\.xml$", unzip(path, list = TRUE)$Name, value = TRUE)
  parts <- parts[order(as.integer(gsub("\\D", "", parts)))]
  do.call(rbind, lapply(parts, function(p) {
    ser <- xml2::xml_find_all(docx_part(path, p), ".//c:ser", W)
    do.call(rbind, lapply(seq_along(ser), function(i) {
      points <- function(tag) {
        pt <- xml2::xml_find_all(ser[[i]], sprintf("./c:%s//c:pt", tag), W)
        setNames(xml2::xml_text(xml2::xml_find_first(pt, "./c:v", W)), xml2::xml_attr(pt, "idx"))
      }
      cat <- points("cat"); val <- points("val"); k <- names(cat)
      data.frame(chart = as.integer(gsub("\\D", "", p)), series = i, series_name = paste(points("tx"), collapse = " "),
                 position = as.integer(k) + 1L, category = unname(cat), value = as.numeric(val[k]))
    }))
  }))
}

docx_paragraphs <- function(path) {
  p <- xml2::xml_find_all(docx_part(path, "word/document.xml"), "/w:document/w:body/w:p", W)
  trimws(vapply(p, function(x) paste(xml2::xml_text(xml2::xml_find_all(x, "./w:r/w:t | ./w:hyperlink//w:t | ./w:ins//w:t | ./w:sdt//w:t", W)), collapse = ""), ""))
}
