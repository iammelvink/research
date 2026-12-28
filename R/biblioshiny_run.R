# Drives the real biblioshiny interface in a headless browser and saves its exports and screenshots.
# Usage: Rscript R/biblioshiny_run.R <paper> [port]      Browser: CHROMOTE_CHROME, or an installed Chromium browser.
# This is a replication run. The log carries the date on which it is executed.
suppressMessages({library(bibliometrix); library(chromote)})
for (f in c("R/util.R", "R/replicate.R")) source(f, encoding = "UTF-8")
args <- commandArgs(TRUE); cfg <- read_config(args[1]); port <- if (length(args) > 1) as.integer(args[2]) else 3838L
out <- out_dir(cfg, "replication"); dir.create(file.path(out, "screenshots"), recursive = TRUE, showWarnings = FALSE)
dl <- normalizePath(tempfile("dl"), mustWork = FALSE); dir.create(dl)

inputs <- sprintf(c(wos = "wos_%d.txt", scopus = "scopus_%d.csv"), max(rounds(cfg))); names(inputs) <- c("wos", "scopus")
plain <- vapply(inputs, function(f) {
  to <- file.path(dl, f); con <- xzfile(raw_dir(cfg, "exports", paste0(f, ".xz")), "rb"); on.exit(close(con))
  writeBin(readBin(con, "raw", 5e8), to); normalizePath(to, winslash = "/")
}, "")

app <- callr::r_bg(function(port) bibliometrix::biblioshiny(port = port, launch.browser = FALSE), list(port), stdout = NULL, stderr = NULL)
b <- ChromoteSession$new(width = 1600, height = 1100)
b$Emulation$setDeviceMetricsOverride(width = 1600, height = 1100, deviceScaleFactor = 2.4, mobile = FALSE) # 3840 x 2640 pixels
js <- function(x) b$Runtime$evaluate(x, returnByValue = TRUE)$result$value
wait_for <- function(cond, limit = 600) {
  t0 <- Sys.time()
  while (!isTRUE(tryCatch(js(sprintf("!!(%s)", cond)), error = function(e) FALSE))) {
    if (difftime(Sys.time(), t0, units = "secs") > limit) { b$screenshot(file.path(out, "failure.png"), show = FALSE); stop("timed out: ", cond) }
    Sys.sleep(0.5)
  }
}
idle <- function() { Sys.sleep(1.5); wait_for("window.Shiny && !document.documentElement.classList.contains('shiny-busy')"); Sys.sleep(1) }
set <- function(id, value) { js(sprintf("(function(){var e=$('#%s');if(e[0].selectize)e[0].selectize.setValue(%s);else e.val(%s).trigger('change');})()", id, value, value)); idle() }
click <- function(id) { js(sprintf("document.getElementById('%s').click()", id)); idle() }
tab <- function(name) { js(sprintf("document.querySelector('a[data-value=\"%s\"]').click()", name)); idle() }
upload <- function(id, files) {
  root <- b$DOM$getDocument()$root$nodeId; node <- b$DOM$querySelector(root, paste0("#", id))$nodeId
  b$DOM$setFileInputFiles(as.list(files), nodeId = node); idle()
}
export <- function(select_id, button_id, name) {
  before <- list.files(dl, "Export-File"); set(select_id, "'RData'")
  wait_for(sprintf("$('#%s').is(':visible') || true", button_id)); click(button_id)
  t0 <- Sys.time()
  repeat {
    new <- setdiff(list.files(dl, "Export-File.*RData$"), before)
    if (length(new)) break
    if (difftime(Sys.time(), t0, units = "secs") > 300) stop("no export for ", name)
    Sys.sleep(0.5)
  }
  to <- file.path(dl, paste0(name, ".RData")); file.rename(file.path(dl, new[1]), to); set(select_id, "'null'")
  normalizePath(to, winslash = "/")
}
shot <- function(name) { f <- file.path(out, "screenshots", paste0(name, ".webp")); Sys.sleep(1); writeBin(jsonlite::base64_dec(b$Page$captureScreenshot(format = "webp", quality = 100)$data), f); basename(f) }
load_export <- function(f) { e <- new.env(); load(f, e); as.data.frame(e$M) }

log <- list(); lists <- list()
record <- function(step, setting, export_file, screenshot, before) {
  m <- load_export(export_file)
  lists[[step]] <<- data.frame(record_id = record_id(m), doi = m$DI, title = m$TI, year = m$PY, type = m$DT, database = if ("DB_Original" %in% names(m)) m$DB_Original else m$DB)
  write_table(lists[[step]][order(lists[[step]]$record_id), ], file.path(out, "exports", paste0(step, ".csv")))
  shown <- gsub("\\s+", " ", js("$('#textDim')[0].innerText"))
  shown <- gsub("([0-9])([A-Z])", "\\1; \\2", gsub("([a-z])([0-9])", "\\1 \\2", shown))
  log[[length(log) + 1]] <<- data.frame(run = "replication run", bibliometrix = as.character(packageVersion("bibliometrix")),
    R = as.character(getRversion()), step = step, setting = setting, records_before = before, records_after = nrow(m), removed = before - nrow(m),
    count_shown_on_screen = shown, export = paste0(step, ".csv"), screenshot = screenshot)
  message(cfg$id, " ", step, ": ", nrow(m)); nrow(m)
}

ok <- tryCatch({
  Sys.sleep(8); b$Page$navigate(sprintf("http://127.0.0.1:%d", port)); wait_for("window.Shiny && Shiny.setInputValue && document.getElementById('applyLoad')", 90)
  b$Browser$setDownloadBehavior(behavior = "allow", downloadPath = normalizePath(dl)); idle()
  saved <- c()
  for (src in c("wos", "scopus")) {
    tab("loadData"); set("load", "'import'"); set("dbsource", if (src == "wos") "'isi'" else "'scopus'"); upload("file1", plain[[src]]); click("applyLoad")
    wait_for("$('#save_file').length>0"); Sys.sleep(3); idle(); js("$('.swal2-confirm,.modal.in [data-dismiss=modal]').click()"); idle()
    name <- paste0("0_import_", src); s <- shot(name); saved[src] <- export("save_file", "collection.save", name)
    record(name, paste("import", inputs[[src]]), saved[src], s, NA)
  }
  tab("mergeData"); upload("fileMerge", unname(saved)); click("applyMerge"); Sys.sleep(3); idle(); js("$('.swal2-confirm,.modal.in [data-dismiss=modal]').click()"); idle()
  s <- shot("1_merged"); f <- export("save_fileMerge", "collection.saveMerge", "1_merged")
  n0 <- sum(vapply(lists, nrow, 1L)); n <- record("1_merged", "merge with duplicate removal", f, s, n0)
  tab("filters"); types <- unlist(jsonlite::fromJSON(js("JSON.stringify($('#selectType')[0].selectize.items)")))
  pick <- function(x) set("selectType", jsonlite::toJSON(x))
  step <- function(name, setting, before) {
    click("applyFilter"); wait_for("$('#textDim').text().length>0"); s <- shot(name)
    tab("loadData"); f <- export("save_file", "collection.save", name); r <- record(name, setting, f, s, before); tab("filters"); r
  }
  c0 <- step("2_control_apply_defaults", "press Apply with every option still selected", n)
  click("resetFilter"); tab("filters")
  keep <- types[!grepl("RETRACT", types)]; pick(keep)
  n1 <- step("3_retracted_type_deselected", paste("document types:", paste(keep, collapse = " | ")), n)
  pick("ARTICLE"); n2 <- step("4_article_only", "document type: ARTICLE", n1)
  js(sprintf("void $('#sliderPY').data('ionRangeSlider').update({from:Math.max(%d,$('#sliderPY').data('ionRangeSlider').options.min),to:%d})", cfg$years[1], cfg$years[2])); js("void $('#sliderPY').trigger('change')"); idle()
  n3 <- step("5_publication_years", sprintf("publication years %d-%d", cfg$years[1], cfg$years[2]), n2)
  TRUE
}, error = function(e) { message("FAILED ", conditionMessage(e)); FALSE })
app$kill(); try(b$close(), silent = TRUE)
if (!ok) quit(status = 1)
write_table(do.call(rbind, log), file.path(out, "biblioshiny_run_log.csv"))
steps <- c("1_merged", "3_retracted_type_deselected", "4_article_only", "5_publication_years")
for (i in seq_along(steps)[-1]) {
  gone <- lists[[steps[i - 1]]]; gone <- gone[!gone$record_id %in% lists[[steps[i]]]$record_id, ]
  write_table(gone[order(gone$record_id), ], file.path(out, "removed", paste0(steps[i], ".csv")))
}
