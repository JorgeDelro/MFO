# Checks every download of the published in-browser app by clicking it as a
# user and fails if any does not give the right file (Jorge, 2026-12-01).
# Run by .github/workflows/pkgdown.yaml after the app is deployed:
#   Rscript shinylive/check_downloads.R [url] [commit sha] [inject.js]
# url defaults to the published app. With a commit sha it first waits (up to
# MFO_CHECK_WAIT_MIN minutes, default 20) until GitHub pages serves the app
# of that commit (app/COMMIT). inject.js, for a local test only, is run in
# the app before the clicks, to try a fix on the published page.
# Needs chromote and Chrome. A click on a download must give a file with the
# name of the download handler, served with its content type and with the
# right first bytes (a 404 page saved as <output-id>.html is the failure of
# links that skip the service worker). "Save as PDF" (print of a hidden
# frame) is checked by the report it loads; the print dialog is not opened.
args <- commandArgs(TRUE)
url <- if (length(args) >= 1 && nzchar(args[1])) args[1] else
  "https://jorgedelro.github.io/MFO/app/"
sha <- if (length(args) >= 2 && nzchar(args[2])) args[2] else NA
inject <- if (length(args) >= 3) readLines(args[3], warn = FALSE) else NULL
url <- sub("/?$", "/", url)

# 1. Wait until the page is the app of this commit
if (!is.na(sha)) {
  wait_min <- as.numeric(Sys.getenv("MFO_CHECK_WAIT_MIN", "20"))
  t0 <- Sys.time()
  repeat {
    served <- tryCatch(readLines(paste0(url, "COMMIT?t=", as.numeric(Sys.time())), warn = FALSE)[1],
                       error = function(e) NA)
    if (identical(served, sha)) break
    waited <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
    if (waited > wait_min) {
      stop(sprintf("%s serves commit %s, not %s, after %d min.", url, served, sha, wait_min),
           call. = FALSE)
    }
    message(sprintf("Waiting for GitHub pages to serve %s (%.0f min)", substr(sha, 1, 7), waited))
    Sys.sleep(30)
  }
}

# 2. A fresh Chrome, its own profile and download folder, removed on exit
work <- tempfile("check_downloads")
profile <- file.path(work, "profile")
downloads <- file.path(work, "downloads")
dir.create(downloads, recursive = TRUE)
# (no sandbox on the Linux runners of GitHub, where Chrome cannot create it)
chrome <- chromote::Chrome$new(args = c(chromote::default_chrome_args(),
                                        paste0("--user-data-dir=", profile),
                                        if (Sys.getenv("CI") == "true") "--no-sandbox"))
b <- chromote::ChromoteSession$new(width = 1400, height = 1000,
                                   parent = chromote::Chromote$new(browser = chrome))
on.exit({
  try(b$close(), silent = TRUE)
  try(chrome$close(), silent = TRUE)
  unlink(work, recursive = TRUE)
}, add = TRUE)
context <- b$Target$getTargetInfo()$targetInfo$browserContextId
invisible(b$parent$Browser$setDownloadBehavior(behavior = "allow", browserContextId = context,
                                     downloadPath = normalizePath(downloads)))

ev <- function(js) {
  b$Runtime$evaluate(js, returnByValue = TRUE, awaitPromise = TRUE, timeout_ = 60)$result$value
}
frame <- paste("var f = document.querySelector('iframe');",
               "var d = f && f.contentDocument; var w = f && f.contentWindow;")
in_frame <- function(js) invisible(ev(paste(frame, js)))
wait_for <- function(js, timeout = 300) {
  t0 <- Sys.time()
  repeat {
    if (isTRUE(tryCatch(in_frame(js), error = function(e) FALSE))) return(invisible(TRUE))
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > timeout) {
      stop("Timed out waiting for: ", js, call. = FALSE)
    }
    Sys.sleep(0.25)
  }
}
idle <- function() {
  Sys.sleep(0.5)
  wait_for(paste("w && w.Shiny && w.Shiny.shinyapp && w.Shiny.shinyapp.isConnected() &&",
                 "!d.documentElement.classList.contains('shiny-busy')"))
}
tab <- function(v) {
  invisible(in_frame(sprintf("d.querySelector('a[data-value=\"%s\"]').click(); true", v)))
  idle()
}
# A click of the mouse, as a user: on the centre of the element of the app.
# While another element (a notification) is on top of it, it waits (15 s at
# most) and returns FALSE if the element never got the click
click <- function(id) {
  t0 <- Sys.time()
  while (!(hit <- click_once(id)) &&
         as.numeric(difftime(Sys.time(), t0, units = "secs")) < 15) Sys.sleep(1)
  invisible(hit)
}
click_once <- function(id) {
  xy <- in_frame(sprintf(paste(
    "var e = d.getElementById('%s'); e.scrollIntoView({block: 'center'});",
    "var r = e.getBoundingClientRect(), o = f.getBoundingClientRect();",
    "var x = r.left + r.width / 2, y = r.top + r.height / 2;",
    "var hit = d.elementFromPoint(x, y);",
    "[o.left + x, o.top + y, !!hit && (hit === e || e.contains(hit))]"), id))
  if (!isTRUE(xy[[3]])) return(invisible(FALSE))
  for (type in c("mousePressed", "mouseReleased")) {
    invisible(b$Input$dispatchMouseEvent(type = type, x = xy[[1]], y = xy[[2]],
                                         button = "left", clickCount = 1))
  }
  invisible(TRUE)
}
select <- function(id, value) {
  in_frame(sprintf("d.getElementById('%s').selectize.setValue('%s'); true", id, value))
  idle()
}

# 3. The app, with the example analysed, one participant in the group table
# and the reliability of a results table
invisible(b$Page$navigate(url))
wait_for(paste("w && w.Shiny && w.Shiny.shinyapp && w.Shiny.shinyapp.isConnected() &&",
               "d.getElementById('data-read') !== null"))
idle()
# The responses to the downloads fetched by the page (through the service
# worker): content type and file name sent by the download handlers
in_frame(paste(
  "w.__mfoResponses = []; var fetch0 = w.fetch;",
  "w.fetch = function() { return fetch0.apply(this, arguments).then(function(r) {",
  "  if (r.url.indexOf('/download/') >= 0) w.__mfoResponses.push({type:",
  "    r.headers.get('content-type'), disposition: r.headers.get('content-disposition')});",
  "  return r; }); }; true"))
if (!is.null(inject)) {
  in_frame(sprintf("w.eval(%s); true",
                   jsonlite::toJSON(paste(inject, collapse = "\n"), auto_unbox = TRUE)))
}
click("data-read"); idle()
wait_for("d.getElementById('data-summary').innerText.indexOf('MFO test') >= 0")
tab("analysis"); click("analysis-run"); idle()
wait_for("d.getElementById('analysis-alerts').innerText.indexOf('Analysis done') >= 0")
tab("results")
in_frame("var i = d.getElementById('results-ID'); i.value = 'P01'; w.$(i).trigger('change'); true")
idle(); click("results-add"); idle()
results <- file.path(work, "MFO_results.csv")
set.seed(1)
mfo <- stats::rnorm(12, 0.35, 0.08)
fatmax <- stats::rnorm(12, 45, 8)
utils::write.csv(data.frame(id = rep(sprintf("P%02d", 1:12), each = 2),
                            session = rep(c("S1", "S2"), 12),
                            MFO = round(rep(mfo, each = 2) * stats::rnorm(24, 1, 0.08), 3),
                            Fatmax = round(rep(fatmax, each = 2) + stats::rnorm(24, 0, 3), 1)),
                 results, row.names = FALSE)
tab("reliability")
in_frame("d.querySelector('input[name=\"reliability-source\"][value=\"file\"]').click(); true")
idle()
input <- b$Runtime$evaluate(paste(frame, "d.getElementById('reliability-file')"))$result$objectId
invisible(b$DOM$setFileInputFiles(files = list(normalizePath(results)), objectId = input))
wait_for("d.getElementById('reliability-file_progress').innerText.indexOf('Upload complete') >= 0")
idle(); click("reliability-run"); idle()
wait_for("!!d.getElementById('reliability-fig_bland_altman_download').getAttribute('href')")

# 4. Every download; where are the tabs to open (tab, then inner tab)
types <- c(xlsx = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
           csv = "text/csv", html = "text/html", png = "image/png", pdf = "application/pdf",
           svg = "image/svg+xml")
first_bytes_ok <- function(file, ext) {
  x <- readBin(file, "raw", 2000)
  s <- rawToChar(x[x != as.raw(0)])
  switch(ext,
         xlsx = identical(x[1:2], charToRaw("PK")),
         png = identical(x[1:4], as.raw(c(0x89, 0x50, 0x4e, 0x47))),
         pdf = identical(x[1:4], charToRaw("%PDF")),
         svg = grepl("<svg", s, fixed = TRUE),
         html = grepl("<title>MFO report</title>", s, fixed = TRUE),
         csv = !grepl("<", substr(s, 1, 1), fixed = TRUE) && grepl(",", strsplit(s, "\n")[[1]][1]))
}
only <- Sys.getenv("MFO_CHECK_ONLY", ".")  # a regex of ids, to debug
check <- function(where, id, file, format = NULL) {
  if (!grepl(only, id)) return(NULL)
  for (v in where) tab(v)
  if (!is.null(format)) select(sub("_download$", "_format", id), format)
  wait_for(sprintf("!!d.getElementById('%s').getAttribute('href')", id))
  ext <- tools::file_ext(file)
  unlink(list.files(downloads, full.names = TRUE))
  in_frame("w.__mfoResponses = []; true")
  hit <- click(id)
  t0 <- Sys.time()
  got <- character(0)
  repeat {
    got <- list.files(downloads)
    if (length(got) && !any(grepl("\\.crdownload$", got))) break
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > 30) break
    Sys.sleep(0.25)
  }
  r <- in_frame("w.__mfoResponses[w.__mfoResponses.length - 1] || null")
  type <- r$type %||% NA_character_
  name_sent <- sub('.*filename="([^"]+)".*', "\\1", r$disposition %||% NA_character_)
  ok_name <- identical(got, file)
  ok_type <- !is.na(type) && startsWith(type, types[[ext]]) && identical(name_sent, file)
  ok_bytes <- ok_name && first_bytes_ok(file.path(downloads, file), ext)
  data.frame(download = paste(id, format %||% ""), expected = file, clicked = hit,
             got = if (length(got)) paste(got, collapse = " ") else "(nothing)",
             type = type %||% NA_character_, name = ok_name, header = ok_type,
             bytes = ok_bytes, ok = ok_name && ok_type && ok_bytes)
}
`%||%` <- function(a, b) if (is.null(a)) b else a
figures <- list(list(c("data", "loaded"), "data-fig_recording_download", "MFO_recording"),
                list("results", "results-fig_curve_download", "MFO_curve"),
                list("results", "results-fig_sin_download", "MFO_SIN"),
                list("reliability", "reliability-fig_bland_altman_download", "MFO_Bland_Altman"))
rows <- list(
  check(c("data", "prepare"), "data-template_test", "MFO_test_template.xlsx"),
  check(c("data", "prepare"), "data-template_results", "MFO_results_template.csv"),
  check("reliability", "reliability-template", "MFO_results_template.csv"),
  check("results", "results-steps_xlsx", "MFO_steps.xlsx"),
  check("results", "results-steps_csv", "MFO_steps.csv"),
  check("report", "report-report", "MFO_report.html"),
  check("report", "report-group_xlsx", "MFO_group.xlsx"),
  check("report", "report-group_csv", "MFO_group.csv"))
for (fg in figures) for (fmt in c("png", "pdf", "svg")) {
  rows[[length(rows) + 1]] <- check(fg[[1]], fg[[2]], paste0(fg[[3]], ".", fmt), fmt)
}

# "Save as PDF": the hidden frame gets the report; its print() is replaced
# by a probe, the dialog of the browser would stop the check
tab("report")
in_frame(paste(
  "new MutationObserver(function(ms) { ms.forEach(function(m) { m.addedNodes.forEach(function(n) {",
  "  if (n.id === 'mfo-print-frame') n.onload = function() { w.__mfoPrinted =",
  "    n.contentDocument.title + '|' + typeof n.contentWindow.print; }; }); });",
  "}).observe(d.body, {childList: true}); true"))
click("report-print")
printed <- tryCatch({
  wait_for("!!w.__mfoPrinted", timeout = 60)
  in_frame("w.__mfoPrinted")
}, error = function(e) "(nothing)")
rows[[length(rows) + 1]] <- data.frame(
  download = "report-print", expected = "MFO report|function", clicked = NA, got = printed,
  type = NA, name = NA, header = NA, bytes = NA, ok = identical(printed, "MFO report|function"))

out <- do.call(rbind, rows)
options(width = 250)
print(out[, c("download", "expected", "clicked", "got", "type", "ok")], row.names = FALSE,
      right = FALSE)
if (!all(out$ok)) {
  stop(sprintf("%d of %d downloads of %s failed.", sum(!out$ok), nrow(out), url), call. = FALSE)
}
message(sprintf("OK: the %d downloads of %s work.", nrow(out), url))
