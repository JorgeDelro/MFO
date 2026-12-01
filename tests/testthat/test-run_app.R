# App structure (#24): the interface, in English only (Jorge, 2026-11-25)

test_that("the interface is built", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  en <- as.character(.app_ui(list(QUERY_STRING = "")))
  expect_match(en, "MFO analysis")
  expect_match(en, "Maximal fat oxidation and Fatmax")
  expect_match(en, "Protocol and analysis")
  expect_match(en, "Read data")
  expect_no_match(en, "Espa\u00f1ol")
  expect_s3_class(.app(), "shiny.appobj")
  # the local app: no notice of the in-browser version
  expect_no_match(en, "web-notice")
  expect_match(en, "The app runs on your computer")
})

# In-browser version (shinylive; Jorge, 2026-11-30): MFO_app(web = TRUE)
test_that("MFO_app() returns the app; web = TRUE is the in-browser version", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  expect_s3_class(MFO_app(web = TRUE), "shiny.appobj")
  expect_error(MFO_app(web = NA), "TRUE or FALSE")
  ui <- htmltools::renderTags(.app_ui(list(QUERY_STRING = ""), .app_theme(font = "files"),
                                      web = TRUE))
  web <- as.character(ui$html)
  expect_match(web, paste("Your files are processed in your browser and are never uploaded;",
                          "the page only downloads its own code from this site.",
                          "First visit downloads ~90 MB. Word report: use the local app."),
               fixed = TRUE)
  expect_match(as.character(ui$head), "fonts/font.css", fixed = TRUE)
  # no Word report in the browser (#55), and the local wording is not used
  expect_no_match(web, "report-report_docx")
  expect_match(web, "Word report: use the local app (MFO::run_app()).", fixed = TRUE)
  expect_no_match(web, "The app runs on your computer")
  expect_match(web, sprintf("MFO %s", utils::packageVersion("MFO")), fixed = TRUE)
  # downloads go through fetch() and a blob: the network gives the 404 page
  # of the site (Jorge, 2026-12-01); the local app keeps plain links
  head <- as.character(ui$head)
  expect_match(head, "a.shiny-download-link", fixed = TRUE)
  expect_match(head, "URL.createObjectURL", fixed = TRUE)
  expect_match(head, "'The download failed. Reload the page and try again", fixed = TRUE)
  local <- htmltools::renderTags(.app_ui(list(QUERY_STRING = "")))
  expect_no_match(as.character(local$head), "createObjectURL", fixed = TRUE)
  # the theme names Inter without downloading it
  th <- .app_theme(font = "files")
  expect_match(bslib::bs_get_variables(th, "font-family-base"), "Inter")
})

test_that("the server starts the Data module", {
  skip_if_not_installed("shiny")
  app <- new.env()
  shiny::testServer(function(input, output, session) {
    app$r <- .app_server(input, output, session)
  }, {
    session$setInputs(`data-source` = "example", `data-read` = 1)
    expect_equal(app$r$data()$cart$step_time, 20)
  })
})
