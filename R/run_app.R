#' Run the MFO Shiny app
#'
#' Opens the app of the package in the browser: load the data of one
#' participant, describe the protocol, fit the curve and download the results
#' (SPEC 10). The app only calls the functions of the package, so its results
#' are those of [read_cart()], [MFO()], [MFO_kinetics()], [MFO_zones()] and
#' [MFO_reliability()]. The data stay on your computer: the app runs locally.
#'
#' The app needs the packages \pkg{shiny} and \pkg{bslib} (in Suggests).
#'
#' @param ... further arguments to [shiny::runApp()], e.g. `port` or
#'   `launch.browser`.
#'
#' @return Called for its side effect (runs the app); returns what
#'   [shiny::runApp()] returns.
#'
#' @export
#'
#' @examples
#' if (interactive()) run_app()
run_app <- function(...) {
  shiny::runApp(MFO_app(), ...)
}


#' The MFO Shiny app as an object
#'
#' Returns the app that [run_app()] runs, as a Shiny app object, for an
#' `app.R` file (to deploy it on a Shiny server, or to compile it to
#' WebAssembly with \pkg{shinylive}). `MFO_app()` alone does not start
#' anything; printing the object at the console runs it.
#'
#' With `web = TRUE` the app is the in-browser version published at
#' <https://jorgedelro.github.io/MFO/app/>: R runs inside the browser
#' (webR), so a notice says that files are processed in the browser and never
#' uploaded, that the first visit downloads about 90 MB, and that the Word
#' report needs the local app (it does not work in WebAssembly yet, issue
#' #55). The font Inter is read from `fonts/font.css` next to `app.R` instead
#' of being downloaded. For laboratory work the local app ([run_app()]) is
#' recommended.
#'
#' @param web `FALSE` (default) for the local app; `TRUE` for the in-browser
#'   (shinylive) version.
#'
#' @return A Shiny app object (class `shiny.appobj`).
#'
#' @seealso [run_app()]
#'
#' @export
#'
#' @examples
#' if (interactive()) {
#'   app <- MFO_app()
#'   shiny::runApp(app)
#' }
MFO_app <- function(web = FALSE) {
  missing_pkgs <- c("shiny", "bslib")[!vapply(c("shiny", "bslib"), requireNamespace,
                                              logical(1), quietly = TRUE)]
  if (length(missing_pkgs) > 0) {
    stop("The app needs ", paste(missing_pkgs, collapse = " and "), ": ",
         "install.packages(c(", paste0("\"", missing_pkgs, "\"", collapse = ", "), ")).",
         call. = FALSE)
  }
  if (!is.logical(web) || length(web) != 1 || is.na(web)) {
    stop("web must be TRUE or FALSE.", call. = FALSE)
  }
  # in the browser nothing can be downloaded after the load: Inter comes
  # from the files of the page
  theme <- if (web) .app_theme(font = "files") else .app_theme_offline_safe()
  .app(theme = theme, web = web)
}


# The app object
.app <- function(theme = NULL, web = FALSE) {
  shiny::shinyApp(ui = function(request) .app_ui(request, theme, web = web),
                  server = .app_server)
}
