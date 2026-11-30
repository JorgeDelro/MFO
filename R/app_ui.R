# Interface of the app (#24): one tab per screen of SPEC 10

.app_ui <- function(request, theme = NULL, web = FALSE) {
  t <- function(key) .tr(key)
  # In-browser version (shinylive): notice on every tab, Inter from the
  # files of the page, version and commit in the footer
  header <- if (web) {
    shiny::tagList(
      shiny::tags$head(shiny::tags$link(rel = "stylesheet", href = "fonts/font.css")),
      shiny::div(class = "alert alert-info mx-3 mt-3 mb-0", role = "note",
                 id = "web-notice", t("app.web_notice"))
    )
  }
  footer <- if (web) {
    commit <- .app_commit()
    sprintf("MFO %s%s.", utils::packageVersion("MFO"),
            if (is.na(commit)) "" else sprintf(" (commit %s)", commit))
  } else {
    sprintf("MFO %s. %s", utils::packageVersion("MFO"), t("app.local"))
  }
  bslib::page_navbar(
    title = t("app.title"),
    id = "tabs",
    theme = if (is.null(theme)) bslib::bs_theme(version = 5) else theme,
    lang = "en",
    # pages scroll; filling the window squeezes the cards and their plots
    fillable = FALSE,
    bslib::nav_panel(t("tab.data"), .mod_data_ui("data"), value = "data"),
    bslib::nav_panel(t("tab.analysis"), .mod_analysis_ui("analysis"), value = "analysis"),
    bslib::nav_panel(t("tab.results"), .mod_results_ui("results"), value = "results"),
    bslib::nav_panel(t("tab.zones"), .mod_zones_ui("zones"), value = "zones"),
    bslib::nav_panel(t("tab.report"), .mod_report_ui("report", web = web), value = "report"),
    bslib::nav_panel(t("tab.reliability"), .mod_reliability_ui("reliability"),
                     value = "reliability"),
    bslib::nav_spacer(),
    # Dark mode, as in the ACWR app (Jorge, 2026-11-25)
    bslib::nav_item(bslib::input_dark_mode(id = "dark_mode", mode = "light")),
    header = header,
    footer = shiny::div(class = "text-muted small p-2",
                        footer)
  )
}
