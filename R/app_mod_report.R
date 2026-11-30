# Report and downloads tab of the app (#24, SPEC 10 point 4): the individual
# HTML report of the current result and the group table of the session.

# The group table as a file: xlsx (openxlsx, in Imports) or csv
.app_write_group <- function(group, file, format = c("xlsx", "csv")) {
  format <- match.arg(format)
  if (format == "xlsx") openxlsx::write.xlsx(group, file) else
    utils::write.csv(group, file, row.names = FALSE, fileEncoding = "UTF-8")
  invisible(file)
}


# Prints a report sent by the server: a hidden iframe gets the page and its
# print dialog is opened when it has loaded
.app_print_js <- "
Shiny.addCustomMessageHandler('mfo-print', function(m) {
  var f = document.getElementById('mfo-print-frame');
  if (f) f.remove();
  f = document.createElement('iframe');
  f.id = 'mfo-print-frame';
  f.style.position = 'fixed'; f.style.width = '0'; f.style.height = '0'; f.style.border = '0';
  f.onload = function() { f.contentWindow.focus(); f.contentWindow.print(); };
  f.srcdoc = m.html;
  document.body.appendChild(f);
});
"

.mod_report_ui <- function(id, web = FALSE) {
  ns <- shiny::NS(id)
  t <- function(key) .tr(key)
  shiny::tagList(
    # "Save as PDF": the report is written into a hidden frame and the print
    # dialog of the browser is opened on it (Jorge, 2026-11-25)
    shiny::tags$script(shiny::HTML(.app_print_js)),
    bslib::layout_columns(
      col_widths = c(4, 8),
      bslib::card(
        bslib::card_header(t("rep.report")),
        shiny::uiOutput(ns("status")),
        shiny::textInput(ns("ID"), t("res.ID")),
        shiny::helpText(t("rep.report.help")),
        bslib::layout_columns(
          .app_outline(shiny::downloadButton(ns("report"), t("rep.download_report"))),
          .app_outline(shiny::actionButton(ns("print"), t("rep.print"),
                                           icon = shiny::icon("print")))
        ),
        shiny::helpText(t("rep.print.help")),
        # Word, with officer in Suggests (Jorge, 2026-11-25); not in the
        # in-browser app, where it crashes the page (#55; Jorge, 2026-11-30)
        if (web) {
          shiny::helpText(t("rep.docx.web"))
        } else if (requireNamespace("officer", quietly = TRUE)) {
          .app_outline(shiny::downloadButton(ns("report_docx"), t("rep.download_docx")))
        } else {
          shiny::helpText(t("rep.docx.missing"))
        }
      ),
      bslib::card(
        bslib::card_header(t("res.group")),
        shiny::tableOutput(ns("group")),
        bslib::layout_columns(
          .app_outline(shiny::downloadButton(ns("group_xlsx"), t("rep.download_xlsx"))),
          .app_outline(shiny::downloadButton(ns("group_csv"), t("rep.download_csv"))),
          .app_outline(shiny::actionButton(ns("clear"), t("rep.clear")))
        ),
        shiny::helpText(t("rep.group.help"))
      )
    )
  )
}


.mod_report_server <- function(id, results, zones, group) {
  shiny::moduleServer(id, function(input, output, session) {
    t <- function(key) .tr(key)

    current <- shiny::reactive(tryCatch(results(), error = function(e) NULL))
    # zones only if computed for the current run
    current_zones <- shiny::reactive({
      z <- zones()
      a <- current()
      if (!is.null(z) && !is.null(a) && identical(z$run, a$run)) z
    })

    output$status <- shiny::renderUI({
      if (is.null(current())) shiny::div(class = "alert alert-secondary", t("res.none"))
    })

    # The participant code of the report ("" if none or invalid)
    report_id <- function() {
      id <- trimws(input$ID)
      if (nzchar(id) && !.app_valid_id(id)) {
        shiny::showNotification(t("res.ID.invalid"), type = "error")
        id <- ""
      }
      id
    }

    shiny::observeEvent(input$print, {
      a <- current()
      if (is.null(a)) {
        shiny::showNotification(t("res.none"), type = "error")
        return()
      }
      session$sendCustomMessage("mfo-print", list(
        html = .app_report(a = a, zones = current_zones(), id = report_id())))
    })

    output$report <- shiny::downloadHandler(
      filename = function() {
        id <- trimws(input$ID)
        paste0("MFO_report", if (.app_valid_id(id)) paste0("_", id), ".html")
      },
      content = function(file) {
        a <- current()
        shiny::req(a)
        .app_write_report(file, a = a, zones = current_zones(), id = report_id())
      })

    output$report_docx <- shiny::downloadHandler(
      filename = function() {
        id <- trimws(input$ID)
        paste0("MFO_report", if (.app_valid_id(id)) paste0("_", id), ".docx")
      },
      content = function(file) {
        a <- current()
        shiny::req(a)
        .app_report_docx(file, a = a, zones = current_zones(), id = report_id())
      })

    output$group <- shiny::renderTable({
      g <- group()
      shiny::req(g)
      g[, intersect(c("ID", "session", "analysis_date", "MFO_g_min", "FAT_MAX_perVO2max",
                      "FatMax_zone_lower", "FatMax_zone_upper", "method_used", "phase_cuts"),
                    names(g))]
    }, digits = 3)

    output$group_xlsx <- shiny::downloadHandler(
      filename = function() "MFO_group.xlsx",
      content = function(file) .app_write_group(group(), file, "xlsx"))
    output$group_csv <- shiny::downloadHandler(
      filename = function() "MFO_group.csv",
      content = function(file) .app_write_group(group(), file, "csv"))

    shiny::observeEvent(input$clear, group(NULL))
  })
}
