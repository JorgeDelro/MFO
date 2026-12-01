# Interface of the app (#24): one tab per screen of SPEC 10

# Downloads of the in-browser version. There is no server: a download is
# answered by the service worker of shinylive, but Chrome sends a link with
# the download attribute (every downloadButton and downloadLink) straight to
# the network, which gives the 404 page of the site. So a click asks for the
# file with fetch(), which goes through the service worker, and hands it to
# the browser as a blob with the name sent by the download handler.
.app_web_download_js <- "
document.addEventListener('click', function(e) {
  var a = e.target.closest ? e.target.closest('a.shiny-download-link') : null;
  if (!a) return;
  e.preventDefault();
  if (a.classList.contains('disabled') || !a.getAttribute('href')) return;
  fetch(a.href).then(function(r) {
    if (!r.ok) throw new Error('HTTP ' + r.status);
    var cd = r.headers.get('content-disposition') || '';
    var m = cd.match(/filename\\*=UTF-8''([^;]+)/i);
    var name = m ? decodeURIComponent(m[1]) :
      ((cd.match(/filename=\"?([^\";]+)\"?/i) || [])[1] || a.id);
    return r.blob().then(function(b) { return [b, name]; });
  }).then(function(x) {
    var u = URL.createObjectURL(x[0]);
    var l = document.createElement('a');
    l.href = u; l.download = x[1]; l.style.display = 'none';
    document.body.appendChild(l); l.click(); l.remove();
    setTimeout(function() { URL.revokeObjectURL(u); }, 60000);
  }).catch(function(err) {
    console.error('MFO download', a.id, err);
    if (window.Shiny && Shiny.notifications)
      Shiny.notifications.show({html: %s, type: 'error', duration: 10000});
  });
}, true);
"

.app_ui <- function(request, theme = NULL, web = FALSE) {
  t <- function(key) .tr(key)
  # In-browser version (shinylive): notice on every tab, Inter from the
  # files of the page, version and commit in the footer, downloads as blobs
  header <- if (web) {
    shiny::tagList(
      shiny::tags$head(shiny::tags$link(rel = "stylesheet", href = "fonts/font.css"),
                       shiny::tags$script(shiny::HTML(sprintf(
                         .app_web_download_js,
                         encodeString(t("app.download_failed"), quote = "'"))))),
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
