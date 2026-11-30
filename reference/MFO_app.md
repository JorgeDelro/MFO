# The MFO Shiny app as an object

Returns the app that \[run_app()\] runs, as a Shiny app object, for an
\`app.R\` file (to deploy it on a Shiny server, or to compile it to
WebAssembly with shinylive). \`MFO_app()\` alone does not start
anything; printing the object at the console runs it.

## Usage

``` r
MFO_app(web = FALSE)
```

## Arguments

- web:

  \`FALSE\` (default) for the local app; \`TRUE\` for the in-browser
  (shinylive) version.

## Value

A Shiny app object (class \`shiny.appobj\`).

## Details

With \`web = TRUE\` the app is the in-browser version published at
\<https://jorgedelro.github.io/MFO/app/\>: R runs inside the browser
(webR), so a notice says that files are processed in the browser and
never uploaded, that the first visit downloads about 90 MB, and that the
Word report needs the local app (it does not work in WebAssembly yet,
issue \#55). The font Inter is read from \`fonts/font.css\` next to
\`app.R\` instead of being downloaded. For laboratory work the local app
(\[run_app()\]) is recommended.

## See also

\[run_app()\]

## Examples

``` r
if (interactive()) {
  app <- MFO_app()
  shiny::runApp(app)
}
```
