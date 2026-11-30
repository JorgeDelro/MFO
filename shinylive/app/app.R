# The MFO app in the browser (shinylive, webR), published at
# https://jorgedelro.github.io/MFO/app/ by .github/workflows/pkgdown.yaml.
# The library() calls tell shinylive which packages to bundle: shiny, bslib,
# htmltools and spiro are in Suggests of MFO, which shinylive does not follow.
library(shiny)
library(bslib)
library(htmltools)
library(spiro)
library(MFO)

MFO_app(web = TRUE)
