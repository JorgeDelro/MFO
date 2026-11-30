# Builds the in-browser app (shinylive) from the MFO of one commit and checks
# that the page carries that commit. Run by .github/workflows/pkgdown.yaml:
#   Rscript shinylive/build.R <commit sha> <output folder>
# MFO is taken from r-universe, which builds every commit of main for
# WebAssembly; the script waits until the build of this commit is there.
# For a local test, MFO_SHINYLIVE_APPDIR points to another app folder.
args <- commandArgs(TRUE)
sha <- args[1]
out <- args[2]
appdir <- Sys.getenv("MFO_SHINYLIVE_APPDIR", "shinylive/app")
universe <- "https://jorgedelro.r-universe.dev"
wait_min <- as.numeric(Sys.getenv("MFO_SHINYLIVE_WAIT_MIN", "90"))
stopifnot(!is.na(sha), nchar(sha) == 40, !is.na(out))

# 1. Wait for the source and WebAssembly builds of this commit
built <- function() {
  p <- tryCatch(jsonlite::fromJSON(paste0(universe, "/api/packages/MFO")),
                error = function(e) NULL)
  if (is.null(p) || !identical(p$RemoteSha, sha)) return(FALSE)
  b <- p[["_binaries"]]
  any(b$os == "wasm" & b$commit == sha & b$status == "success")
}
t0 <- Sys.time()
repeat {
  if (built()) break
  waited <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
  if (waited > wait_min) {
    stop(sprintf("r-universe has no WebAssembly build of %s after %d min.", sha, wait_min),
         call. = FALSE)
  }
  message(sprintf("Waiting for the r-universe build of %s (%.0f min)", substr(sha, 1, 7), waited))
  Sys.sleep(60)
}

# 2. Install that MFO (shinylive bundles the WebAssembly build that matches
# the Repository and RemoteSha of the installed package)
lib <- file.path(tempdir(), "lib")
dir.create(lib, showWarnings = FALSE)
utils::install.packages("MFO", lib = lib, repos = c(universe, "https://cloud.r-project.org"),
                        dependencies = FALSE, quiet = TRUE)
.libPaths(c(lib, .libPaths()))
installed <- utils::packageDescription("MFO", lib.loc = lib)$RemoteSha
if (!identical(installed, sha)) {
  stop(sprintf("Installed MFO is %s, not %s.", installed, sha), call. = FALSE)
}

# 3. Export
shinylive::export(appdir, out)

# 4. The page carries this commit: the MFO bundled in it, its metadata and
# the fonts of the page
tgz <- Sys.glob(file.path(out, "shinylive", "webr", "packages", "MFO", "MFO_*.tgz"))
if (length(tgz) != 1) stop("The page does not bundle MFO.", call. = FALSE)
desc_dir <- file.path(tempdir(), "bundled")
utils::untar(tgz, files = "MFO/DESCRIPTION", exdir = desc_dir)
bundled <- read.dcf(file.path(desc_dir, "MFO", "DESCRIPTION"), fields = "RemoteSha")[1, 1]
if (!identical(unname(bundled), sha)) {
  stop(sprintf("The page bundles MFO %s, not %s.", bundled, sha), call. = FALSE)
}
meta <- readRDS(file.path(out, "shinylive", "webr", "packages", "metadata.rds"))
if (!grepl(sha, meta$MFO$ref, fixed = TRUE)) {
  stop("The package metadata of the page do not name ", sha, ".", call. = FALSE)
}
if (!file.exists(file.path(out, "app.json")) ||
    !any(grepl("fonts/font.css", readLines(file.path(out, "app.json"), warn = FALSE),
               fixed = TRUE))) {
  stop("The fonts of the page are missing.", call. = FALSE)
}
writeLines(sha, file.path(out, "COMMIT"))
message(sprintf("OK: the page bundles MFO %s.", sha))
