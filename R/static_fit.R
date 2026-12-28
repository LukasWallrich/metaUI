# Only an unchanged generated app with opening fits enabled and built-in
# models is eligible. Never forward the native fit to a browser.
static_web_fit <- function(app, runtime, app_json) {
  node <- Sys.which("node")
  if (!nzchar(node) || !file.exists(file.path(app, "opening_results.rds")) ||
      !identical(metaUI_edited_files(app), character()) ||
      !any(grepl("metaUI_slim_runtime <- file.exists", readLines(file.path(app, "global.R")), fixed = TRUE)) ||
      !any(grepl("metaUI_web_versions <-", readLines(file.path(app, "analysis.R")), fixed = TRUE))) return(NULL)
  runtime <- normalizePath(runtime, winslash = "/")
  packages <- readRDS(file.path(runtime, "packages", "metadata.rds"))
  mounts <- vapply(packages, function(p) {
    stopifnot(p$type == "package", isTRUE(p$cached))
    sprintf('webr::mount(%s, %s)', encodeString(paste0("/shinylive/webr/packages/", p$name), quote = '"'),
      encodeString(file.path(runtime, p$path), quote = '"'))
  }, character(1))
  setup <- tempfile(fileext = ".R")
  output <- tempfile(fileext = ".rds")
  on.exit(unlink(c(setup, output)))
  writeLines(c(sprintf('webr::mount("/shinylive/library", %s)',
    encodeString(file.path(runtime, "library.data.gz"), quote = '"')), mounts,
    '.libPaths(c(.libPaths(), "/shinylive/webr/packages", "/shinylive/library"))',
    'setwd("/home/web_user"); dir.create("www"); options(expressions = 1000)',
    readLines(system.file("static", "fit.R", package = "metaUI", mustWork = TRUE))), setup)
  dump(c("static_default_inputs", "static_unescape"), setup, append = TRUE,
    envir = environment(static_web_fit))
  script <- system.file("static", "fit.cjs", package = "metaUI", mustWork = TRUE)
  log <- system2(node, shQuote(c(script, runtime, app_json, setup, output)), stdout = TRUE, stderr = TRUE, timeout = 180)
  if (!is.null(attr(log, "status"))) stop(paste(utils::tail(log, 3), collapse = " "))
  if (file.exists(output)) list(name = "metaui-web-fit.rds", type = "binary",
    content = jsonlite::base64_enc(readBin(output, "raw", file.size(output))))
}
