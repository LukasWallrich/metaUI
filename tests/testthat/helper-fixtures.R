fixture <- function() {
  data.frame(study = rep(LETTERS[1:8], each = 2), id = rep(1:2, 8), label = rep("duplicate label", 16),
             yi = c(.1, .1, .5, .2, -.2, .3, .4, .4, .6, .2, -.1, .1, .2, .3, .1, .8), vi = seq(.01, .04, length.out = 16))
}
prepared <- function(x = fixture(), direction = "unspecified", ...) prepare_data(x, "study", "yi", variance = "vi", es_label = "label", es_id = "id", direction = direction, ...)
fit <- function(x, models = metaui_default_models()[1:2, ]) metaUI:::metaUI_fit_models(x, models)
# Mapped columns plus unmapped author columns (quality, note) and an alternative computation.
slim_fixture <- function() {
  x <- fixture()
  x$study <- paste("Study", x$study)
  x$grp <- factor(rep(c("b", "a"), 8), levels = c("b", "a"))
  x$quality <- c(NA, seq(.2, 1, length.out = 15))
  x$note <- factor(rep(c("kept", NA), 8), levels = c("kept", "other"))
  x$alt <- x$yi * .9
  prepared(x, filters = c(Group = "grp"), direction = "positive",
    alternatives = list(Corrected = list(es_field = "alt", variance = "vi", es_type = "SMD", justification = "Illustrative")))
}
if (requireNamespace("RhpcBLASctl", quietly = TRUE)) RhpcBLASctl::blas_set_num_threads(1)
skip_without_app_packages <- function() testthat::skip_if_not(metaUI:::metaUI_app_ready(), "generated-app packages are not installed")

local_app <- function(path, frame = parent.frame()) {
  wd <- setwd(path)
  do.call(on.exit, list(substitute(setwd(wd), list(wd = wd)), add = TRUE, after = FALSE), envir = frame)
  env <- new.env(parent = globalenv()); suppressMessages(sys.source("global.R", env)); env
}

build_fixture_app <- function(d, name = "Fixture", ..., frame = parent.frame()) {
  path <- tempfile("metaui-app-")
  do.call(on.exit, list(substitute(unlink(path, recursive = TRUE), list(path = path)), add = TRUE), envir = frame)
  suppressMessages(generate_shiny(d, name, save_to_folder = path, launch_app = FALSE, ...))
  path
}

default_inputs <- function(env) {
  inputs <- metaUI:::static_default_inputs(env); attr(inputs, "z_slider") <- NULL; inputs
}

# Runs an R script with Rscript --vanilla on the session's libraries (no metaUI attached); returns its output.
# env: named character vector of environment variables, such as c(LC_COLLATE = "C").
rscript_vanilla <- function(script, args = character(), env = character()) {
  old <- Sys.getenv(unique(c("R_TESTS", "R_LIBS", names(env))), unset = NA)
  Sys.unsetenv("R_TESTS"); Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  if (length(env)) do.call(Sys.setenv, as.list(env))
  on.exit({ for (n in names(old)) if (is.na(old[[n]])) Sys.unsetenv(n) else do.call(Sys.setenv, as.list(old[n])) }, add = TRUE)
  suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", script, args), stdout = TRUE, stderr = TRUE))
}

# Runs exported reproduction code in a clean R process without metaUI; it must reproduce the app table.
run_exports <- function(runs) {
  out <- tempfile(fileext = ".rds"); on.exit(unlink(out))
  lines <- c("results <- list()")
  for (i in seq_along(runs)) {
    r <- runs[[i]]
    if (normalizePath(r$workbook) != normalizePath(file.path(r$dir, "analysis-metaUIdata.xlsx"), mustWork = FALSE))
      file.copy(r$workbook, file.path(r$dir, "analysis-metaUIdata.xlsx"), overwrite = TRUE)
    lines <- c(lines, sprintf(
      "results[[%d]] <- local({ wd <- setwd(%s); on.exit(setwd(wd)); env <- new.env(parent = globalenv()); sys.source(%s, env); list(estimates = env$estimates, agreement = env$agreement, selected = nrow(env$selected), metaUI = 'metaUI' %%in%% loadedNamespaces()) })",
      i, deparse(r$dir), deparse(r$script)))
  }
  runner <- tempfile(fileext = ".R"); on.exit(unlink(runner), add = TRUE)
  writeLines(c(lines, sprintf("saveRDS(results, %s)", deparse(out))), runner)
  log <- rscript_vanilla(runner, "analysis-metaUIdata.xlsx")
  if (!file.exists(out)) stop("Exported code failed:\n", paste(log, collapse = "\n"))
  lapply(readRDS(out), function(x) c(x, list(log = log)))
}
copy_download <- function(path, dir, name) { file.copy(path, file.path(dir, name), overwrite = TRUE); file.path(dir, name) }
expect_reproduces <- function(result, app) {
  expect_false(result$metaUI)
  expect_true(all(result$agreement$agrees), info = paste(result$log, collapse = "\n"))
  expect_false(any(grepl("^Warning|differs? from", result$log)), info = paste(result$log, collapse = "\n"))
  x <- result$estimates[match(app$Model, result$estimates$Model), ]; ok <- app$status == "ok"
  expect_identical(x$status, app$status)
  for (field in c("es", "LCL", "UCL", "fit_es", "k")) expect_equal(x[[field]][ok], app[[field]][ok], tolerance = 1e-8)
}

# Runs R code in a fresh R process (the session's libraries, no metaUI attached) and returns its value.
# env: named character vector of environment variables, such as c(LC_COLLATE = "C").
run_clean <- function(code, env = character()) {
  out <- tempfile(fileext = ".rds"); script <- tempfile(fileext = ".R")
  on.exit(unlink(c(out, script)), add = TRUE)
  writeLines(c("value <- local({", code, "})", sprintf("saveRDS(value, %s)", deparse(out))), script)
  log <- rscript_vanilla(script, env = env)
  if (!file.exists(out)) stop("Clean R process failed:\n", paste(log, collapse = "\n"))
  readRDS(out)
}
