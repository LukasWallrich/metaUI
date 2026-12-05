# Exported reproduction code runs in a fresh R process, next to the workbook of the
# same analysis, and must reproduce the app's model rows without loading metaUI.
run_export <- function(dir, script, workbook) {
  if (normalizePath(workbook) != normalizePath(file.path(dir, "analysis-metaUIdata.xlsx"), mustWork = FALSE))
    file.copy(workbook, file.path(dir, "analysis-metaUIdata.xlsx"), overwrite = TRUE)
  out <- file.path(dir, "reproduced.rds")
  writeLines(c(sprintf("source(%s)", deparse(script)),
    sprintf("saveRDS(list(estimates = estimates, agreement = agreement, selected = nrow(selected), metaUI = \"metaUI\" %%in%% loadedNamespaces()), %s)",
      deparse(out))), file.path(dir, "runner.R"))
  old <- Sys.getenv(c("R_TESTS", "R_LIBS"), unset = NA)
  Sys.unsetenv("R_TESTS"); Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  wd <- setwd(dir)
  on.exit({ setwd(wd); for (n in names(old)) if (is.na(old[[n]])) Sys.unsetenv(n) else do.call(Sys.setenv, as.list(old[n])) })
  log <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", "runner.R", "analysis-metaUIdata.xlsx"),
    stdout = TRUE, stderr = TRUE))
  if (!file.exists(out)) stop("Exported code failed:\n", paste(log, collapse = "\n"))
  c(readRDS(out), list(log = log))
}

copy_download <- function(path, dir, name) { file.copy(path, file.path(dir, name), overwrite = TRUE); file.path(dir, name) }

expect_reproduces <- function(result, app) {
  expect_false(result$metaUI)
  expect_true(all(result$agreement$agrees), info = paste(result$log, collapse = "\n"))
  expect_false(any(grepl("^Warning|differs? from", result$log)), info = paste(result$log, collapse = "\n"))
  x <- result$estimates[match(app$Model, result$estimates$Model), ]
  expect_identical(x$status, app$status)
  ok <- app$status == "ok"
  for (field in c("es", "LCL", "UCL", "fit_es", "k")) expect_equal(x[[field]][ok], app[[field]][ok], tolerance = 1e-8)
}

test_that("exported R code reproduces filtered, alternative and empty selections under GLS aggregation", {
  skip_on_cran()
  skip_without_app_packages()
  root <- tempfile(); dir.create(root); on.exit(unlink(root, recursive = TRUE))
  models <- file.path(root, "author-models.R")
  writeLines(c("# Author helper and constant, as models.R allows.",
    "fixed_level <- 95",
    "fixed_effect_fit <- function(df) metafor::rma(df$metaUI__effect_size, df$metaUI__variance, method = \"FE\", level = fixed_level)",
    "models_to_run <- dplyr::bind_rows(",
    "  # A preset without its 90% interval: not assessed for equivalence.",
    "  metaui_model(\"Random-Effects Multilevel Model\", fit = metaUI_multilevel_fit(df),",
    "    extract = \"rma\", LCL90 = NA, UCL90 = NA),",
    "  metaui_model(\"P-uniform star\", aggregated = TRUE,",
    "    fit = puniform::puni_star(yi = df$metaUI__effect_size, vi = df$metaUI__variance, alpha = .05,",
    "      side = \"right\", method = \"ML\", boot = FALSE),",
    "    es = mod$est, LCL = mod$ci.lb, UCL = mod$ci.ub, k = mod$k),",
    "  metaui_model(\"Fixed effect (author helper)\", aggregated = TRUE, fit = fixed_effect_fit(df), extract = \"rma\"),",
    "  # The intercept is the first factor level's mean, so it depends on the level order.",
    "  metaui_model(\"Reference group (author)\",",
    "    fit = { mods <- ~ factor(df$metaUI__filter_Group); metafor::rma(df$metaUI__effect_size, df$metaUI__variance, mods = mods) },",
    "    es = mod$b[1], LCL = mod$ci.lb[1], UCL = mod$ci.ub[1], k = mod$k))"), models)
  x <- fixture(); x$yi <- -x$yi; x$alt <- x$yi * .9
  # Non-alphabetical levels and a trailing space must survive the workbook.
  x$year <- c(NA, 2002:2016); x$group <- factor(rep(c("G1", "G2", "G3", "G4 "), 4), levels = c("G3", "G1", "G2", "G4 "))
  d <- prepared(x, filters = c(Year = "year", Group = "group"), direction = "negative",
    alternatives = list(Corrected = list(es_field = "alt", variance = "vi", es_type = "SMD", justification = "Illustrative correction")))
  app_dir <- file.path(root, "app")
  suppressMessages(generate_shiny(d, "Export: fixture", models = models, primary_model = "Fixed effect (author helper)",
    options = list(aggregation_method = "gls", correlation_dependent = .3), save_to_folder = app_dir, launch_app = FALSE))
  env <- local_app(app_dir)
  runs <- file.path(root, c("filtered", "empty")); for (r in runs) dir.create(r)
  shiny::testServer(env$server, {
    session$setInputs(outliers_z_scores = c(-1.8, 2.2), metaUI__filter_Year = c(2003, 2014),
      metaUI__filter_Year_include_NA = FALSE, metaUI__filter_Group = c("G1", "G3", "G4 "),
      computation = "alt1", sesoi = .3, go = 1)
    app <- estimatesfiltered()
    expect_equal(nrow(df_filtered()), 9)
    expect_identical(app$status, c("ok", "ok", "ok", "ok"))
    expect_true(app$reflected[2])
    script <- copy_download(output$executeCodeDownload, runs[1], "selection.R")
    code <- paste(readLines(script), collapse = "\n")
    expect_false(grepl("metaUI::|library\\(metaUI\\)", code))
    expect_match(code, "bound <- 0.3", fixed = TRUE)
    # The optional groundhog call is commented out and parses once uncommented.
    groundhog <- grep("^# groundhog::groundhog.library", readLines(script), value = TRUE)
    expect_length(groundhog, 1L)
    call <- parse(text = sub("^# ", "", groundhog))[[1]]
    # Packages attached or used by the copied helpers count too, not only models.R.
    expect_true(all(c("metafor", "dplyr") %in% eval(call[[2]])))
    expect_match(code, "\n  dplyr = \"", fixed = TRUE)
    # Without a P-curve model, neither pcurve() nor its packages travel with the code,
    # although the default-code table quotes metaUI_pcurve_fit().
    expect_false(grepl("pcurve <- function", code, fixed = TRUE))
    expect_false(any(c("poibin", "stringr", "weightr") %in% eval(call[[2]])))
    expect_match(call[[3]], "^[0-9]{4}-[0-9]{2}-[0-9]{2}$")
    result <- run_export(runs[1], script, output$executeDownload)
    expect_equal(result$selected, 9)
    expect_reproduces(result, app)
    expect_identical(result$estimates$Model[1], "Fixed effect (author helper)")
    expect_identical(result$estimates$role[1], "primary")

    # The server's study-level models use the app's GLS aggregation at its correlation.
    session$setInputs(computation = "primary", go = 2)
    app <- estimatesfiltered()
    es <- metafor::escalc(yi = metaUI__effect_size, vi = metaUI__variance, data = as.data.frame(df_filtered()))
    agg <- metafor::aggregate.escalc(es, cluster = metaUI__study_id, struct = "CS", rho = .3, weighted = TRUE)
    expect_equal(app$fit_es[app$Model == "Fixed effect (author helper)"], as.numeric(metafor::rma(yi, vi, data = agg, method = "FE")$b), tolerance = 1e-8)
    # An empty selection exports code that selects nothing and fits nothing.
    session$setInputs(outliers_z_scores = c(5, 6), go = 3)
    expect_equal(nrow(df_filtered()), 0)
    result <- run_export(runs[2], copy_download(output$executeCodeDownload, runs[2], "selection.R"), output$executeDownload)
    expect_equal(result$selected, 0)
    expect_null(result$estimates)
    expect_true(result$agreement$agrees)
  })
})

test_that("exported Quarto file has the same analysis and renders to the same rows", {
  skip_on_cran()
  skip_without_app_packages()
  root <- tempfile(); dir.create(root); on.exit(unlink(root, recursive = TRUE))
  x <- fixture(); x$r <- x$yi / 2; x$vr <- x$vi / 4
  x$z <- atanh(x$r); x$vz <- x$vr / (1 - x$r^2)^2
  d <- prepare_data(x, "study", "r", variance = "vr", es_id = "id", es_type = "COR", variance_scale = "r",
    alternatives = list(Z = list(es_field = "z", variance = "vz", es_type = "ZCOR", variance_scale = "z", justification = "Same information on Fisher z")))
  app_dir <- file.path(root, "app")
  suppressMessages(generate_shiny(d, "Export correlations", models = metaui_default_models()[c(1, 2, 6), ], bayesian = list(enabled = TRUE),
    save_to_folder = app_dir, launch_app = FALSE))
  env <- local_app(app_dir)
  run <- file.path(root, "run"); dir.create(run)
  shiny::testServer(env$server, {
    session$setInputs(outliers_z_scores = c(-1.8, 2.2), computation = "primary", go = 1)
    app <- estimatesfiltered()
    expect_true(all(app$status == "ok"))
    workbook <- copy_download(output$executeDownload, run, "analysis-metaUIdata.xlsx")
    qmd <- copy_download(output$executeQuartoDownload, run, "selection.qmd")
    # The Bayesian row is refitted by the copied grid function, without bayesmeta.
    expect_false(any(grepl("bayesmeta", readLines(qmd), fixed = TRUE)))
    purled <- file.path(run, "purled.R")
    knitr::purl(qmd, purled, quiet = TRUE)
    result <- run_export(run, purled, workbook)
    expect_reproduces(result, app)
    expect_equal(result$estimates$es, tanh(result$estimates$fit_es))
  })
  skip_if(!nzchar(Sys.which("quarto")), "Quarto CLI not installed")
  # Quarto runs the document from its own folder, next to the workbook.
  status <- system2("quarto", c("render", shQuote(file.path(run, "selection.qmd")), "--quiet"), stdout = TRUE, stderr = TRUE)
  html <- paste(readLines(file.path(run, "selection.html"), warn = FALSE), collapse = "\n")
  expect_match(html, "Agrees with the app")
})

test_that("code helpers write exact numbers and ignore packages named in comments", {
  x <- c(.6, -0.38356079413915367, 1/3, NA, 2e-20, 12)
  expect_identical(eval(parse(text = metaUI:::metaUI_code_number(x))), x)
  expect_identical(metaUI:::metaUI_code_number(.6), "0.6")
  expect_identical(metaUI:::metaUI_code_number(numeric()), "numeric()")
  code <- c("# see metaUI::prepare_data()\nlibrary(dplyr)\nfit <- metafor::rma(1)\nlabel <- \"robumeta::robu\"",
    "meta::trimfill(meta::metagen(TE = 1))")
  expect_identical(metaUI:::metaUI_code_packages(code), c("dplyr", "meta", "metafor"))
  expect_error(metaUI:::metaUI_code_packages("if (TRUE) {"))
  # Quoted code is data: its functions and packages are not dependencies.
  quoted <- "x <- quote(puniform::puni_star(1)); y <- metafor::rma(1)"
  expect_identical(metaUI:::metaUI_code_packages(quoted, skip_quoted = TRUE), "metafor")
  expect_identical(metaUI:::metaUI_code_packages(quoted), c("metafor", "puniform"))  # author code may eval() it
  expect_setequal(metaUI:::metaUI_code_names(quote(vapply(list(a = quote(pcurve_fit(df))), fmt, character(1)))),
    c("vapply", "list", "fmt", "character"))
  expect_true("helper" %in% metaUI:::metaUI_code_names(quote(function(x, f = helper) x[, 1])))
  defs <- metaUI:::metaUI_code_definitions(system.file("template_code", c("helpers.R", "analysis.R", "dmetar_contributions.R"), package = "metaUI"))
  expect_false("pcurve" %in% names(metaUI:::metaUI_code_closure("metaUI_fit_models", defs)))
  expect_true("pcurve" %in% names(metaUI:::metaUI_code_closure(c("metaUI_fit_models", "metaUI_pcurve_fit"), defs)))
})
