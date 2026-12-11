# Exported reproduction code runs in a clean R process without metaUI and must reproduce the app table.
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
  old <- Sys.getenv(c("R_TESTS", "R_LIBS"), unset = NA)
  Sys.unsetenv("R_TESTS"); Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  on.exit({ for (n in names(old)) if (is.na(old[[n]])) Sys.unsetenv(n) else do.call(Sys.setenv, as.list(old[n])) }, add = TRUE)
  log <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", runner, "analysis-metaUIdata.xlsx"), stdout = TRUE, stderr = TRUE))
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

test_that("exported R code reproduces filtered, alternative and empty selections under GLS aggregation", {
  skip_on_cran(); skip_without_app_packages(); skip_if_not_installed("puniform")
  root <- tempfile(); dir.create(root); on.exit(unlink(root, recursive = TRUE))
  models <- file.path(root, "author-models.R")
  writeLines(c("fixed_level <- 95",
    "fixed_effect_fit <- function(df) metafor::rma(df$metaUI__effect_size, df$metaUI__variance, method = \"FE\", level = fixed_level)",
    "models_to_run <- dplyr::bind_rows(",
    "  metaui_model(\"Random-Effects Multilevel Model\", fit = metaUI_multilevel_fit(df), extract = \"rma\", LCL90 = NA, UCL90 = NA),",
    "  metaui_model(\"P-uniform star\", aggregated = TRUE, fit = puniform::puni_star(yi = df$metaUI__effect_size, vi = df$metaUI__variance, alpha = .05, side = \"right\", method = \"ML\", boot = FALSE), es = mod$est, LCL = mod$ci.lb, UCL = mod$ci.ub, k = mod$k),",
    "  metaui_model(\"Fixed effect (author helper)\", aggregated = TRUE, fit = fixed_effect_fit(df), extract = \"rma\"),",
    "  metaui_model(\"Reference group (author)\", fit = { mods <- ~ factor(df$metaUI__filter_Group); metafor::rma(df$metaUI__effect_size, df$metaUI__variance, mods = mods) }, es = mod$b[1], LCL = mod$ci.lb[1], UCL = mod$ci.ub[1], k = mod$k))"), models)
  x <- fixture(); x$yi <- -x$yi; x$alt <- x$yi * .9
  x$year <- c(NA, 2002:2016); x$group <- factor(rep(c("G1", "G2", "G3", "G4 "), 4), levels = c("G3", "G1", "G2", "G4 "))
  d <- prepared(x, filters = c(Year = "year", Group = "group"), direction = "negative",
    alternatives = list(Corrected = list(es_field = "alt", variance = "vi", es_type = "SMD", justification = "Illustrative")))
  app_dir <- file.path(root, "app")
  suppressMessages(generate_shiny(d, "Export: fixture", models = models, primary_model = "Fixed effect (author helper)",
    options = list(aggregation_method = "gls", correlation_dependent = .3, opening_results = FALSE), save_to_folder = app_dir, launch_app = FALSE))
  expect_true("puniform" %in% utils::read.csv(file.path(app_dir, "dependencies.csv"), stringsAsFactors = FALSE)$package)
  env <- local_app(app_dir); runs <- file.path(root, c("filtered", "empty")); for (r in runs) dir.create(r)
  shiny::testServer(env$server, {
    session$setInputs(outliers_z_scores = c(-1.8, 2.2), metaUI__filter_Year = c(2003, 2014),
      metaUI__filter_Year_include_NA = FALSE, metaUI__filter_Group = c("G1", "G3", "G4 "), computation = "alt1", sesoi = .3, go = 1)
    app <- estimatesfiltered()
    expect_true(nrow(df_filtered()) == 9L && all(app$status == "ok") && isTRUE(app$reflected[2]))
    es <- metafor::escalc(yi = metaUI__effect_size, vi = metaUI__variance, data = as.data.frame(df_filtered()))
    agg <- metafor::aggregate.escalc(es, cluster = metaUI__study_id, struct = "CS", rho = .3, weighted = TRUE)
    expect_equal(app$fit_es[app$Model == "Fixed effect (author helper)"], as.numeric(metafor::rma(yi, vi, data = agg, method = "FE")$b), tolerance = 1e-8)
    s1 <- copy_download(output$executeCodeDownload, runs[1], "selection.R"); w1 <- copy_download(output$executeDownload, runs[1], "analysis-metaUIdata.xlsx")
    code <- paste(readLines(s1), collapse = "\n")
    expect_true(!grepl("metaUI::|library\\(metaUI\\)", code) && grepl("bound <- 0.3", code, fixed = TRUE))
    # Without a P-curve model, neither pcurve() nor its packages travel with the code,
    # although the default-code table quotes metaUI_pcurve_fit().
    expect_false(grepl("pcurve <- function", code, fixed = TRUE))
    expect_false(grepl("\n  (poibin|stringr|weightr) = \"", code))
    expect_match(code, "\n  dplyr = \"", fixed = TRUE)
    session$setInputs(outliers_z_scores = c(5, 6), go = 2)
    expect_equal(nrow(df_filtered()), 0L)
    s2 <- copy_download(output$executeCodeDownload, runs[2], "selection.R"); w2 <- copy_download(output$executeDownload, runs[2], "analysis-metaUIdata.xlsx")
    res <- run_exports(list(list(dir = runs[1], script = s1, workbook = w1), list(dir = runs[2], script = s2, workbook = w2)))
    expect_equal(res[[1]]$selected, 9L); expect_reproduces(res[[1]], app)
    expect_identical(c(res[[1]]$estimates$Model[1], res[[1]]$estimates$role[1]), c("Fixed effect (author helper)", "primary"))
    expect_true(res[[2]]$selected == 0L && is.null(res[[2]]$estimates) && isTRUE(res[[2]]$agreement$agrees))
  })
})

test_that("exported Quarto file reproduces the analysis in clean R and renders via Quarto CLI", {
  skip_on_cran(); skip_without_app_packages()
  root <- tempfile(); dir.create(root); on.exit(unlink(root, recursive = TRUE))
  x <- fixture(); x$r <- x$yi / 2; x$vr <- x$vi / 4; x$z <- atanh(x$r); x$vz <- x$vr / (1 - x$r^2)^2
  d <- prepare_data(x, "study", "r", variance = "vr", es_id = "id", es_type = "COR", variance_scale = "r", direction = "unspecified",
    alternatives = list(Z = list(es_field = "z", variance = "vz", es_type = "ZCOR", variance_scale = "z", justification = "Fisher z")))
  app_dir <- file.path(root, "app")
  suppressMessages(generate_shiny(d, "Export correlations", models = metaui_default_models()[1, ], bayesian = list(enabled = TRUE),
    options = list(opening_results = FALSE), save_to_folder = app_dir, launch_app = FALSE))
  env <- local_app(app_dir); run <- file.path(root, "run"); dir.create(run)
  shiny::testServer(env$server, {
    session$setInputs(outliers_z_scores = c(-1.8, 2.2), computation = "primary", go = 1)
    app <- estimatesfiltered(); expect_true(all(app$status == "ok"))
    workbook <- copy_download(output$executeDownload, run, "analysis-metaUIdata.xlsx")
    qmd <- copy_download(output$executeQuartoDownload, run, "selection.qmd")
    expect_false(any(grepl("bayesmeta", readLines(qmd), fixed = TRUE)))
    purled <- file.path(run, "purled.R"); knitr::purl(qmd, purled, quiet = TRUE)
    result <- run_exports(list(list(dir = run, script = purled, workbook = workbook)))[[1]]
    expect_reproduces(result, app); expect_equal(result$estimates$es, tanh(result$estimates$fit_es))
  })
  skip_if(!nzchar(Sys.which("quarto")), "Quarto CLI not installed")
  system2("quarto", c("render", shQuote(file.path(run, "selection.qmd")), "--quiet"), stdout = TRUE, stderr = TRUE)
  expect_match(paste(readLines(file.path(run, "selection.html"), warn = FALSE), collapse = "\n"), "Agrees with the app")
})

test_that("code helpers write exact numbers and collect packages and functions the code actually uses", {
  x <- c(.6, -0.38356079413915367, 1/3, NA, 2e-20, 12)
  expect_identical(eval(parse(text = metaUI:::metaUI_code_number(x))), x)
  code <- c("# see metaUI::prepare_data()\nlibrary(dplyr)\nfit <- metafor::rma(1)\nlabel <- \"robumeta::robu\"", "meta::trimfill(meta::metagen(TE = 1))")
  expect_identical(metaUI:::metaUI_code_packages(code), c("dplyr", "meta", "metafor"))
  # Quoted code is data in metaUI's own code: its functions and packages are not dependencies.
  quoted <- "x <- quote(puniform::puni_star(1)); y <- metafor::rma(1)"
  expect_identical(metaUI:::metaUI_code_packages(quoted, skip_quoted = TRUE), "metafor")
  expect_identical(metaUI:::metaUI_code_packages(quoted), c("metafor", "puniform"))  # author code may eval() it
  expect_identical(metaUI:::metaUI_code_packages(c("requireNamespace('puniform')", "library(\n  weightr\n)", "function(x = requireNamespace('meta')) x")), c("meta", "puniform", "weightr"))
  expect_identical(metaUI:::metaUI_code_packages("`::`(puniform, puni_star)"), "puniform")
  expect_identical(metaUI:::metaUI_code_packages("base::quote(puniform::puni_star(1))", skip_quoted = TRUE), character())
  expect_identical(metaUI:::metaUI_code_packages(c("library(help = puniform)", "require(quietly = TRUE)")), character())
  expect_identical(metaUI:::metaUI_code_packages(c("library(pack = 'puniform')", "library(quietly = TRUE, weightr)", "requireNamespace(p = 'meta')")), c("meta", "puniform", "weightr"))
  expect_false(metaUI:::models_use_package("library(help = puniform)", "puniform"))
  expect_true(metaUI:::models_use_package("library(pack = 'puniform')", "puniform"))
  expect_true(metaUI:::models_use_package("library(quietly = TRUE, puniform)", "puniform"))
  expect_setequal(metaUI:::metaUI_code_names(quote(vapply(list(a = quote(pcurve_fit(df))), fmt, character(1)))), c("vapply", "list", "fmt", "character"))
  expect_true("helper" %in% metaUI:::metaUI_code_names(quote(function(x, f = helper) x[, 1])))
  defs <- metaUI:::metaUI_code_definitions(system.file("template_code", c("helpers.R", "analysis.R", "dmetar_contributions.R"), package = "metaUI"))
  expect_false("pcurve" %in% names(metaUI:::metaUI_code_closure("metaUI_fit_models", defs)))
  expect_true("pcurve" %in% names(metaUI:::metaUI_code_closure(c("metaUI_fit_models", "metaUI_pcurve_fit"), defs)))
  puni_closure <- metaUI:::metaUI_code_closure("metaUI_puni_star_fit", defs)
  expect_true(all(c("metaUI_puni_star_fit", "metaUI_puni_star_ll") %in% names(puni_closure)))
  expect_match(puni_closure$metaUI_puni_star_fit$text, "Robbie C\\.M\\. van Aert")
})

test_that("a slim app exports the workbook, selected data and code of an app that analyses every column", {
  skip_on_cran(); skip_without_app_packages()
  root <- tempfile(); dir.create(root); on.exit(unlink(root, recursive = TRUE))
  x <- fixture(); x$study <- paste("Study", x$study)
  x$grp <- factor(rep(c("b", "a"), 8), levels = c("b", "a"))
  x$quality <- c(NA, seq(.2, 1, length.out = 15)); x$note <- factor(rep(c("kept", NA), 8), levels = c("kept", "other"))
  x$alt <- x$yi * .9
  d <- prepared(x, filters = c(Group = "grp"), direction = "positive",
    alternatives = list(Corrected = list(es_field = "alt", variance = "vi", es_type = "SMD", justification = "Illustrative")))
  slim <- file.path(root, "slim")
  suppressMessages(generate_shiny(d, "Round trip", models = metaui_default_models()[1:2, ], options = list(opening_results = FALSE),
    save_to_folder = slim, launch_app = FALSE))
  # The same app holding every column in the data it analyses, as apps with the authors' models do.
  full <- file.path(root, "full"); dir.create(full)
  file.copy(list.files(slim, full.names = TRUE), full, recursive = TRUE)
  # Editing models.R in place makes the copy analyse every column, as apps with the authors' models do.
  models_full <- file.path(full, "models.R")
  writeLines(c("# Full columns", readLines(models_full, warn = FALSE)), models_full)
  exports <- function(dir, run) {
    env <- local_app(dir); dir.create(run)
    out <- NULL
    shiny::testServer(env$server, {
      do.call(session$setInputs, default_inputs(env))
      session$setInputs(metaUI__filter_Group = "a", computation = "alt1", sesoi = .2, go = 1)
      expect_identical(attr(df_filtered(), "metaUI_computation"), "alt1")
      out <<- list(slim = env$metaUI_slim_runtime, analysed = names(df_filtered()), rows = df_filtered()$metaUI__effect_id,
        data = data_list(), selected = selected_export(), code = reproduction_code("R"), estimates = estimatesfiltered(),
        script = copy_download(output$executeCodeDownload, run, "selection.R"),
        workbook = copy_download(output$executeDownload, run, "analysis-metaUIdata.xlsx"))
    })
    out
  }
  a <- exports(slim, file.path(root, "run-slim")); b <- exports(full, file.path(root, "run-full"))
  expect_true(a$slim && !b$slim)
  expect_true(all(startsWith(a$analysed, "metaUI__")) && all(c("quality", "note") %in% b$analysed))
  expect_identical(a$rows, b$rows)
  plain <- function(x) { x <- as.data.frame(x); attributes(x) <- attributes(x)[c("names", "row.names", "class")]; x }
  for (sheet in c("instructions", "dataset", "filters", "provenance")) expect_identical(plain(a$data[[sheet]]), plain(b$data[[sheet]]), info = sheet)
  expect_identical(plain(a$selected), plain(b$selected))
  # The selected rows keep the authors' columns, levels and missing values, and the chosen computation.
  sel <- a$selected
  expect_identical(levels(sel$note), c("kept", "other"))
  expect_identical(as.character(sel$note), as.character(d$note[match(paste(sel$study, sel$effect_id), paste(d$metaUI__study_id, d$metaUI__effect_id))]))
  expect_identical(sel$quality, d$quality[match(paste(sel$study, sel$effect_id), paste(d$metaUI__study_id, d$metaUI__effect_id))])
  expect_equal(sel$effect_size, d$metaUI__alt_1_fit_effect[match(paste(sel$study, sel$effect_id), paste(d$metaUI__study_id, d$metaUI__effect_id))])
  # The scripts' code differs only in attaching dplyr.
  same <- function(code) code[!grepl("dplyr", code) & !startsWith(code, "#")]
  expect_identical(same(strsplit(paste(a$code, collapse = "\n"), "\n")[[1]]), same(strsplit(paste(b$code, collapse = "\n"), "\n")[[1]]))
  expect_false(any(grepl("dplyr", readLines(a$script))))
  res <- run_exports(list(list(dir = dirname(a$script), script = a$script, workbook = a$workbook)))[[1]]
  expect_reproduces(res, a$estimates)
  # The workbook uploads back to the same rows and columns.
  env <- local_app(slim)
  up <- env$metaUI_validate_upload(readxl::read_xlsx(a$workbook, "dataset", trim_ws = FALSE), env$metaUI__df_full)
  expect_setequal(names(up), names(env$metaUI__df_full))
  expect_identical(paste(up$metaUI__study_id, up$metaUI__effect_id), paste(d$metaUI__study_id, d$metaUI__effect_id))
  expect_equal(up$quality, d$quality)
})
