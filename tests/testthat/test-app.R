# Building apps end to end: generate_shiny(), build_app() and the generated server.
skip_without_app_packages()

test_that("a default build runs its own server, matches metafor, and protects edited files", {
  skip_on_cran() # builds an app; CI runs it
  d <- prepared()
  path <- build_fixture_app(d, "Tiny synthetic fixture", date = "2026-10-05")
  expect_true(all(file.exists(file.path(path, c("global.R", "ui.R", "server.R", "models.R", "analysis.R", "validation.json", "opening_results.rds")))))
  expect_false(any(grepl("install.packages", readLines(file.path(path, "global.R")), fixed = TRUE)))
  report <- jsonlite::read_json(file.path(path, "validation.json"))
  expect_equal(c(report$retained_rows, report$aggregation$correlation), c(16, .6))
  expect_null(report$primary_model)
  # Visitors open on results saved at build, which a fresh fit reproduces.
  env <- local_app(path)
  key <- env$metaUI_opening$fit$key
  fresh <- suppressWarnings(env$metaUI_fit_models(key$data, key$models, key$correlation, key$aggregation))$table
  for (column in c("Model", "es", "LCL", "UCL", "k", "status")) expect_equal(env$metaUI_opening$fit$value$table[[column]], fresh[[column]], info = column)
  shiny::testServer(env$server, {
    do.call(session$setInputs, default_inputs(env))
    session$setInputs(go = 1)
    expect_true(estimatesreactive()$precomputed)
  })
  # Any edit to the app's analysis files retires the saved results.
  writeLines("# hand edit", "author.R")
  expect_null(env$metaUI_opening_load("."))
  env <- local_app(path)
  ref <- metafor::rma.mv(d$metaUI__effect_size, V = metafor::vcalc(d$metaUI__variance, cluster = d$metaUI__study_id, obs = d$metaUI__effect_id, rho = .6),
    random = ~ 1 | metaUI__study_id/metaUI__effect_id, data = d, method = "REML", test = "t", sparse = TRUE)
  shiny::testServer(env$server, {
    expect_error(capture_filters(), class = "shiny.silent.error")
    z_range <- unlist(metaUI:::metaUI_slider_spec(d$metaUI__es_z, integer = FALSE)[c("min", "max")])
    session$setInputs(outliers_z_scores = z_range, go = 1)
    table <- estimatesfiltered()
    expect_equal(table$status[1:2], c("ok", "ok"))
    expect_equal(table$fit_es[1], as.numeric(ref$b), tolerance = 1e-8)
    expect_false(estimatesreactive()$cache_hit)
    # Without a primary model, the Summary says so instead of choosing one; the table gives 95% CIs.
    expect_match(as.character(output$primary_estimate$html), "have not marked a primary model")
    expect_match(output$effectestimate, "95% CI")
    # Unapplied edits are flagged, and the displayed results keep the applied selection.
    session$setInputs(outliers_z_scores = c(0, z_range[2]))
    expect_true(filters_changed())
    expect_equal(nrow(df_filtered()), 16)
    session$setInputs(outliers_z_scores = z_range, go = 2)
    expect_true(estimatesreactive()$cache_hit)
    expect_identical(estimatesfiltered()$fit_es, table$fit_es)
  })
  # A rebuild in place keeps the author's files, but refuses to overwrite edited generated files.
  writeLines("notes", "notes.txt")
  suppressMessages(generate_shiny(d, "Second", save_to_folder = path, launch_app = FALSE))
  expect_identical(readLines("author.R"), "# hand edit")
  expect_identical(readLines("notes.txt"), "notes")
  original <- readLines("server.R")
  cat("\n# author edit\n", file = "ui.R", append = TRUE)
  expect_error(generate_shiny(d, "Third", save_to_folder = path, launch_app = FALSE), "changed since metaUI built the app there: ui.R")
  expect_identical(readLines("server.R"), original)
  suppressMessages(generate_shiny(d, "Third", save_to_folder = path, launch_app = FALSE, overwrite = TRUE))
  other <- tempfile(); dir.create(other); on.exit(unlink(other, recursive = TRUE), add = TRUE)
  writeLines("x", file.path(other, "ui.R"))
  expect_error(generate_shiny(d, "Other", save_to_folder = other, launch_app = FALSE), "holds no app built")
})

test_that("uploaded workbooks replace the data, restore their saved filters and invalidate cached results", {
  skip_on_cran() # builds an app; CI runs it
  x <- fixture(); x$year <- 2001:2016; x$group <- factor(rep(paste0("G", 1:8), each = 2))
  d <- prepare_data(x, "study", "yi", variance = "vi", es_id = "id", filters = c(Year = "year", Group = "group"))
  env <- local_app(build_fixture_app(d, "Uploads"))
  u <- as.data.frame(d); attr(u, "metaUI_validation") <- NULL
  u$metaUI__filter_Year[1] <- 1900; u$metaUI__filter_Year[2] <- NA_real_
  u$metaUI__es_z[1] <- 20
  u$metaUI__effect_size[1] <- u$metaUI__input_effect[1] <- mean(d$metaUI__effect_size) + 20 * sd(d$metaUI__effect_size)
  file <- tempfile(fileext = ".xlsx"); on.exit(unlink(file), add = TRUE)
  writexl::write_xlsx(list(dataset = u, filters = data.frame(
    id = c(rep("outliers_z_scores", 2), rep("metaUI__filter_Year", 2), rep("metaUI__filter_Group", 2)),
    selection = c(-100, 100, 1800, 2100, "G1", "G2"))), file)
  shiny::testServer(env$server, {
    session$setInputs(outliers_z_scores = c(-10, 10), metaUI__filter_Year = c(2001, 2016),
      metaUI__filter_Group = paste0("G", 1:8), metaUI__filter_Year_include_NA = TRUE, go = 1)
    original <- estimatesfiltered()$fit_es
    session$setInputs(uploadData = list(datapath = file, name = "extremes.xlsx"), executeUpload = 1)
    expect_false(is.null(state_values$pending_upload_filters))
    expect_error(data_list(), class = "shiny.silent.error")
    # The browser applies the saved selection; extreme and missing values stay in it.
    session$setInputs(outliers_z_scores = c(-100, 100), metaUI__filter_Year = c(1800, 2100),
      metaUI__filter_Group = c("G1", "G2"), go = 2)
    expect_null(state_values$pending_upload_filters)
    expect_equal(nrow(df_filtered()), 4)
    expect_equal(df_filtered()$metaUI__es_z[1], 20)
    expect_true(is.na(df_filtered()$metaUI__filter_Year[2]))
    expect_false(estimatesreactive()$cache_hit)
    expect_false(identical(estimatesfiltered()$fit_es, original))
    expect_match(output$selection_status, "Uploaded data")
    session$setInputs(go = 3)
    expect_true(estimatesreactive()$cache_hit)
    session$setInputs(metaUI__filter_Year_include_NA = FALSE, go = 4)
    expect_equal(nrow(df_filtered()), 3)
    saved <- data_list()$filters
    expect_identical(saved$selection[saved$id == "metaUI__filter_Year_include_NA"], "FALSE")
    # The practical bound is saved with the data, without refitting.
    fitted <- estimatesreactive()
    session$setInputs(sesoi = .5)
    expect_identical(estimatesreactive(), fitted)
    expect_false(filters_changed())
    writexl::write_xlsx(data_list(), file)
    expect_identical(metaUI:::metaUI_saved_bound(file), .5)
    # An empty category selection survives the round trip instead of becoming "all categories".
    session$setInputs(metaUI__filter_Group = character(), go = 5)
    expect_equal(nrow(df_filtered()), 0)
    writexl::write_xlsx(data_list(), file)
    session$setInputs(metaUI__filter_Group = "G1") # so that the restore waits for the browser
    session$setInputs(uploadData = list(datapath = file, name = "empty.xlsx"), executeUpload = 2)
    expect_identical(state_values$pending_upload_filters$metaUI__filter_Group$selection, character())
  })
})

test_that("build_app() builds from JSON, passes options through, and refuses ambiguous configurations", {
  skip_on_cran() # builds an app; CI runs it
  root <- tempfile(); dir.create(root); on.exit(unlink(root, recursive = TRUE))
  # Study S1 gets a negative GLS weight at rho = .8.
  raw <- data.frame(study = c("S1", "S1", rep(paste0("S", 2:8), each = 2)), id = 1:16,
    yi = c(0, 2, .2, .3, .1, .4, .2, .5, .3, .2, .1, .3, .4, .5, .2, .3), vi = c(.01, .25, rep(c(.03, .04), 7)),
    region = rep(c("West", "East"), 8))
  utils::write.csv(raw, file.path(root, "data.csv"), row.names = FALSE)
  config <- list(schema_version = 1, data = "data.csv", output = "app", dataset_name = "JSON fixture",
    primary_model = "Random-Effects Multilevel Model",
    mapping = list(study_label = "study", es_field = "yi", variance = "vi", es_type = "SMD", es_id = "id",
      filters = list(Region = "region"), categorical_filters = list("region")),
    options = list(correlation_dependent = .8, aggregation_method = "gls"))
  path <- file.path(root, "config.json")
  write <- function(config) jsonlite::write_json(config, path, auto_unbox = TRUE)
  write(config)
  expect_warning(suppressMessages(build_app(path)), "GLS study-level aggregation assigns negative weights")
  report <- jsonlite::read_json(file.path(root, "app", "validation.json"))
  expect_identical(report$primary_model, config$primary_model)
  expect_identical(report$aggregation$method, "gls")
  expect_equal(report$aggregation$correlation, .8)
  expect_identical(unlist(report$aggregation$diagnostics$negative_weight_studies), "S1")
  expect_identical(levels(readRDS(file.path(root, "app", "dataset.rds"))$metaUI__filter_Region), c("East", "West"))
  # Edited: refused unless overwrite = TRUE.
  cat("# hand edit\n", file = file.path(root, "app", "ui.R"), append = TRUE)
  expect_error(suppressWarnings(build_app(path)), "build_app\\(\\.\\.\\., overwrite = TRUE\\)")
  expect_true(file.exists(suppressWarnings(suppressMessages(build_app(path, overwrite = TRUE)))))
  # Configurations that cannot be read one way only fail before anything is written.
  config$output <- "other"
  bad <- list("Unknown configuration" = list(unknown = TRUE), "schema_version" = list(schema_version = 99),
    "primary_model must name exactly one model" = list(primary_model = "Unknown"),
    "options\\$aggregation_method" = list(options = list(aggregation_method = "median")))
  for (pattern in names(bad)) {
    write(utils::modifyList(config, bad[[pattern]]))
    expect_error(build_app(path), pattern)
    expect_false(dir.exists(file.path(root, "other")))
  }
  alternatives <- config; alternatives$mapping$alternatives <- list(Corrected = list(es_field = "yi", variance = "vi", es_type = "SMD", justification = "x"))
  expect_error(build_app(alternatives), "schema_version 2")
})

test_that("a declared primary model leads the Summary, is never substituted, and renders under webR's error handling", {
  skip_on_cran() # builds an app; CI runs it
  # Static apps run webR's patched Shiny, whose error handling once left the Summary blank after startup.
  fixture_env <- new.env()
  sys.source(test_path("fixtures", "webr-hybrid-chain.R"), fixture_env)
  hybrid <- fixture_env$webr_hybrid_chain
  environment(hybrid) <- asNamespace("shiny")
  local_mocked_bindings(hybrid_chain = hybrid, .package = "shiny")
  primary <- "P-uniform star"
  path <- build_fixture_app(prepared(), "Primary fixture", primary_model = primary)
  expect_identical(jsonlite::read_json(file.path(path, "validation.json"))$primary_model, primary)
  expect_error(generate_shiny(prepared(), "x", primary_model = "Not a model", save_to_folder = tempfile(), launch_app = FALSE),
    "primary_model must name exactly one model")
  env <- local_app(path)
  shiny::testServer(env$server, {
    # Evaluated before Analyze, as a connected browser does: it must not abort.
    expect_error(output$effectestimate, class = "shiny.silent.error")
    session$setInputs(outliers_z_scores = c(-10, 10), go = 1)
    # Without a declared direction P-uniform* cannot be fitted; the headline says so and shows no other model's estimate.
    headline <- as.character(output$primary_estimate$html)
    expect_match(headline, "Not estimated for this selection: ")
    expect_match(headline, "does not substitute another model")
    expect_false(grepl("CI\u00a0[", headline, fixed = TRUE))
    expect_match(output$effectestimate, paste0('<tbody><tr class="metaui-primary-row"><td>', primary), fixed = TRUE)
    provenance <- data_list()$provenance
    expect_identical(provenance$value[provenance$field == "primary_model"], primary)
    # An empty selection blanks the table, which redraws once effects are selected again.
    session$setInputs(outliers_z_scores = c(9, 10), go = 2)
    expect_error(output$effectestimate, class = "shiny.silent.error")
    expect_match(as.character(output$primary_estimate$html), "No effects match this selection", fixed = TRUE)
    session$setInputs(outliers_z_scores = c(-10, 10), go = 3)
    expect_match(output$effectestimate, "metaui-track-diamond", fixed = TRUE)
  })
})

test_that("one effect per study: a single random-effects model by default, and dependent uploads are refused", {
  skip_on_cran() # builds an app; CI runs it
  set.seed(3); x <- data.frame(study = paste0("S", 1:8), yi = rnorm(8, .3, .2), vi = runif(8, .01, .05))
  d <- prepare_data(x, "study", "yi", variance = "vi")
  path <- tempfile(); on.exit(unlink(path, recursive = TRUE), add = TRUE)
  expect_message(generate_shiny(d, "Independent", save_to_folder = path, launch_app = FALSE), "one random-effects model")
  env <- local_app(path)
  expect_identical(env$models_to_run$name[1], "Random-Effects Model")
  shiny::testServer(env$server, {
    session$setInputs(outliers_z_scores = c(-10, 10), go = 1)
    sheets <- data_list()
    valid <- tempfile(fileext = ".xlsx"); on.exit(unlink(valid), add = TRUE)
    writexl::write_xlsx(sheets, valid)
    session$setInputs(uploadData = list(datapath = valid, name = "same.xlsx"), executeUpload = 1)
    expect_false(is.null(state_values$uploaded_data))
    state_values$uploaded_data <- NULL
    sheets$dataset$metaUI__study_id[2] <- sheets$dataset$metaUI__study_id[1]
    sheets$dataset$metaUI__effect_id[2] <- "2"
    file <- tempfile(fileext = ".xlsx"); on.exit(unlink(file), add = TRUE)
    writexl::write_xlsx(sheets, file)
    session$setInputs(uploadData = list(datapath = file, name = "dependent.xlsx"), executeUpload = 1)
    expect_null(state_values$uploaded_data)
  })
})

test_that("quotes, braces, symbols and URLs in labels and levels give a parseable, working app", {
  skip_on_cran() # builds an app; CI runs it
  x <- fixture()
  x$group <- factor(rep(c("a", '"quoted" b'), 8)); x$dose <- c(1:15, NA); x$share <- seq_len(16) / 16
  x$url <- rep(c("10.1234/abc", "https://example.org/?a=1&b=2"), 8)
  d <- prepared(x, filters = c('The "kind" (x+)' = "group", "Dose (mg)" = "dose", "R&D %" = "share"), url = "url")
  path <- build_fixture_app(d, 'Study "A" {literal}', citation = 'Example "quoted" citation', eff_size_type_label = "A 'label'")
  for (file in c("global.R", "ui.R", "server.R", "labels_and_options.R")) expect_silent(parse(file.path(path, file)))
  env <- local_app(path)
  expect_match(as.character(env$ui), "&quot;quoted&quot; b", fixed = TRUE)
  shiny::testServer(env$server, {
    do.call(session$setInputs, default_inputs(env))
    session$setInputs(go = 1)
    expect_equal(nrow(df_filtered()), 16)
    expect_true(all(estimatesfiltered()$status[1:2] == "ok"))
  })
})

test_that("invalid arguments and options fail before anything is written", {
  d <- prepared()
  path <- tempfile("metaui-bad-"); on.exit(unlink(path, recursive = TRUE))
  bad_options <- list(list(typo_option = 1), list(shiny_theme = "not-a-theme"), list(max_forest_plot_rows = 1.5),
    list(prediction_level = .8), list(opening_results = "yes"), list(aggregation_method = "median"), list(intro = 123))
  for (options in bad_options) {
    expect_error(generate_shiny(d, "Bad", save_to_folder = path, launch_app = FALSE, options = options), info = names(options))
    expect_false(dir.exists(path))
  }
  expect_error(generate_shiny(d, "", save_to_folder = path, launch_app = FALSE), "dataset_name")
  expect_error(generate_shiny(d, "Bad", design = list(accent = "#FFFFFF"), save_to_folder = path, launch_app = FALSE), "contrast")
  # Data changed after prepare_data() no longer matches its validation report.
  expect_error(generate_shiny(d[1:4, ], "Subset", save_to_folder = path, launch_app = FALSE), "stale")
  expect_false(dir.exists(path))
})

test_that("generated apps declare and check the packages they use", {
  suggests <- trimws(gsub("\\([^)]*\\)", "", strsplit(utils::packageDescription("metaUI")$Suggests, ",")[[1]]))
  expect_true(all(metaUI:::metaUI_app_suggests %in% suggests))
  expect_true(all(c(metaUI:::declared_imports(), metaUI:::metaUI_app_suggests) %in% metaUI:::app_dependencies()))
  expect_identical(metaUI:::metaUI_app_minimums[["ggplot2"]], "3.5.0")
  # meta is needed only when author code calls it, not when prose or strings mention it.
  expect_false(metaUI:::models_use_meta(metaui_default_models()$code))
  for (code in c("# meta::metagen(x)", '"meta::metagen(x)"', 'x <- "library(meta)"'))
    expect_false(metaUI:::models_use_meta(code))
  for (code in c("meta::metagen(x)", 'require("meta")', 'requireNamespace("meta", quietly = TRUE)', 'base::library(package = "meta")'))
    expect_true(metaUI:::models_use_meta(code))
  expect_true(grepl("packageVersion('meta')", metaUI:::generate_global.R("g", uses_meta = TRUE), fixed = TRUE))
  local_mocked_bindings(missing_app_packages = function(meta = FALSE) c("weightr", "zcurve"))
  expect_error(metaUI:::check_app_packages(), 'install.packages\\(c\\("weightr", "zcurve"\\)\\)')
})
