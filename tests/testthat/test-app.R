# Building apps end to end: generate_shiny(), build_app() and the generated server.
skip_without_app_packages()

test_that("a default build parses quoted labels, runs its server, handles uploads and protects edited files", {
  skip_on_cran()
  x <- fixture(); x$year <- 2001:2016; x$group <- factor(rep(c('"quoted" G1', paste0("G", 2:8)), each = 2))
  x$url <- rep(c("10.1234/abc", "https://example.org/?a=1&b=2"), 8)
  d <- prepared(x, filters = c(Year = "year", Group = "group"), url = "url")
  path <- build_fixture_app(d, 'Study "A" {literal}', citation = 'Example "quoted" citation', eff_size_type_label = "A 'label'")
  expect_true(all(file.exists(file.path(path, c("global.R", "ui.R", "server.R", "models.R", "analysis.R", "validation.json", "opening_results.rds")))))
  for (f in c("global.R", "ui.R", "server.R", "labels_and_options.R")) expect_silent(parse(file.path(path, f)))
  expect_false(any(grepl("install.packages", readLines(file.path(path, "global.R")), fixed = TRUE)))
  report <- jsonlite::read_json(file.path(path, "validation.json"))
  expect_true(report$retained_rows == 16 && report$aggregation$correlation == .6 && is.null(report$primary_model))
  # Opening results answer the first visit; editing an analysis file retires them so the server fits fresh.
  env <- local_app(path)
  expect_match(as.character(env$ui), "&quot;quoted&quot; G1", fixed = TRUE)
  expect_length(env$metaUI_opening$moderators, 2L)
  opening_tbl <- env$metaUI_opening$fit$value$table
  shiny::testServer(env$server, { do.call(session$setInputs, default_inputs(env)); session$setInputs(go = 1); expect_true(estimatesreactive()$precomputed) })
  writeLines("# hand edit", "author.R")
  expect_null(env$metaUI_opening_load("."))
  env <- local_app(path)
  ref <- metafor::rma.mv(d$metaUI__effect_size, V = metafor::vcalc(d$metaUI__variance, cluster = d$metaUI__study_id, obs = d$metaUI__effect_id, rho = .6),
    random = ~ 1 | metaUI__study_id/metaUI__effect_id, data = d, method = "REML", test = "t", sparse = TRUE)
  u <- as.data.frame(d); attr(u, "metaUI_validation") <- NULL
  u$metaUI__filter_Year[1:2] <- c(1900, NA_real_); u$metaUI__es_z[1] <- 20
  u$metaUI__effect_size[1] <- u$metaUI__input_effect[1] <- mean(d$metaUI__effect_size) + 20 * sd(d$metaUI__effect_size)
  xlsx <- tempfile(fileext = ".xlsx"); on.exit(unlink(xlsx), add = TRUE)
  writexl::write_xlsx(list(dataset = u, filters = data.frame(
    id = c(rep("outliers_z_scores", 2), rep("metaUI__filter_Year", 2), rep("metaUI__filter_Group", 2)),
    selection = c(-100, 100, 1800, 2100, '"quoted" G1', "G2"))), xlsx)
  shiny::testServer(env$server, {
    expect_error(capture_filters(), class = "shiny.silent.error")
    init <- default_inputs(env); do.call(session$setInputs, init); session$setInputs(go = 1)
    table <- estimatesfiltered()
    for (col in c("Model", "es", "LCL", "UCL", "k", "status")) expect_equal(opening_tbl[[col]], table[[col]], info = col)
    expect_equal(table$fit_es[1], as.numeric(ref$b), tolerance = 1e-8)
    expect_false(estimatesreactive()$cache_hit)
    expect_match(as.character(output$primary_estimate$html), "No primary model is set\\.")
    expect_match(output$effectestimate, "95% CI")
    session$setInputs(outliers_z_scores = c(0, init$outliers_z_scores[2]))
    expect_true(filters_changed() && nrow(df_filtered()) == 16L)
    session$setInputs(outliers_z_scores = init$outliers_z_scores, go = 2)
    expect_true(estimatesreactive()$cache_hit && identical(estimatesfiltered()$fit_es, table$fit_es))
    moderator_store$put("before-upload", TRUE)
    # Uploaded workbook replaces data, restores saved filters (extreme + NA), and invalidates the cache.
    session$setInputs(uploadData = list(datapath = xlsx, name = "extremes.xlsx"), executeUpload = 1)
    expect_null(moderator_store$get("before-upload"))
    expect_true(!is.null(state_values$pending_upload_filters))
    expect_error(data_list(), class = "shiny.silent.error")
    session$setInputs(outliers_z_scores = c(-100, 100), metaUI__filter_Year = c(1800, 2100),
      metaUI__filter_Group = c('"quoted" G1', "G2"), go = 3)
    expect_true(is.null(state_values$pending_upload_filters) && nrow(df_filtered()) == 4L &&
      df_filtered()$metaUI__es_z[1] == 20 && is.na(df_filtered()$metaUI__filter_Year[2]))
    sel <- selected_export()
    expect_equal(nrow(sel), 4L)
    expect_false(any(grepl("^metaUI__", names(sel))))
    expect_true(all(c("study", "effect_id", "effect_size", "variance", "se", "z_score", "Year", "Group") %in% names(sel)))
    session$setInputs(sesoi = NA_real_)
    expect_equal(nrow(data_list()$dataset), 16L)
    expect_false(estimatesreactive()$cache_hit || identical(estimatesfiltered()$fit_es, table$fit_es))
    # Empty category selection survives workbook round trip instead of becoming "all categories".
    session$setInputs(metaUI__filter_Group = character(), go = 4)
    expect_equal(nrow(df_filtered()), 0L)
    expect_equal(nrow(selected_export()), 0L)
    expect_true(all(c("study", "effect_size", "Group") %in% names(selected_export())))
    writexl::write_xlsx(data_list(), xlsx); session$setInputs(metaUI__filter_Group = "G2")
    session$setInputs(uploadData = list(datapath = xlsx, name = "empty.xlsx"), executeUpload = 2)
    expect_identical(state_values$pending_upload_filters$metaUI__filter_Group$selection, character())
  })
  # Edited generated files and stale data fail before writing.
  original <- readLines("server.R"); cat("\n# author edit\n", file = "ui.R", append = TRUE)
  expect_error(generate_shiny(d, "Third", save_to_folder = path, launch_app = FALSE), "changed since metaUI built the app there: ui.R")
  expect_identical(readLines("server.R"), original)
  bad <- tempfile("metaui-bad-"); on.exit(unlink(bad, recursive = TRUE), add = TRUE)
  expect_error(generate_shiny(d[1:4, ], "Stale", save_to_folder = bad, launch_app = FALSE), "stale")
  expect_false(dir.exists(bad))
  # A folder that holds no metaUI app is never written into.
  other <- tempfile(); dir.create(other); on.exit(unlink(other, recursive = TRUE), add = TRUE); writeLines("x", file.path(other, "ui.R"))
  expect_error(generate_shiny(d, "Other", save_to_folder = other, launch_app = FALSE), "holds no app built")
})

test_that("build_app() builds from JSON with GLS options, handles overwrite, and refuses ambiguous configs", {
  skip_on_cran()
  root <- tempfile(); dir.create(root); on.exit(unlink(root, recursive = TRUE))
  raw <- data.frame(study = c("S1", "S1", rep(paste0("S", 2:8), each = 2)), id = 1:16,
    yi = c(0, 2, .2, .3, .1, .4, .2, .5, .3, .2, .1, .3, .4, .5, .2, .3), vi = c(.01, .25, rep(c(.03, .04), 7)),
    region = rep(c("West", "East"), 8))
  utils::write.csv(raw, file.path(root, "data.csv"), row.names = FALSE)
  config <- list(schema_version = 1, data = "data.csv", output = "app", dataset_name = "JSON fixture",
    primary_model = "Random-Effects Multilevel Model",
    mapping = list(study_label = "study", es_field = "yi", variance = "vi", es_type = "SMD", direction = "unspecified", es_id = "id",
      filters = list(Region = "region"), categorical_filters = list("region")),
    options = list(correlation_dependent = .8, aggregation_method = "gls", opening_results = FALSE))
  path <- file.path(root, "config.json"); write <- function(cfg) jsonlite::write_json(cfg, path, auto_unbox = TRUE)
  write(config)
  expect_warning(suppressMessages(build_app(path)), "GLS study-level aggregation assigns negative weights")
  report <- jsonlite::read_json(file.path(root, "app", "validation.json"))
  expect_identical(c(report$primary_model, report$aggregation$method, unlist(report$aggregation$diagnostics$negative_weight_studies)),
    c(config$primary_model, "gls", "S1"))
  expect_equal(report$aggregation$correlation, .8)
  expect_identical(levels(readRDS(file.path(root, "app", "dataset.rds"))$metaUI__filter_Region), c("East", "West"))
  cat("# hand edit\n", file = file.path(root, "app", "ui.R"), append = TRUE)
  expect_error(suppressWarnings(build_app(path)), "build_app\\(\\.\\.\\., overwrite = TRUE\\)")
  expect_true(file.exists(suppressWarnings(suppressMessages(build_app(path, overwrite = TRUE)))))
  config$output <- "other"
  for (item in list(list(p = "Unknown configuration", c = list(unknown = TRUE)), list(p = "schema_version", c = list(schema_version = 99)),
    list(p = "primary_model must name exactly one model", c = list(primary_model = "Unknown")),
    list(p = "options\\$aggregation_method", c = list(options = list(aggregation_method = "median"))))) {
    write(utils::modifyList(config, item$c)); expect_error(build_app(path), item$p); expect_false(dir.exists(file.path(root, "other")))
  }
  alternatives <- config; alternatives$mapping$alternatives <- list(Corrected = list(es_field = "yi", variance = "vi", es_type = "SMD", justification = "x"))
  expect_error(build_app(alternatives), "Set schema_version to 2 to use alternatives")
  justified <- config
  justified$mapping$primary_justification <- "As reported."
  expect_error(build_app(justified), "Set schema_version to 2 to use primary_justification")
  no_dir <- config; no_dir$mapping$direction <- NULL
  expect_error(build_app(no_dir), "Mapping requires.*direction")
})

test_that("moderators omitted from opening results are fitted on demand", {
  skip_on_cran()
  x <- fixture()
  x$year <- 2001:2016
  x$group <- rep(c("East", "West"), each = 8)
  path <- build_fixture_app(prepared(x, filters = c(Year = "year", Group = "group")),
    options = list(opening_results = FALSE))
  expect_true(metaUI:::opening_precompute(path, moderator_bytes = 1))
  env <- local_app(path)
  expect_length(env$metaUI_opening$moderators, 0L)
  shiny::testServer(env$server, {
    do.call(session$setInputs, default_inputs(env))
    session$setInputs(go = 1, moderator = "metaUI__filter_Group")
    expect_true(estimatesreactive()$precomputed)
    expect_false(is.null(moderator_fit()))
  })
})

test_that("one effect per study: defaults to one random-effects model and refuses dependent uploads", {
  skip_on_cran()
  set.seed(3); x <- data.frame(study = paste0("S", 1:8), yi = rnorm(8, .3, .2), vi = runif(8, .01, .05))
  d <- prepare_data(x, "study", "yi", variance = "vi", direction = "unspecified")
  path <- tempfile(); on.exit(unlink(path, recursive = TRUE), add = TRUE)
  expect_message(generate_shiny(d, "Independent", save_to_folder = path, launch_app = FALSE, options = list(opening_results = FALSE)), "one random-effects model")
  env <- local_app(path)
  expect_identical(env$models_to_run$name[1], "Random-Effects Model")
  valid <- tempfile(fileext = ".xlsx"); dep <- tempfile(fileext = ".xlsx"); on.exit(unlink(c(valid, dep)), add = TRUE)
  df <- as.data.frame(d); attr(df, "metaUI_validation") <- NULL
  fl <- data.frame(id = rep("outliers_z_scores", 2), selection = c(-10, 10))
  writexl::write_xlsx(list(dataset = df, filters = fl), valid)
  df$metaUI__study_id[2] <- df$metaUI__study_id[1]; df$metaUI__effect_id[2] <- "2"
  writexl::write_xlsx(list(dataset = df, filters = fl), dep)
  shiny::testServer(env$server, {
    session$setInputs(uploadData = list(datapath = valid, name = "same.xlsx"), executeUpload = 1)
    expect_false(is.null(state_values$uploaded_data))
    state_values$uploaded_data <- NULL
    session$setInputs(uploadData = list(datapath = dep, name = "dependent.xlsx"), executeUpload = 2)
    expect_null(state_values$uploaded_data)
  })
})

test_that("metaUI_selected_data() exports readable columns on displayed and fitting scales", {
  x <- data.frame(study = c("S1", "S2"), r = c(0.3, -0.2), vr = c(0.02, 0.03),
    country = factor(c("DE", "UK")), note = c("a", "b"), se = c("extra1", "extra2"))
  d <- prepare_data(x, "study", "r", variance = "vr", es_type = "COR", variance_scale = "r", direction = "unspecified", filters = c(Country = "country"))
  d$tags <- I(list(c("one", "two"), "three"))
  d$mat <- I(matrix(1:4, nrow = 2))
  out <- metaUI:::metaUI_selected_data(d[1, , drop = FALSE], d)
  expect_equal(nrow(out), 1L)
  expect_false(any(grepl("^metaUI__", names(out))))
  expect_true(all(c("study", "effect_id", "r", "fisher_z", "variance_z", "se_z", "z_score", "Country", "note", "se", "tags", "mat") %in% names(out)))
  expect_equal(out$r, 0.3, tolerance = 1e-12)
  expect_equal(out$fisher_z, atanh(0.3), tolerance = 1e-12)
  expect_identical(out$tags, "one; two")
  expect_identical(out$mat, "1; 3")
  # Filter name colliding with core column is disambiguated instead of overwriting.
  d2 <- prepare_data(x, "study", "r", variance = "vr", es_type = "COR", variance_scale = "r", fitting_scale = "r", direction = "unspecified", filters = c(study = "country"))
  out2 <- metaUI:::metaUI_selected_data(d2, d2)
  expect_true(all(c("study", "study_1", "r", "variance_r", "se_r", "se") %in% names(out2)))
  expect_identical(out2$study, c("S1", "S2"))
  expect_identical(as.character(out2$study_1), c("DE", "UK"))
  # 2x2 counts remain exported even when uploaded source lacks metaUI_validation, and list-valued mapped labels normalize.
  or_raw <- data.frame(study = c("S1", "S2"), a = c(10, 12), b = c(20, 18), c = c(5, 8), d = c(25, 22))
  or_built <- prepare_data(or_raw, "study", counts = c(ai = "a", bi = "b", ci = "c", di = "d"), es_type = "OR", direction = "unspecified")
  or_uploaded <- or_built; attr(or_uploaded, "metaUI_validation") <- NULL
  or_uploaded$metaUI__es_label <- I(list(c("one", "two"), "three"))
  or_out <- metaUI:::metaUI_selected_data(or_uploaded[1, , drop = FALSE], or_uploaded, or_built)
  expect_true(all(c("odds_ratio", "log_or", "ai", "bi", "ci", "di", "effect_label") %in% names(or_out)))
  expect_identical(or_out$effect_label, "one; two")
})

test_that("the computation comparison reuses fitted rows, keeps one table per selection, opens on the build's table and honours the opt-outs", {
  skip_on_cran()
  x <- fixture(); x$alt <- x$yi * .9; x$year <- 2001:2016
  d <- prepared(x, filters = c(Year = "year"), alternatives = list(Corrected = list(es_field = "alt", variance = "vi", es_type = "SMD", justification = "x")))
  # Counts the models fitted for the comparison itself; the identical fresh tables are fitted outside it.
  counted <- function(path) {
    env <- local_app(path, frame = parent.frame()); count <- new.env(); count$n <- 0L; count$on <- FALSE
    one <- env$metaUI_fit_one_model; rows <- env$metaUI_fit_rows
    env$metaUI_fit_one_model <- function(...) { if (count$on) count$n <- count$n + 1L; one(...) }
    env$metaUI_fit_rows <- function(...) { count$on <- TRUE; on.exit(count$on <- FALSE); rows(...) }
    list(env = env, count = count)
  }
  check <- function(app, cmp, df, source_df = app$env$metaUI__df) {
    env <- app$env; choices <- env$metaUI_computations(env$metaUI__df)
    fresh <- do.call(rbind, lapply(seq_along(choices), function(i) data.frame(computation = names(choices)[i],
      env$metaUI_fit_models(env$metaUI_select_computation(df, unname(choices[i]), contract = source_df),
        env$models_to_run[1:2, ], env$correlation_dependent, env$aggregation_method[1], env$prediction_level)$table, row.names = NULL)))
    keep <- setdiff(names(cmp), c("fit_seconds", "cache_hit"))
    expect_identical(cmp[keep], fresh[keep])
  }
  app <- counted(build_fixture_app(d, "Comparison"))
  xlsx <- tempfile(fileext = ".xlsx"); on.exit(unlink(xlsx), add = TRUE)
  u <- as.data.frame(d); attr(u, "metaUI_validation") <- NULL; u$metaUI__variance[1] <- u$metaUI__variance[1] * 2; u$metaUI__se[1] <- sqrt(u$metaUI__variance[1])
  u$metaUI__input_variance[1] <- u$metaUI__variance[1]; u$vi[1] <- u$metaUI__variance[1]
  writexl::write_xlsx(list(dataset = u, filters = data.frame(id = rep("outliers_z_scores", 2), selection = c(-100, 100))), xlsx)
  shiny::testServer(app$env$server, {
    go <- 0L
    run <- function(..., fits, hits) {
      app$count$n <- 0L; go <<- go + 1L; session$setInputs(..., go = go); estimatesfiltered()
      cmp <- computations_comparison()
      expect_identical(c(app$count$n, cmp$cache_hit), c(fits, hits), info = paste("go", go))
      check(app, cmp, df_filtered(), applied_source_df())
    }
    do.call(session$setInputs, default_inputs(app$env))
    # The build saved the default selection's table, so neither calculation is fitted.
    run(fits = 0L, hits = rep(TRUE, 4))
    # Switching calculation keeps the selection's table.
    run(computation = "alt1", fits = 0L, hits = rep(TRUE, 4))
    # A changed filter is a new selection: Summary's rows answer its calculation.
    run(metaUI__filter_Year = c(2003, 2014), fits = 2L, hits = c(FALSE, FALSE, TRUE, TRUE))
    run(computation = "primary", metaUI__filter_Year = c(2001, 2016), fits = 0L, hits = rep(TRUE, 4))
    # Six selections are kept; the seventh pushes out the oldest.
    for (end in 2010:2014) run(metaUI__filter_Year = c(2001, end), fits = 2L, hits = c(TRUE, TRUE, FALSE, FALSE))
    run(metaUI__filter_Year = c(2001, 2015), fits = 2L, hits = c(TRUE, TRUE, FALSE, FALSE))
    run(metaUI__filter_Year = c(2001, 2010), fits = 0L, hits = rep(TRUE, 4))
    run(metaUI__filter_Year = c(2001, 2016), fits = 2L, hits = c(TRUE, TRUE, FALSE, FALSE))
    # Uploaded data replace the source, so nothing fitted on the built data answers.
    session$setInputs(uploadData = list(datapath = xlsx, name = "changed.xlsx"), executeUpload = 1)
    run(outliers_z_scores = c(-100, 100), fits = 2L, hits = c(TRUE, TRUE, FALSE, FALSE))
    expect_false(isTRUE(estimatesreactive()$precomputed))
  })
  # fit_cache_entries = 0 keeps no comparison tables; the build's table still answers its own selection.
  off <- counted(build_fixture_app(d, "No cache", options = list(fit_cache_entries = 0L)))
  shiny::testServer(off$env$server, {
    go <- 0L
    run <- function(..., fits, hits) {
      off$count$n <- 0L; go <<- go + 1L; session$setInputs(..., go = go); estimatesfiltered()
      cmp <- computations_comparison()
      expect_identical(c(off$count$n, cmp$cache_hit), c(fits, hits), info = paste("go", go))
      check(off, cmp, df_filtered(), applied_source_df())
    }
    do.call(session$setInputs, default_inputs(off$env))
    run(fits = 0L, hits = rep(TRUE, 4))
    run(computation = "alt1", fits = 0L, hits = rep(TRUE, 4))
    # Without a cache, Summary keeps no fits either, so another selection is fitted in full, every time.
    run(computation = "primary", metaUI__filter_Year = c(2003, 2014), fits = 4L, hits = rep(FALSE, 4))
    run(computation = "alt1", fits = 4L, hits = rep(FALSE, 4))
    run(computation = "primary", metaUI__filter_Year = c(2001, 2016), fits = 0L, hits = rep(TRUE, 4))
  })
  # Without opening results (the author's opt-out), the session fits as before: only the alternative.
  fresh_path <- build_fixture_app(d, "No opening", options = list(opening_results = FALSE))
  expect_false(file.exists(file.path(fresh_path, "opening_results.rds")))
  fresh <- counted(fresh_path)
  shiny::testServer(fresh$env$server, {
    fresh$count$n <- 0L; do.call(session$setInputs, default_inputs(fresh$env)); session$setInputs(go = 1); estimatesfiltered()
    cmp <- computations_comparison()
    expect_identical(c(fresh$count$n, cmp$cache_hit), c(2L, TRUE, TRUE, FALSE, FALSE))
    check(fresh, cmp, df_filtered(), applied_source_df())
  })
})

test_that("the build's comparison table is saved only for built-in models and used only while it matches", {
  skip_on_cran()
  x <- fixture(); x$alt <- x$yi * .9; x$year <- 2001:2016
  d <- prepared(x, filters = c(Year = "year"), alternatives = list(Corrected = list(es_field = "alt", variance = "vi", es_type = "SMD", justification = "x")))
  path <- build_fixture_app(d, "Saved comparison")
  saved <- readRDS(file.path(path, "opening_results.rds"))
  # Tables only: the key is rebuilt from the opening analysis's data.
  expect_named(saved$comparison, c("models", "correlation", "aggregation", "table", "table_hash"))
  expect_identical(saved$comparison$table$computation, rep(c("As supplied", "Corrected"), each = 2))
  expect_lt(utils::object.size(saved$comparison), 50 * 1024)
  # Seeds the store only while models and settings match; a damaged entry is ignored.
  seeded <- function(change) {
    s <- saved; s$comparison <- change(s$comparison); saveRDS(s, file.path(path, "opening_results.rds"))
    env <- local_app(path, frame = parent.frame())
    res <- new.env()
    shiny::testServer(env$server, res$n <- length(comparison_store$entries))
    res$n
  }
  expect_identical(seeded(identity), 1L)
  expect_identical(seeded(function(x) { x$correlation <- .5; x }), 0L)
  expect_identical(seeded(function(x) { x$models$code[1] <- "custom"; x }), 0L)
  expect_identical(seeded(function(x) { x$table <- NULL; x }), 0L)
  expect_identical(seeded(function(x) { x$table <- x$table[-1, ]; x }), 0L)
  expect_identical(seeded(function(x) { x$table$es[1] <- 123; x }), 0L)
  expect_identical(seeded(function(x) "corrupt"), 0L)
  writeLines("not an RDS file", file.path(path, "opening_results.rds"))
  env <- local_app(path)
  expect_null(env$metaUI_opening)
  shiny::testServer(env$server, expect_length(comparison_store$entries, 0L))
  # A failed fit is not saved: it may come from the build machine rather than the data.
  s <- saved; s$comparison <- NULL; saveRDS(s, file.path(path, "opening_results.rds"))
  env <- local_app(path)
  rows <- env$metaUI_fit_rows
  env$metaUI_fit_rows <- function(...) {
    table <- rows(...); table$status[1] <- "failed"; table$reason[1] <- "fixture fit failed"; table
  }
  shiny::testServer(env$server, {
    do.call(session$setInputs, default_inputs(env)); session$setInputs(go = 1)
    expect_error(comparison_opening(), "failed for As supplied.*fixture fit failed")
  })
  saveRDS(saved, file.path(path, "opening_results.rds"))
  # An edited analysis file retires the whole artifact, comparison included.
  cat("\n", file = file.path(path, "helpers.R"), append = TRUE)
  expect_null(local_app(path)$metaUI_opening)
  # Comparison errors reach the author even though routine server messages are suppressed.
  cat('\nmetaUI_fit_rows <- function(...) stop("comparison fixture failed")\n', file = file.path(path, "global.R"), append = TRUE)
  expect_message(metaUI:::opening_precompute(path), "will fit the default comparison.*comparison fixture failed")
  rebuilt <- readRDS(file.path(path, "opening_results.rds"))
  expect_true(isTRUE(rebuilt$fit$value$precomputed))
  expect_null(rebuilt$comparison)
  # Author-written extractions may read anything, so their comparison is not saved and is fitted per visit.
  models <- metaui_default_models()
  models$es[models$code == models$code[1]] <- "as.numeric(mod$b)"
  custom <- build_fixture_app(d, "Custom extraction", models = models)
  expect_null(readRDS(file.path(custom, "opening_results.rds"))$comparison)
})

test_that("opening results and startup stay slim without eagerly loading model or graphics packages", {
  skip_on_cran()
  x <- fixture(); x$year <- 2001:2016; x$extra_note <- paste("extra", seq_len(nrow(x)))
  d <- prepared(x, filters = c(Year = "year"))
  path <- build_fixture_app(d, "Slim boot")
  saved <- readRDS(file.path(path, "opening_results.rds"))
  expect_null(saved$fit$key[["data"]])
  expect_true(is.character(saved$fit$key[["data_hash"]]) && nzchar(saved$fit$key[["data_hash"]]))
  expect_null(saved$fit$value[["fit_data"]])
  expect_null(saved$fit$value$fits[[1]])
  expect_false("extra_note" %in% names(saved$fit$value$df_agg))
  expect_lt(length(serialize(saved, NULL)), 150000L)
  # generate_global.R() must return a single scalar string (no glue vector recycling across packages).
  expect_length(metaUI:::generate_global.R("Correlation (r)"), 1L)
  global_lines <- readLines(file.path(path, "global.R"))
  expect_identical(sum(grepl("^\\s*metaUI_missing_pkgs <- c\\(", global_lines)), 1L)
  expect_lt(length(global_lines), 200L)
  # Default apps no longer require puniform unless author model code calls it directly.
  deps_default <- utils::read.csv(file.path(path, "dependencies.csv"), stringsAsFactors = FALSE)$package
  expect_false("puniform" %in% deps_default)
  expect_true("puniform" %in% metaUI:::app_dependencies(puniform = TRUE))
  expect_true(metaUI:::models_use_package("puniform::puni_star(yi = 1, vi = 1)", "puniform"))
  expect_true(metaUI:::models_use_package("`::`(puniform, puni_star)", "puniform"))
  expect_true(metaUI:::models_use_package("function(x = requireNamespace('puniform')) x", "puniform"))
  expect_false(metaUI:::models_use_package(c("# puniform::foo", "x <- ("), "puniform"))
  expect_false(metaUI:::models_use_package("metaUI_puni_star_fit(df)", "puniform"))
  if (requireNamespace("renv", quietly = TRUE)) {
    # Loading/running renv can reset LC_COLLATE away from testthat's "C" locale.
    scanned <- local({
      old_collate <- Sys.getlocale("LC_COLLATE")
      on.exit(suppressWarnings(Sys.setlocale("LC_COLLATE", old_collate)), add = TRUE)
      unique(renv::dependencies(path, progress = FALSE)$Package)
    })
    expect_false("puniform" %in% scanned)
    expect_false("plotly" %in% scanned)
    # Server deployments find the plot device and font packages that plots load by name.
    for (pkg in metaUI:::metaUI_deploy_packages) if (requireNamespace(pkg, quietly = TRUE)) expect_true(pkg %in% scanned)
  }
  # Author puniform usage in any executable model field (including k) adds puniform to dependencies.csv.
  if (requireNamespace("puniform", quietly = TRUE)) {
    k_mod <- metaui_model("K uses puniform", aggregated = TRUE,
      fit = metaUI_univariate(df$metaUI__effect_size, df$metaUI__se),
      es = mod$b, LCL = mod$ci.lb, UCL = mod$ci.ub, k = { requireNamespace("puniform"); mod$k })
    k_app <- build_fixture_app(d, "K dep check", models = k_mod, options = list(opening_results = FALSE))
    k_deps <- utils::read.csv(file.path(k_app, "dependencies.csv"), stringsAsFactors = FALSE)$package
    expect_true("puniform" %in% k_deps)
  }
  # Sourcing global.R in a fresh R session loads opening_results.rds without loading Matrix, metafor or ggplot2.
  probe <- tempfile(fileext = ".R"); on.exit(unlink(probe), add = TRUE)
  writeLines(c(
    sprintf("setwd(%s)", deparse(path)),
    "source('global.R', local = FALSE)",
    "ns <- loadedNamespaces()",
    "cat(paste(c(!is.null(metaUI_opening), 'Matrix' %in% ns, 'metafor' %in% ns, 'ggplot2' %in% ns, 'plotly' %in% ns), collapse = ','))"
  ), probe)
  out <- system2(file.path(R.home("bin"), "Rscript"), probe, stdout = TRUE, stderr = FALSE)
  expect_identical(trimws(paste(out, collapse = "")), "TRUE,FALSE,FALSE,FALSE,FALSE")
  # If a new upload arrives and filter restoration times out before go runs, exports still match the applied analysis.
  env <- local_app(path)
  shiny::testServer(env$server, {
    do.call(session$setInputs, default_inputs(env)); session$setInputs(go = 1, sesoi = NA_real_)
    applied_src <- applied_source_df()
    expect_equal(nrow(data_list()$dataset), nrow(d))
    replaced <- d[1:4, , drop = FALSE]
    state_values$uploaded_data <- replaced
    state_values$pending_upload_filters <- NULL
    # Live filter previews (df_reactive / pending_rows) must not overwrite the applied export source before go runs.
    expect_equal(nrow(df_reactive()), 4L)
    expect_identical(applied_source_df(), applied_src)
    expect_equal(nrow(data_list()$dataset), nrow(d))
    expect_equal(nrow(selected_export()), nrow(d))
  })
})

test_that("generated apps precompile hot kernels, drop template srcrefs, guard JIT, and load tabs on demand", {
  skip_on_cran()
  old_keep <- options(keep.source = FALSE); on.exit(options(old_keep), add = TRUE)
  jit_before <- compiler::enableJIT(-1)
  models_file <- tempfile(fileext = ".R"); on.exit(unlink(models_file), add = TRUE)
  writeLines(c(
    'author_fit <- function(df) metafor::rma(yi = metaUI__effect_size, vi = metaUI__variance, data = df)',
    'models_to_run <- metaui_model("Commented", aggregated = TRUE, fit = {',
    '  # keep author comment',
    '  author_fit(df)',
    '}, extract = "rma")'
  ), models_file)
  path <- build_fixture_app(prepared(), "JIT and tabs", models = models_file, options = list(opening_results = FALSE))
  env <- local_app(path)
  expect_null(attr(env$server, "srcref"))
  expect_true(any(grepl("^<bytecode:", utils::capture.output(print(env$metaUI_rve_ce)))))
  expect_true(any(grepl("^<bytecode:", utils::capture.output(print(env$metaUI_puni_star_ll)))))
  expect_true(any(grepl("^<bytecode:", utils::capture.output(print(env$metaUI_puni_star_fit)))))
  expect_match(env$models_to_run$code[1], "# keep author comment", fixed = TRUE)
  expect_identical(compiler::enableJIT(-1), jit_before)
  shiny::testServer(env$server, {
    do.call(session$setInputs, default_inputs(env)); session$setInputs(go = 1, sesoi = NA_real_)
    expect_identical(compiler::enableJIT(-1), jit_before)
    script <- reproduction_code("R")
    expect_match(script, "author_fit <- function", fixed = TRUE)
    expect_match(script, "# keep author comment", fixed = TRUE)
  })
  # Under a running Shiny server, metaUI_manage_jit() disables JIT and registers an app-level onStop restorer.
  stop_cb <- NULL; stop_session <- "unset"
  testthat::with_mocked_bindings(
    isRunning = function() TRUE,
    onStop = function(fun, session = NULL) { stop_cb <<- fun; stop_session <<- session },
    .package = "shiny",
    {
      on.exit(compiler::enableJIT(jit_before), add = TRUE)
      env$metaUI_manage_jit()
      expect_identical(compiler::enableJIT(-1), 0L)
      expect_null(stop_session)
      expect_true(is.function(stop_cb))
      stop_cb()
      expect_identical(compiler::enableJIT(-1), jit_before)
    }
  )
  js <- paste(readLines(file.path(path, "www", "metaui.js")), collapse = "\n")
  expect_false(grepl("metaui-preloading|backgroundOrder", js))
  expect_true(grepl("Preparing ", js, fixed = TRUE) && grepl("metaui-pane-loading", js, fixed = TRUE) && grepl("hide.bs.tab", js, fixed = TRUE))
})

test_that("only mapped filters create controls and each Sample output uses its own column", {
  skip_on_cran()
  x <- fixture()
  x$raw_metaUI__filter_notes <- "unmapped"
  x$group <- rep(c("Group A", "Group B"), 8)
  x$year <- 2001:2016
  x$year[c(1, 2, 3)] <- NA
  x$score <- 1:16
  x$score[c(1, 4)] <- NA
  d <- prepared(x, filters = c(Year = "year", Group = "group", Score = "score"))
  app <- build_fixture_app(d, options = list(opening_results = FALSE))
  expect_identical(readLines(file.path(app, "server.R")),
    readLines(system.file("template_code", "server.R", package = "metaUI")))
  env <- local_app(app)
  expect_false(grepl("raw_metaUI__filter_notes", as.character(env$ui), fixed = TRUE))
  shiny::testServer(env$server, {
    do.call(session$setInputs, default_inputs(env))
    session$setInputs(go = 1)
    expect_length(filters, 3)
    expect_match(output$summary_metaUI__filter_Year_table, "2004")
    expect_match(output$summary_metaUI__filter_Group_table, "Group A")
    expect_false(grepl("2004", output$summary_metaUI__filter_Score_table, fixed = TRUE))
    expect_identical(nrow(df_filtered()), nrow(d))
    expect_equal(unname(missing_counts()), c(3, 2))
    # Both checkboxes off. The row missing both values fails the other filter.
    session$setInputs(metaUI__filter_Year_include_NA = FALSE, metaUI__filter_Score_include_NA = FALSE)
    session$elapse(350)
    expect_equal(unname(missing_counts()), c(2, 1))
    session$setInputs(metaUI__filter_Group = "Group A")
    session$elapse(350)
    expect_equal(unname(missing_counts()), c(1, 0))
  })
})

test_that("the study search gets its names when the Forest plot tab opens", {
  skip_on_cran()
  skip_without_app_packages()
  env <- local_app(build_fixture_app(prepared(), "Study search"))
  sent <- list()
  env$updateSelectizeInput <- function(session, inputId, choices, ...) if (inputId == "forest_find") sent[[length(sent) + 1L]] <<- choices
  shiny::testServer(env$server, {
    do.call(session$setInputs, default_inputs(env))
    session$setInputs(metaui_tabs = "Summary", go = 1)
    expect_length(sent, 0L)
    session$setInputs(metaui_tabs = "Forest plot")
    expect_identical(sent, list(sort(unique(as.character(env$metaUI__df$metaUI__study_id)))))
    # Going back to the tab does not send them again.
    session$setInputs(metaui_tabs = "Summary")
    session$setInputs(metaui_tabs = "Forest plot")
    expect_length(sent, 1L)
  })
})
