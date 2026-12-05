skip_without_app_packages()

test_that("the sample overview has one output binding and follows the selection", {
  skip_on_cran() # builds an app; CI runs it
  path <- tempfile(); on.exit(unlink(path, recursive = TRUE))
  d <- prepared()
  generate_shiny(d, "Sample overview", save_to_folder = path, launch_app = FALSE)
  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(path)
  env <- new.env(parent = globalenv()); sys.source("global.R", env)
  html <- as.character(env$ui)
  expect_equal(lengths(regmatches(html, gregexpr('id="sample_overview"', html, fixed = TRUE))), 1L)
  shiny::testServer(env$server, {
    session$setInputs(outliers_z_scores = c(-10, 10), go = 1)
    before <- output$sample_overview
    session$setInputs(outliers_z_scores = c(0, 10), go = 2)
    expect_false(identical(before, output$sample_overview))
  })
})

test_that("forest PDFs hold every study over several pages, and PNGs the page shown", {
  skip_on_cran() # builds an app; CI runs it
  path <- tempfile(); on.exit(unlink(path, recursive = TRUE))
  d <- prepared()
  generate_shiny(d, "Forest pages", save_to_folder = path, launch_app = FALSE,
    options = list(max_forest_plot_rows = 8))
  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(path)
  env <- new.env(parent = globalenv()); sys.source("global.R", env)
  shiny::testServer(env$server, {
    session$setInputs(outliers_z_scores = c(-10, 10), go = 1)
    expect_match(output$forest_panel$html, 'id="forest_pdf"', fixed = TRUE)
    expect_match(output$forest_panel$html, 'id="forest_png"', fixed = TRUE)
    expect_match(output$foreststudies, "metaui-forest-key", fixed = TRUE)
    rows <- forest_rows()
    pages <- metaUI_forest_chunks(rows, forest_screen_order(), 8)
    expect_gt(length(pages), 1L)
    # Every effect appears once, and each page keeps whole studies.
    effects <- do.call(rbind, lapply(pages, function(x) x[x$kind == "Selected effect", ]))
    expect_setequal(paste(effects$study, effects$effect_id), paste(rows$study, rows$effect_id)[rows$kind == "Selected effect"])
    expect_false(any(duplicated(unlist(lapply(pages, function(x) unique(x$study[x$kind == "Selected effect"]))))))
    pdf <- output$forest_pdf
    expect_equal(readBin(pdf, "raw", 5), charToRaw("%PDF-"))
  })
})

test_that("inline filter help preserves HTML, Unicode and plain-text escaping", {
  skip_on_cran() # builds an app; CI runs it
  x <- fixture(); x$year <- 2001:2016; x$group <- factor(rep(c("A", "B"), 8))
  d <- prepare_data(x, "study", "yi", variance = "vi", es_id = "id",
    filters = c(Year = "year", Group = "group"))
  path <- tempfile(); on.exit(unlink(path, recursive = TRUE))
  generate_shiny(d, "Filter-help fixture", save_to_folder = path, launch_app = FALSE,
    filter_popups = list(Year = shiny::HTML("<b>Year's</b> \"quoted\" help <table><tr><td>Été</td></tr></table><a href='https://example.org'>Details</a>"), Group = "Scores < 5 or A&B"))
  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(path)
  env <- new.env(parent = globalenv()); sys.source("global.R", env)
  html <- as.character(env$ui)
  expect_match(html, "Help for Year", fixed = TRUE)
  expect_match(html, "Help for Group", fixed = TRUE)
  expect_match(html, "<td>Été</td>", fixed = TRUE)
  expect_match(html, "https://example.org", fixed = TRUE)
  expect_match(html, "Scores &lt; 5 or A&amp;B", fixed = TRUE)
  expect_match(html, "<b>Year's</b>", fixed = TRUE)
  expect_match(html, 'aria-controls="metaui-help-1"', fixed = TRUE)
  expect_false(any(grepl("shinyBS", readLines("global.R"), fixed = TRUE)))
  expect_true(file.exists("www/metaui.js"))
})

test_that("invalid forest limits fail before creating an app", {
  skip_on_cran() # builds an app; CI runs it
  for (limit in list(0, -1, 1.5, Inf, NA_real_, "10", c(1, 2))) {
    path <- tempfile()
    expect_error(generate_shiny(prepared(), "Bad limit", save_to_folder = path,
      launch_app = FALSE, options = list(max_forest_plot_rows = limit)),
      "positive finite whole number")
    expect_false(dir.exists(path))
  }
})

test_that("installed correlation example builds and matches its independent fit", {
  root <- tempfile(); dir.create(root); on.exit(unlink(root, recursive = TRUE))
  file.copy(system.file("examples", "correlations", "build.R", package = "metaUI"), root)
  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(root)
  env <- new.env(parent = globalenv()); sys.source("build.R", env)
  table <- fit(env$d, get_model_tibble(one_effect_per_study = TRUE)[1, ])$table
  expect_equal(table$fit_es[1], as.numeric(env$reference$b), tolerance = 1e-8)
  expect_equal(table$es[1], tanh(as.numeric(env$reference$b)), tolerance = 1e-8)
  expect_equal(table$LCL[1], tanh(env$reference$ci.lb), tolerance = 1e-8)
  expect_equal(table$UCL[1], tanh(env$reference$ci.ub), tolerance = 1e-8)
  expect_true(file.exists("correlation-app/validation.json"))
})

test_that("forest rows retain independent intervals and both summary models", {
  d <- prepared()
  estimates <- fit(d)$table
  rows <- metaUI:::metaUI_forest_rows(d, estimates)
  expect_equal(nrow(rows), nrow(d) + 2L)
  expect_equal(rows$label[rows$kind == "Model summary"], estimates$Model)
  expect_equal(rows$LCL[rows$kind == "Model summary"], estimates$LCL)
  expect_equal(rows$fit_UCL[1], d$metaUI__effect_size[1] + qnorm(.975) * d$metaUI__se[1])
  renamed <- get_model_tibble()[1:2, ]; renamed$name[1] <- "RE 2-level model"
  renamed_rows <- metaUI:::metaUI_forest_rows(d, fit(d, renamed)$table, renamed)
  expect_equal(renamed_rows$label[renamed_rows$kind == "Model summary"], c("RE 2-level model", "Robust Variance Estimation"))
  x <- fixture(); x$yi <- x$yi/2
  z <- prepared(x, es_type = "COR", variance_scale = "r")
  r <- metaUI:::metaUI_forest_rows(z, fit(z)$table)
  expect_equal(r$es, tanh(r$fit_es))
  expect_equal(r$LCL, tanh(r$fit_LCL))
  expect_equal(r$UCL, tanh(r$fit_UCL))
  expect_s3_class(metaUI:::metaUI_forest_plot(r, "r"), "ggplot")
})

test_that("interval assessments use strict bounds, valid intervals and display scales", {
  t <- data.frame(Model = letters[1:8], status = c(rep("ok", 6), "failed", "unsupported"),
    LCL90 = c(-.1, .05, .21, -.4, -.2, -.5, NA, NA), UCL90 = c(.1, .1, .4, -.21, .2, .5, NA, NA))
  r <- metaUI:::metaUI_interval_assessment(t, .2, known_models = "a")
  expect_equal(r$assessment, c(rep("Interval within bounds",2), "Exceeds positive bound",
    "Exceeds negative bound", "Inconclusive", "Inconclusive", "Not assessed", "Not assessed"))
  expect_equal(r$threshold[1:6], c(.1, .1, .4, .4, .2, .5))
  expect_equal(r$interval[1], "90% CI")
  expect_match(r$interval[2], "unknown")
  expect_equal(metaUI:::metaUI_interval_assessment(t)$assessment[1], "No bound chosen")
  expect_error(metaUI:::metaUI_interval_assessment(t, 1, "r"), "between 0 and 1")
  expect_error(metaUI:::metaUI_interval_assessment(t, 0), "positive finite")
  expect_equal(nrow(metaUI:::metaUI_interval_assessment(t[0, ], .2)), 0L)
  # Monotone transform gives the same containment decisions on z and r scales.
  z <- t; z$LCL90 <- atanh(t$LCL90); z$UCL90 <- atanh(t$UCL90)
  expect_identical(metaUI:::metaUI_interval_assessment(t, .2, "r")$assessment,
    metaUI:::metaUI_interval_assessment(z, atanh(.2))$assessment)
  # The 95% interval is not used: without a 90% interval a model is not assessed.
  expect_equal(metaUI:::metaUI_interval_assessment(data.frame(Model = "a", status = "ok", LCL = -.1, UCL = .1), .2)$assessment, "Not assessed")
})

test_that("every default model gives a 90% interval nested in its 95% interval", {
  set.seed(4)
  d <- data.frame(study = rep(1:25, each = 2), es = rnorm(50, .25, .3), se = runif(50, .1, .3))
  x <- prepare_data(d, "study", "es", se = "se", es_type = "SMD", direction = "positive")
  t <- metaUI:::metaUI_fit_models(x, get_model_tibble())$table
  ok <- t$status == "ok"
  expect_true(all(is.finite(t$LCL90[ok]) & is.finite(t$UCL90[ok])))
  expect_true(all(t$LCL[ok] < t$LCL90[ok] & t$LCL90[ok] < t$es[ok] & t$es[ok] < t$UCL90[ok] & t$UCL90[ok] < t$UCL[ok]))
  # At 95%, the P-uniform* profile reproduces the package interval.
  agg <- metaUI:::metaUI_aggregate(x, .6)
  mod <- puniform::puni_star(yi = agg$metaUI__effect_size, vi = agg$metaUI__variance, alpha = .05, side = "right", method = "ML", boot = FALSE)
  expect_equal(metaUI:::metaUI_puni_star_interval(mod, agg, .95), c(mod$ci.lb, mod$ci.ub), tolerance = 1e-3)
})

test_that("changing the practical bound does not refit or change applied filters", {
  skip_on_cran() # builds an app; CI runs it
  path <- tempfile(); on.exit(unlink(path, recursive = TRUE))
  generate_shiny(prepared(), "Bound change", save_to_folder = path, launch_app = FALSE)
  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(path)
  env <- new.env(parent = globalenv()); sys.source("global.R", env)
  file <- tempfile(fileext = ".xlsx"); on.exit(unlink(file), add = TRUE)
  shiny::testServer(env$server, {
    session$setInputs(outliers_z_scores = c(-10, 10), go = 1)
    original <- estimatesreactive()
    expect_equal(length(known_interval_models), 7L)
    session$setInputs(sesoi = 1)
    expect_identical(estimatesreactive(), original)
    expect_false(filters_changed())
    expect_equal(data_list()$equivalence$bound, rep(1, 7))
    expect_true(any(interval_assessment()$assessment == "Interval within bounds"))
    writexl::write_xlsx(data_list(), file)
    expect_identical(metaUI:::metaUI_saved_bound(file), 1)
    session$setInputs(sesoi = -1)
    expect_match(interval_assessment()$reason, "positive finite")
    expect_identical(estimatesreactive(), original)
    # Empty selections still record the bound for upload.
    session$setInputs(sesoi = .5, outliers_z_scores = c(50, 60), go = 2)
    expect_equal(nrow(df_filtered()), 0L)
    writexl::write_xlsx(data_list(), file)
    expect_identical(metaUI:::metaUI_saved_bound(file), .5)
    session$setInputs(sesoi = NA)
    writexl::write_xlsx(data_list(), file)
    expect_identical(metaUI:::metaUI_saved_bound(file), NA_real_)
    writexl::write_xlsx(data_list()[c("dataset", "filters")], file)
    expect_identical(metaUI:::metaUI_saved_bound(file), NA_real_)  # no equivalence sheet
  })
})

test_that("phone-width plots keep legible widths and two-line forest labels", {
  expect_equal(metaUI:::metaUI_plot_width(NULL, 680), 680)
  expect_equal(metaUI:::metaUI_plot_width(NA, 680), 680)
  expect_equal(metaUI:::metaUI_plot_width(360, 680), 540)
  expect_equal(metaUI:::metaUI_plot_width(280, 680), 480)
  expect_equal(metaUI:::metaUI_plot_width(1000, 680), 1000)
  rows <- data.frame(row = 1:2, es = c(.1, .2), LCL = 0, UCL = .3, kind = "Selected effect",
    label = c("Short 2001", "A very long study label from an earlier replication project, 2019 (effect 3)"))
  labels <- ggplot2::ggplot_build(metaUI:::metaUI_forest_plot(rows, "SMD", label_width = 26))$layout$panel_params[[1]]$y$get_labels()
  expect_equal(labels[1], "Short 2001")
  lines <- strsplit(labels[2], "\n")[[1]]
  expect_length(lines, 2)
  expect_equal(lines[1], "A very long study label")
  expect_match(lines[2], "^….*2019 \\(effect 3\\)$")
  expect_lte(nchar(lines[2]), 26)
})

test_that("compact p-curve returns its notes as HTML only on request", {
  png(tempfile()); on.exit(dev.off(), add = TRUE)
  x <- metaUI:::metaUI_pcurve_data(prepared(direction = "positive"))
  invisible(suppressWarnings(utils::capture.output(r <- metaUI:::pcurve(x))))
  expect_null(r$notes)
  invisible(suppressWarnings(utils::capture.output(compact <- metaUI:::pcurve(x, compact = TRUE))))
  expect_type(compact$notes, "character")
  expect_gt(length(compact$notes), 0)
  expect_identical(compact$pcurveResults, r$pcurveResults)
})

test_that("prepare_data decodes HTML escapes in text and factor columns", {
  raw <- data.frame(study = c("Strack, Martin, &amp; Stepper (1988)", "Lee &#8211; Kim", "O&#39;Neil"),
    d = c(.1, .3, -.1), vi = rep(.02, 3), stim = factor(c("A &lt; B", "A &lt; B", "C")),
    note = c("&amp;lt; stays escaped once", NA, "plain"))
  expect_message(out <- prepare_data(raw, "study", "d", variance = "vi", filters = c(Stimulus = "stim")),
    "study, stim, note")
  expect_equal(as.character(out$metaUI__study_id), c("Strack, Martin, & Stepper (1988)", "Lee – Kim", "O'Neil"))
  expect_equal(levels(out$metaUI__filter_Stimulus), c("A < B", "C"))
  expect_equal(out$note, c("&lt; stays escaped once", NA, "plain"))
  expect_equal(metaUI:::metaUI_decode_entities(c("a &ndash; b &#X2014; c", "bad &#xD800; kept &amp; ok")),
    c("a \u2013 b \u2014 c", "bad &#xD800; kept & ok"))
})

test_that("tall forest plots repeat the x axis at the top", {
  rows <- data.frame(label = c("A: 1", "B: 1"), kind = "Selected effect", es = c(.1, .2), LCL = c(-.1, 0), UCL = c(.3, .4), row = 2:1)
  secondary <- function(...) metaUI:::metaUI_forest_plot(rows, "SMD", ...)$scales$get_scales("x")$secondary.axis
  expect_s3_class(secondary(top_axis = TRUE), "AxisSecondary")
  expect_s3_class(secondary(), "waiver")
})

test_that("double-escaped IDs are decoded once for alternatives and study details", {
  raw <- data.frame(study = c("A &amp;lt; B", "C &amp; D"), d = c(.1, .3), vi = c(.02, .03), d2 = c(.12, .28))
  out <- suppressMessages(prepare_data(raw, "study", "d", variance = "vi",
    alternatives = list(Alt = list(es_field = "d2", variance = "vi", es_type = "SMD", justification = "Test."))))
  expect_equal(as.character(out$metaUI__study_id), c("A &lt; B", "C & D"))
  info <- metaUI:::validate_study_info(data.frame(study = c("A &lt; B", "C &amp; D"), title = c("T1", "T2")), out)
  expect_setequal(info$study, c("A &lt; B", "C & D"))
})

test_that("visitors get precomputed default results that match a fresh fit", {
  skip_on_cran() # builds an app; CI runs it
  path <- tempfile(); on.exit(unlink(path, recursive = TRUE))
  generate_shiny(prepared(), "Opening", save_to_folder = path, launch_app = FALSE)
  expect_true(file.exists(file.path(path, "opening_results.rds")))
  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(path)
  env <- new.env(parent = globalenv()); suppressMessages(sys.source("global.R", env))
  opening <- env$metaUI_opening
  expect_false(is.null(opening$html$primary_estimate))
  key <- opening$fit$key
  fresh <- suppressWarnings(env$metaUI_fit_models(key$data, key$models, key$correlation, key$aggregation))$table
  saved <- opening$fit$value$table
  for (column in c("Model", "es", "LCL", "UCL", "k", "status")) expect_equal(saved[[column]], fresh[[column]], info = column)
  # The server answers the default selection from the saved fit, without refitting.
  defaults <- metaUI:::static_default_inputs(env); attr(defaults, "z_slider") <- NULL
  shiny::testServer(env$server, {
    do.call(session$setInputs, defaults)
    session$setInputs(go = 1)
    expect_true(estimatesreactive()$precomputed)
    expect_match(output$calculation_status, "Precomputed")
  })
  # Any edit to the app's analysis files retires the saved results.
  cat("\n# edited\n", file = "models.R", append = TRUE)
  expect_null(env$metaUI_opening_load("."))
})

test_that("forest rows combine a study's effects as the study-level models do and keep every effect", {
  d <- prepared()
  fit <- metaUI:::metaUI_fit_models(d, get_model_tibble(), .6, "unweighted")
  rows <- metaUI:::metaUI_forest_rows(d, fit$table)
  studies <- metaUI:::metaUI_forest_studies(fit$df_agg)
  expect_equal(studies$es, fit$df_agg$metaUI__effect_size)
  html <- metaUI:::metaUI_forest_html(rows, "SMD", studies)
  expect_equal(lengths(regmatches(html, gregexpr("metaui-forest-toggle", html, fixed = TRUE))), length(unique(d$metaUI__study_id)))
  expect_equal(lengths(regmatches(html, gregexpr("metaui-forest-effect metaui-forest-closed", html, fixed = TRUE))), nrow(d))
  expect_match(html, metaUI:::metaUI_minus(formatC(studies$es[1], format = "f", digits = 2)), fixed = TRUE)
})
