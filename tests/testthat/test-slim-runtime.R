# Apps with only metaUI's models run without the tidyverse and analyse only the mapped columns;
# apps with the authors' own models keep dplyr attached and every column. Fits of the published data
# are shared across sessions in a bounded, app-local store. Plots are drawn with base graphics.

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

tidyverse <- c("dplyr", "glue", "purrr", "stringr", "tibble", "tidyr")

# Runs R code in a fresh R process (the session's libraries, no metaUI attached) and returns its value.
run_clean <- function(code) {
  out <- tempfile(fileext = ".rds"); script <- tempfile(fileext = ".R")
  on.exit(unlink(c(out, script)), add = TRUE)
  writeLines(c("value <- local({", code, "})", sprintf("saveRDS(value, %s)", deparse(out))), script)
  old <- Sys.getenv(c("R_TESTS", "R_LIBS"), unset = NA)
  Sys.unsetenv("R_TESTS"); Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  on.exit({ for (n in names(old)) if (is.na(old[[n]])) Sys.unsetenv(n) else do.call(Sys.setenv, as.list(old[n])) }, add = TRUE)
  log <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", script), stdout = TRUE, stderr = TRUE))
  if (!file.exists(out)) stop("Clean R process failed:\n", paste(log, collapse = "\n"))
  readRDS(out)
}

test_that("default builds run without the tidyverse and analyse only the mapped columns", {
  skip_on_cran(); skip_without_app_packages()
  d <- slim_fixture()
  app <- build_fixture_app(d, "Slim", options = list(opening_results = FALSE))
  global <- readLines(file.path(app, "global.R"))
  expect_false(any(grepl("library(dplyr)", global, fixed = TRUE)))
  expect_true(any(grepl("metaUI_slim_runtime <- file.exists", global, fixed = TRUE)))
  deps <- utils::read.csv(file.path(app, "dependencies.csv"), stringsAsFactors = FALSE)$package
  expect_length(intersect(deps, c(tidyverse, "robumeta", "ragg", "systemfonts")), 0L)
  expect_false(any(grepl("dplyr|bind_rows|%>%", readLines(file.path(app, "models.R")))))
  if (requireNamespace("renv", quietly = TRUE)) {
    found <- unique(renv::dependencies(app, quiet = TRUE, progress = FALSE)$Package)
    expect_length(intersect(found, c(tidyverse, "stringi", "robumeta", "ragg", "systemfonts")), 0L)
  }
  env <- local_app(app)
  expect_true(env$metaUI_slim_runtime)
  expect_true(all(startsWith(names(env$metaUI__df), "metaUI__")))
  expect_identical(class(env$metaUI__df), "data.frame")
  expect_true(all(c("quality", "note") %in% names(env$metaUI__df_full)))
  expect_identical(env$metaUI__df_full[names(env$metaUI__df)], env$metaUI__df, ignore_attr = TRUE)
  for (a in c("metaUI_validation", "metaUI_alternatives", "metaUI_input_scale", "metaUI_primary_label"))
    expect_identical(attr(env$metaUI__df, a), attr(d, a), info = a)
  expect_true(isTRUE(attr(env$metaUI__df, "metaUI_is_builtin")) && isTRUE(attr(env$metaUI__df_full, "metaUI_is_builtin")))
})

test_that("author models.R with dplyr verbs and unmapped columns keeps the package-backed startup", {
  skip_on_cran(); skip_without_app_packages()
  d <- slim_fixture()
  models <- tempfile(fileext = ".R"); on.exit(unlink(models), add = TRUE)
  writeLines(c(
    "rated <- function(df) df %>% filter(!is.na(quality)) %>% mutate(w = quality)",
    "models_to_run <- dplyr::bind_rows(",
    "  metaui_model(\"Rated studies\", fit = metafor::rma(metaUI__effect_size, metaUI__variance, data = rated(df)), extract = \"rma\",",
    "    interval_type = \"95% CI (Wald)\"),",
    "  metaui_model(\"Random-Effects Multilevel Model\", fit = metaUI_multilevel_fit(df), extract = \"rma\"))"), models)
  app <- build_fixture_app(d, "Legacy", models = models, options = list(opening_results = FALSE))
  global <- readLines(file.path(app, "global.R"))
  expect_true(any(grepl("suppressPackageStartupMessages(library(dplyr))", global, fixed = TRUE)))
  expect_true(any(grepl("metaUI_slim_runtime <- FALSE", global, fixed = TRUE)))
  expect_true(any(grepl("metaUI_shared_cache(0L", global, fixed = TRUE)))
  deps <- utils::read.csv(file.path(app, "dependencies.csv"), stringsAsFactors = FALSE)$package
  expect_true(all(tidyverse %in% deps))
  # A models.R that only lists metaUI's default models, but is the authors' file, is also kept package-backed.
  copy <- tempfile(fileext = ".R"); on.exit(unlink(copy), add = TRUE)
  writeLines(c("# Our models", metaUI:::metaUI_models_code(metaui_default_models())), copy)
  expect_false(metaUI:::metaUI_slim_runtime(metaui_default_models(), copy))
  writeLines(metaUI:::metaUI_models_code(metaui_default_models()), copy)
  expect_true(metaUI:::metaUI_slim_runtime(metaui_default_models(), copy))

  # In a clean R process, the model reads the unmapped column of the published and of uploaded data alike.
  res <- run_clean(c(
    sprintf("setwd(%s)", deparse(app)),
    "env <- new.env(); suppressMessages(sys.source('global.R', env))",
    "wb <- tempfile(fileext = '.xlsx')",
    "writexl::write_xlsx(list(dataset = env$metaUI_workbook_dataset(env$metaUI__df_full, env$metaUI__df_full)), wb)",
    "up <- env$metaUI_validate_upload(readxl::read_xlsx(wb, 'dataset', trim_ws = FALSE), env$metaUI__df_full)",
    "list(attached = 'package:dplyr' %in% search(), cols = names(env$metaUI__df),",
    "  built = env$metaUI_fit_models(env$metaUI__df, env$models_to_run[1, ])$table,",
    "  uploaded = env$metaUI_fit_models(up, env$models_to_run[1, ])$table)"))
  expect_true(res$attached)
  expect_true(all(c("quality", "note") %in% res$cols))
  expected <- metafor::rma(metaUI__effect_size, metaUI__variance, data = d[!is.na(d$quality), ])
  expect_identical(c(res$built$status, res$uploaded$status), c("ok", "ok"))
  expect_equal(res$built$es, as.numeric(expected$b), tolerance = 1e-10)
  expect_equal(res$uploaded$es, res$built$es, tolerance = 1e-10)
  expect_equal(res$uploaded$k, nrow(d) - 1)
})

test_that("editing models.R in place on a default build restores dplyr, all columns and disables shared caching", {
  skip_on_cran(); skip_without_app_packages()
  d <- slim_fixture()
  app <- build_fixture_app(d, "InPlaceEdit", options = list(opening_results = FALSE))
  models_path <- file.path(app, "models.R")
  orig_lines <- readLines(models_path, warn = FALSE)

  # CRLF line endings on an unedited models.R still stay slim.
  writeBin(charToRaw(paste0(paste(orig_lines, collapse = "\r\n"), "\r\n")), models_path)
  crlf_res <- run_clean(c(
    sprintf("setwd(%s)", deparse(app)),
    "env <- new.env(); suppressMessages(sys.source('global.R', env))",
    "list(slim = env$metaUI_slim_runtime, attached = 'package:dplyr' %in% search())"))
  expect_true(crlf_res$slim)
  expect_false(crlf_res$attached)

  # Hand-editing models.R in place with %>%, filter() and unmapped columns works on restart.
  writeLines(c(
    "rated <- function(df) df %>% filter(!is.na(quality))",
    "models_to_run <- rbind(",
    "  metaui_model(\"Rated pipe\", fit = metafor::rma(metaUI__effect_size, metaUI__variance, data = rated(df)), extract = \"rma\",",
    "    interval_type = \"95% CI (Wald)\"),",
    "  metaui_model(\"Weighted unmapped\", fit = metafor::rma(metaUI__effect_size, metaUI__variance, weights = quality + 1, data = df[!is.na(df$quality), ]), extract = \"rma\",",
    "    interval_type = \"95% CI (Wald)\"),",
    "  metaui_model(\"Subset unmapped\", fit = metafor::rma(metaUI__effect_size, metaUI__variance, subset = df$quality > .5, data = df), extract = \"rma\",",
    "    interval_type = \"95% CI (Wald)\"))"), models_path)

  edited <- run_clean(c(
    sprintf("setwd(%s)", deparse(app)),
    "env <- new.env(); suppressMessages(sys.source('global.R', env))",
    "tbl <- env$metaUI_fit_models(env$metaUI__df, env$models_to_run)$table",
    "env$metaUI_shared_fits$put('k', 1L)",
    "list(slim = env$metaUI_slim_runtime, attached = 'package:dplyr' %in% search(),",
    "  cols = names(env$metaUI__df), tbl = tbl, shared_size = env$metaUI_shared_fits$size()$entries)"))
  expect_false(edited$slim)
  expect_true(edited$attached)
  expect_true(all(c("quality", "note") %in% edited$cols))
  expect_identical(edited$tbl$status, c("ok", "ok", "ok"))
  expect_equal(edited$tbl$k, c(sum(!is.na(d$quality)), sum(!is.na(d$quality)), sum(!is.na(d$quality) & d$quality > .5)))
  expect_identical(edited$shared_size, 0L)
})

test_that("a default app starts without the tidyverse, ggplot2, ragg or systemfonts, and loads fonts only to draw", {
  skip_on_cran(); skip_without_app_packages()
  app <- build_fixture_app(slim_fixture(), "Namespaces")
  inputs <- tempfile(fileext = ".rds"); on.exit(unlink(inputs), add = TRUE)
  saveRDS(default_inputs(local_app(app)), inputs)
  # shiny::testServer() renders every output, hidden tabs included (a browser session renders only the
  # visible ones); shiny's own PNG device is set to grDevices, so that only metaUI's code could load ragg.
  res <- run_clean(c(
    "options(shiny.useragg = FALSE)",
    sprintf("setwd(%s)", deparse(app)),
    "env <- new.env(parent = globalenv()); suppressMessages(sys.source('global.R', env))",
    "out <- list(global = loadedNamespaces())",
    "colours <- env$metaUI_plot_colours()",
    "out$colours <- list(family = colours$family, ns = loadedNamespaces())",
    sprintf("inputs <- readRDS(%s)", deparse(inputs)),
    "shiny::testServer(env$server, {",
    "  do.call(session$setInputs, inputs); session$setInputs(go = 1)",
    "  estimatesfiltered()",
    "  funnel <- output$funnel; pcurve <- output$pcurve",
    "  out$session <<- loadedNamespaces()",
    "  out$drawn <<- c(nchar(funnel$src) > 1000, nchar(pcurve$src) > 1000)",
    "})",
    "out"))
  # shiny itself imports glue.
  absent <- c(setdiff(tidyverse, "glue"), "ggplot2", "ragg", "systemfonts", "stringi")
  expect_length(intersect(res$global, absent), 0L)
  expect_null(res$colours$family)
  expect_length(intersect(res$colours$ns, absent), 0L)
  expect_true(all(res$drawn))
  # Every plot drawn, yet no tidyverse package and no ggplot2 (only the z-curve plot uses it, for
  # enough studies); fonts may now be registered (systemfonts).
  expect_length(intersect(res$session, c(setdiff(tidyverse, "glue"), "ragg", "stringi")), 0L)
})

test_that("the shared store is bounded by entries and memory and keeps nothing at size 0", {
  store <- metaUI:::metaUI_shared_cache(2, max_bytes = 1e6)
  expect_true(store$put("a", 1)); store$put("b", 2)
  expect_identical(store$get("a"), 1)
  store$put("c", 3) # "b" was used least recently
  expect_identical(store$keys(), c("c", "a"))
  expect_null(store$get("b"))
  store$put("big", numeric(1e5)) # about 800 kB: fits beside "c"
  expect_identical(store$keys(), c("big", "c"))
  store$put("big2", numeric(1e5)) # two would pass 1 MB, so the older one leaves
  expect_identical(store$keys(), "big2")
  expect_lte(store$size()$bytes, 1e6)
  expect_false(store$put("huge", numeric(2e5))) # larger than the cap: not kept
  expect_identical(store$keys(), "big2")
  expect_null(store$get(NULL)); expect_false(store$put(NULL, 1))
  none <- metaUI:::metaUI_shared_cache(0)
  expect_false(none$put("a", 1)); expect_null(none$get("a")); expect_identical(none$size()$entries, 0L)
  expect_error(metaUI:::metaUI_shared_cache(-1), "nonnegative")
})

test_that("sessions share fits of the published data only, keyed by ordered rows, computation and settings", {
  skip_on_cran(); skip_without_app_packages()
  app <- build_fixture_app(slim_fixture(), "Shared", options = list(opening_results = FALSE))
  env <- local_app(app)
  inputs <- default_inputs(env)
  fits <- env$metaUI_shared_fits
  expect_identical(fits$size()$entries, 0L)
  first <- NULL
  shiny::testServer(env$server, {
    do.call(session$setInputs, inputs); session$setInputs(go = 1)
    res <- estimatesreactive()
    expect_false(isTRUE(res$cache_hit))
    first <<- res$table
    session$setInputs(moderator = "metaUI__filter_Group")
    moderator_fit()
    expect_identical(env$metaUI_shared_moderators$size()$entries, 1L)
  })
  expect_gte(fits$size()$entries, 1L)
  shiny::testServer(env$server, {
    do.call(session$setInputs, inputs); session$setInputs(go = 1)
    res <- estimatesreactive()
    # Second session: the first session's fit, not a new one.
    expect_true(isTRUE(res$cache_hit))
    expect_identical(res$table$es, first$es)
    # The moderator test too: refitting it here would fail.
    assign("moderator_summary", function(...) stop("refitted"), envir = session$env)
    session$setInputs(moderator = "metaUI__filter_Group")
    expect_false(inherits(try(moderator_fit(), silent = TRUE), "try-error"))

    df <- df_filtered()
    key <- shared_fit_key(df, env$models_to_run, env$correlation_dependent, env$aggregation_method[1])
    expect_true(is.character(key))
    # Reordered rows have another key (row-level results would not line up), and miss.
    reordered <- df[rev(seq_len(nrow(df))), , drop = FALSE]
    expect_false(identical(shared_fit_key(reordered, env$models_to_run, env$correlation_dependent, env$aggregation_method[1]), key))
    entries <- fits$size()$entries
    expect_false(isTRUE(fit_cached(reordered, env$models_to_run, env$correlation_dependent, env$aggregation_method[1], env$prediction_level)$cache_hit))
    expect_identical(fits$size()$entries, entries + 1L)
    # Other settings miss.
    expect_false(identical(shared_fit_key(df, env$models_to_run, .3, env$aggregation_method[1]), key))
    expect_false(identical(shared_fit_key(df, env$models_to_run, env$correlation_dependent, "gls"), key))
    expect_false(identical(shared_fit_key(df, env$models_to_run[1, ], env$correlation_dependent, env$aggregation_method[1]), key))
    # Models other than metaUI's own are never shared.
    custom <- rbind(env$models_to_run[1, ], metaui_model("Custom", fit = metafor::rma(df$metaUI__effect_size, df$metaUI__variance), extract = "rma"))
    expect_null(shared_fit_key(df, custom, env$correlation_dependent, env$aggregation_method[1]))
    # Another effect-size computation is another key.
    session$setInputs(computation = "alt1", go = 2)
    expect_false(identical(shared_fit_key(df_filtered(), env$models_to_run, env$correlation_dependent, env$aggregation_method[1]), key))
    expect_false(isTRUE(estimatesreactive()$cache_hit))

    # Uploaded data with the same IDs (changed or even unchanged values) never enter or answer.
    for (shift in c(.1, 0)) {
      size <- fits$size()$entries
      wb <- env$metaUI_workbook_dataset(env$metaUI__df_full, env$metaUI__df_full)
      wb$metaUI__input_effect <- wb$metaUI__input_effect + shift
      state_values$uploaded_data <- env$metaUI_validate_upload(wb, env$metaUI__df_full)
      state_values$upload_info <- list(file = "upload.xlsx", rows = nrow(wb), changes = "", z_rule = "")
      session$setInputs(computation = "primary", go = 3 + 10 * shift)
      up <- df_filtered()
      expect_false(isTRUE(attr(up, "metaUI_is_builtin")))
      expect_null(shared_fit_key(up, env$models_to_run, env$correlation_dependent, env$aggregation_method[1]))
      expect_false(isTRUE(estimatesreactive()$cache_hit))
      expect_identical(fits$size()$entries, size)
      session$setInputs(moderator = "metaUI__filter_Group")
      expect_null(moderator_shared_key(up, "metaUI__filter_Group"))
    }
  })
})

test_that("fit_cache_entries = 0 shares nothing between sessions", {
  skip_on_cran(); skip_without_app_packages()
  app <- build_fixture_app(slim_fixture(), "No cache", options = list(opening_results = FALSE, fit_cache_entries = 0))
  expect_true(any(grepl("metaUI_shared_cache(0L", readLines(file.path(app, "global.R")), fixed = TRUE)))
  env <- local_app(app)
  inputs <- default_inputs(env)
  for (i in 1:2) shiny::testServer(env$server, {
    do.call(session$setInputs, inputs); session$setInputs(go = 1)
    expect_false(isTRUE(estimatesreactive()$cache_hit))
  })
  expect_identical(env$metaUI_shared_fits$size()$entries, 0L)
  expect_identical(env$metaUI_shared_moderators$size()$entries, 0L)
})

test_that("the p-uniform* interval cache belongs to its fit, not to the R process", {
  d1 <- metaUI:::metaUI_aggregate(prepared(direction = "positive"), .6, "unweighted")
  d2 <- d1; d2$metaUI__effect_size <- d2$metaUI__effect_size + .15 # an upload with the same IDs
  before <- names(options())
  m1 <- metaUI:::metaUI_puni_star_fit(d1); m2 <- metaUI:::metaUI_puni_star_fit(d2)
  i1 <- metaUI:::metaUI_puni_star_interval(m1, d1); i2 <- metaUI:::metaUI_puni_star_interval(m2, d2)
  expect_false(isTRUE(all.equal(i1, i2)))
  expect_identical(names(options()), before)
  expect_null(getOption("metaUI.puni_star_cache"))
  expect_false(identical(attr(m1, "metaUI_interval_cache"), attr(m2, "metaUI_interval_cache")))
  expect_identical(attr(m1, "metaUI_interval_cache")$key$yi, as.numeric(d1$metaUI__effect_size))
  # The cache answers only for the data it was computed on.
  expect_identical(metaUI:::metaUI_puni_star_interval(m1, d1), i1)
  m1_again <- metaUI:::metaUI_puni_star_fit(d1)
  expect_null(attr(m1_again, "metaUI_interval_cache")$key)
  expect_equal(metaUI:::metaUI_puni_star_interval(m1_again, d1), i1)
})

forest_fixture <- function() {
  x <- fixture(); x$study <- paste("Study", x$study); x$label <- paste("Effect", x$id)
  d <- prepared(x)
  models <- metaui_default_models()[1:2, ]
  rows <- metaUI:::metaUI_forest_rows(d, fit(d, models)$table, models, "Random-Effects Multilevel Model")
  list(d = d, rows = rows)
}

test_that("the forest plot download shows the rows, labels and intervals of the screen and the PDF", {
  skip_on_cran()
  f <- forest_fixture(); rows <- f$rows
  studies <- unique(rows$study[rows$kind == "Selected effect"])
  order <- rev(studies)
  page <- metaUI:::metaUI_forest_subset(rows, order)
  layout <- metaUI:::metaUI_forest_plot(page, "SMD", primary_model = "Random-Effects Multilevel Model", primary_note = "as in paper",
    limits = c(-.2, .5), caption = "Interval limits beyond -1 or 1 are shown truncated at -1 or 1.")
  pdf <- metaUI:::metaUI_forest_pdf_build(rows, order, primary_model = "Random-Effects Multilevel Model", primary_note = "as in paper")
  # Summaries lead, with the primary note, as in the PDF.
  summaries <- layout$data[layout$data$kind == "Model summary", ]
  expect_identical(summaries$label, as.character(pdf$summaries$label))
  expect_identical(summaries$label[1], "Random-Effects Multilevel Model (as in paper)")
  # Effects follow the requested study order with the PDF's intervals; rows run top to bottom.
  effects <- layout$data[layout$data$kind == "Selected effect", ]
  expect_identical(unique(effects$study), vapply(pdf$groups, function(g) g$study, character(1)))
  pdf_rows <- do.call(rbind, lapply(pdf$groups, function(g) g$rows))
  expect_equal(unname(as.list(effects[c("es", "LCL", "UCL")])), unname(as.list(pdf_rows[c("es", "LCL", "UCL")])))
  expect_true(all(diff(layout$data$row) < 0))
  expect_true(all(startsWith(effects$label[effects$study == order[1]], paste0(order[1], ", "))))
  expect_false(anyDuplicated(effects$label) > 0)
  expect_identical(layout$values[1], paste0(metaUI:::metaUI_minus(formatC(summaries$es[1], format = "f", digits = metaUI:::metaUI_digits(layout$data$LCL, layout$data$UCL))), " [",
    metaUI:::metaUI_minus(formatC(summaries$LCL[1], format = "f", digits = metaUI:::metaUI_digits(layout$data$LCL, layout$data$UCL))), ", ",
    metaUI:::metaUI_minus(formatC(summaries$UCL[1], format = "f", digits = metaUI:::metaUI_digits(layout$data$LCL, layout$data$UCL))), "]"))
  # Intervals beyond the axis are clipped at its edges; the caption is kept.
  expect_true(all(layout$segments$x0 >= layout$xlim[1] & layout$segments$x1 <= layout$xlim[2]))
  expect_true(any(layout$segments$x1 == layout$xlim[2]) && any(layout$segments$x0 == layout$xlim[1]))
  expect_identical(layout$caption, "Interval limits beyond -1 or 1 are shown truncated at -1 or 1.")
  # The screen table lists the studies in the order of metaUI_forest_order().
  html <- metaUI:::metaUI_forest_html(rows, "SMD", sort = "name")
  screen <- metaUI:::metaUI_forest_order(rows, NULL, "name")
  expect_identical(order(vapply(screen, function(s) regexpr(s, html, fixed = TRUE)[1], integer(1))), seq_along(screen))
  # The PNG: 10 inches at 120 dpi, drawn without ggplot2.
  png <- tempfile(fileext = ".png"); on.exit(unlink(png), add = TRUE)
  metaUI:::metaUI_forest_png_write(png, layout, width = 10, height = 4, res = 120)
  header <- readBin(png, "raw", 24L)
  expect_identical(header[2:4], charToRaw("PNG"))
  expect_identical(sum(as.integer(header[17:20]) * 256^(3:0)), 1200)
})

test_that("the funnel plot keeps the summary and null centres, contours, inverted SE axis and back-transformed ticks", {
  skip_on_cran()
  d <- metaUI:::metaUI_aggregate(prepared(direction = "positive"), .6, "unweighted")
  fit_agg <- metafor::rma(d$metaUI__effect_size, d$metaUI__variance)
  grDevices::png(tempfile(fileext = ".png"), width = 700, height = 400); on.exit(grDevices::dev.off(), add = TRUE)
  f <- metaUI:::metaUI_funnel(fit_agg, xlab = "Hedges g", width = 700)
  expect_equal(f$summary_centre, as.numeric(fit_agg$b))
  expect_identical(f$null_centre, 0)
  expect_gt(abs(f$summary_centre - f$null_centre), .05)
  expect_equal(f$points$x, as.numeric(fit_agg$yi)); expect_equal(f$points$y, sqrt(fit_agg$vi))
  usr <- graphics::par("usr")
  expect_gt(usr[3], usr[4]) # standard error increases downwards
  half <- stats::qnorm(.975) * max(f$points$y) * 1.05
  expect_true(f$limits[1] <= min(-half, f$summary_centre - half) && f$limits[2] >= max(half, f$summary_centre + half))
  expect_true(all(f$ticks$at >= f$limits[1] & f$ticks$at <= f$limits[2]))
  expect_match(f$pooled_text, "^pooled ")
  # Ratios: positions on the log scale, labels as ratios.
  ratio <- metafor::rma(log(c(.5, .8, 1.2, 2, 1.5, .9)), c(.04, .09, .02, .2, .05, .1))
  r <- metaUI:::metaUI_funnel(ratio, xlab = "Odds ratio", back = "OR")
  expect_equal(as.numeric(gsub("−", "-", r$ticks$label)), exp(r$ticks$at), tolerance = 1e-8)
  expect_match(r$pooled_text, formatC(exp(as.numeric(ratio$b)), format = "f", digits = 2), fixed = TRUE)
  # Correlations fitted as Fisher z: labels are r.
  z <- metaUI:::metaUI_funnel(metafor::rma(atanh(c(.1, .3, .2, .5)), c(.02, .03, .05, .01)), xlab = "Correlation r", back = "ZCOR")
  expect_equal(as.numeric(gsub("−", "-", z$ticks$label)), tanh(z$ticks$at), tolerance = 1e-8)
  expect_match(z$ylab, "Fisher")
})

test_that("the p-curve plot shows the observed and expected shares with their labels and legend", {
  skip_on_cran()
  data <- readRDS(test_path("fixtures", "pcurve-before.rds"))$cases$twelve$output$PlotData # as pcurve() returns it
  grDevices::png(tempfile(fileext = ".png"), width = 700, height = 400); on.exit(grDevices::dev.off(), add = TRUE)
  res <- metaUI:::metaUI_pcurve_plot(data, metaUI:::metaUI_plot_colours())
  expect_equal(unname(as.list(res$values)), unname(as.list(data[1:4])))
  expect_identical(res$labels$label, paste0(round(data[[2]]), "%"))
  expect_equal(nrow(res$labels), 5L)
  expect_identical(res$legend$label, c("Observed", "33% power", "No effect"))
  expect_true(all(res$legend$y >= c(data[[2]][5], data[[3]][5], data[[4]][5]) - 1e-12))
  expect_gte(res$top, max(unlist(data[2:4])))
  expect_true(all(res$labels$x > .0095 & res$labels$x < .0505 & res$labels$y < res$top))
})

test_that("plots never load ggplot2: only z-curve uses it", {
  code <- deparse(body(metaUI:::metaUI_funnel))
  for (f in c("metaUI_funnel", "metaUI_pcurve_plot", "metaUI_forest_plot", "metaUI_forest_draw", "metaUI_forest_png_write", "metaUI_hist_base", "metaUI_plot_colours"))
    expect_false(any(grepl("ggplot2", deparse(get(f, asNamespace("metaUI"))), fixed = TRUE)), info = f)
  colours <- metaUI:::metaUI_plot_colours()
  expect_null(colours$family) # fonts are registered when a plot first needs them
})

test_that("forest PNG wraps long study labels within the device width instead of failing plot.new()", {
  skip_on_cran()
  f <- forest_fixture(); rows <- f$rows
  rows$label[rows$kind == "Selected effect"][1] <- paste(rep("VeryLongStudyAuthorName", 12), collapse = " ")
  rows$label[rows$kind == "Selected effect"][2] <- "Short\nSecondLine"
  layout <- metaUI:::metaUI_forest_plot(rows, "SMD", primary_model = "Random-Effects Multilevel Model")
  png <- tempfile(fileext = ".png"); on.exit(unlink(png), add = TRUE)
  expect_no_error(metaUI:::metaUI_forest_png_write(png, layout, width = 10, height = 4, res = 120))
  expect_true(file.exists(png) && file.info(png)$size > 1000)
})

test_that("custom robumeta models keep robumeta in dependencies and opening cache keys", {
  skip_on_cran(); skip_without_app_packages(); skip_if_not_installed("robumeta")
  d <- slim_fixture()
  robu_mod <- rbind(
    metaui_model("Custom RVE",
      fit = robumeta::robu(metaUI__effect_size ~ 1, data = df, studynum = metaUI__study_id, var.eff.size = metaUI__variance, small = TRUE),
      extract = "robu", interval_type = "95% CI (RVE)"),
    metaui_default_models()[1, ])
  app <- build_fixture_app(d, "RobuApp", models = robu_mod, options = list(opening_results = FALSE))
  deps <- utils::read.csv(file.path(app, "dependencies.csv"), stringsAsFactors = FALSE)$package
  expect_true("robumeta" %in% deps)
  expect_true(any(grepl("^robumeta ", metaUI:::metaUI_opening_files(app))))
})

test_that("Bayesian mode accepts model tables with extra columns", {
  skip_on_cran(); skip_without_app_packages()
  d <- slim_fixture()
  extra_mod <- metaui_default_models()[1:2, ]
  extra_mod$author_note <- c("a", "b")
  app_bayes <- build_fixture_app(d, "BayesExtraCol", models = extra_mod,
    bayesian = list(enabled = TRUE), options = list(opening_results = FALSE))
  env <- local_app(app_bayes)
  expect_true(inherits(env$models_to_run, "metaui_models"))
  expect_true("Bayesian normal-normal model" %in% env$models_to_run$name)
})

test_that("metaUI_restore_columns preserves distinct IDs (epsilon, separator, POSIXct DST, integer64), matrices, and 0-row selections", {
  full <- data.frame(
    metaUI__study_id = c("S1", "S1", "a\rb", "a"),
    metaUI__effect_id = c("1", "2", "c", "b\rc"),
    metaUI__effect_size = c(0.1, 0.2, 0.3, 0.4),
    author_tag = c("first", "second", "third", "fourth"),
    stringsAsFactors = FALSE
  )
  full$author_mat <- matrix(c(1, 2, 3, 4, 10, 20, 30, 40), nrow = 4L, ncol = 2L)
  df_sub <- full[c(4L, 3L), c("metaUI__study_id", "metaUI__effect_id", "metaUI__effect_size")]
  restored <- metaUI:::metaUI_restore_columns(df_sub, full)
  expect_identical(restored$author_tag, c("fourth", "third"))
  expect_true(is.matrix(restored$author_mat))
  expect_identical(restored$author_mat[1L, ], c(4, 40))
  # 0-row selection keeps every column and matrix dimensions without throwing.
  empty_res <- metaUI:::metaUI_restore_columns(df_sub[0L, , drop = FALSE], full)
  expect_identical(nrow(empty_res), 0L)
  expect_identical(names(empty_res), names(full))
  expect_true(is.matrix(empty_res$author_mat) && ncol(empty_res$author_mat) == 2L)
  # POSIXct DST-ambiguous IDs and numeric double-epsilon IDs (both via slim_df row index and direct fallback).
  t1 <- as.POSIXct("2024-10-27 00:30:00", tz = "UTC")
  t2 <- t1 + 3600
  attr(t1, "tzone") <- "Europe/London"; attr(t2, "tzone") <- "Europe/London"
  full_dst <- data.frame(
    metaUI__study_id = c("S1", "S1"), metaUI__effect_id = c(t1, t2),
    metaUI__effect_size = c(0.1, 0.2), note = c("bst", "gmt"), stringsAsFactors = FALSE
  )
  slim_dst <- metaUI:::metaUI_app_data(full_dst, slim = TRUE)
  sub_dst <- slim_dst$data[2L, , drop = FALSE]
  attr(sub_dst, "metaUI_source_rows") <- 2L
  expect_identical(metaUI:::metaUI_restore_columns(sub_dst, slim_dst$full)$note, "gmt")
  expect_identical(metaUI:::metaUI_restore_columns(full_dst[2L, 1:3, drop = FALSE], full_dst)$note, "gmt")
  full_num <- data.frame(
    metaUI__study_id = c(1, 1), metaUI__effect_id = c(1, 1 + .Machine$double.eps),
    metaUI__effect_size = c(0.1, 0.2), author_tag = c("eps0", "eps1"), stringsAsFactors = FALSE
  )
  expect_identical(metaUI:::metaUI_restore_columns(full_num[2L, 1:3, drop = FALSE], full_num)$author_tag, "eps1")
})

test_that("slim apps preserve integer64 IDs, filters, numeric columns, and exports with bit64 unloaded or preloaded", {
  skip_on_cran(); skip_without_app_packages()
  skip_if_not_installed("bit64"); skip_if_not_installed("writexl"); skip_if_not_installed("readxl")
  # Numeric analysis columns stay numeric; small integer64 filters stay numeric; >2^53 filters stay exact text.
  df_types <- data.frame(
    metaUI__study_id = bit64::as.integer64(c("1", "2")),
    metaUI__effect_id = bit64::as.integer64(c("42", "9007199254740993")),
    metaUI__N = bit64::as.integer64(c("100", "250")),
    metaUI__filter_small = bit64::as.integer64(c("2020", "2024")),
    metaUI__filter_big = bit64::as.integer64(c("9007199254740992", "9007199254740993")),
    stringsAsFactors = FALSE
  )
  ad <- metaUI:::metaUI_app_data(df_types, slim = TRUE)
  expect_identical(ad$data$metaUI__N, c(100, 250))
  expect_identical(ad$data$metaUI__filter_small, c(2020, 2024))
  expect_true(is.factor(ad$data$metaUI__filter_big))
  expect_identical(as.character(ad$data$metaUI__filter_big), c("9007199254740992", "9007199254740993"))
  # Generated UI/server align with runtime for >2^53 integer64 filters (retaining all 6 studies) and
  # alternative integer64 effect-size computations stay numeric when selected.
  big_vals <- as.character(c("9007199254740992", "9007199254740993", "9007199254740994",
    "9007199254740995", "9007199254740996", "9007199254740997"))
  raw64_ui <- data.frame(
    study = paste0("S", 1:6), d = seq(0.1, 0.6, by = 0.1), vi = rep(0.05, 6L),
    alt_es = bit64::as.integer64(1:6), big_f = bit64::as.integer64(big_vals),
    stringsAsFactors = FALSE
  )
  d64_ui <- prepare_data(raw64_ui, "study", "d", variance = "vi", filters = c(big_f = "big_f"),
    alternatives = list(Alt64 = list(es_field = "alt_es", variance = "vi", es_type = "SMD", justification = "Alt")),
    direction = "positive")
  app64_ui <- build_fixture_app(d64_ui, "Int64UiApp", models = metaui_default_models()[1:2, ], options = list(opening_results = FALSE))
  ui_txt <- paste(readLines(file.path(app64_ui, "ui.R")), collapse = "\n")
  expect_false(grepl("metaUI_slider_input\\(\"metaUI__filter_big_f\"", ui_txt))
  expect_true(grepl("9007199254740997", ui_txt, fixed = TRUE))
  env_ui <- local_app(app64_ui)
  expect_true(is.factor(env_ui$metaUI__df$metaUI__filter_big_f))
  alt_id <- unname(env_ui$metaUI_computations(env_ui$metaUI__df)[2L])
  alt_sel <- env_ui$metaUI_select_computation(env_ui$metaUI__df, alt_id)
  expect_identical(alt_sel$metaUI__effect_size, as.numeric(1:6))
  srv_ui <- source(file.path(app64_ui, "server.R"), local = new.env(parent = env_ui))$value
  old_wd <- setwd(app64_ui)
  tryCatch(shiny::testServer(srv_ui, {
    session$setInputs(go = 1, metaUI__filter_big_f = big_vals, outliers_z_scores = c(-10, 10))
    expect_identical(nrow(df_filtered()), 6L)
  }), finally = setwd(old_wd))
  # Two-process integer64 test: build fixture with bit64 in this process, then load & export in fresh R
  # subprocesses both without and with bit64 preloaded, verifying exact decimal text in CSV & XLSX.
  raw64 <- data.frame(
    study = c("S1", "S1", "S2", "S2", "S3", "S3"),
    eff = bit64::as.integer64(c("42", "9007199254740992", "9007199254740993", "9223372036854775807", "-9007199254740993", "0")),
    d = c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6),
    vi = rep(0.05, 6L),
    grp = c("keep", "drop", "keep", "drop", "drop", "drop"),
    note = c("n42", "n53_0", "n53_1", "nmax", "nneg", "n0"),
    stringsAsFactors = FALSE
  )
  d64 <- prepare_data(raw64, "study", "d", variance = "vi", es_id = "eff", filters = c(grp = "grp"), direction = "positive")
  app64 <- build_fixture_app(d64, "Int64SlimApp", models = metaui_default_models()[1:2, ], options = list(opening_results = FALSE))
  tmp_files <- character()
  on.exit(unlink(tmp_files), add = TRUE)
  for (preload_bit64 in c(FALSE, TRUE)) {
    child <- tempfile(fileext = ".R"); out_rds <- tempfile(fileext = ".rds")
    tmp_files <- c(tmp_files, child, out_rds)
    writeLines(c(
      sprintf('.libPaths(%s)', paste(deparse(.libPaths()), collapse = "")),
      if (preload_bit64) 'loadNamespace("bit64")' else NULL,
      sprintf('setwd(%s)', deparse(app64)),
      'env <- new.env(parent = globalenv())',
      'source("global.R", local = env)',
      'bit64_loaded <- "bit64" %in% loadedNamespaces()',
      'srv_fn <- source("server.R", local = new.env(parent = env))$value',
      'res <- list()',
      'shiny::testServer(srv_fn, {',
      '  session$setInputs(go = 1, metaUI__filter_grp = "keep", outliers_z_scores = c(-10, 10))',
      '  ex <- selected_export()',
      '  csv_f <- tempfile(fileext = ".csv"); xlsx_f <- tempfile(fileext = ".xlsx")',
      '  utils::write.csv(ex, csv_f, row.names = FALSE)',
      '  writexl::write_xlsx(list(selected_data = ex), xlsx_f)',
      '  csv_back <- utils::read.csv(csv_f, colClasses = "character")',
      '  xlsx_back <- as.data.frame(readxl::read_xlsx(xlsx_f))',
      '  res <<- list(bit64_loaded = bit64_loaded, csv_id = csv_back$effect_id, csv_note = csv_back$note, xlsx_id = as.character(xlsx_back$effect_id), xlsx_note = as.character(xlsx_back$note))',
      '})',
      sprintf('saveRDS(res, %s)', deparse(out_rds))
    ), child)
    st64 <- system2(metaUI:::metaUI_bg_rscript(), c("--vanilla", shQuote(child)), stdout = TRUE, stderr = TRUE)
    expect_true(file.exists(out_rds), info = paste(preload_bit64, paste(st64, collapse = "\n")))
    got <- readRDS(out_rds)
    expect_identical(got$bit64_loaded, preload_bit64)
    expect_identical(got$csv_id, c("42", "9007199254740993"))
    expect_identical(got$csv_note, c("n42", "n53_1"))
    expect_identical(got$xlsx_id, c("42", "9007199254740993"))
    expect_identical(got$xlsx_note, c("n42", "n53_1"))
  }
})

test_that("slim background worker runs without dplyr, shared-cache hit wakes bg_poll, and slim arg does not fail", {
  skip_on_cran(); skip_without_app_packages()
  d <- slim_fixture()
  app <- build_fixture_app(d, "SlimBgApp", models = metaui_default_models()[1:2, ],
    bayesian = list(enabled = TRUE, tau_scale = 0.5),
    options = list(opening_results = FALSE), slim = TRUE)
  env <- local_app(app)
  expect_true(env$metaUI_models_builtin_only(env$models_to_run))
  # Behavioral check: when a shared cache hit arrives while bg_poll() is running, bg_part_tick() increments
  # and fit_status_state() marks the fit done so a waiting Summary output wakes immediately.
  srv_fn <- source(file.path(app, "server.R"), local = new.env(parent = env))$value
  old_wd <- setwd(app)
  tryCatch(shiny::testServer(srv_fn, {
    df_now <- env$metaUI__df
    res_fake <- env$metaUI_fit_models(df_now, env$models_to_run, 0.6, "unweighted", 95)
    attr(fit_cached, "put")(df_now, env$models_to_run, 0.6, "unweighted", res_fake)
    bg_state$active <- TRUE
    bg_state$gen <- 42L
    bg_state$df <- df_now
    bg_state$proc <- list(dir = tempfile("fakebg"), pid = NULL)
    tick_before <- isolate(bg_part_tick())
    bg_poll(42L)
    expect_gt(isolate(bg_part_tick()), tick_before)
    expect_identical(isolate(fit_status_state())$status, "done")
    expect_true(isTRUE(isolate(fit_status_state())$cache_hit))
    expect_false(isTRUE(bg_state$active))
  }), finally = setwd(old_wd))
  # Worker subprocess must complete built-in models (even when Bayesian row is present) without loading dplyr.
  no_dplyr_lib <- tempfile("nodplyr_lib")
  dir.create(file.path(no_dplyr_lib, "dplyr"), recursive = TRUE)
  on.exit(unlink(no_dplyr_lib, recursive = TRUE), add = TRUE)
  writeLines(c("Package: dplyr", "Version: 0.0.0"), file.path(no_dplyr_lib, "dplyr", "DESCRIPTION"))
  old_lp <- .libPaths()
  on.exit(.libPaths(old_lp), add = TRUE)
  shadow_lp <- c(no_dplyr_lib, old_lp)
  chk_script <- tempfile(fileext = ".R"); on.exit(unlink(chk_script), add = TRUE)
  writeLines(c(sprintf('.libPaths(%s)', paste(deparse(shadow_lp), collapse = "")), 'library("dplyr", character.only = TRUE)'), chk_script)
  chk <- suppressWarnings(system2(env$metaUI_bg_rscript(), c("--vanilla", shQuote(chk_script)), stdout = TRUE, stderr = TRUE))
  expect_true(!is.null(attr(chk, "status")) && attr(chk, "status") != 0L)
  expect_true(any(grepl("not a valid installed package", chk, fixed = TRUE)))
  .libPaths(shadow_lp)
  proc <- env$metaUI_bg_spawn(env$metaUI__df, env$models_to_run, 0.6, "unweighted", 95,
    order_idx = seq_len(nrow(env$models_to_run)), app_dir = app)
  .libPaths(old_lp)
  on.exit(env$metaUI_bg_stop(proc, remove_dir = TRUE), add = TRUE)
  deadline <- proc.time()[["elapsed"]] + 60
  while (!file.exists(file.path(proc$dir, "done.txt")) && !file.exists(file.path(proc$dir, "error.rds")) &&
         proc.time()[["elapsed"]] < deadline) Sys.sleep(0.1)
  expect_false(file.exists(file.path(proc$dir, "error.rds")))
  expect_true(file.exists(file.path(proc$dir, "done.txt")))
  parts_written <- lapply(seq_len(nrow(env$models_to_run)), function(i) readRDS(file.path(proc$dir, sprintf("part_%d.rds", i))))
  expect_identical(vapply(parts_written, function(p) p$part$row$status, character(1)), rep("ok", nrow(env$models_to_run)))
})
