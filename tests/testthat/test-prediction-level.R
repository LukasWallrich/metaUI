# The level of the prediction intervals of intercept-only metafor models is set by the author (default 95%).

test_that("metaUI_fit_models gives prediction intervals at the requested level", {
  skip_without_app_packages()
  d <- prepared()
  models <- metaui_default_models()[1, ]
  at95 <- metaUI:::metaUI_fit_models(d, models)$table
  at80 <- metaUI:::metaUI_fit_models(d, models, prediction_level = 80)$table
  mod <- metaUI:::metaUI_multilevel_fit(d)
  reference <- metafor::predict.rma(mod, level = 80)
  expect_equal(at80$PI_LCL, as.numeric(reference$pi.lb), tolerance = 1e-8)
  expect_equal(at80$PI_UCL, as.numeric(reference$pi.ub), tolerance = 1e-8)
  expect_lt(at80$PI_UCL - at80$PI_LCL, at95$PI_UCL - at95$PI_LCL)
  # Confidence intervals do not change with it.
  expect_equal(at80$LCL, at95$LCL)
})

test_that("options$prediction_level must be a percentage, checked before anything is written", {
  path <- tempfile(); on.exit(unlink(path, recursive = TRUE))
  for (bad in list("95", .8, 1, 100, NA_real_, c(80, 95)))
    expect_error(generate_shiny(prepared(), "Bad", save_to_folder = path, launch_app = FALSE, options = list(prediction_level = bad)),
      "prediction_level must be a percentage")
  expect_false(dir.exists(path))
})

test_that("an app built with prediction_level = 80 states and exports that level", {
  skip_on_cran() # builds an app; CI runs it
  skip_without_app_packages()
  path <- tempfile(); on.exit(unlink(path, recursive = TRUE))
  suppressMessages(generate_shiny(prepared(), "Level", primary_model = "Random-Effects Multilevel Model", save_to_folder = path,
    launch_app = FALSE, options = list(prediction_level = 80)))
  expect_true(any(trimws(readLines(file.path(path, "labels_and_options.R"))) == "prediction_level <- 80"))
  report <- jsonlite::read_json(file.path(path, "validation.json"))
  expect_equal(report$prediction_interval$level, 80)
  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(path)
  env <- new.env(parent = globalenv()); suppressMessages(sys.source("global.R", env))
  expect_match(as.character(env$ui), "&quot;prediction_interval&quot;", fixed = TRUE)
  defaults <- metaUI:::static_default_inputs(env); attr(defaults, "z_slider") <- NULL
  shiny::testServer(env$server, {
    do.call(session$setInputs, defaults)
    session$setInputs(go = 1)
    expect_match(output$primary_estimate$html, "(80% prediction interval)", fixed = TRUE)
    row <- estimatesreactive()$table[1, ]
    mod <- metaUI:::metaUI_multilevel_fit(df_filtered())
    expect_equal(row$fit_PI_LCL, as.numeric(metafor::predict.rma(mod, level = 80)$pi.lb), tolerance = 1e-8)
    code <- reproduction_code("R")
    expect_match(code, "prediction_level <- 80", fixed = TRUE)
    expect_match(code, "metaUI_fit_models(selected, models_to_run, correlation_dependent, aggregation_method, prediction_level)", fixed = TRUE)
    # The agreement check covers the prediction intervals, so a different level would not agree.
    expect_match(code, "PI_LCL = c(", fixed = TRUE)
    expect_match(code, "same(x$PI_LCL, app_estimates$PI_LCL)", fixed = TRUE)
  })
})
