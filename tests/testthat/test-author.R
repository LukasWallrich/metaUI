test_that("a build prints a checklist, and preview notes appear only under preview_app()", {
  skip_on_cran() # builds an app; CI runs it
  skip_without_app_packages()
  root <- tempfile(); on.exit(unlink(root, recursive = TRUE))
  x <- fixture(); x$grp <- rep(c("a", "b", "c", NA), 4); x$single <- "same"; x$private <- "note"
  d <- suppressMessages(prepared(x, filters = c(Group = "grp", single = "single")))
  messages <- character()
  withCallingHandlers(generate_shiny(d, "Checks", save_to_folder = root, launch_app = FALSE),
    message = function(m) { messages <<- c(messages, conditionMessage(m)); invokeRestart("muffleMessage") })
  printed <- paste(messages, collapse = "\n")
  expect_match(printed, "Before publishing, check:")
  expect_match(printed, "No expected direction is set, so P-uniform star, Hedges-Vevea Selection Model")
  expect_match(printed, "No primary model is set")
  expect_match(printed, "About gives no citation or contact")
  expect_match(printed, "The filter \"single\" shows its column name")
  expect_match(printed, "The filter \"single\" has only one value")
  expect_match(printed, "25% of effects \\(4 of 16\\) have no value for \"Group\"")
  expect_match(printed, "\"private\"")
  expect_match(printed, "metaUI::preview_app")

  checks <- metaUI:::metaUI_author_checks(root)
  expect_true(all(vapply(checks$items, function(i) i$level %in% c("check", "consider"), logical(1))))
  # Author-set values are read back from the folder, so later edits count.
  labels <- readLines(file.path(root, "labels_and_options.R"))
  labels <- sub("^(\\s*)primary_model <- NULL", "\\1primary_model <- \"Random-Effects Multilevel Model\"", labels)
  writeLines(labels, file.path(root, "labels_and_options.R"))
  texts <- vapply(metaUI:::metaUI_author_checks(root)$items, `[[`, character(1), "text")
  expect_false(any(grepl("No primary model", texts)))

  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(root)
  env <- new.env(parent = globalenv()); sys.source("global.R", env)
  expect_no_match(as.character(env$ui), "metaui-author")
  old <- options(metaUI.author = checks); on.exit(options(old), add = TRUE)
  env <- new.env(parent = globalenv()); sys.source("global.R", env)
  html <- as.character(env$ui)
  expect_match(html, "Author preview: ")
  expect_match(html, "metaui-author-note")
  expect_match(html, "metaui-author-tag")
  expect_null(env$metaUI_opening$html)
  expect_match(metaUI:::metaUI_author_reason("Requires explicit positive or negative effect direction"), "prepare_data")
})

test_that("author helpers return nothing outside preview_app()", {
  old <- options(metaUI.author = NULL); on.exit(options(old))
  expect_null(metaUI:::metaUI_author_panel())
  expect_null(metaUI:::metaUI_author_note("about"))
  expect_null(metaUI:::metaUI_author_tag("x"))
  expect_identical(metaUI:::metaUI_author_reason("Requires explicit positive or negative effect direction"), "")
  expect_error(preview_app(tempdir()), "created by generate_shiny")
})

test_that("the checklist names custom models whose interval label states no coverage", {
  models <- metaui_default_models()
  models$interval_type <- c("Confidence interval", "95% CI (cluster-robust)", "Confidence interval (coverage model-dependent)", rep(NA, nrow(models) - 3L))
  custom <- data.frame(name = c("Mine", "Copied", "Labelled", "Spelled"), code = c("fit_a(df)", "fit_b(df)", "fit_c(df)", "fit_d(df)"),
    interval_type = c(NA, "Confidence interval (coverage model-dependent)", "90 % interval", "95 percent confidence interval"))
  models <- dplyr::bind_rows(models, custom)
  # The app labels default estimators with a missing or default type 95%. A custom model with
  # the default type ("Copied") would be labelled 95% too, though its coverage is unknown.
  expect_identical(metaUI:::metaUI_uncovered_intervals(models), c(models$name[1], "Mine", "Copied"))
  # The Bayesian model is labelled elsewhere.
  expect_identical(metaUI:::metaUI_uncovered_intervals(models, skip_code = "fit_a(df)"), c(models$name[1], "Copied"))

  skip_on_cran() # builds an app; CI runs it
  skip_without_app_packages()
  raw <- data.frame(study = letters[1:6], d = c(.1, .3, -.1, .4, .2, .5), vi = c(.02, .03, .02, .04, .01, .05))
  d <- prepare_data(raw, "study", "d", variance = "vi")
  build <- function(type) {
    m <- metaui_default_models(one_effect_per_study = TRUE)[1, ]
    m$name <- "My REML model"; m$interval_type <- type
    root <- tempfile()
    suppressMessages(generate_shiny(d, "Coverage", models = m, primary_model = m$name, save_to_folder = root, launch_app = FALSE))
    root
  }
  roots <- c(build("Confidence interval"), build("95% confidence interval"))
  on.exit(unlink(roots, recursive = TRUE), add = TRUE)
  texts <- function(root) vapply(metaUI:::metaUI_author_checks(root)$items, `[[`, character(1), "text")
  expect_true(any(grepl("The interval label of \"My REML model\" states no coverage", texts(roots[1]), fixed = TRUE)))
  root <- roots[2]
  expect_false(any(grepl("states no coverage", texts(root))))
  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(root)
  env <- new.env(parent = globalenv()); sys.source("global.R", env)
  shiny::testServer(env$server, {
    session$setInputs(outliers_z_scores = c(-10, 10), go = 1)
    expect_match(as.character(output$primary_estimate$html), "95%\u00a0confidence\u00a0interval\u00a0[", fixed = TRUE)
  })
})

test_that("the checklist flags a custom primary model that reproduces a built-in row", {
  skip_on_cran() # builds an app; CI runs it
  skip_without_app_packages()
  root <- tempfile(); on.exit(unlink(root, recursive = TRUE))
  # Different code, same model: the author's own call of the default multilevel fit.
  own <- get_model_tibble()[1, ]
  own$name <- "Our CHE model"; own$code <- "{ x <- df; metaUI_multilevel_fit(x) }"
  own$description <- "Correlated and hierarchical effects."; own$interval_type <- "95% confidence interval"
  models <- dplyr::bind_rows(get_model_tibble(), own)
  suppressMessages(generate_shiny(prepared(), "Duplicate", models = models, primary_model = "Our CHE model",
    save_to_folder = root, launch_app = FALSE))
  texts <- vapply(metaUI:::metaUI_author_checks(root)$items, `[[`, character(1), "text")
  flagged <- grep("^The primary model \"Our CHE model\" gives the same estimate", texts, value = TRUE)
  expect_length(flagged, 1L)
  expect_match(flagged, "\"Random-Effects Multilevel Model\"", fixed = TRUE)
  expect_no_match(flagged, "Robust Variance Estimation", fixed = TRUE)
  expect_no_match(flagged, "Trim-and-fill", fixed = TRUE)
})
