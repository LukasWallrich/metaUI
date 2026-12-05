# Opening results are fitted at build for every app; the per-visitor session cache stays opt-in for custom code.

test_that("unchanged rows of the package's model tables count as package models", {
  rows <- metaUI:::metaUI_package_rows
  expect_true(rows(metaui_default_models()))
  expect_true(rows(metaui_default_models(one_effect_per_study = TRUE)))
  expect_true(rows(dplyr::filter(metaui_default_models(), name %in% c("Random-Effects Multilevel Model", "Trim-and-fill"))))
  expect_true(rows(metaui_default_models(one_effect_per_study = TRUE)[c(1, 3), ]))
  expect_true(rows(as.data.frame(metaui_default_models())[2:1, rev(names(metaui_default_models()))]))
  renamed <- metaui_default_models()[1, ]; renamed$name <- "My model"
  expect_false(rows(renamed))
  edited <- metaui_default_models()[1, ]; edited$code <- paste(edited$code, "# edited")
  expect_false(rows(edited))
  described <- metaui_default_models()[1, ]; described$description <- "Our primary model."
  expect_false(rows(described))
  expect_false(rows(metaui_default_models()[0, ]))
})

test_that("options$opening_results must be TRUE or FALSE, checked before anything is written", {
  path <- tempfile(); on.exit(unlink(path, recursive = TRUE))
  for (bad in list("yes", NA, c(TRUE, FALSE), 1))
    expect_error(generate_shiny(prepared(), "Bad", save_to_folder = path, launch_app = FALSE, options = list(opening_results = bad)),
      "opening_results must be TRUE or FALSE")
  expect_false(dir.exists(path))
})

custom_models <- function() {
  own <- metaui_default_models()[1, ]
  own$name <- "Author model"
  own$description <- "The multilevel model, refitted under the authors' name."
  own$interval_type <- "Confidence interval"
  dplyr::bind_rows(metaui_default_models()[1:2, ], own)
}
checklist_note <- "Visitors see the default selection's results as fitted when you built the app."

test_that("an app with custom models opens on results saved at build, without a session cache", {
  skip_on_cran() # builds an app; CI runs it
  skip_without_app_packages()
  x <- fixture(); x$grp <- rep(c("a", "b"), 8)
  d <- suppressMessages(prepared(x, filters = c(Group = "grp")))
  path <- tempfile(); on.exit(unlink(path, recursive = TRUE))
  suppressMessages(generate_shiny(d, "Custom", models = custom_models(), save_to_folder = path, launch_app = FALSE))
  expect_true(file.exists(file.path(path, "opening_results.rds")))
  report <- jsonlite::read_json(file.path(path, "validation.json"))
  expect_identical(report$performance$fit_cache_entries, 0L)
  expect_true(report$performance$opening_results)
  expect_true(report$authoring$custom_models)
  texts <- vapply(metaUI:::metaUI_author_checks(path)$items, `[[`, character(1), "text")
  expect_true(any(startsWith(texts, checklist_note)))
  expect_true(any(grepl("options = list(opening_results = FALSE)", texts, fixed = TRUE)))
  expect_false(any(grepl("fit_cache_entries", texts, fixed = TRUE)))

  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(path)
  env <- new.env(parent = globalenv()); suppressMessages(sys.source("global.R", env))
  expect_false(is.null(env$metaUI_opening$html$primary_estimate))
  defaults <- metaUI:::static_default_inputs(env); attr(defaults, "z_slider") <- NULL
  shiny::testServer(env$server, {
    do.call(session$setInputs, defaults)
    session$setInputs(go = 1)
    expect_true(estimatesreactive()$precomputed)
    expect_match(output$calculation_status, "Precomputed when this app was built.", fixed = TRUE)
    expect_true("Author model" %in% estimatesreactive()$table$Model)
    # The moderator tests saved at build answer too; the session adds none of its own.
    saved <- ls(moderator_store)
    expect_gt(length(saved), 0L)
    session$setInputs(moderator = "metaUI__filter_Group")
    value <- moderator_fit()
    expect_true(any(vapply(saved, function(k) identical(get(k, envir = moderator_store), value), logical(1))))
    expect_setequal(ls(moderator_store), saved)
  })
})

test_that("opening_results = FALSE fits afresh at opening; an explicit session cache is kept", {
  skip_on_cran() # builds an app; CI runs it
  skip_without_app_packages()
  path <- tempfile(); on.exit(unlink(path, recursive = TRUE))
  suppressMessages(generate_shiny(prepared(), "Fresh", models = custom_models(), save_to_folder = path, launch_app = FALSE,
    options = list(opening_results = FALSE, fit_cache_entries = 2L)))
  expect_false(file.exists(file.path(path, "opening_results.rds")))
  report <- jsonlite::read_json(file.path(path, "validation.json"))
  expect_identical(report$performance$fit_cache_entries, 2L)
  expect_false(report$performance$opening_results)
  texts <- vapply(metaUI:::metaUI_author_checks(path)$items, `[[`, character(1), "text")
  expect_false(any(startsWith(texts, checklist_note)))
})

test_that("a selection of the default model rows gets the package-model defaults", {
  skip_on_cran() # builds an app; CI runs it
  skip_without_app_packages()
  path <- tempfile(); on.exit(unlink(path, recursive = TRUE))
  subset <- dplyr::filter(metaui_default_models(), name %in% c("Random-Effects Multilevel Model", "Robust Variance Estimation", "Trim-and-fill"))
  suppressMessages(generate_shiny(prepared(), "Subset", models = subset, save_to_folder = path, launch_app = FALSE))
  report <- jsonlite::read_json(file.path(path, "validation.json"))
  expect_identical(report$performance$fit_cache_entries, 3L)
  expect_false(report$authoring$custom_models)
  expect_true(file.exists(file.path(path, "opening_results.rds")))
  # Methods describes no author-added rows, and the checklist has no custom-model note.
  expect_no_match(paste(readLines(file.path(path, "labels_and_options.R")), collapse = "\n"), "added by the authors")
  texts <- vapply(metaUI:::metaUI_author_checks(path)$items, `[[`, character(1), "text")
  expect_false(any(startsWith(texts, checklist_note)))
})
