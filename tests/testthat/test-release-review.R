test_that("categorical moderators use treatment coding whatever the session's contrasts", {
  dat <- data.frame(study = letters[1:12], g = rep(c("A", "B"), each = 6),
    yi = rep(c(.15, .65), each = 6) + rep(seq(-.1, .1, length.out = 6), 2), vi = .04)
  d <- prepare_data(dat, "study", "yi", variance = "vi", filters = "g")
  old <- options(contrasts = c("contr.sum", "contr.poly"))
  on.exit(options(old))
  fit <- metaUI:::metaUI_moderator_fit(d, "metaUI__filter_g")
  expect_equal(fit$levels$b, c(.15, .65), tolerance = 1e-6)
})

test_that("a 2x2 table with an empty group is left out, not given a continuity-corrected ratio", {
  dat <- data.frame(study = c("a", "b", "c"), ai = c(0, 3, 4), bi = c(0, 7, 6), ci = c(4, 5, 2), di = c(6, 5, 8))
  expect_warning(d <- prepare_data(dat, "study", es_type = "OR", counts = c(ai = "ai", bi = "bi", ci = "ci", di = "di")), "1 rows excluded")
  expect_identical(nrow(d), 2L)
  expect_match(attr(d, "metaUI_validation")$exclusions$reason, "a group with no participants")
})

test_that("CSV headers are mapped as written, and R's syntactic names still work", {
  csv <- tempfile(fileext = ".csv")
  on.exit(unlink(csv))
  writeLines(c("Study ID,Hedges g,Sampling variance", "a,0.1,0.02", "b,0.3,0.03", "c,0.2,0.01"), csv)
  verbatim <- prepare_data(csv, "Study ID", "Hedges g", variance = "Sampling variance")
  legacy <- prepare_data(csv, "Study.ID", "Hedges.g", variance = "Sampling.variance")
  expect_equal(verbatim$metaUI__effect_size, c(.1, .3, .2))
  expect_equal(legacy$metaUI__effect_size, verbatim$metaUI__effect_size)
  # Repeated headers stay distinct, as R's syntactic names made them.
  writeLines(c("Study ID,g,g", "a,0.1,0.02", "b,0.3,0.03", "c,0.2,0.01"), csv)
  expect_equal(prepare_data(csv, "Study ID", "g", variance = "g.1")$metaUI__variance, c(.02, .03, .01))
  # Columns used only by an alternative computation are found by their syntactic names too.
  writeLines(c("Study ID,Hedges g,Sampling variance,Corrected effect", "a,0.1,0.02,0.12", "b,0.3,0.03,0.33", "c,0.2,0.01,0.21"), csv)
  alt <- list(Corrected = list(es_field = "Corrected.effect", variance = "Sampling.variance", es_type = "SMD", justification = "Attenuation-corrected"))
  with_alt <- prepare_data(csv, "Study.ID", "Hedges.g", variance = "Sampling.variance", alternatives = alt)
  expect_length(attr(with_alt, "metaUI_alternatives"), 1L)
})

test_that("prepare_data() returns a tibble with or without an effect label", {
  dat <- data.frame(study = letters[1:3], d = c(.1, .2, .3), vi = .02, lab = c("x", "y", "z"))
  expect_s3_class(prepare_data(dat, "study", "d", variance = "vi"), "tbl_df")
  expect_s3_class(prepare_data(dat, "study", "d", variance = "vi", es_label = "lab"), "tbl_df")
})

test_that("the correlation scale check says when too few rows could be compared", {
  check <- metaUI:::metaUI_check_correlation_variances(c(.75, .8), rep(1 / 97, 2), c(100, 100), "COR", warn = FALSE)
  expect_match(check$status, "^insufficient: only 2 rows")
})

test_that("building an app leaves the author's search path as it was, and the checklist counts exclusions", {
  skip_on_cran() # builds an app; CI runs it
  skip_without_app_packages()
  dat <- data.frame(study = letters[1:6], d = c(.1, .3, -.1, .4, .2, NA), vi = c(.02, .03, .02, .04, .01, .05))
  d <- suppressWarnings(prepare_data(dat, "study", "d", variance = "vi"))
  folder <- tempfile("metaui-release-")
  on.exit(unlink(folder, recursive = TRUE))
  attached <- c("package:dplyr", "package:shiny")
  # The check needs a session where the app's packages are not attached already.
  skip_if(any(attached %in% search()), "dplyr or shiny is attached in this session")
  suppressMessages(generate_shiny(d, dataset_name = "Release", save_to_folder = folder, launch_app = FALSE))
  expect_false(any(attached %in% search()))
  texts <- vapply(metaUI:::metaUI_author_checks(folder)$items, function(i) i$text, character(1))
  expect_true(any(grepl("1 of the 6 effects supplied was left out", texts, fixed = TRUE)))
})

test_that("a failed static export restores the previous site, and extra files are named", {
  skip_if_not_installed("shinylive")
  root <- tempfile(); app <- file.path(root, "app"); site <- file.path(root, "site")
  on.exit(unlink(root, recursive = TRUE))
  dir.create(file.path(app, "www"), recursive = TRUE)
  for (f in c("global.R", "ui.R", "server.R", "www/metaui.js")) writeLines("", file.path(app, f))
  writeLines("draft", file.path(app, "reviewer-notes.csv"))
  writeLines("draft", file.path(app, "www", ".private-notes"))
  dir.create(site)
  writeLines("old site", file.path(site, "index.html"))
  writeLines("", file.path(site, "shinylive-sw.js"))
  local_mocked_bindings(export = function(...) stop("simulated download failure"), .package = "shinylive")
  expect_error(expect_message(export_static(app, site, overwrite = TRUE, precompute = FALSE), "reviewer-notes.csv.*www/.private-notes"),
    "simulated download failure")
  expect_identical(readLines(file.path(site, "index.html")), "old site")
  expect_length(list.files(root, "^metaui-static-previous-"), 0L)
})

test_that("generated apps and the build check require ggplot2 3.5.0, which the forest plot needs", {
  expect_true(grepl("packageVersion('ggplot2') < '3.5.0'", metaUI:::generate_global.R("g"), fixed = TRUE))
  expect_identical(metaUI:::metaUI_app_minimums[["ggplot2"]], "3.5.0")
  expect_match(as.character(utils::packageDescription("metaUI")$Suggests), "ggplot2 (>= 3.5.0)", fixed = TRUE)
})
