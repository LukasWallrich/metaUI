# The opt-in Forestmap tab: one row per study, with moderators combined across a study's effects.

test_that("forestmap rows combine moderators per study and back-transform intervals", {
  df <- data.frame(metaUI__study_id = c("A", "A", "B", "C"), metaUI__es_type = "OR",
    metaUI__filter_Design = factor(c("rct", "obs", "rct", NA), levels = c("rct", "obs", "other")),
    metaUI__filter_Age = c(20, 30, NA, 40))
  agg <- data.frame(metaUI__study_id = c("A", "B", "C"), metaUI__effect_size = log(c(1, 2, .5)), metaUI__variance = c(.04, .01, .09))
  rows <- metaUI:::metaUI_forestmap_data(df, agg, c("Design", "Age"))
  expect_equal(rows$es, c(1, 2, .5))
  expect_equal(rows$lb, exp(log(c(1, 2, .5)) - qnorm(.975) * sqrt(agg$metaUI__variance)))
  expect_identical(as.character(rows$m1), c("Mixed", "rct", NA))
  expect_identical(levels(rows$m1), c("rct", "Mixed"))
  expect_identical(rows$m2, c(25, NA, 40))
})

test_that("forestmap rows treat (Missing) as no value, truncate at bounds, and set aside empty moderators", {
  df <- data.frame(metaUI__study_id = c("A", "A", "B", "C"), metaUI__es_type = "COR",
    metaUI__filter_Design = c("rct", "(Missing)", "(Missing)", "obs"), metaUI__filter_Age = NA_real_)
  agg <- data.frame(metaUI__study_id = c("A", "B", "C"), metaUI__effect_size = c(.9, .1, -.95), metaUI__variance = .01)
  rows <- metaUI:::metaUI_forestmap_data(df, agg, c("Design", "Age"), bounds = c(-1, 1))
  expect_identical(as.character(rows$m1), c("rct", "(Missing)", "obs"))
  expect_false("m2" %in% names(rows))
  expect_identical(attr(rows, "empty"), "Age")
  expect_true(attr(rows, "truncated"))
  expect_equal(c(rows$ub[1], rows$lb[3]), c(1, -1))
  expect_false(attr(metaUI:::metaUI_forestmap_data(df, agg, "Design"), "truncated"))
  # A GLS average can lie beyond the bounds; the estimate is truncated with its limits.
  out <- metaUI:::metaUI_forestmap_data(df, transform(agg, metaUI__effect_size = c(1.24, .1, -.95)), "Design", bounds = c(-1, 1))
  expect_true(all(out$lb <= out$es & out$es <= out$ub))
  # A category with only (Missing) in the selection is set aside; a real level "Mixed" keeps its own row.
  df$metaUI__filter_Design <- "(Missing)"
  expect_identical(attr(metaUI:::metaUI_forestmap_data(df, agg, "Design"), "empty"), "Design")
  df$metaUI__filter_Design <- c("Mixed", "Urban", "Rural", "Urban")
  expect_identical(as.character(metaUI:::metaUI_forestmap_data(df, agg, "Design")$m1), c("Mixed within study", "Rural", "Urban"))
  df$metaUI__filter_Design <- c("Mixed", "Urban", "Mixed within study", "Urban")
  expect_identical(as.character(metaUI:::metaUI_forestmap_data(df, agg, "Design")$m1), c("Mixed (2)", "Mixed within study", "Urban"))
})

test_that("forestmap averages integer64 moderators as numbers", {
  skip_if_not_installed("bit64")
  df <- data.frame(metaUI__study_id = c("A", "A"), metaUI__es_type = "SMD")
  df$metaUI__filter_N <- bit64::as.integer64(c(21, 30))
  agg <- data.frame(metaUI__study_id = "A", metaUI__effect_size = .2, metaUI__variance = .01)
  expect_identical(metaUI:::metaUI_forestmap_data(df, agg, "N")$m1, 25.5)
})

test_that("forestmap heights count the rows forestmap draws under max_levels", {
  f <- function(counts) factor(rep(names(counts), counts), levels = names(counts))
  cols <- list(f(c(a = 5, b = 3, c = 3, d = 1, e = 1)), 1:3)
  levels <- function(...) metaUI:::metaUI_forestmap_levels(..., layout = "compact")
  expect_identical(levels(cols), 6L)
  # Top 2 with a tie at the cut: a, b, c kept, d and e merged into Other.
  expect_identical(levels(cols, 3), 5L)
  # A tie can leave one level over, which forestmap does not merge.
  expect_identical(levels(list(f(c(a = 5, b = 3, c = 3, d = 1))), 3), 4L)
  expect_identical(levels(list(f(c(a = 5, b = 3, c = 2, d = 1))), 3), 3L)
  # The standard layout adds a heading row for each categorical moderator.
  expect_identical(metaUI:::metaUI_forestmap_levels(cols), 7L)
})

test_that("the install hint for a missing forestmap is valid R", {
  hint <- tryCatch(local({
    local_mocked_bindings(missing_app_packages = function(...) "forestmap", .package = "metaUI")
    metaUI:::check_app_packages(forestmap = TRUE)
  }), error = conditionMessage)
  expect_false(is.null(str2lang(sub("^.*Install them with ", "", sub("\\.$", "", hint)))))
})

test_that("static package lists link r-universe builds to r-universe", {
  root <- tempfile("webr-"); on.exit(unlink(root, recursive = TRUE))
  webr <- file.path(root, "webr"); src <- file.path(root, "src")
  dir.create(src, recursive = TRUE)
  add <- function(name, repository) {
    dir.create(file.path(src, name))
    writeLines(c(paste("Package:", name), "Version: 1.0.0", "License: MIT", paste("Repository:", repository)), file.path(src, name, "DESCRIPTION"))
    dir.create(file.path(webr, "packages", name), recursive = TRUE)
    wd <- setwd(src); on.exit(setwd(wd))
    utils::tar(file.path(webr, "packages", name, paste0(name, ".tgz")), name, compression = "gzip", tar = "internal")
  }
  add("forestmap", "https://shaheedazaad.r-universe.dev")
  add("patchwork", "CRAN")
  bundled <- metaUI:::static_bundled_packages(webr)
  expect_identical(bundled$source[bundled$package == "forestmap"], "https://shaheedazaad.r-universe.dev/forestmap")
  expect_identical(bundled$source[bundled$package == "patchwork"], "https://cran.r-project.org/package=patchwork")
})

test_that("forestmap options name existing filters", {
  expect_null(metaUI:::metaUI_forestmap_options(NULL, "Group"))
  expect_null(metaUI:::metaUI_forestmap_options(list(enabled = FALSE), "Group"))
  expect_identical(metaUI:::metaUI_forestmap_options(list(enabled = TRUE), c("A", "B")), list(moderators = c("A", "B"),
    orientation = "horizontal", layout = "standard", continuous_style = "bar", continuous_range = "none"))
  expect_identical(metaUI:::metaUI_forestmap_options(list(enabled = TRUE, layout = "compact", continuous_style = "tint",
    continuous_range = "label"), "A")[c("layout", "continuous_style", "continuous_range")], list(layout = "compact", continuous_style = "tint", continuous_range = "label"))
  expect_error(metaUI:::metaUI_forestmap_options(list(enabled = TRUE, layout = "compact", orientation = "vertical"), "A"), "only with orientation")
  expect_error(metaUI:::metaUI_forestmap_options(list(enabled = TRUE, continuous_range = "axis"), "A"), "continuous_range must be one of")
  expect_null(metaUI:::metaUI_forestmap_options(list(enabled = TRUE), "A")$max_levels)
  expect_identical(metaUI:::metaUI_forestmap_options(list(enabled = TRUE, max_levels = 4L), "A")$max_levels, 4L)
  for (bad in list(1, 2.5, "3", c(2, 3))) expect_error(metaUI:::metaUI_forestmap_options(list(enabled = TRUE, max_levels = bad), "A"), "max_levels must be")
  expect_identical(metaUI:::metaUI_forestmap_options(list(enabled = TRUE, orientation = "vertical"), "A")$orientation, "vertical")
  expect_error(metaUI:::metaUI_forestmap_options(list(enabled = TRUE, orientation = "diagonal"), "A"), "orientation must be")
  expect_error(metaUI:::metaUI_forestmap_options(list(enabled = TRUE, moderators = "C"), c("A", "B")), "no matching filter")
  expect_error(metaUI:::metaUI_forestmap_options(list(enabled = TRUE), character()), "at least one filter")
  expect_error(metaUI:::metaUI_forestmap_options(list(enabled = TRUE, colour = "red"), "A"), "forestmap must be")
  # Disabled settings are still checked, and enabled is read by its exact name.
  expect_null(metaUI:::metaUI_forestmap_options(list(enabled = FALSE, moderators = "Gone"), "A"))
  expect_error(metaUI:::metaUI_forestmap_options(list(enabled = FALSE, layout = "compact", orientation = "vertical"), "A"), "only with orientation")
  expect_error(metaUI:::metaUI_forestmap_options(list(enable = FALSE), "A"), "forestmap must be")
  expect_null(metaUI:::metaUI_forestmap_options(list(enabled = FALSE), character()))
  expect_error(metaUI:::metaUI_forestmap_options(list(enabled = TRUE, moderators = list("A", NULL)), "A"), "must name filter labels")
  # JSON configurations give moderators as a list.
  expect_identical(metaUI:::metaUI_forestmap_options(list(enabled = TRUE, moderators = list("B")), c("A", "B"))$moderators, "B")
})

test_that("apps without a forestmap neither list nor show it", {
  skip_on_cran(); skip_without_app_packages()
  plain <- build_fixture_app(slim_fixture(), "Plain", options = list(opening_results = FALSE))
  expect_false("forestmap" %in% utils::read.csv(file.path(plain, "dependencies.csv"))$package)
  expect_false(any(grepl("Forestmap", readLines(file.path(plain, "ui.R")))))
})

test_that("apps with a forestmap list it and draw it", {
  skip_on_cran(); skip_without_app_packages(); skip_if_not_installed("forestmap")
  x <- fixture(); x$grp <- rep(c("a", "b"), 8); x$quality <- seq(.1, 1.6, by = .1)
  d <- prepared(x, filters = c(Group = "grp", Quality = "quality")) # with a numeric moderator
  app <- build_fixture_app(d, "FM", options = list(opening_results = FALSE),
    forestmap = list(enabled = TRUE, layout = "compact", continuous_style = "stripe", continuous_range = "legend", max_levels = 2))
  expect_true("forestmap" %in% utils::read.csv(file.path(app, "dependencies.csv"))$package)
  expect_true(any(grepl('requireNamespace("forestmap"', readLines(file.path(app, "global.R")), fixed = TRUE)))
  expect_true(any(grepl("forestmap >= 0.2.0 is required", readLines(file.path(app, "global.R")), fixed = TRUE)))
  env <- local_app(app)
  shiny::testServer(env$server, {
    do.call(session$setInputs, default_inputs(env)); session$setInputs(go = 1)
    expect_s3_class(forestmap_plot(), "patchwork")
    expect_match(output$forestmap$src, "^data:image/png")
    expect_false(forestmap_vertical)
    expect_false(is.null(output$forestmap_download))
    expect_match(output$forestmap$alt, "^Forestmap: 8 studies sorted by effect")
  })
  vertical <- build_fixture_app(d, "FM vertical", options = list(opening_results = FALSE), forestmap = list(enabled = TRUE, orientation = "vertical"))
  env <- local_app(vertical)
  shiny::testServer(env$server, {
    do.call(session$setInputs, default_inputs(env)); session$setInputs(go = 1)
    expect_true(forestmap_vertical)
    expect_s3_class(forestmap_plot(), "patchwork")
    expect_match(output$forestmap$alt, "beside a heatmap")
  })
})
