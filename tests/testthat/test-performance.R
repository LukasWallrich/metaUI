test_that("p-curve optimisation preserves complete baseline results and process options", {
  reference <- readRDS(test_path("fixtures", "pcurve-before.rds"))
  png(tempfile()); on.exit(dev.off(), add = TRUE)
  original <- getOption("scipen")
  for (case in reference$cases) {
    if (!is.null(case$output$error)) expect_error(metaUI:::pcurve(case$input, effect.estimation = FALSE), case$output$error)
    else expect_identical(metaUI:::pcurve(case$input, effect.estimation = FALSE), case$output)
    expect_identical(getOption("scipen"), original)
  }
  x <- prepared(direction = "negative")
  x$metaUI__effect_size <- -abs(x$metaUI__effect_size) - .5
  mirrored <- x; mirrored$metaUI__effect_size <- -x$metaUI__effect_size
  mirrored$metaUI__direction <- "positive"
  expect_identical(metaUI:::pcurve(metaUI:::metaUI_pcurve_data(x)),
                   metaUI:::pcurve(metaUI:::metaUI_pcurve_data(mirrored)))
  bad <- data.frame(studlab = 1:3, TE = .01, seTE = 1)
  expect_error(metaUI:::pcurve(bad), "Two or less")
  expect_identical(getOption("scipen"), original)
  old_warn <- getOption("warn"); options(warn = -1)
  on.exit(options(warn = old_warn), add = TRUE)
  effect <- metaUI:::pcurve(reference$cases$twelve$input, effect.estimation = TRUE,
    N = rep(100, 12), dmax = .6)
  expect_true(is.finite(effect$dEstimate))
  expect_identical(getOption("warn"), -1L)
})

test_that("exact session cache invalidates data, attributes, models and configuration", {
  env <- new.env(parent = asNamespace("metaUI"))
  env$count <- new.env(); env$count$n <- 0L
  cache_factory <- metaUI:::metaUI_fit_cache; environment(cache_factory) <- env
  fitter <- metaUI:::metaUI_fit_models; environment(fitter) <- env; env$metaUI_fit_models <- fitter
  cache <- cache_factory(3)
  model <- metaui_default_models()[1, ]
  model$code <- 'count$n <- count$n + 1L; list(b = mean(df$metaUI__effect_size), ci.lb = -.1, ci.ub = 1, k = nrow(df))'
  d <- prepared()
  first <- cache(d, model); repeated <- cache(d, model)
  expect_false(first$cache_hit); expect_true(repeated$cache_hit)
  expect_identical(first$table$fit_seconds, repeated$table$fit_seconds)
  expect_equal(env$count$n, 1L)
  for (change in c("effect", "variance", "attribute", "direction")) {
    altered <- d
    if (change == "effect") altered$metaUI__effect_size[1] <- .123
    if (change == "variance") { altered$metaUI__variance[1] <- .05; altered$metaUI__se[1] <- sqrt(.05) }
    if (change == "attribute") attr(altered, "new_provenance") <- "changed"
    if (change == "direction") altered$metaUI__direction <- "negative"
    expect_false(cache(altered, model)$cache_hit)
  }
  expect_false(cache(d, model)$cache_hit) # original evicted from three-entry history
  expect_false(cache(d, model, .5)$cache_hit)
  expect_false(cache(d, model, .5, "first")$cache_hit)
  edited <- model; edited$code <- paste0(edited$code, " # author edit")
  expect_false(cache(d, edited)$cache_hit)
  attr(cache, "clear")(); expect_false(cache(d, edited)$cache_hit)
  disabled <- cache_factory(0)
  expect_false(disabled(d, model)$cache_hit); expect_false(disabled(d, model)$cache_hit)
  expect_error(cache_factory(4), "0 to 3")
})

test_that("diagnostics reuse only exact compatible fits and report unidentified splits", {
  d <- prepared(); models <- metaui_default_models()[1:2, ]
  result <- fit(d, models)
  reused <- metaUI:::metaUI_reuse_fit(result, models, metaUI:::metaUI_code_multilevel, d, function() stop("unexpected refit"))
  expect_identical(reused, result$fits[[1]])
  fresh <- metaUI:::metaUI_multilevel_fit(d)
  expect_equal(metaUI:::metaUI_heterogeneity(reused, d), metaUI:::metaUI_heterogeneity(fresh, d), tolerance = 1e-10)
  edited <- models; edited$code[1] <- paste0(edited$code[1], " ")
  expect_identical(metaUI:::metaUI_reuse_fit(result, edited, metaUI:::metaUI_code_multilevel, d, function() "fallback"), "fallback")
  changed <- d; changed$metaUI__effect_size[1] <- .4
  expect_identical(metaUI:::metaUI_reuse_fit(result, models, metaUI:::metaUI_code_multilevel, changed, function() "fallback"), "fallback")
  aggregated <- models; aggregated$aggregated[1] <- TRUE
  expect_identical(metaUI:::metaUI_reuse_fit(result, aggregated, metaUI:::metaUI_code_multilevel, d, function() "fallback"), "fallback")
  reflected <- result; reflected$table$reflected[1] <- TRUE
  expect_identical(metaUI:::metaUI_reuse_fit(reflected, models, metaUI:::metaUI_code_multilevel, d, function() "fallback"), "fallback")
  single <- prepare_data(fixture()[seq(1, 16, 2), ], "study", "yi", variance = "vi", es_id = "id")
  het <- metaUI:::metaUI_heterogeneity(metaUI:::metaUI_multilevel_fit(single), single)
  expect_true(is.na(het$study_variance) && is.na(het$effect_variance))
  expect_match(het$components, "not identified")
})

test_that("standalone helper copies stay identical", {
  for (file in c("analysis.R", "helpers.R", "dmetar_contributions.R")) {
    source <- test_path("..", "..", "R", file)
    skip_if_not(file.exists(source), "Source tree only")
    target <- test_path("..", "..", "inst", "template_code", file)
    expect_identical(readBin(source, "raw", file.info(source)$size),
                     readBin(target, "raw", file.info(target)$size))
  }
})

test_that("upload scale and descriptive-z contracts are explicit", {
  d <- prepared()
  upload <- as.data.frame(d); attr(upload, "metaUI_validation") <- NULL
  upload$metaUI__es_z <- 100
  checked <- metaUI:::metaUI_validate_upload(upload, d)
  expect_equal(checked$metaUI__es_z, d$metaUI__es_z, tolerance = 1e-10)
  expect_equal(attr(checked, "metaUI_upload_derivations")$supplied_z_disagreements, nrow(d))
  # Derived columns follow the edited source columns; edits to them are ignored.
  edited <- upload; edited$metaUI__effect_size[1] <- .9
  checked <- metaUI:::metaUI_validate_upload(edited, d)
  expect_equal(checked$metaUI__effect_size, d$metaUI__effect_size)
  expect_equal(attr(checked, "metaUI_upload_derivations")$recomputed_rows, 1)
  raw <- fixture(); raw$yi <- raw$yi / 2
  cor <- prepare_data(raw, "study", "yi", variance = "vi", es_id = "id", es_type = "COR", variance_scale = "r")
  edited <- as.data.frame(cor); edited$metaUI__effect_size <- edited$metaUI__input_effect
  expect_equal(metaUI:::metaUI_validate_upload(edited, cor)$metaUI__effect_size, cor$metaUI__effect_size)
  expect_equal(metaUI:::metaUI_validate_upload(as.data.frame(cor), cor)$metaUI__effect_size, cor$metaUI__effect_size)
})

test_that("uploads take new rows and IDs, and explain invalid cells by row", {
  d <- prepared()
  upload <- as.data.frame(d); attr(upload, "metaUI_validation") <- NULL
  new <- upload[1, ]; new[] <- NA
  new$metaUI__study_id <- "added study"; new$metaUI__input_effect <- .4; new$metaUI__input_variance <- .04
  checked <- metaUI:::metaUI_validate_upload(rbind(upload, new), d)
  last <- checked[nrow(checked), ]
  expect_equal(c(last$metaUI__effect_size, last$metaUI__variance, last$metaUI__se), c(.4, .04, .2))
  expect_false(is.na(last$metaUI__effect_id))
  expect_identical(last$metaUI__direction, d$metaUI__direction[1])
  expect_equal(attr(checked, "metaUI_upload_derivations")$added_ids, 1)
  text <- upload; text$metaUI__input_effect <- as.character(text$metaUI__input_effect); text$metaUI__input_effect[3] <- "n/a"
  expect_error(metaUI:::metaUI_validate_upload(text, d), "metaUI__input_effect .*row 4")
  scale <- upload; scale$metaUI__es_type[2] <- "COR"
  expect_error(metaUI:::metaUI_validate_upload(scale, d), "metaUI__es_type must be")
  roles <- metaUI:::metaUI_upload_roles(d)
  expect_true(all(c("metaUI__input_effect", "metaUI__input_variance") %in% roles$column[roles$role == "Edit"]))
  expect_true(all(c("metaUI__effect_size", "metaUI__variance", "metaUI__se", "metaUI__es_z") %in% roles$column[roles$role == "Derived"]))
  expect_identical(names(metaUI:::metaUI_workbook_dataset(upload, d))[1], "metaUI__study_id")
})

test_that("the multilevel model uses dense matrices for small data and sparse ones for large data", {
  small <- prepare_data(data.frame(study = rep(1:6, each = 2), id = rep(1:2, 6), yi = c(.1, .3, .2, .5, .0, .2, .4, .3, .1, .2, .6, .4), vi = .02),
    "study", "yi", variance = "vi", es_id = "id")
  expect_false(metaUI:::metaUI_multilevel_fit(small)$sparse)
  set.seed(2)
  large <- data.frame(study = rep(1:130, each = 2), id = rep(1:2, 130), yi = stats::rnorm(260, .2, .2), vi = .02)
  large <- prepare_data(large, "study", "yi", variance = "vi", es_id = "id")
  fit <- metaUI:::metaUI_multilevel_fit(large)
  expect_true(fit$sparse)
  # The switch sits at 250 effects: dense at 250, sparse at 251.
  expect_false(metaUI:::metaUI_multilevel_fit(large[1:250, ])$sparse)
  expect_true(metaUI:::metaUI_multilevel_fit(large[1:251, ])$sparse)
  # Same estimates either way.
  dense <- metafor::rma.mv(large$metaUI__effect_size, V = metafor::vcalc(large$metaUI__variance, cluster = large$metaUI__study_id, obs = large$metaUI__effect_id, rho = .6), random = ~ 1 | metaUI__study_id/metaUI__effect_id,
    data = large, test = "t", dfs = "contain", method = "REML", sparse = FALSE)
  expect_equal(c(fit$b, fit$sigma2), c(dense$b, dense$sigma2), tolerance = 1e-6)
})

test_that("generated apps run BLAS on one thread where they can, without naming the package for static exports", {
  global <- metaUI:::generate_global.R("Effect size")
  expect_true(is.expression(parse(text = global)))
  expect_match(global, "getExportedValue(blas_control, \"blas_set_num_threads\")(1)", fixed = TRUE)
  expect_false(grepl("RhpcBLASctl::", global, fixed = TRUE))
})

test_that("moderator fits use model-based standard errors when there are too few studies for cluster-robust ones", {
  skip_if_not_installed("clubSandwich")
  x <- fixture(); x$year <- 2001:2016; x$group <- factor(rep(paste0("G", 1:8), each = 2))
  d <- prepared(x, filters = c(Year = "year", Group = "group"))
  # Two studies and two coefficients: the CR2 covariance is singular.
  small <- d[d$metaUI__study_id %in% c("A", "B"), ]
  for (moderator in c("metaUI__filter_Year", "metaUI__filter_Group")) {
    fitted <- metaUI:::metaUI_moderator_fit(small, moderator)
    expect_false(fitted$robust)
    expect_true(all(is.finite(fitted$model$se)))
  }
  expect_true(metaUI:::metaUI_moderator_fit(d, "metaUI__filter_Year")$robust)
  # Single-study categories keep robust inference for the other categories (3/3/1/1 studies).
  x$group <- factor(rep(c("G1", "G1", "G1", "G2", "G2", "G2", "G3", "G4"), each = 2))
  d <- prepared(x, filters = c(Group = "group"))
  expect_true(metaUI:::metaUI_moderator_fit(d, "metaUI__filter_Group")$robust)
})

test_that("precomputing restores the author's BLAS threads after the app's global.R sets one", {
  skip_if_not_installed("RhpcBLASctl")
  before <- RhpcBLASctl::blas_get_num_procs()
  on.exit(RhpcBLASctl::blas_set_num_threads(before), add = TRUE)
  restore <- metaUI:::metaUI_blas_restorer()
  RhpcBLASctl::blas_set_num_threads(1)
  restore()
  expect_equal(RhpcBLASctl::blas_get_num_procs(), before)
})
