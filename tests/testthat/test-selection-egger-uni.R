# metaUI's own Hedges-Vevea selection model, Egger's test and ML/REML random-effects solver, checked
# against the packages they replace: weightr 2.0.2, metafor::regtest(model = "lm") and
# metafor::rma.uni() (metafor 5.2.1).

hv <- function(...) metaUI:::metaUI_weightfunct_fit(...)
hv_weightr <- function(...) suppressWarnings(weightr::weightfunct(...))
hv_data <- function(seed, k = 30, tau2 = .04) {
  set.seed(seed); v <- runif(k, .01, .1); list(y = rnorm(k, .2, sqrt(v + tau2)), v = v)
}
# Warnings and error of a call, without stopping.
conditions <- function(expr) {
  warnings <- character()
  error <- tryCatch(withCallingHandlers({ expr; NULL }, warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning")
  }), error = function(e) conditionMessage(e))
  list(warnings = warnings, error = error)
}
# One effect per study; seed 6 gives identified selection models on all, every other and r-scale data.
hv_prepared <- function(seed = 6, k = 40, sign = 1, direction = "positive") {
  d <- hv_data(seed, k)
  x <- data.frame(study = sprintf("S%02d", seq_len(k)), id = 1L, yi = sign * d$y, vi = d$v, grp = factor(rep(c("b", "a"), length.out = k)))
  prepare_data(x, "study", "yi", variance = "vi", es_id = "id", filters = c(Group = "grp"), direction = direction)
}
hv_row <- function() { m <- metaui_default_models(); m[m$name == "Hedges-Vevea Selection Model", , drop = FALSE] }
# Small datasets (one effect per study) on which weightr 2.0.2's optimisation or Hessian fails.
hv_gate_fixtures <- function() list(
  adj52 = list(y = c(0.22, 0.09, -0.09, 0.52, 0.09, 1.05, 0.04, 0.26, 0.02, -0.03, 0.36),
    v = c(0.044, 0.077, 0.057, 0.07, 0.043, 0.078, 0.038, 0.024, 0.054, 0.082, 0.011)),
  unadj52 = list(y = c(-0.04, 0.01, 0.76, 0.38, 0.55, 0.09, 0.27), v = c(0.028, 0.095, 0.047, 0.048, 0.054, 0.038, 0.083)),
  unadj_nan = list(y = c(0.2, 0.59, 0.63, 0.32, 0.19, 0.12, -0.35, 0.45, 0.23, -0.13, 0.45, 0.25, 0.44, 0.18),
    v = c(0.023, 0.074, 0.09, 0.015, 0.062, 0.034, 0.094, 0.085, 0.058, 0.057, 0.044, 0.012, 0.028, 0.065)),
  singular = list(y = c(0.12, 0.02, 0.25, 0.06, 0.21, 0.38, 0.04), v = c(0.066, 0.072, 0.048, 0.048, 0.028, 0.095, 0.058)),
  nonpd = list(y = c(0.29, 0.44, 0.26, 0.49, -0.08, 0.09, 0.31, -0.06, 0.45, -0.2, -0.15, -0.43, -0.6, 0),
    v = c(0.022, 0.115, 0.12, 0.083, 0.181, 0.012, 0.101, 0.034, 0.114, 0.109, 0.174, 0.067, 0.157, 0.187), steps = c(.025, .5, 1)),
  bound = list(y = c(0.88, 0.06, -0.36, -0.11, -0.66, 0.32, 0.49, 0.77), v = c(0.095, 0.025, 0.031, 0.051, 0.069, 0.018, 0.046, 0.09)))
# The fixture's Summary row (default steps) has failed and shows no estimate or interval.
expect_failed_row <- function(f) {
  d <- prepare_data(data.frame(study = sprintf("S%02d", seq_along(f$y)), yi = f$y, vi = f$v), "study", "yi", variance = "vi", direction = "positive")
  a <- metaUI:::metaUI_aggregate(d)
  expect_identical(c(a$metaUI__effect_size, a$metaUI__variance), c(f$y, f$v))
  row <- fit(d, hv_row())$table
  expect_identical(row$status, "failed")
  expect_true(all(is.na(c(row$es, row$LCL, row$UCL, row$LCL90, row$UCL90, row$fit_se))))
  expect_true(nzchar(row$reason))
}

# Hedges-Vevea selection model ----------------------------------------------------------------------

test_that("the selection model reproduces weightr 2.0.2 bit for bit: adjusted and unadjusted ML fits and SEs", {
  skip_if_not_installed("weightr", "2.0.2")
  cases <- list(list(seed = 1, steps = c(.025, 1), fe = FALSE), list(seed = 2, steps = c(.025, .5, 1), fe = FALSE),
    list(seed = 3, steps = c(.025, 1), fe = TRUE), list(seed = 4, steps = c(.5, .025), fe = FALSE),
    list(seed = 5, steps = c(.05, .5, 1), fe = TRUE))
  for (case in cases) {
    d <- hv_data(case$seed, k = 40)
    a <- hv_weightr(d$y, d$v, steps = case$steps, fe = case$fe)
    b <- suppressWarnings(hv(d$y, d$v, steps = case$steps, fe = case$fe))
    info <- paste("seed", case$seed)
    expect_identical(b$steps, a$steps, info = info)
    expect_identical(b$p, a$p, info = info)
    for (part in c("par", "value", "counts", "convergence", "hessian"))
      expect_identical(unname(b$output_adj[[part]]), unname(a$output_adj[[part]]), info = paste(info, "adjusted", part))
    for (part in c("par", "value", "counts", "convergence", "hessian"))
      expect_identical(unname(b$output_unadj[[part]]), unname(a$output_unadj[[part]]), info = paste(info, "unadjusted", part))
    for (part in c("adj_se", "unadj_se", "ci.lb_adj", "ci.ub_adj", "ci.lb_unadj", "ci.ub_unadj"))
      expect_identical(unname(c(b[[part]])), unname(c(a[[part]])), info = paste(info, part))
    mean <- if (case$fe) 1L else 2L
    expect_identical(c(b$est, b$se, b$ci.lb, b$ci.ub), unname(c(a$adj_est[mean], a$adj_se[mean], a$ci.lb_adj[mean], a$ci.ub_adj[mean])), info = info)
    expect_identical(names(b$output_adj$par)[mean], "mean")
    expect_identical(b$k, a$k)
  }
})

test_that("the unadjusted model is the ordinary ML random-effects model, not REML", {
  skip_if_not_installed("weightr", "2.0.2")
  d <- hv_data(1, k = 40)
  b <- suppressWarnings(hv(d$y, d$v))
  ml <- metafor::rma.uni(d$y, d$v, method = "ML", control = list(threshold = 1e-12))
  reml <- metafor::rma.uni(d$y, d$v, method = "REML", control = list(threshold = 1e-12))
  expect_equal(unname(b$output_unadj$par), c(ml$tau2, as.numeric(ml$b)), tolerance = 1e-4)
  expect_gt(abs(reml$tau2 - b$output_unadj$par[["tau2"]]), 10 * abs(ml$tau2 - b$output_unadj$par[["tau2"]]))
  # weightr's objective is the normal negative log-likelihood without its 2 pi constant.
  eta <- sqrt(d$v + b$output_unadj$par[["tau2"]])
  expect_equal(b$output_unadj$value, -sum(dnorm(d$y, b$output_unadj$par[["mean"]], eta, log = TRUE)) - length(d$y) / 2 * log(2 * pi), tolerance = 1e-12)
})

test_that("p-values on a cutpoint fall in the interval below it, as in weightr", {
  skip_if_not_installed("weightr", "2.0.2")
  # 1 - pnorm() is a multiple of 2^-53 near .025, so no effect has a p-value of exactly .025;
  # p = .5 (effect 0) is exactly on a cutpoint, and the p-values next to .025 bracket it.
  expect_false(isTRUE(all.equal(.025 * 2^53, round(.025 * 2^53), tolerance = 0)))
  set.seed(42)
  v <- c(.04, .02, .03, .05, stats::runif(40, .01, .08))
  y <- c(0, 0, .5, .45, stats::rnorm(40, .15, sqrt(v[-(1:4)] + .06)))
  x <- stats::qnorm(.975) * sqrt(v[3]); step <- 2^(floor(log2(x)) - 52)
  below <- x; while (1 - pnorm(below / sqrt(v[3])) >= .025) below <- below + step
  above <- x; while (1 - pnorm(above / sqrt(v[3])) <= .025) above <- above - step
  y[3] <- below; y[4] <- above * sqrt(v[4]) / sqrt(v[3])
  steps <- c(.025, .5, 1)
  b <- suppressWarnings(hv(y, v, steps = steps))
  expect_identical(b$p[1:2], c(.5, .5))
  expect_lt(b$p[3], .025)
  expect_gt(b$p[4], .025)
  expect_identical(b$counts, as.integer(table(weightr:::intervaltally(b$p, steps))))
  expect_identical(b$counts[1:2], c(sum(b$p <= .025), sum(b$p > .025 & b$p <= .5)))
  a <- hv_weightr(y, v, steps = steps)
  expect_identical(unname(b$output_adj$par), unname(a$output_adj$par))
})

test_that("empty and sparse p-value intervals give weightr's warnings, and invalid steps are refused", {
  skip_if_not_installed("weightr", "2.0.2")
  d <- hv_data(6, k = 12)
  # No significant effect: the first interval is empty.
  y <- d$y * 0; v <- d$v
  # weightr's further "NaNs produced" warnings come from its standard errors, where metaUI stops instead.
  interval_warnings <- function(x) setdiff(x$warnings, "NaNs produced")
  mine <- conditions(hv(y, v)); theirs <- conditions(weightr::weightfunct(y, v))
  expect_identical(mine$warnings, interval_warnings(theirs))
  expect_match(mine$warnings, "contains no effect sizes", all = FALSE)
  # Two significant effects: a sparse but nonempty interval.
  y <- c(.9, .8, d$y[-(1:2)] * 0 + .05)
  mine <- conditions(hv(y, v)); theirs <- conditions(weightr::weightfunct(y, v))
  expect_identical(mine$warnings, interval_warnings(theirs))
  expect_match(mine$warnings, "three or fewer effect sizes", all = FALSE)
  expect_error(hv(y, v, steps = c(0, .025)), "bounded by 0 and 1")
  expect_error(hv(y, v, steps = c(.025, 1.2)), "bounded by 0 and 1")
  expect_error(hv(y, v, steps = c(.025, .025, 1)), "identical")
  expect_error(hv(y, v, steps = 1), "at least one p-value cutpoint")
  expect_error(hv(y, c(v[-1], -.01)), "cannot be negative")
  expect_error(hv(y, c(v[-1], 0)), "positive, finite")
  # As weightr, missing values are dropped and unsorted steps are sorted.
  d <- hv_data(6, k = 40)
  b <- suppressWarnings(hv(c(d$y, NA), c(d$v, .02), steps = c(.5, .025)))
  expect_identical(b$removed, length(d$y) + 1L)
  expect_identical(b$steps, c(.025, .5, 1))
  expect_identical(unname(b$output_adj$par), unname(hv_weightr(d$y, d$v, steps = c(.025, .5, 1))$output_adj$par))
})

test_that("selection-model reliability gates reject non-convergence, non-PD Hessians and bound weights deterministically", {
  wald <- metaUI:::metaUI_weightfunct_wald_se
  bound <- metaUI:::metaUI_weightfunct_check_bound
  ok_h <- diag(c(10, 25, 4))
  ok_out <- list(convergence = 0L, message = "", par = c(tau2 = 0.05, mean = 0.2, w2 = 0.6), hessian = ok_h)
  expect_equal(unname(wald(ok_out, "adjusted")), sqrt(1 / c(10, 25, 4)))
  expect_equal(bound(ok_out$par, "w2"), c(w2 = 0.6))

  # Code 52 (abnormal line search) is rejected even when the Hessian is positive definite.
  bad_conv <- ok_out; bad_conv$convergence <- 52L; bad_conv$message <- "ERROR: ABNORMAL_TERMINATION_IN_LNSRCH"
  expect_error(wald(bad_conv, "adjusted"), "adjusted selection-model likelihood was not maximised \\(optim code 52")
  expect_error(wald(bad_conv, "unadjusted"), "unadjusted selection-model likelihood was not maximised \\(optim code 52")

  # Non-PD Hessian whose inverse diagonal is all positive (1, 1, 1) yet eigenvalues are (1, 1/3, -1),
  # and a singular Hessian: specifically exercises the Cholesky PD gate beyond weightr's finite-SE check.
  nonpd <- ok_out; nonpd$hessian <- matrix(c(-1, 2, 0, 2, -1, 0, 0, 0, 3), 3, 3) / 3
  expect_true(all(diag(solve(nonpd$hessian)) > 0))
  expect_error(wald(nonpd, "adjusted"), "adjusted selection model's Hessian is not positive definite")
  sing <- ok_out; sing$hessian <- matrix(c(10, 0, 0, 0, 0, 0, 0, 0, 4), 3, 3)
  expect_error(wald(sing, "unadjusted"), "unadjusted selection model's Hessian is not positive definite")

  # Selection weight at its lower bound (0.01) or non-finite.
  at_bound <- c(tau2 = 0.05, mean = 0.2, w2 = 0.01)
  expect_error(bound(at_bound, "w2"), "lower bound \\(0.01\\)")
  expect_error(bound(c(tau2 = 0.05, mean = 0.2, w2 = NA_real_), "w2"), "lower bound \\(0.01\\)")
})

test_that("a failed optimisation or invalid Hessian never yields an estimate with a finite interval", {
  skip_if_not_installed("weightr", "2.0.2")
  fixtures <- hv_gate_fixtures()
  # Stable data fixtures across platforms (unadjusted NaN SEs and weight at the 0.01 bound).
  f <- fixtures$unadj_nan
  expect_warning(weightr::weightfunct(f$y, f$v), "NaNs produced")
  expect_error(suppressWarnings(hv(f$y, f$v)), "Hessian is not positive definite|not maximised")
  expect_failed_row(f)

  f <- fixtures$bound
  a <- hv_weightr(f$y, f$v)
  expect_equal(unname(a$output_adj$par[3]), .01)
  expect_true(all(is.finite(c(a$ci.lb_adj, a$ci.ub_adj))))
  expect_error(suppressWarnings(hv(f$y, f$v)), "lower bound \\(0.01\\)")
  expect_failed_row(f)

  # Platform-invariant check for borderline L-BFGS-B/Hessian fixtures (libm rounding can flip
  # code 52 or borderline eigenvalues across OSes): whenever weightr fails, returns a non-zero
  # convergence code, a non-PD Hessian, or a non-finite SE on this platform, metaUI must fail
  # with all-NA numbers; otherwise both must agree.
  for (nm in c("adj52", "unadj52", "singular", "nonpd")) {
    f <- fixtures[[nm]]
    st <- if (is.null(f$steps)) c(.025, 1) else f$steps
    ref <- tryCatch(hv_weightr(f$y, f$v, steps = st), error = function(e) e)
    ref_bad <- inherits(ref, "error") ||
      ref$output_adj$convergence != 0L || ref$output_unadj$convergence != 0L ||
      any(!is.finite(c(ref$adj_se, ref$unadj_se))) ||
      min(eigen(ref$output_adj$hessian, symmetric = TRUE, only.values = TRUE)$values) <= 0 ||
      min(eigen(ref$output_unadj$hessian, symmetric = TRUE, only.values = TRUE)$values) <= 0
    if (ref_bad) {
      expect_error(suppressWarnings(hv(f$y, f$v, steps = st)), "not maximised|Hessian is not positive definite|lower bound", info = nm)
      if (identical(st, c(.025, 1))) expect_failed_row(f)
    } else {
      got <- suppressWarnings(hv(f$y, f$v, steps = st))
      expect_equal(got$est, unname(ref$output_adj$par[2]), tolerance = 1e-12, info = nm)
    }
  }
})

test_that("the default Summary row reads the selection model by name, with 95% and 90% limits, reflected for negative effects", {
  skip_if_not_installed("weightr", "2.0.2")
  row_spec <- hv_row()
  expect_identical(c(row_spec$es, row_spec$LCL, row_spec$UCL, row_spec$k), c("mod$est", "mod$ci.lb", "mod$ci.ub", "mod$k"))
  expect_identical(metaUI:::metaUI_model_role(row_spec), "Hedges-Vevea Selection Model")
  d <- hv_prepared(); a <- metaUI:::metaUI_aggregate(d)
  plus <- fit(d, row_spec)$table
  ref <- hv_weightr(a$metaUI__effect_size, a$metaUI__variance, steps = c(.025, 1), fe = FALSE)
  half <- (ref$ci.ub_adj[2] - ref$ci.lb_adj[2]) / (2 * qnorm(.975))
  expect_identical(plus$status, "ok")
  expect_equal(c(plus$es, plus$LCL, plus$UCL, plus$LCL90, plus$UCL90, plus$k),
    unname(c(ref$output_adj$par[2], ref$ci.lb_adj[2], ref$ci.ub_adj[2], ref$output_adj$par[2] + c(-1, 1) * qnorm(.95) * half, ref$k)),
    tolerance = 1e-12)
  minus <- fit(hv_prepared(sign = -1, direction = "negative"), row_spec)$table
  expect_true(minus$reflected)
  expect_equal(c(minus$es, minus$LCL, minus$UCL, minus$LCL90, minus$UCL90), -c(plus$es, plus$UCL, plus$LCL, plus$UCL90, plus$LCL90), tolerance = 1e-12)
  # Correlations fitted on r: the selection model runs on Fisher z and its estimate is shown as r.
  h <- hv_data(6, k = 40); x <- data.frame(study = sprintf("S%02d", 1:40), id = 1L, r = tanh(h$y)); x$vr <- h$v * (1 - x$r^2)^2
  dr <- prepare_data(x, "study", "r", variance = "vr", es_id = "id", es_type = "COR", variance_scale = "r", direction = "positive")
  out <- fit(dr, row_spec)
  bias <- out$bias_agg
  ref <- hv_weightr(bias$metaUI__effect_size, bias$metaUI__variance, steps = c(.025, 1), fe = FALSE)
  expect_identical(out$table$status, "ok")
  expect_equal(out$table$fit_es, unname(ref$output_adj$par[2]), tolerance = 1e-12)
  expect_equal(c(out$table$es, out$table$LCL, out$table$UCL), tanh(unname(c(ref$output_adj$par[2], ref$ci.lb_adj[2], ref$ci.ub_adj[2]))), tolerance = 1e-12)
})

test_that("author rows that call weightr::weightfunct() still run weightr and keep it as a dependency", {
  skip_on_cran(); skip_if_not_installed("weightr", "2.0.2")
  legacy <- metaui_model("Hedges-Vevea Selection Model", aggregated = TRUE,
    fit = weightr::weightfunct(df$metaUI__effect_size, df$metaUI__variance, steps = c(0.025, 1), fe = FALSE),
    es = as.numeric(mod$output_adj$par[2]), LCL = mod$ci.lb_adj[2], UCL = mod$ci.ub_adj[2], k = mod$k,
    LCL90 = mod$output_adj$par[2] - qnorm(.95) * (mod$ci.ub_adj[2] - mod$ci.lb_adj[2]) / (2 * qnorm(.975)),
    UCL90 = mod$output_adj$par[2] + qnorm(.95) * (mod$ci.ub_adj[2] - mod$ci.lb_adj[2]) / (2 * qnorm(.975)))
  expect_identical(metaUI:::metaUI_model_role(legacy, NA_character_), "Hedges-Vevea Selection Model")
  expect_identical(metaUI:::metaUI_bg_builtin_indices(rbind(legacy, hv_row())), 1:2)
  expect_true(metaUI:::models_use_package(legacy$code, "weightr"))
  expect_false(metaUI:::models_use_package(hv_row()$code, "weightr"))
  expect_false("weightr" %in% metaUI:::app_dependencies(slim = TRUE))
  expect_true("weightr" %in% metaUI:::app_dependencies(slim = TRUE, weightr = TRUE))
  expect_true("weightr" %in% metaUI:::app_dependencies(slim = FALSE))
  expect_false(metaUI:::metaUI_package_rows(legacy))
  d <- hv_prepared()
  app <- build_fixture_app(d, "OwnVsWeightr", models = hv_row(), options = list(opening_results = FALSE))
  data <- tempfile(fileext = ".rds"); on.exit(unlink(data), add = TRUE)
  saveRDS(list(d = d, legacy = legacy, default = hv_row()), data)
  res <- run_clean(c(
    sprintf("setwd(%s)", deparse(app)),
    "env <- new.env(); suppressMessages(sys.source('global.R', env))",
    sprintf("input <- readRDS(%s)", deparse(data)),
    "own <- env$metaUI_fit_models(input$d, input$default)$table",
    "after_own <- loadedNamespaces()",
    "theirs <- env$metaUI_fit_models(input$d, input$legacy)$table",
    "list(own = own, theirs = theirs, after_own = after_own, after_theirs = loadedNamespaces())"))
  expect_false(any(c("weightr", "ggplot2", "scales") %in% res$after_own))
  expect_true("weightr" %in% res$after_theirs)
  expect_identical(c(res$own$status, res$theirs$status), c("ok", "ok"))
  fields <- c("status", "es", "LCL", "UCL", "LCL90", "UCL90", "k", "warnings")
  expect_equal(res$own[fields], res$theirs[fields], tolerance = 1e-12)
})

test_that("the background worker fits the selection model with the same code as the app", {
  skip_on_cran(); skip_if_not_installed("weightr", "2.0.2")
  d <- hv_prepared()
  models <- hv_row()
  path <- tempfile("metaui-bg-hv-"); on.exit(unlink(path, recursive = TRUE), add = TRUE)
  suppressMessages(generate_shiny(d, "BgHV", models = models, options = list(opening_results = FALSE),
    save_to_folder = path, launch_app = FALSE))
  expect_true(any(grepl("^metaUI_weightfunct_fit <- function", readLines(file.path(path, "analysis.R")))))
  proc <- metaUI:::metaUI_bg_spawn(d, models, prediction_level = 95, order_idx = 1L, app_dir = path)
  on.exit(metaUI:::metaUI_bg_stop(proc, remove_dir = TRUE), add = TRUE)
  parts <- list(NULL); deadline <- proc.time()[["elapsed"]] + 60
  repeat {
    h <- metaUI:::metaUI_bg_harvest(proc, 1L, parts); parts <- h$parts
    if (!is.null(h$error) || isTRUE(h$done) || proc.time()[["elapsed"]] >= deadline) break
    Sys.sleep(.05)
  }
  expect_null(h$error)
  expect_true(isTRUE(h$done))
  direct <- fit(d, models)$table
  expect_identical(direct$status, "ok")
  fields <- c("status", "es", "LCL", "UCL", "LCL90", "UCL90", "k", "fit_se", "warnings", "reason")
  expect_identical(parts[[1]]$row[fields], direct[fields])
})

test_that("a slim default app refits Summary without loading weightr or ggplot2, and does not list them", {
  skip_on_cran(); skip_without_app_packages()
  d <- hv_prepared()
  app <- build_fixture_app(d, "No weightr", options = list(opening_results = FALSE, fit_cache_entries = 0L))
  deps <- utils::read.csv(file.path(app, "dependencies.csv"), stringsAsFactors = FALSE)$package
  expect_false(any(c("weightr", "scales") %in% deps))
  if (requireNamespace("renv", quietly = TRUE))
    expect_false("weightr" %in% unique(renv::dependencies(app, quiet = TRUE, progress = FALSE)$Package))
  expect_false(any(grepl("weightr", readLines(file.path(app, "global.R")), fixed = TRUE)))
  inputs <- tempfile(fileext = ".rds"); on.exit(unlink(inputs), add = TRUE)
  saveRDS(default_inputs(local_app(app)), inputs)
  res <- run_clean(c(
    sprintf("setwd(%s)", deparse(app)),
    "env <- new.env(parent = globalenv()); suppressMessages(sys.source('global.R', env))",
    "out <- list(global = loadedNamespaces())",
    sprintf("inputs <- readRDS(%s)", deparse(inputs)),
    "shiny::testServer(env$server, {",
    "  do.call(session$setInputs, inputs); session$setInputs(go = 1)",
    "  out$table <<- estimatesfiltered()",
    "  session$setInputs(metaUI__filter_Group = 'a', go = 2)",
    "  out$refit <<- estimatesfiltered()",
    "  out$session <<- loadedNamespaces()",
    "})",
    "out"))
  for (table in list(res$table, res$refit)) {
    row <- table[table$Model == "Hedges-Vevea Selection Model", ]
    expect_identical(row$status, "ok")
    expect_true(all(is.finite(c(row$es, row$LCL, row$UCL))))
  }
  expect_false(identical(res$table$es, res$refit$es))
  expect_false(any(c("weightr", "ggplot2", "scales") %in% res$global))
  expect_false(any(c("weightr", "ggplot2", "scales") %in% res$session))
})

test_that("exported R code runs the app's selection model and Egger helper without metaUI or weightr", {
  skip_on_cran(); skip_without_app_packages()
  root <- tempfile(); dir.create(root); on.exit(unlink(root, recursive = TRUE))
  d <- hv_prepared()
  models <- metaui_default_models()
  models <- models[models$name %in% c("Random-Effects Multilevel Model", "Trim-and-fill", "Hedges-Vevea Selection Model"), ]
  app_dir <- file.path(root, "app")
  suppressMessages(generate_shiny(d, "Export: selection model", models = models, options = list(opening_results = FALSE),
    save_to_folder = app_dir, launch_app = FALSE))
  env <- local_app(app_dir); run <- file.path(root, "run"); dir.create(run)
  shiny::testServer(env$server, {
    session$setInputs(outliers_z_scores = c(-3, 3), go = 1)
    app <- estimatesfiltered()
    expect_true(all(app$status == "ok"))
    script <- copy_download(output$executeCodeDownload, run, "selection.R")
    workbook <- copy_download(output$executeDownload, run, "analysis-metaUIdata.xlsx")
    code <- paste(readLines(script), collapse = "\n")
    expect_match(code, "\nmetaUI_weightfunct_fit <- function", fixed = TRUE)
    expect_match(code, "\nmetaUI_egger <- function", fixed = TRUE)
    expect_match(code, "weightr 2.0.2", fixed = TRUE)
    expect_match(code, "metafor 5.2.1", fixed = TRUE)
    expect_false(grepl("\n  weightr = \"", code, fixed = TRUE))
    expect_false("weightr" %in% metaUI:::metaUI_code_packages(code))
    result <- run_exports(list(list(dir = run, script = script, workbook = workbook)))[[1]]
    expect_reproduces(result, app)
    expect_false(any(grepl("weightr", result$log, fixed = TRUE)))
  })
})

# Egger's regression test ---------------------------------------------------------------------------

egger_metafor <- function(y, se) {
  r <- metafor::regtest(y, sei = se, model = "lm", ret.fit = TRUE)
  s <- summary(r$fit)
  list(estimate = c(bias = unname(stats::coef(r$fit)[2]), se.bias = s$coefficients[2, 2]), tau = s$sigma,
    statistic = unname(r$zval), p.value = unname(r$pval))
}

test_that("Egger's test reproduces metafor::regtest(model = 'lm') bit for bit", {
  egger <- metaUI:::metaUI_egger
  y <- c(-.7, -.3, -.2, .1, .4, .6, 1.2); se <- c(.1, .15, .2, .25, .3, .35, .4)
  expect_identical(egger(y, se), egger_metafor(y, se))
  set.seed(7)
  for (i in 1:50) {
    k <- sample(3:40, 1); s <- sqrt(runif(k, .001, .5)) * 10^runif(1, -2, 2); yy <- rnorm(k, 0, s) + s * runif(1, -1, 3)
    expect_identical(egger(yy, s), egger_metafor(yy, s), info = paste("dataset", i))
  }
  # Slope, its SE, the residual dispersion (tau), t and p, by hand.
  fit <- lm(y ~ se, weights = 1 / se^2); coefs <- summary(fit)$coefficients
  expect_equal(unlist(egger(y, se)), c(estimate.bias = coefs[2, 1], estimate.se.bias = coefs[2, 2], tau = summary(fit)$sigma,
    statistic = coefs[2, 3], p.value = coefs[2, 4]), tolerance = 1e-12)
  # Missing values are dropped, with metaUI's warning; the result is that of the complete cases.
  expect_warning(missing <- egger(c(y, NA, .3), c(se, .2, NA)), "2 observation\\(s\\) dropped")
  expect_identical(missing, egger_metafor(y, se))
  # Fewer than three studies: not estimated.
  expect_identical(egger(y[1:2], se[1:2]), list(k = 2L, k.min = 3))
  expect_identical(suppressWarnings(egger(c(y[1:2], NA), c(se[1:2], .2))), list(k = 2L, k.min = 3))
  # Equal and nearly equal precision.
  expect_error(egger(y, rep(.2, 7)), "same precision")
  nearly <- .2 + (1:7) * 1e-9
  expect_error(egger(y, nearly), "no longer of full rank")
  expect_error(metafor::regtest(y, sei = nearly, model = "lm"), "no longer of full rank")
  # Standard errors must be positive and finite (regtest would square a negative one).
  for (bad in list(c(0, se[-1]), c(-.1, se[-1]), c(Inf, se[-1])))
    expect_error(egger(y, bad), "positive, finite standard errors")
  expect_error(egger(c(Inf, y[-1]), se), "finite effects")
})

test_that("trim-and-fill picks the sparse side from the sign of the Egger slope", {
  y <- c(-.7, -.3, -.2, .1, .4, .6, 1.2); se <- c(.1, .15, .2, .25, .3, .35, .4)
  for (sign in c(1, -1)) {
    tf <- metaUI:::metaUI_trimfill(data.frame(metaUI__effect_size = sign * y, metaUI__se = se))
    expect_identical(tf$left, unname(egger_metafor(sign * y, se)$estimate[1] > 0))
  }
})

# Univariate ML/REML solver -------------------------------------------------------------------------

rma_fast <- function(...) metaUI:::metaUI_rma_uni_fast(...)
rma_ref <- function(y, v, X = NULL, method = "REML", test = "z") {
  args <- list(yi = y, vi = v, method = method, test = test, control = list(threshold = 1e-12, maxiter = 2000))
  if (!is.null(X)) args$mods <- X
  do.call(metafor::rma.uni, args)
}
uni_data <- function(seed, k = 25, p = 0, tau2 = .05) {
  set.seed(seed); v <- runif(k, .01, .2)
  X <- if (p) matrix(rnorm(k * p), k, p, dimnames = list(NULL, paste0("x", seq_len(p)))) else NULL
  y <- rnorm(k, .3 + if (p) c(X %*% rep(.2, p)) else 0, sqrt(v + tau2))
  list(y = y, v = v, X = X)
}
expect_matches_metafor <- function(b, a, tolerance = 1e-8, info = NULL) {
  expect_equal(b$tau2, a$tau2, tolerance = tolerance, info = info)
  expect_equal(c(b$b), c(a$b), tolerance = tolerance, info = info)
  expect_equal(rownames(b$b), rownames(a$b), info = info)
  expect_equal(b$se, a$se, tolerance = tolerance, info = info)
  expect_equal(unname(b$vb), unname(a$vb), tolerance = tolerance, info = info)
  expect_equal(c(b$zval, b$pval, b$ci.lb, b$ci.ub), c(a$zval, a$pval, a$ci.lb, a$ci.ub), tolerance = tolerance, info = info)
  for (part in c("QE", "QEp", "I2", "H2", "se.tau2", "s2w"))
    expect_equal(b[[part]], a[[part]], tolerance = tolerance, info = paste(info, part))
  expect_equal(b$ddf, if (a$test == "z") NA_integer_ else a$ddf, info = info)
  expect_equal(unname(b$ll), unname(c(a$fit.stats["ll", "ML"], a$fit.stats["ll", "REML"])), tolerance = tolerance, info = info)
  expect_equal(as.numeric(logLik(b)), as.numeric(logLik(a)), tolerance = tolerance, info = info)
  expect_equal(attributes(logLik(b))[c("df", "nobs")], attributes(logLik(a))[c("df", "nobs")], info = info)
  expect_equal(fitted(b), unname(fitted(a)), tolerance = tolerance, info = info)
  expect_equal(residuals(b), unname(c(residuals(a))), tolerance = tolerance, info = info)
  expect_equal(coef(b), coef(a), tolerance = tolerance, info = info)
  expect_equal(vcov(b), vcov(a), tolerance = tolerance, info = info)
}

test_that("ML and REML fits match metafor::rma.uni with z, t and unmodified Hartung-Knapp tests", {
  for (seed in 1:4) for (p in 0:2) for (method in c("REML", "ML")) for (test in c("z", "t", "knha")) {
    d <- uni_data(seed, p = p, tau2 = c(0, .02, .1, .4)[seed])
    a <- rma_ref(d$y, d$v, d$X, method, test)
    b <- rma_fast(d$y, d$v, d$X, method = method, test = test)
    expect_matches_metafor(b, a, info = paste(seed, p, method, test))
    pa <- predict(a); pb <- predict(b)
    for (part in c("pred", "se", "ci.lb", "ci.ub", "pi.lb", "pi.ub"))
      expect_equal(pb[[part]], as.vector(pa[[part]]), tolerance = 1e-8, info = paste(seed, p, method, test, part))
  }
})

test_that("Hartung-Knapp is not floored at 1, and tau2 at its boundary matches metafor", {
  # Homogeneous effects: RSS / (k - p) < 1, which an ad hoc correction would raise to 1.
  y <- c(.30, .31, .29, .30, .32, .28); v <- c(.04, .05, .03, .06, .04, .05)
  b <- rma_fast(y, v, test = "knha"); a <- rma_ref(y, v, test = "knha")
  expect_identical(b$tau2, 0)
  expect_lt(b$s2w, 1)
  expect_equal(b$s2w, sum((y - sum(y / v) / sum(1 / v))^2 / v) / (length(y) - 1), tolerance = 1e-12)
  expect_matches_metafor(b, a)
})

test_that("one study keeps its own estimate and normal interval, with heterogeneity and prediction unavailable", {
  for (method in c("REML", "ML")) for (test in c("z", "knha")) {
    b <- rma_fast(.3, .04, method = method, test = test)
    expect_identical(c(b$b), .3)
    expect_identical(b$se, .2)
    expect_equal(c(b$ci.lb, b$ci.ub), .3 + c(-1, 1) * qnorm(.975) * .2, tolerance = 1e-15)
    expect_identical(b$test, "z")
    expect_true(all(is.na(c(b$tau2, b$se.tau2, b$I2, b$H2, b$QE, b$QEp))))
    pr <- predict(b)
    expect_identical(c(pr$pred, pr$ci.lb, pr$ci.ub), c(.3, b$ci.lb, b$ci.ub))
    expect_identical(c(pr$pi.lb, pr$pi.ub), c(NA_real_, NA_real_))
  }
  a <- metafor::rma.uni(.3, .04, method = "REML")
  b <- rma_fast(.3, .04)
  expect_equal(c(c(b$b), b$se, b$ci.lb, b$ci.ub), c(c(a$b), a$se, a$ci.lb, a$ci.ub), tolerance = 1e-12)
  expect_equal(unname(b$ll), unname(c(a$fit.stats["ll", "ML"], a$fit.stats["ll", "REML"])), tolerance = 1e-12)
  # One study left after dropping a missing row; a moderator is then redundant.
  expect_warning(expect_warning(b <- rma_fast(c(.3, NA), c(.04, .02), X = c(1, 2)), "NAs omitted"), "Redundant predictors")
  expect_identical(c(c(b$b), b$se, b$tau2), c(.3, .2, NA_real_))
  # The residual-df guard applies after the one-study case.
  expect_error(rma_fast(c(.3, .5), c(.04, .02), X = c(1, 2)), "larger than the number of observations")
})

test_that("redundant moderators are dropped with metafor's warning; too few studies are refused", {
  d <- uni_data(11, k = 15, p = 2)
  X <- cbind(d$X, twice = 2 * d$X[, 1], const = 5)
  expect_warning(b <- rma_fast(d$y, d$v, X), "Redundant predictors dropped from the model.")
  a <- suppressWarnings(rma_ref(d$y, d$v, X))
  expect_identical(rownames(b$b), c("intrcpt", "x1", "x2"))
  expect_matches_metafor(b, a)
  expect_error(rma_fast(d$y[1:3], d$v[1:3], d$X[1:3, ]), "larger than the number of observations")
  expect_error(rma_fast(d$y, d$v, factor(rep(c("a", "b"), length.out = 15))), "X must be numeric")
  expect_error(rma_fast(d$y, c(d$v[-1], 0)), "positive, finite sampling variances")
})

test_that("control options are honoured and unsupported ones are refused", {
  d <- uni_data(12, k = 20)
  expect_error(rma_fast(d$y, d$v, control = list(tau2.init = .1)), "Unsupported control option\\(s\\): tau2.init")
  expect_error(rma_fast(d$y, d$v, control = list(thresh = 1e-8)), "Unsupported control option\\(s\\): thresh")
  expect_error(rma_fast(d$y, d$v, control = list(.1)), "must be named")
  free <- rma_fast(d$y, d$v)
  floor <- rma_fast(d$y, d$v, control = list(tau2.min = 2 * free$tau2))
  expect_identical(floor$tau2, 2 * free$tau2)
  expect_equal(floor$tau2, metafor::rma.uni(d$y, d$v, control = list(tau2.min = 2 * free$tau2, threshold = 1e-12, maxiter = 2000))$tau2, tolerance = 1e-8)
  cap <- rma_fast(d$y, d$v, control = list(tau2.max = free$tau2 / 2))
  expect_identical(cap$tau2, free$tau2 / 2)
  expect_warning(neg <- rma_fast(d$y, d$v, control = list(tau2.min = -1)), "constrained to -min\\(vi\\)")
  expect_gte(neg$tau2, -min(d$v))
  neg_cap <- rma_fast(d$y, d$v, control = list(tau2.min = -min(d$v) / 2, tau2.max = -min(d$v) / 4))
  expect_lte(neg_cap$tau2, -min(d$v) / 4 + 1e-12)
  expect_error(rma_fast(d$y, d$v, control = list(maxiter = Inf)), "integer maxiter")
  expect_error(rma_fast(d$y, d$v, control = list(maxiter = 1.9)), "integer maxiter")
  expect_equal(rma_fast(d$y, d$v, control = list(stepadj = .5, maxiter = 1000))$tau2, free$tau2, tolerance = 1e-8)
  expect_error(rma_fast(d$y, d$v, control = list(maxiter = 1, threshold = 1e-300, stepadj = 1e-3)), "did not converge")
  coarse <- rma_fast(d$y, d$v, control = list(threshold = 1))
  expect_equal(coarse$tau2, free$tau2, tolerance = 1e-6)
})

test_that("results do not depend on the units or location of the effects and moderators", {
  d <- uni_data(13, k = 20, p = 1, tau2 = .1)
  base <- rma_fast(d$y, d$v, d$X)
  for (a in c(2^-17, 2^20)) {
    r <- rma_fast(a * d$y, a^2 * d$v, d$X)
    expect_identical(r$tau2, a^2 * base$tau2)
    expect_identical(c(r$b), a * c(base$b))
    expect_identical(r$se, a * base$se)
    expect_identical(c(r$I2, r$H2, r$QE), c(base$I2, base$H2, base$QE))
  }
  for (a in c(1e-5, 3e-3, 7.3, 1e6)) {
    r <- rma_fast(a * d$y, a^2 * d$v, d$X)
    expect_equal(r$tau2 / a^2, base$tau2, tolerance = 1e-10, info = a)
    expect_equal(c(r$b, r$se, r$ci.lb, r$ci.ub) / a, c(base$b, base$se, base$ci.lb, base$ci.ub), tolerance = 1e-10, info = a)
    expect_equal(c(r$I2, r$H2, r$QE, r$zval), c(base$I2, base$H2, base$QE, base$zval), tolerance = 1e-10, info = a)
    expect_equal(r$ll[["REML"]] + (20 - 2) * log(a), base$ll[["REML"]], tolerance = 1e-10, info = a)
    expect_equal(r$ll[["ML"]] + 20 * log(a), base$ll[["ML"]], tolerance = 1e-10, info = a)
  }
  shifted <- rma_fast(d$y + 1e6, d$v, d$X)
  expect_equal(shifted$tau2, base$tau2, tolerance = 1e-8)
  expect_equal(c(shifted$b) - c(1e6, 0), c(base$b), tolerance = 1e-8)
  expect_equal(shifted$se, base$se, tolerance = 1e-8)
  moved <- rma_fast(d$y, d$v, d$X * 1e3 + 1e6)
  expect_equal(moved$tau2, base$tau2, tolerance = 1e-8)
  expect_equal(c(moved$b)[2] * 1e3, c(base$b)[2], tolerance = 1e-8)
  # Rescaling a moderator changes log|X'X| and log|X'WX| alike, so the REML constant keeps the likelihood.
  expect_equal(moved$ll, base$ll, tolerance = 1e-8)
})

test_that("a multimodal likelihood gives its global maximum (four-study fixture)", {
  y <- c(-.002, 0, .002, 1); v <- c(1e-6, 1e-6, 1e-6, .05)
  for (method in c("REML", "ML")) {
    # The profile (restricted) log-likelihood, evaluated independently of the solver.
    profile <- function(t) {
      w <- 1 / (v + t); mu <- sum(w * y) / sum(w)
      -1/2 * sum(log(v + t)) - 1/2 * sum(w * (y - mu)^2) - if (method == "REML") 1/2 * log(sum(w)) else 0
    }
    grid <- c(0, 10^seq(-9, 1, length.out = 20001)); ll <- vapply(grid, profile, numeric(1))
    n <- length(ll); peaks <- which(ll >= c(-Inf, ll[-n]) & ll >= c(ll[-1], -Inf))
    expect_gte(length(peaks), 2L)
    best <- stats::optimize(profile, grid[peaks[which.max(ll[peaks])] + c(-1, 1)], maximum = TRUE, tol = 1e-14)
    b <- rma_fast(y, v, method = method)
    expect_equal(b$tau2, best$maximum, tolerance = 1e-6, info = method)
    expect_gte(profile(b$tau2), max(ll) - 1e-12)
    expect_lt(b$tau2, 1e-5)
    # metafor's REML constant adds 1/2 log|X'X| = 1/2 log(4).
    expect_equal(as.numeric(logLik(b)), profile(b$tau2) - 1/2 * (4 - (method == "REML")) * log(2 * pi) + (method == "REML") * 1/2 * log(4), tolerance = 1e-12)
    # metafor's Fisher scoring stops at the other maximum and then falls back to tau2 = 0.
    expect_warning(metafor::rma.uni(y, v, method = method), "local maximum")
  }
})

test_that("predict() follows metafor's level convention and supports new moderator values and transformations", {
  d <- uni_data(14, k = 20, p = 1)
  b <- rma_fast(d$y, d$v, d$X, test = "t"); a <- rma_ref(d$y, d$v, d$X, test = "t")
  width <- function(level) { pr <- predict(b, newmods = 0, level = level); pr$ci.ub - pr$ci.lb }
  expect_equal(width(95), width(.95))
  expect_equal(width(95), width(.05))
  expect_equal(width(95), 2 * qt(.975, 18) * predict(b, newmods = 0)$se)
  expect_equal(width(1), 2 * qt(.505, 18) * predict(b, newmods = 0)$se)
  expect_equal(predict(b, level = 1)$level, .01)
  for (level in c(95, .95, .05, 1, 80)) {
    pb <- predict(b, newmods = c(-1, 0, 2), level = level); pa <- predict(a, newmods = c(-1, 0, 2), level = level)
    for (part in c("pred", "se", "ci.lb", "ci.ub", "pi.lb", "pi.ub"))
      expect_equal(pb[[part]], as.vector(pa[[part]]), tolerance = 1e-8, info = paste(level, part))
  }
  two <- uni_data(15, k = 25, p = 2); b2 <- rma_fast(two$y, two$v, two$X); a2 <- rma_ref(two$y, two$v, two$X)
  new <- rbind(c(0, 1), c(1, -1))
  pb <- predict(b2, newmods = new); pa <- predict(a2, newmods = new)
  for (part in c("pred", "ci.lb", "ci.ub", "pi.lb", "pi.ub")) expect_equal(pb[[part]], as.vector(pa[[part]]), tolerance = 1e-8)
  expect_equal(predict(b2, newmods = c(0, 1))$pred, pb$pred[1])
  expect_equal(predict(b2, newmods = cbind(1, new))$pred, pb$pred)
  expect_error(predict(b2, newmods = 1), "columns")
  expect_error(predict(rma_fast(d$y, d$v), newmods = 1), "without moderators")
  tr <- predict(b2, newmods = new, transf = exp); ta <- predict(a2, newmods = new, transf = exp)
  for (part in c("pred", "ci.lb", "ci.ub", "pi.lb", "pi.ub")) expect_equal(tr[[part]], as.vector(ta[[part]]), tolerance = 1e-8)
  expect_true(all(is.na(tr$se)))
})

test_that("the solver's S3 methods work in the package, in generated apps and in exported code", {
  d <- uni_data(16, k = 12)
  fit_pkg <- rma_fast(d$y, d$v)
  expect_s3_class(fit_pkg, "metaUI_rma_uni")
  expect_false(inherits(fit_pkg, "rma"))
  expect_identical(stats::coef(fit_pkg), c(intrcpt = c(fit_pkg$b)))
  expect_identical(stats::predict(fit_pkg)$pred, c(fit_pkg$b))
  # The app's copy of analysis.R, sourced as generated apps source it, dispatches to its own methods.
  env <- new.env(parent = globalenv())
  sys.source(system.file("template_code", "analysis.R", package = "metaUI"), envir = env, keep.source = FALSE)
  local_fit <- env$metaUI_rma_uni_fast(d$y, d$v)
  expect_identical(evalq(predict(local_fit, level = 90), list2env(list(local_fit = local_fit), parent = env)), predict(fit_pkg, level = 90))
  # Exported code copies the methods of the classes its functions create.
  defs <- metaUI:::metaUI_code_definitions(system.file("template_code", "analysis.R", package = "metaUI"))
  copied <- names(metaUI:::metaUI_code_closure("metaUI_rma_uni_fast", defs))
  expect_true(all(c(paste0(c("predict", "coef", "vcov", "fitted", "residuals", "logLik"), ".metaUI_rma_uni"), "metaUI_level_alpha") %in% copied))
  expect_false(any(grepl("metaUI_rma_uni", names(metaUI:::metaUI_code_closure("metaUI_weightfunct_fit", defs)))))
})

test_that("on large data the solver is fast and agrees with metafor", {
  skip_on_cran()
  set.seed(17); k <- 1500; v <- runif(k, .005, .2); y <- rnorm(k, .2, sqrt(v + .03))
  elapsed <- system.time(b <- rma_fast(y, v, test = "knha"))[["elapsed"]]
  expect_lt(elapsed, 2)
  expect_matches_metafor(b, rma_ref(y, v, test = "knha"), tolerance = 1e-7)
})

test_that("univariate solver handles extreme variance ratios, named newmods, strict inputs, and weightr cache fingerprinting", {
  skip_on_cran()
  # REML information cancellation with one ultra-precise study (both intercept-only and with a moderator).
  y1 <- rep(0, 10); v1 <- c(1e-9, rep(1, 9))
  f1 <- rma_fast(y1, v1, method = "REML")
  r1 <- suppressWarnings(rma_ref(y1, v1, method = "REML"))
  expect_equal(f1$se.tau2, r1$se.tau2, tolerance = 1e-6)
  f1m <- rma_fast(rep(0, 9), c(1e-18, rep(1, 8)), cbind(x = c(0, -4:-1, 1:4)), method = "REML")
  expect_equal(f1m$vt, 7 / 15, tolerance = 1e-10)
  expect_equal(f1m$se.tau2, sqrt(2 / 87), tolerance = 1e-10)
  # Full-rank moderator with extreme precision ratio keeps exact QE, QEp, vt, and se.tau2 at tau2 = 0.
  f1q <- rma_fast(c(0, 10, rep(0, 7)), c(1e-18, rep(1, 8)), cbind(x = c(1, -4:-1, 1:4)), method = "REML")
  expect_equal(f1q$QE, 1075 / 17, tolerance = 1e-8)
  expect_equal(f1q$QEp, stats::pchisq(1075 / 17, df = 7, lower.tail = FALSE), tolerance = 1e-10)
  expect_true(length(f1q$vt) == 1L && is.finite(f1q$vt) && length(f1q$I2) == 1L && is.finite(f1q$I2))
  # Reduced-space REML trace is invariant to moderator column order and exact for both exact and near-indicator moderators.
  y_ord <- rep(0, 9); v_ord <- c(.0001, .1, .2, .45, .6, .8, 1, 2, 4)
  x_ord <- c(0, -4:-1, 1:4)
  for (eps in c(0, 1e-9)) {
    dum <- c(1, eps, rep(0, 7))
    ro1 <- suppressWarnings(rma_ref(y_ord, v_ord, cbind(dummy = dum, x = x_ord), method = "REML"))
    for (X_ord in list(cbind(dummy = dum, x = x_ord), cbind(x = x_ord, dummy = dum), cbind(comp = 1 - dum, x = x_ord))) {
      fo <- rma_fast(y_ord, v_ord, X_ord, method = "REML")
      expect_equal(c(fo$vt, fo$se.tau2), c(ro1$vt, ro1$se.tau2), tolerance = 1e-8, info = paste(eps, paste(colnames(X_ord), collapse = ",")))
    }
  }
  # Tiny sampling variances with normal effects converge even at strict control$threshold = 1e-12.
  f_tiny <- rma_fast(c(0.1, 0.4, 0.2, 0.3), rep(5e-14, 4L), method = "REML", control = list(threshold = 1e-12, maxiter = 1000))
  expect_equal(f_tiny$tau2, stats::var(c(0.1, 0.4, 0.2, 0.3)) - 5e-14, tolerance = 1e-10)
  # Factor inputs are rejected rather than coerced to level indices.
  expect_error(rma_fast(factor(c("0.1", "0.2", "0.3")), rep(.04, 3)), "numeric")
  expect_error(rma_fast(c(0.1, 0.2, 0.3), factor(c("0.04", "0.04", "0.04"))), "numeric")
  # Grid and REML trace stay O(k) without quadratic allocation even with 2,000 high-precision studies among 5,000.
  set.seed(42); v_big <- c(stats::runif(2000, 1e-6, 2e-6), stats::runif(3000, 1, 2)); y_big <- stats::rnorm(5000, 0.2, sqrt(v_big))
  expect_lt(system.time(f_big <- rma_fast(y_big, v_big, method = "REML"))[["user.self"]], 5)
  expect_true(is.finite(f_big$se.tau2) && is.finite(f_big$vt))
  # ML multi-scale search finds the higher small-tau^2 peak despite a 1e16 variance outlier.
  y2 <- c(-.002, 0, .002, 1.35, 0); v2 <- c(1e-6, 1e-6, 1e-6, .05, 1e16)
  f2 <- rma_fast(y2, v2, method = "ML")
  expect_lt(f2$tau2, 1e-4)
  expect_equal(f2$tau2, 1.668927e-6, tolerance = 1e-5)
  # predict() aligns named newmods columns, supports metafor-style targs and transf = FALSE, and rejects unknown/duplicate names.
  a <- c(0, 1, 0, 1, 2, 0, 1, 2); b <- c(0, 0, 1, 1, 0, 2, 2, 1); v3 <- rep(.01, 8)
  f3 <- rma_fast(1 + 1 * a - 4 * b, v3, cbind(a = a, b = b), method = "REML")
  expect_equal(stats::predict(f3, newmods = cbind(b = 2, a = 1))$pred, -6, tolerance = 1e-8)
  expect_equal(stats::predict(f3, newmods = cbind(b = 2, a = 1), transf = FALSE)$pred, -6, tolerance = 1e-8)
  expect_equal(stats::predict(f3, newmods = cbind(b = 2, a = 1), transf = function(x, add = 0) x + add, targs = 4)$pred, -2, tolerance = 1e-8)
  p_ztor <- stats::predict(f1, transf = metafor::transf.ztor.int, targs = list(tau2 = .2))
  r_ztor <- stats::predict(r1, transf = metafor::transf.ztor.int, targs = list(tau2 = .2))
  expect_equal(c(p_ztor$pred, p_ztor$ci.lb, p_ztor$ci.ub), c(r_ztor$pred, r_ztor$ci.lb, r_ztor$ci.ub), tolerance = 1e-8)
  expect_null(p_ztor$pi.lb); expect_null(p_ztor$pi.ub)
  p_ztor0 <- stats::predict(f1, transf = metafor::transf.ztor.int)
  r_ztor0 <- stats::predict(r1, transf = metafor::transf.ztor.int)
  expect_equal(p_ztor0$pred, r_ztor0$pred, tolerance = 1e-8)
  expect_null(p_ztor0$pi.lb); expect_null(p_ztor0$pi.ub)
  expect_error(stats::predict(f3, newmods = cbind(c = 2, a = 1)), "uniquely match")
  expect_error(stats::predict(f3, newmods = cbind(a = 2, a = 1)), "uniquely match")
  # Strict input checks for selection model and Egger helper.
  expect_error(metaUI:::metaUI_weightfunct_fit(factor(c("-.2", ".05", ".3")), rep(.04, 3), fe = TRUE), "numeric")
  expect_error(metaUI:::metaUI_egger(c(.1, .2, .3), c(.1, .2)), "same length")
  expect_error(metaUI:::metaUI_egger(c(.1, .2), c(-.1, .2)), "positive, finite")
  # Methods text omits metaUI_weightfunct_fit failure-gate claim when app uses legacy weightr::weightfunct().
  expect_false(grepl("bound is not shown", metaUI:::metaUI_default_model_help(present = "P-uniform star", builtin_weightfunct = FALSE)))
  expect_true(grepl("metaUI_weightfunct_fit", metaUI:::metaUI_default_model_help(present = "P-uniform star", builtin_weightfunct = TRUE)))
  # Opening cache fingerprint reads declared weightr dependency even for dynamic getExportedValue() calls.
  skip_without_app_packages(); skip_if_not_installed("weightr")
  d <- hv_prepared()
  dyn_mod <- rbind(
    metaui_model("Dynamic HV",
      fit = getExportedValue("weightr", "weightfunct")(df$metaUI__effect_size, df$metaUI__variance, steps = c(0.025, 1)),
      es = mod$adj_est[2], LCL = mod$ci.lb_adj[2], UCL = mod$ci.ub_adj[2], k = nrow(df), aggregated = TRUE),
    metaui_default_models()[1, ])
  app <- build_fixture_app(d, "DynWeightr", models = dyn_mod, options = list(opening_results = FALSE))
  expect_true(any(grepl("^weightr ", metaUI:::metaUI_opening_files(app))))
})
