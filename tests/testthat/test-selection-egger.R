# metaUI's own Hedges-Vevea selection model and Egger's test, checked against the packages they
# replace: weightr 2.0.2 and metafor::regtest(model = "lm") (metafor 5.2.1).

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
    for (out in c("output_adj", "output_unadj")) for (part in c("par", "value", "counts", "convergence", "hessian"))
      expect_identical(unname(b[[out]][[part]]), unname(a[[out]][[part]]), info = paste(info, out, part))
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
  expect_error(hv(factor(c("-.2", ".05", ".3")), rep(.04, 3), fe = TRUE), "numeric")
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
  inputs <- default_inputs(env); inputs$sesoi <- NA_real_
  shiny::testServer(env$server, {
    do.call(session$setInputs, c(inputs, list(go = 1)))
    app <- estimatesfiltered()
    expect_identical(NROW(app), 3L)
    expect_true(all(app$status == "ok"))
    expect_true(file.exists(file.path(app_dir, "LICENSE")))
    script <- copy_download(output$executeCodeDownload, run, "selection.R")
    qmd <- copy_download(output$executeQuartoDownload, run, "selection.qmd")
    workbook <- copy_download(output$executeDownload, run, "analysis-metaUIdata.xlsx")
    code <- paste(readLines(script), collapse = "\n")
    qmd_txt <- paste(readLines(qmd), collapse = "\n")
    expect_match(code, "\nmetaUI_weightfunct_fit <- function", fixed = TRUE)
    expect_match(code, "\nmetaUI_egger <- function", fixed = TRUE)
    expect_match(code, "weightr 2.0.2", fixed = TRUE)
    expect_match(code, "metafor 5.2.1", fixed = TRUE)
    expect_match(paste(sub("^# ?", "", readLines(script)), collapse = " "), "not needed for this fit", fixed = TRUE)
    expect_match(qmd_txt, "not needed for this fit", fixed = TRUE)
    expect_match(code, "GNU GENERAL PUBLIC LICENSE", fixed = TRUE)
    expect_match(qmd_txt, "GNU GENERAL PUBLIC LICENSE", fixed = TRUE)
    expect_false(grepl("\n  weightr = \"", code, fixed = TRUE))
    expect_false("weightr" %in% metaUI:::metaUI_code_packages(code))
    result <- run_exports(list(list(dir = run, script = script, workbook = workbook)))[[1]]
    expect_reproduces(result, app)
    expect_false(any(grepl("weightr", result$log, fixed = TRUE)))
    # A non-GPL LICENSE in app_dir is not mislabelled as GPL-3; export falls back to R's GPL-3 copy.
    writeLines("MIT License", file.path(app_dir, "LICENSE"))
    fallback_code <- paste(readLines(copy_download(output$executeCodeDownload, run, "selection_fb.R")), collapse = "\n")
    expect_match(fallback_code, "GNU GENERAL PUBLIC LICENSE", fixed = TRUE)
    expect_false(grepl("MIT License", fallback_code, fixed = TRUE))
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
  expect_error(egger(c(.1, .2, .3), c(.1, .2)), "same length")
  expect_error(egger(c(.1, .2), c(-.1, .2)), "positive, finite")
})

test_that("trim-and-fill picks the sparse side from the sign of the Egger slope", {
  y <- c(-.7, -.3, -.2, .1, .4, .6, 1.2); se <- c(.1, .15, .2, .25, .3, .35, .4)
  for (sign in c(1, -1)) {
    tf <- metaUI:::metaUI_trimfill(data.frame(metaUI__effect_size = sign * y, metaUI__se = se))
    expect_identical(tf$left, unname(egger_metafor(sign * y, se)$estimate[1] > 0))
  }
})

test_that("Methods text scopes the failure gates to metaUI_weightfunct_fit(), and the opening cache fingerprints weightr", {
  skip_on_cran()
  # No failure-gate claim when the app's selection model is the authors' weightr::weightfunct() row.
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
