# metaUI's own correlated and hierarchical effects (CHE) model, its CR2 cluster-robust inference and the
# leave-one-out blocks agree with metafor::rma.mv() and clubSandwich, and apps with only metaUI's models
# run without metafor, Matrix or clubSandwich.

ns <- asNamespace("metaUI")
che <- function(d, X = NULL, rho = .6, ...) ns$metaUI_che_reml(d$y, d$v, d$s, d$e, X, rho = rho, ...)
# metafor's fit of the same model; sigma2 fixes the variance components.
che_ref <- function(d, X = NULL, rho = .6, sigma2 = NULL, ...) {
  V <- metafor::vcalc(v, cluster = s, obs = e, rho = rho, data = d)
  mods <- if (!is.null(X) && ncol(X) > 1L) X[, -1L, drop = FALSE]
  args <- list(d$y, V, random = ~ 1 | s/e, data = d, method = "REML", test = "t", dfs = "contain", ...)
  if (!is.null(mods)) args$mods <- mods
  if (!is.null(sigma2)) args$sigma2 <- sigma2
  suppressWarnings(do.call(metafor::rma.mv, args))
}
balanced <- function(scale = 1) data.frame(s = rep(1:8, each = 3), e = rep(1:3, 8),
  y = scale * (.2 * rep(1:8, each = 3) + rep(c(-.3, 0, .3), 8)), v = scale^2 * .05)
# Five studies of 4, 3, 3, 2 and 1 effects, as in the case where an earlier prototype stopped on the wrong
# boundary face (seed 60 of this generator).
five_studies <- function(seed = 60) {
  set.seed(seed); n <- c(4, 3, 3, 2, 1); s <- rep(1:5, n); k <- 13
  v <- stats::runif(k, .005, .05); u <- stats::rnorm(5, 0, .25); w <- stats::rnorm(k, 0, .25)
  y <- ifelse(stats::runif(1) < .5, 1, 0) * u[s] + ifelse(stats::runif(1) < .5, 1, 0) * w + stats::rnorm(k, 0, sqrt(v))
  data.frame(s = s, e = sequence(n), y = y, v = v)
}
expect_matches_ref <- function(fit, ref, tol = 1e-6) {
  expect_gte(as.numeric(fit$ll), as.numeric(stats::logLik(ref)) - 1e-8)
  expect_equal(as.numeric(fit$b), as.numeric(ref$b), tolerance = tol)
  expect_equal(c(fit$se, fit$ci.lb, fit$ci.ub, fit$ddf), c(ref$se, ref$ci.lb, ref$ci.ub, ref$ddf), tolerance = tol)
  expect_equal(fit$sigma2, ref$sigma2, tolerance = 1e-4 * max(1, sum(ref$sigma2)))
}

test_that("the CHE fit equals metafor's REML fit at any scale, with exact equivariance", {
  skip_if_not_installed("metafor")
  base <- che(balanced())
  expect_s3_class(base, "metaUI_che")
  expect_identical(base$optimum$convergence, 0L)
  expect_matches_ref(base, che_ref(balanced()))
  for (scale in c(1e-4, 1e4)) {
    fit <- che(balanced(scale))
    expect_equal(as.numeric(fit$b), scale * as.numeric(base$b), tolerance = 1e-10)
    expect_equal(c(fit$se, fit$ci.lb, fit$ci.ub), scale * c(base$se, base$ci.lb, base$ci.ub), tolerance = 1e-8)
    expect_equal(fit$sigma2, scale^2 * base$sigma2, tolerance = 1e-8)
    # The REML log-likelihood moves by -(k - p) log(scale).
    expect_equal(as.numeric(fit$ll), as.numeric(base$ll) - (fit$k - fit$p) * log(scale), tolerance = 1e-10)
    expect_equal(c(fit$QE, fit$QEp, fit$typical / scale^2), c(base$QE, base$QEp, base$typical), tolerance = 1e-10)
    # metafor's optimiser is less precise away from unit scale; the likelihood is never below its value.
    expect_gte(as.numeric(fit$ll), as.numeric(stats::logLik(che_ref(balanced(scale)))) - 1e-8)
  }
  # A location shift of 1e6 moves only the estimate.
  shifted <- balanced(); shifted$y <- shifted$y + 1e6
  fit <- che(shifted)
  expect_equal(as.numeric(fit$b) - 1e6, as.numeric(base$b), tolerance = 1e-8)
  expect_equal(c(fit$se, fit$sigma2, fit$QE), c(base$se, base$sigma2, base$QE), tolerance = 1e-8)
  # Tiny sampling variances with a correlation near 1: certified, and the same as the rescaled problem.
  tiny <- balanced(1e-4); tiny$v <- 1e-8
  fit <- che(tiny, rho = .95)
  big <- tiny; big$y <- big$y * 1e4; big$v <- big$v * 1e8
  ref <- che(big, rho = .95)
  expect_equal(as.numeric(fit$b), as.numeric(ref$b) / 1e4, tolerance = 1e-8)
  expect_equal(fit$sigma2, ref$sigma2 / 1e8, tolerance = 1e-6)
})

test_that("the five-study boundary case reaches the global REML maximum from every start", {
  skip_if_not_installed("metafor")
  d <- five_studies()
  fit <- che(d)
  expect_identical(fit$optimum$convergence, 0L)
  # Profile over a dense grid of both components (metafor with the components fixed).
  V <- metafor::vcalc(v, cluster = s, obs = e, rho = .6, data = d)
  grid <- c(0, exp(seq(log(1e-4), log(.5), length.out = 40)))
  ll <- outer(grid, grid, Vectorize(function(a, b)
    as.numeric(stats::logLik(metafor::rma.mv(y, V, random = ~ 1 | s/e, data = d, sigma2 = c(a, b))))))
  expect_gte(as.numeric(fit$ll), max(ll) - 1e-10)
  expect_gte(as.numeric(fit$ll), as.numeric(stats::logLik(che_ref(d))) - 1e-8)
  # Started on either boundary face, or anywhere else, the same optimum.
  for (start in list(c(0, .05), c(.05, 0), c(1, 1), c(1e-6, 1e-6))) {
    again <- che(d, start = start)
    expect_equal(c(again$sigma2, as.numeric(again$ll)), c(fit$sigma2, as.numeric(fit$ll)), tolerance = 1e-8, info = paste(start, collapse = ","))
  }
  # And over many datasets of this design, never below metafor.
  for (seed in 1:40) {
    d <- five_studies(seed)
    fit <- che(d)
    ref <- tryCatch(che_ref(d), error = function(e) NULL)
    if (!is.null(ref)) expect_gte(as.numeric(fit$ll), as.numeric(stats::logLik(ref)) - 1e-8)
  }
})

test_that("identification: one effect per study, one study, and moderators that span the studies", {
  skip_if_not_installed("metafor")
  # One effect per study: the total variance is identified, split equally as metafor does.
  set.seed(2); d <- data.frame(s = 1:12, e = 1, y = stats::rnorm(12, .3, .3), v = stats::runif(12, .01, .05))
  fit <- che(d)
  uni <- metafor::rma.uni(d$y, d$v, method = "REML", test = "t", control = list(threshold = 1e-12, maxiter = 1000))
  expect_equal(sum(fit$sigma2), uni$tau2, tolerance = 1e-8)
  expect_equal(fit$sigma2[1], fit$sigma2[2])
  expect_matches_ref(fit, che_ref(d), tol = 1e-6)
  expect_true(all(fit$sigma2_fixed))
  # One study: its effects vary within it only, with the study component fixed to 0 and metafor's warning.
  set.seed(3); d1 <- data.frame(s = 1, e = 1:6, y = stats::rnorm(6, .3, .3), v = stats::runif(6, .01, .05))
  expect_warning(fit <- che(d1), "Single-level factor")
  expect_identical(fit$sigma2_fixed, c(TRUE, FALSE))
  expect_identical(fit$sigma2[1], 0)
  expect_matches_ref(fit, che_ref(d1))
  # A category per study: the study component is not identified, so it is fixed to 0.
  set.seed(5); d2 <- data.frame(s = rep(1:3, each = 4), e = rep(1:4, 3), v = stats::runif(12, .01, .05))
  d2$y <- c(.1, .4, -.2)[d2$s] + stats::rnorm(12, 0, .2)
  X <- stats::model.matrix(~ factor(s), d2)
  fit <- che(d2, X)
  expect_identical(fit$sigma2_fixed, c(TRUE, FALSE))
  expect_identical(fit$sigma2[1], 0)
  ref <- che_ref(d2, X, sigma2 = c(0, NA))
  expect_equal(c(fit$b, fit$se, fit$sigma2[2]), c(as.numeric(ref$b), ref$se, ref$sigma2[2]), tolerance = 1e-6)
})

test_that("inputs are checked: ids, missing values, correlations and redundant moderators", {
  d <- balanced()
  dup <- d; dup$e[2] <- 1
  expect_error(che(dup), "repeat")
  # Distinct numeric study ids that print alike stay distinct studies.
  num <- d; num$s <- ifelse(d$s == 1, 0.1 + 0.2, ifelse(d$s == 2, 0.3, d$s))
  expect_identical(as.character(0.1 + 0.2), "0.3")
  expect_identical(che(num)$m, 8L)
  expect_equal(che(num)$sigma2, che(d)$sigma2, tolerance = 1e-12)
  for (rho in list(1, 1 - 1e-8, -.1, NA, c(.5, .6))) expect_error(che(d, rho = rho), "rho|correlation", info = paste(rho))
  # A missing value in any input drops that row only.
  na <- d; na$v[5] <- NA
  expect_warning(fit_na <- che(na), "omitted")
  expect_equal(as.numeric(fit_na$b), as.numeric(che(d[-5, ])$b), tolerance = 1e-10)
  expect_identical(fit_na$not.na, !is.na(na$v))
  # A duplicated moderator column is dropped, with a warning.
  X <- cbind(1, x = rep(1:3, 8), x2 = rep(1:3, 8))
  expect_warning(fit <- che(d, X), "redundant|dropped")
  expect_equal(as.numeric(fit$b), as.numeric(che(d, X[, 1:2])$b), tolerance = 1e-10)
  # No residual degrees of freedom left.
  X_full <- diag(nrow(d)); X_full[, 1L] <- 1
  expect_error(che(d, X_full), "Number of parameters")
})

test_that("typical variance, I^2, Q and log-likelihood equal metafor's, live, in the background worker and from opening results", {
  skip_on_cran(); skip_if_not_installed("metafor"); skip_without_app_packages()
  x <- fixture(); x$id <- rep(1:2, 8)
  d <- prepared(x)
  for (rho in c(.6, .8)) {
    V <- metafor::vcalc(metaUI__variance, cluster = metaUI__study_id, obs = metaUI__effect_id, rho = rho, data = d)
    ref <- metafor::rma.mv(metaUI__effect_size, V, random = ~ 1 | metaUI__study_id/metaUI__effect_id, data = d, test = "t", dfs = "contain")
    fit <- ns$metaUI_multilevel_fit(d, rho)
    expect_equal(as.numeric(fit$ll), as.numeric(stats::logLik(ref)), tolerance = 1e-8)
    expect_equal(as.numeric(stats::logLik(fit)), as.numeric(stats::logLik(ref)), tolerance = 1e-8)
    expect_equal(attr(stats::logLik(fit), "df"), attr(stats::logLik(ref), "df"))
    expected <- ns$metaUI_heterogeneity(ref, d)
    models <- metaui_default_models()[1, ]
    live <- ns$metaUI_fit_models(d, models, rho)
    expect_equal(ns$metaUI_heterogeneity(live$components[[1]], d), expected, tolerance = 1e-6)
    path <- build_fixture_app(d, paste("Rho", rho), models = models, options = list(correlation_dependent = rho))
    saved <- readRDS(file.path(path, "opening_results.rds"))$fit$value
    expect_equal(ns$metaUI_heterogeneity(saved$components[[1]], d), expected, tolerance = 1e-6)
    proc <- ns$metaUI_bg_spawn(d, models, correlation = rho, aggregation = "unweighted", prediction_level = 95,
      order_idx = 1L, done_idx = integer(), app_dir = path)
    parts <- list(NULL); deadline <- proc.time()[["elapsed"]] + 30
    repeat {
      h <- ns$metaUI_bg_harvest(proc, 1L, parts); parts <- h$parts
      if (!is.null(h$error) || !is.null(parts[[1]]) || proc.time()[["elapsed"]] > deadline) break
      Sys.sleep(.05)
    }
    ns$metaUI_bg_stop(proc, remove_dir = TRUE)
    expect_null(h$error)
    bg <- ns$metaUI_fit_assemble(ns$metaUI_fit_prepare(d, rho, "unweighted"), parts, models)
    expect_equal(ns$metaUI_heterogeneity(bg$components[[1]], d), expected, tolerance = 1e-6)
    expect_equal(bg$table$es, live$table$es, tolerance = 1e-12)
  }
})

# CR2 by study, Satterthwaite df and the HTZ test, against clubSandwich on metafor's model with the same
# variance components.
cr2_case <- function(J = 30, kmax = 4, x = c("cat", "num"), nlev = 4, seed = 1, rho = .6) {
  set.seed(seed)
  k <- sample(seq_len(kmax), J, replace = TRUE); s <- rep(seq_len(J), k); n <- length(s)
  d <- data.frame(s = s, e = sequence(k), v = stats::runif(n, .01, .1))
  d$x <- if (match.arg(x) == "num") stats::rnorm(J, 10, 3)[s] + stats::rnorm(n) else
    factor(sample(sprintf("L%d", seq_len(nlev)), J, replace = TRUE)[s])
  d$y <- stats::rnorm(J, 0, .2)[s] + stats::rnorm(n, 0, sqrt(d$v) + .1)
  d
}
expect_cr2 <- function(d, X, rho = .6, L = NULL, info = "") {
  fit <- che(d, X, rho = rho)
  robust <- ns$metaUI_che_cr2(fit)
  ref <- che_ref(d, X, rho = rho, sigma2 = fit$sigma2)
  vc <- clubSandwich::vcovCR(ref, cluster = d$s, type = "CR2")
  ct <- clubSandwich::coef_test(ref, vcov = vc, test = "Satterthwaite")
  expect_equal(as.numeric(robust$b), as.numeric(ref$b), tolerance = 1e-8, info = info)
  expect_equal(unname(robust$vb), unname(as.matrix(vc)), tolerance = 1e-8, info = info)
  expect_equal(c(robust$se, robust$ddf), c(ct$SE, ct$df_Satt), tolerance = 1e-8, info = info)
  ci <- clubSandwich::conf_int(ref, vcov = vc, test = "Satterthwaite")
  expect_equal(c(robust$ci.lb, robust$ci.ub), c(ci$CI_L, ci$CI_U), tolerance = 1e-8, info = info)
  if (ncol(X) > 1L) {
    htz <- ns$metaUI_che_htz(robust)
    w <- clubSandwich::Wald_test(ref, clubSandwich::constrain_zero(2:ncol(X)), vcov = vc, test = "HTZ")
    expect_equal(c(htz$statistic, htz$df_denom, htz$p_value), c(w$Fstat, w$df_denom, w$p_val), tolerance = 1e-8, info = info)
  }
  if (!is.null(L)) {
    lc <- ns$metaUI_che_contrasts(robust, L)
    lc0 <- as.data.frame(clubSandwich::linear_contrast(ref, vcov = vc, contrasts = L, test = "Satterthwaite"))
    expect_equal(lc[c("Est", "SE", "df", "CI_L", "CI_U")], lc0[c("Est", "SE", "df", "CI_L", "CI_U")], tolerance = 1e-8, info = info, ignore_attr = TRUE)
  }
  invisible(robust)
}

test_that("CR2 standard errors, Satterthwaite df, contrasts and the HTZ test equal clubSandwich", {
  skip_if_not_installed("clubSandwich"); skip_if_not_installed("metafor")
  # Intercept only, one numeric moderator (q = 1), and categories (q >= 2).
  d <- cr2_case(x = "num")
  expect_cr2(d, matrix(1, nrow(d)), info = "intercept")
  expect_cr2(d, cbind(1, d$x), L = cbind(1, c(5, 10, 15)), info = "numeric")
  d <- cr2_case(nlev = 5, seed = 2)
  X <- stats::model.matrix(~ x, d)
  L <- cbind(1, rbind(0, diag(4))); rownames(L) <- c("levels", paste0("l", 1:4))
  expect_cr2(d, X, L = L, info = "categories")
  # A contrast called "levels" is an ordinary contrast.
  expect_identical(nrow(ns$metaUI_che_contrasts(ns$metaUI_che_cr2(che(d, X)), L["levels", , drop = FALSE])), 1L)
  # A study of 100 effects next to 50 single-effect studies, with a correlation near 1.
  set.seed(7); s <- c(rep(1L, 100), 2:51)
  u <- data.frame(s = s, e = stats::ave(s, s, FUN = seq_along), v = stats::runif(150, .01, .08))
  u$x <- stats::rnorm(150); u$y <- stats::rnorm(51, 0, .2)[s] + .1 * u$x + stats::rnorm(150, 0, .1)
  expect_cr2(u, cbind(1, u$x), rho = .95, info = "unbalanced")
})

test_that("degenerate robust variances give missing standard errors and df, not rounding error", {
  skip_if_not_installed("clubSandwich"); skip_if_not_installed("metafor")
  # A category of one effect: its residual is 0 and its robust variance zero (leverage 1).
  d <- cr2_case(J = 20, nlev = 3, seed = 4)
  d <- d[d$s != 20 | d$e == 1, ]
  d$x <- factor(as.character(d$x), levels = c(levels(d$x), "single"))
  d$x[d$s == 20] <- "single"
  X <- stats::model.matrix(~ x, d)
  robust <- ns$metaUI_che_cr2(che(d, X))
  lc <- ns$metaUI_che_contrasts(robust, cbind(1, rbind(0, diag(3))))
  expect_true(is.na(lc$SE[4]) && is.na(lc$df[4]) && is.na(lc$CI_L[4]))
  expect_true(all(is.finite(lc$SE[1:3]) & is.finite(lc$df[1:3])))
  # Through the moderator fit: the single-study category is left out of the overall test, as in clubSandwich.
  x <- data.frame(study = paste0("S", d$s), id = d$e, yi = d$y, vi = d$v, g = d$x)
  p <- prepare_data(x, "study", "yi", variance = "vi", es_id = "id", filters = c(g = "g"), direction = "unspecified")
  fitted <- ns$metaUI_moderator_fit(p, "metaUI__filter_g")
  expect_true(fitted$robust && fitted$omnibus)
  expect_true(is.na(fitted$levels$df[4]) && is.na(fitted$levels$ci.lb[4]))
  ref <- che_ref(d, X, sigma2 = fitted$model$model$sigma2)
  w <- clubSandwich::Wald_test(ref, matrix(c(0, 1, 0, 0, 0, 0, 1, 0), 2, byrow = TRUE), vcov = "CR2", cluster = d$s, test = "HTZ")
  expect_equal(fitted$model$QMp, w$p_val, tolerance = 1e-8)
  # Fewer studies than coefficients: the CR2 covariance is singular, and the model-based one is used.
  few <- data.frame(s = rep(1:3, each = 2), e = rep(1:2, 3), v = .02, x = factor(rep(c("a", "b", "c"), each = 2)), y = c(.1, .2, .4, .3, -.1, 0))
  x <- data.frame(study = paste0("S", few$s), id = few$e, yi = few$y, vi = few$v, g = few$x)
  f2 <- ns$metaUI_moderator_fit(prepare_data(x, "study", "yi", variance = "vi", es_id = "id", filters = c(g = "g"), direction = "unspecified"), "metaUI__filter_g")
  expect_identical(c(f2$method, f2$robust), c("model", FALSE))
})

test_that("a numeric moderator's line is computed afresh for each set of values and does not depend on the moderator's origin", {
  skip_if_not_installed("clubSandwich"); skip_if_not_installed("metafor")
  d <- cr2_case(J = 25, x = "num", seed = 5)
  x <- data.frame(study = paste0("S", d$s), id = d$e, yi = d$y, vi = d$v, year = d$x)
  p <- prepare_data(x, "study", "yi", variance = "vi", es_id = "id", filters = c(year = "year"), direction = "unspecified")
  fitted <- ns$metaUI_moderator_fit(p, "metaUI__filter_year")
  expect_s3_class(fitted$model, "metaUI_che_robust")
  values <- p$metaUI__filter_year
  line <- ns$metaUI_moderator_line(fitted$model, values)
  grid <- seq(min(values), max(values), length.out = 40)
  ref <- che_ref(d, cbind(1, d$x), sigma2 = fitted$model$model$sigma2)
  lc <- as.data.frame(clubSandwich::linear_contrast(ref, vcov = "CR2", cluster = d$s, contrasts = cbind(1, c(mean(values), grid)), test = "Satterthwaite"))
  expect_equal(unlist(line$centre[c("pred", "ci.lb", "ci.ub")]), c(lc$Est[1], lc$CI_L[1], lc$CI_U[1]), tolerance = 1e-8, ignore_attr = TRUE)
  expect_equal(line$grid, data.frame(pred = lc$Est[-1], ci.lb = lc$CI_L[-1], ci.ub = lc$CI_U[-1], mod = grid), tolerance = 1e-8, ignore_attr = TRUE)
  # Same range, another mean: a new centre and the same grid; called again, the first answer again.
  other <- c(values, rep(min(values), 30))
  line2 <- ns$metaUI_moderator_line(fitted$model, other)
  expect_equal(line2$grid, line$grid, tolerance = 1e-12)
  expect_false(isTRUE(all.equal(line2$centre$pred, line$centre$pred)))
  expect_identical(ns$metaUI_moderator_line(fitted$model, values), line)
  # The moderator shifted by 1e9: the same slope, df and line at the matching points.
  far <- p; far$metaUI__filter_year <- far$metaUI__filter_year + 1e9
  shifted <- ns$metaUI_moderator_fit(far, "metaUI__filter_year")
  expect_s3_class(shifted$model, "metaUI_che_robust")
  expect_equal(c(shifted$model$b[2], shifted$model$se[2], shifted$model$ddf[2]), c(fitted$model$b[2], fitted$model$se[2], fitted$model$ddf[2]), tolerance = 1e-6, ignore_attr = TRUE)
  expect_equal(shifted$model$QMp, fitted$model$QMp, tolerance = 1e-6)
  far_line <- ns$metaUI_moderator_line(shifted$model, far$metaUI__filter_year)
  expect_equal(far_line$grid[c("pred", "ci.lb", "ci.ub")], line$grid[c("pred", "ci.lb", "ci.ub")], tolerance = 1e-6)
  expect_error(ns$metaUI_moderator_line(fitted$model, c(values, Inf)))
})

test_that("leave-one-out blocks of the CHE fit check their rows and reproduce the fit, and equal metafor with fixed components", {
  skip_if_not_installed("metafor")
  set.seed(8); x <- data.frame(study = rep(paste0("S", 1:9), times = c(1, 2, 3, 2, 1, 4, 2, 1, 2)))
  x$id <- stats::ave(seq_len(nrow(x)), x$study, FUN = seq_along)
  x$yi <- stats::rnorm(nrow(x), .3, .25); x$vi <- stats::runif(nrow(x), .01, .06)
  x$yi <- x$yi + 1e3 # far from zero: the blocks are kept about the fit's centre
  d <- prepare_data(x, "study", "yi", variance = "vi", es_id = "id", direction = "unspecified")
  fit <- ns$metaUI_multilevel_fit(d)
  loo <- ns$metaUI_loo_blocks(fit, d, c(fit$b, fit$ci.lb, fit$ci.ub))
  expect_null(loo$reason)
  rows <- ns$metaUI_loo_estimates(loo)
  for (study in c("S1", "S6")) {
    rest <- d[d$metaUI__study_id != study, ]
    ref <- metafor::rma.mv(metaUI__effect_size, V = metafor::vcalc(metaUI__variance, cluster = metaUI__study_id, obs = metaUI__effect_id, rho = .6, data = rest),
      random = ~ 1 | metaUI__study_id/metaUI__effect_id, data = rest, test = "t", dfs = "contain", sigma2 = fit$sigma2)
    expect_equal(unlist(rows[rows$study == study, c("es", "LCL", "UCL")], use.names = FALSE), c(as.numeric(ref$b), ref$ci.lb, ref$ci.ub), tolerance = 1e-10)
  }
  expect_match(ns$metaUI_loo_blocks(fit, d[-1, ], c(fit$b, fit$ci.lb, fit$ci.ub))$reason, "rows")
  moved <- d; moved$metaUI__effect_size[3] <- moved$metaUI__effect_size[3] + 1
  expect_match(ns$metaUI_loo_blocks(fit, moved, c(fit$b, fit$ci.lb, fit$ci.ub))$reason, "rows")
  expect_match(ns$metaUI_loo_blocks(fit, d, c(fit$b, fit$ci.lb - 1e-3, fit$ci.ub))$reason, "reproduced")
  # Through the app's fit: the default multilevel row keeps its blocks.
  res <- ns$metaUI_fit_models(d, metaui_default_models()[1, ])
  expect_null(res$loo[[1]]$reason)
  expect_equal(ns$metaUI_loo_estimates(res$loo[[1]]), rows, tolerance = 1e-12)
})

# Apps with only metaUI's models: no metafor, Matrix or clubSandwich in the session, dependencies or bundle.
backed <- c("metafor", "Matrix", "clubSandwich")
moderated_fixture <- function() {
  set.seed(12); n <- c(3, 2, 1, 4, 2, 3, 1, 2, 3, 2, 2, 1)
  x <- data.frame(study = rep(paste("Study", seq_along(n)), n), id = sequence(n))
  x$yi <- stats::rnorm(length(n), .3, .2)[as.integer(factor(x$study, levels = unique(x$study)))] + stats::rnorm(nrow(x), 0, .15)
  x$vi <- stats::runif(nrow(x), .01, .05); x$label <- "effect"
  x$grp <- factor(rep(c("a", "b", "c"), length.out = length(n))[as.integer(factor(x$study, levels = unique(x$study)))])
  x$year <- rep(2001:2012, n)
  prepared(x, filters = c(Group = "grp", Year = "year"), direction = "positive")
}

test_that("an app with only metaUI's models never loads metafor, Matrix, clubSandwich, weightr, ggplot2 or dplyr", {
  skip_on_cran(); skip_without_app_packages()
  app <- build_fixture_app(moderated_fixture(), "Pure")
  deps <- utils::read.csv(file.path(app, "dependencies.csv"), stringsAsFactors = FALSE)$package
  expect_length(intersect(deps, c(backed, "weightr")), 0L)
  expect_false(any(grepl(paste(backed, collapse = "|"), readLines(file.path(app, "global.R")))))
  if (requireNamespace("renv", quietly = TRUE)) {
    found <- local({
      old <- Sys.getlocale("LC_COLLATE"); on.exit(suppressWarnings(Sys.setlocale("LC_COLLATE", old)), add = TRUE)
      unique(renv::dependencies(app, quiet = TRUE, progress = FALSE)$Package)
    })
    expect_length(intersect(found, c(backed, "weightr")), 0L)
  }
  inputs <- tempfile(fileext = ".rds"); on.exit(unlink(inputs), add = TRUE)
  saveRDS(default_inputs(local_app(app)), inputs)
  res <- run_clean(c(
    "options(shiny.useragg = FALSE)",
    sprintf("setwd(%s)", deparse(app)),
    "env <- new.env(parent = globalenv()); suppressMessages(sys.source('global.R', env))",
    "out <- list()",
    sprintf("inputs <- readRDS(%s)", deparse(inputs)),
    "shiny::testServer(env$server, {",
    "  do.call(session$setInputs, c(inputs, list(metaui_tabs = 'Summary', go = 1)))",
    "  out$summary <<- estimatesfiltered()",
    "  out$heterogeneity <<- output$heterogeneity",
    "  session$setInputs(metaui_tabs = 'Forest plot'); out$forest <<- output$forest_panel",
    "  session$setInputs(metaui_tabs = 'Moderation', moderator = 'metaUI__filter_Group')",
    "  out$categorical <<- moderator_fit(); out$cat_table <<- output$moderation_table",
    "  session$setInputs(moderator = 'metaUI__filter_Year')",
    "  out$numeric <<- moderator_fit(); out$num_plot <<- output$moderation_plot",
    "  session$setInputs(metaui_tabs = 'Outlier diagnostics'); out$loo <<- loo_result(); out$loo_panel <<- output$loo_panel",
    "  session$setInputs(metaui_tabs = 'Publication bias'); out$funnel <<- output$funnel; out$eggers <<- output$eggers",
    "  out$ns <<- loadedNamespaces()",
    "})",
    "out"))
  expect_length(intersect(res$ns, c(backed, "weightr", "ggplot2", "dplyr")), 0L)
  expect_true(all(res$summary$status[res$summary$Model %in% c("Random-Effects Multilevel Model", "Trim-and-fill")] == "ok"))
  expect_true(all(grepl("cluster-robust standard errors by study (CR2)", c(res$categorical$moderation_text, res$numeric$moderation_text), fixed = TRUE)))
  expect_true(is.null(res$loo$error))
  expect_true(nchar(res$funnel$src) > 1000)
  # The same Summary as metafor's model gives.
  d <- moderated_fixture()
  ref <- metafor::rma.mv(metaUI__effect_size, metafor::vcalc(metaUI__variance, cluster = metaUI__study_id, obs = metaUI__effect_id, rho = .6, data = d),
    random = ~ 1 | metaUI__study_id/metaUI__effect_id, data = d, test = "t", dfs = "contain")
  row <- res$summary[res$summary$Model == "Random-Effects Multilevel Model", ]
  expect_equal(c(row$es, row$LCL, row$UCL), c(as.numeric(ref$b), ref$ci.lb, ref$ci.ub), tolerance = 1e-6)
})

test_that("apps with effects from 2x2 counts or the authors' own models keep metafor", {
  skip_on_cran(); skip_without_app_packages()
  expect_length(intersect(app_dependencies(slim = TRUE), backed), 0L)
  expect_true(all(backed %in% app_dependencies(slim = FALSE)))
  expect_true(all(backed %in% app_dependencies(slim = TRUE, backed = TRUE)))
  set.seed(1)
  counts <- data.frame(study = paste("Study", 1:6), ai = stats::rpois(6, 10) + 1, n1i = 40, ci = stats::rpois(6, 8) + 1, n2i = 40)
  counts$bi <- counts$n1i - counts$ai; counts$di <- counts$n2i - counts$ci
  for (measure in c("OR", "RR")) {
    d <- prepare_data(counts, "study", es_type = measure, counts = c(ai = "ai", bi = "bi", ci = "ci", di = "di"), direction = "unspecified")
    app <- build_fixture_app(d, measure, options = list(opening_results = FALSE))
    deps <- utils::read.csv(file.path(app, "dependencies.csv"), stringsAsFactors = FALSE)$package
    expect_true("metafor" %in% deps, info = measure)
  }
  custom <- metaui_model("Author RE", fit = metafor::rma(yi = metaUI__effect_size, vi = metaUI__variance, data = df), extract = "rma")
  app <- build_fixture_app(prepared(), "Custom", models = custom, options = list(opening_results = FALSE))
  expect_true(all(backed %in% utils::read.csv(file.path(app, "dependencies.csv"), stringsAsFactors = FALSE)$package))
})

test_that("exported R code of a default app reproduces the Summary in a clean R session without metaUI or metafor", {
  skip_on_cran(); skip_without_app_packages()
  d <- moderated_fixture()
  app <- build_fixture_app(d, "Export", options = list(opening_results = FALSE))
  env <- local_app(app)
  dir <- tempfile("metaui-export-"); dir.create(dir); on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  shiny::testServer(env$server, {
    init <- default_inputs(env); init$sesoi <- .2
    do.call(session$setInputs, c(init, list(go = 1)))
    table <- estimatesfiltered()
    script <- copy_download(output$executeCodeDownload, dir, "analysis.R")
    workbook <- copy_download(output$executeDownload, dir, "analysis-metaUIdata.xlsx")
    expect_true(any(grepl("metaUI_che_reml <- function", readLines(script), fixed = TRUE)))
    expect_true(grepl("checked against metafor 5.2.1", paste(sub("^# ?", "", readLines(script)), collapse = " "), fixed = TRUE))
    result <- run_exports(list(list(dir = dir, script = script, workbook = workbook)))[[1]]
    expect_reproduces(result, table)
  })
})

test_that("flat-ridge unidentified variance splits report the equal split, mark components fixed and suppress heterogeneity split", {
  s <- c(1, 1, 2, 3, 4, 5)
  y <- c(3.464, 3.711, 5.354, 4.553, 2.161, 8.716)
  v <- c(.0167, .153, .0187, .0475, .131, .0234)
  g <- factor(c("c", "a", "c", "c", "c", "b"))
  X <- stats::model.matrix(~ g)
  df <- data.frame(metaUI__study_id = s, metaUI__effect_id = seq_along(y), metaUI__effect_size = y, metaUI__variance = v)
  for (rh in c(0.6, 0)) {
    f <- ns$metaUI_che_reml(y, v, s, seq_along(y), X, rho = rh)
    V <- metafor::vcalc(v, cluster = s, obs = seq_along(y), rho = rh)
    r <- metafor::rma.mv(y, V, mods = ~ g, random = ~ 1 | s / seq_along(y), data = data.frame(y, s, g))
    expect_identical(f$sigma2_fixed, c(TRUE, TRUE), info = rh)
    expect_equal(f$sigma2[1], f$sigma2[2], tolerance = 1e-12, info = rh)
    expect_equal(f$sigma2, r$sigma2, tolerance = 1e-6, info = rh)
    expect_equal(c(f$b), c(r$b), tolerance = 1e-6, info = rh)
    expect_equal(f$se, r$se, tolerance = 1e-5, info = rh)
    expect_identical(attr(stats::logLik(f), "df"), ncol(X) + 1L)
    het <- ns$metaUI_heterogeneity(f, df)
    expect_true(is.na(het$study_variance) && is.na(het$effect_variance))
    expect_true(is.na(het$I2_study) && is.na(het$I2_effect))
    expect_match(het$components, "Split not identified")
  }
  # Zero-variance flat ridge still marks the split unidentified, whereas an identified homogeneous model does not.
  f_zero_ridge <- ns$metaUI_che_reml(c(0, 0.01, 0.02, -0.01, 0.01, 0.02), rep(1.0, 6), s, seq_along(s), X, rho = 0.6)
  expect_identical(f_zero_ridge$sigma2_fixed, c(TRUE, TRUE))
  expect_equal(f_zero_ridge$sigma2, c(0, 0), tolerance = 1e-12)
  set.seed(1)
  s_hom <- rep(1:5, each = 3); y_hom <- stats::rnorm(15, 0, 0.05); v_hom <- rep(0.5, 15)
  f_hom <- ns$metaUI_che_reml(y_hom, v_hom, s_hom, seq_along(s_hom), rho = 0.6)
  expect_identical(f_hom$sigma2_fixed, c(FALSE, FALSE))
  expect_equal(f_hom$sigma2, c(0, 0), tolerance = 1e-12)
  # Flat-ridge detection must remain exact and scale-invariant even at SE ratios >= 1e5.
  set.seed(29)
  m_ex <- sample(5:12, 1); extra_ex <- sample(0:2, m_ex, TRUE); if (!any(extra_ex > 0)) extra_ex[1] <- 1
  s_ex <- c(seq_len(m_ex), rep(seq_len(m_ex), extra_ex)); k_ex <- length(s_ex)
  lev_ex <- c(rep("base", m_ex), paste0("x", seq_len(sum(extra_ex))))
  if (m_ex >= 8) lev_ex[sample(m_ex, 3)] <- "alt"
  v_ex <- (10^stats::runif(k_ex, -4, 1))^2
  y_ex <- stats::rnorm(m_ex, 0, .3)[s_ex] + stats::rnorm(k_ex, 0, .3) + stats::rnorm(k_ex, 0, sqrt(v_ex))
  X_ex <- stats::model.matrix(~ factor(lev_ex))
  o_ex <- order(s_ex); y_ex <- y_ex[o_ex]; v_ex <- v_ex[o_ex]; s_ex <- s_ex[o_ex]; X_ex <- X_ex[o_ex, , drop = FALSE]
  # Direct unit check on metaUI_che_flat_ridge(): exact unit ridge = 1, 1e-6 perturbation = NA, identified = NA.
  grp_ex <- match(s_ex, unique(s_ex)); ns_ex <- tabulate(grp_ex)
  expect_equal(ns$metaUI_che_flat_ridge(qr(X_ex), grp_ex, ns_ex), 1, tolerance = 1e-8)
  X_pert <- X_ex; X_pert[, ncol(X_pert)] <- X_pert[, ncol(X_pert)] + 1e-6 * seq_len(k_ex) / k_ex
  expect_true(is.na(ns$metaUI_che_flat_ridge(qr(X_pert), grp_ex, ns_ex)))
  expect_true(is.na(ns$metaUI_che_flat_ridge(qr(matrix(1, k_ex, 1)), grp_ex, ns_ex)))
  for (rh in c(0, 0.6, 0.99)) {
    f_ex <- ns$metaUI_che_reml(y_ex, v_ex, s_ex, seq_len(k_ex), X_ex, rho = rh)
    expect_identical(f_ex$sigma2_fixed, c(TRUE, TRUE), info = rh)
    expect_equal(f_ex$sigma2[1], f_ex$sigma2[2], tolerance = 1e-12, info = rh)
    f_ex_sc <- ns$metaUI_che_reml(y_ex * 3.7, v_ex * 3.7^2, s_ex, seq_len(k_ex), X_ex, rho = rh)
    expect_identical(f_ex_sc$sigma2_fixed, c(TRUE, TRUE), info = rh)
    expect_equal(c(f_ex_sc$b) / 3.7, c(f_ex$b), tolerance = 1e-6, info = rh)
    expect_equal(f_ex_sc$se / 3.7, f_ex$se, tolerance = 1e-6, info = rh)
  }
  expect_error(ns$metaUI_che_reml(0.3, 0.04, 1, 1), "Processing terminated since k = 1")
})

test_that("certification is invariant to non-power-of-two rescaling and extreme SE ratios while rejecting non-optima", {
  set.seed(202)
  S <- 15L; ns_s <- sample(1:4, S, TRUE); st <- rep(seq_len(S), ns_s); k <- length(st)
  se <- 10^stats::runif(k, -3.5, 0.1); v <- se^2
  y <- rep(stats::rnorm(S, 0, .3), ns_s) + stats::rnorm(k, 0, sqrt(v + .05))
  base <- ns$metaUI_che_reml(y, v, st, seq_len(k), rho = 0.8)
  for (mult in c(0.00037, 3.7, 3700)) {
    scaled <- ns$metaUI_che_reml(y * mult, v * mult^2, st, seq_len(k), rho = 0.8)
    expect_equal(c(scaled$b) / mult, c(base$b), tolerance = 1e-7, info = mult)
    expect_equal(scaled$se / mult, base$se, tolerance = 1e-6, info = mult)
    expect_equal(scaled$sigma2 / mult^2, base$sigma2, tolerance = 1e-5, info = mult)
  }
  # Bimodal extreme SE ratio (10^[-4, 1]) rescaling equivariance (reproduces seed-23 boundary rescue).
  set.seed(3023)
  m_b <- sample(6:25, 1); n_b <- sample(1:5, m_b, TRUE); if (all(n_b == 1L)) n_b[1L] <- 2L
  s_b <- rep(seq_len(m_b), n_b); k_b <- length(s_b)
  v_b <- (10^(c(-4, 1)[stats::rbinom(k_b, 1, .5) + 1L] + stats::runif(k_b, 0, .3)))^2
  y_b <- stats::rnorm(m_b, 0, 0)[s_b] + stats::rnorm(k_b, 0, 0) + stats::rnorm(k_b, 0, sqrt(v_b))
  base_b <- ns$metaUI_che_reml(y_b, v_b, s_b, seq_len(k_b), rho = 0.6)
  for (mult in c(0.00037, 3.7, 3700)) {
    sc_b <- ns$metaUI_che_reml(y_b * mult, v_b * mult^2, s_b, seq_len(k_b), rho = 0.6)
    expect_equal(c(sc_b$b) / mult, c(base_b$b), tolerance = 1e-6, info = mult)
    expect_equal(sc_b$se / mult, base_b$se, tolerance = 1e-6, info = mult)
  }
  # Direct unit check: certified at the true optimum, rejected at interior and boundary non-optima even with tiny min(vs).
  st_obj <- list(rho = base$rho, grp = base$grp, sv = sqrt(base$vs), vs = base$vs, Xs = base$Xs, ys = base$ys)
  th_opt <- base$sigma2 / base$scale^2
  expect_true(ns$metaUI_che_certify(st_obj, th_opt, c(FALSE, FALSE)))
  expect_false(ns$metaUI_che_certify(st_obj, c(0, 0), c(FALSE, FALSE)))
  expect_false(ns$metaUI_che_certify(st_obj, th_opt * c(0.25, 1), c(FALSE, FALSE)))
  expect_false(ns$metaUI_che_certify(st_obj, th_opt * c(1, 4), c(FALSE, FALSE)))
})

test_that("metaUI_che_cr2 scales its singularity cutoff to each study's working covariance", {
  set.seed(1)
  # Singleton studies: precise category (v = 1e-9) alongside unit-variance category with sigma2 ~= 0.
  s <- seq_len(8L); g <- factor(rep(c("noisy", "precise"), each = 4L))
  v <- c(rep(1.0, 4L), rep(1e-9, 4L))
  y <- c(stats::rnorm(4L, 0, 1), stats::rnorm(4L, 0.5, sqrt(1e-9)))
  fit <- ns$metaUI_che_reml(y, v, s, seq_along(y), stats::model.matrix(~ g), rho = 0.6)
  cr <- ns$metaUI_che_cr2(fit)
  c_prec <- ns$metaUI_che_contrasts(cr, matrix(c(1, 1), nrow = 1L))
  cr_p <- ns$metaUI_che_cr2(ns$metaUI_che_reml(y[5:8], v[5:8], s[5:8], 1:4, rho = 0.6))
  expect_equal(c_prec$SE, cr_p$se, tolerance = 1e-6)
  expect_equal(c_prec$df, cr_p$ddf, tolerance = 1e-5)
  # Multi-effect studies: 2 effects per study in each category.
  s2 <- rep(seq_len(8L), each = 2L); g2 <- factor(rep(c("noisy", "precise"), each = 8L))
  v2 <- c(rep(1.0, 8L), rep(1e-9, 8L))
  y2 <- c(stats::rnorm(8L, 0, 1), stats::rnorm(8L, 0.5, sqrt(1e-9)))
  fit2 <- ns$metaUI_che_reml(y2, v2, s2, seq_along(y2), stats::model.matrix(~ g2), rho = 0.6)
  cr2 <- ns$metaUI_che_cr2(fit2)
  c2_prec <- ns$metaUI_che_contrasts(cr2, matrix(c(1, 1), nrow = 1L))
  cr2_p <- ns$metaUI_che_cr2(ns$metaUI_che_reml(y2[9:16], v2[9:16], s2[9:16], 1:8, rho = 0.6))
  expect_equal(c2_prec$SE, cr2_p$se, tolerance = 1e-6)
  expect_equal(c2_prec$df, cr2_p$ddf, tolerance = 1e-5)
  # A failed custom primary falls back to the default CHE model and reports working = "default".
  df_m <- data.frame(
    metaUI__study_id = as.character(s2), metaUI__effect_id = seq_along(y2),
    metaUI__effect_size = y2, metaUI__variance = v2, metaUI__se = sqrt(v2),
    metaUI__filter_g = g2, stringsAsFactors = FALSE
  )
  mf <- ns$metaUI_moderator_fit(df_m, "metaUI__filter_g", primary = list(code = 'stop("custom failed")'), correlation = 0.6)
  expect_identical(mf$working, "default")
})

test_that("CR2 handles extreme intra-study variance ratios, general flat ridges stop, and S3/LOO/typical/singleton edges work", {
  # 1. Extreme intra-study variance ratio (1 vs 1e8 inside the same study) at rho = 0 and rho = 0.6, both row orders.
  set.seed(1)
  m <- 8L; y_p <- stats::rnorm(m, 0.14, 0.2); y_p <- y_p - mean(y_p) + 0.14; y_n <- stats::rnorm(m, 0, 1e4)
  exact_se <- stats::sd(y_p) / sqrt(m)
  for (swap in c(FALSE, TRUE)) {
    st <- rep(seq_len(m), each = 2L)
    g <- factor(rep(if (swap) c("noisy", "prec") else c("prec", "noisy"), m), levels = c("noisy", "prec"))
    v <- rep(if (swap) c(1e8, 1) else c(1, 1e8), m)
    y <- as.vector(if (swap) rbind(y_n, y_p) else rbind(y_p, y_n))
    for (rh in c(0, 0.6)) {
      fit <- ns$metaUI_che_reml(y, v, st, seq_along(y), stats::model.matrix(~ g), rho = rh)
      cr <- ns$metaUI_che_cr2(fit)
      cp <- ns$metaUI_che_contrasts(cr, matrix(c(1, 1), nrow = 1L))
      expect_equal(cp$Est, 0.14, tolerance = 1e-6, info = paste(swap, rh))
      expect_equal(cp$SE, exact_se, tolerance = 1e-4, info = paste(swap, rh))
      expect_equal(cp$df, 7, tolerance = 1e-4, info = paste(swap, rh))
      if (rh == 0 && !swap) {
        V <- metafor::vcalc(v, cluster = st, obs = seq_along(y), rho = 0)
        rmafit <- suppressWarnings(metafor::rma.mv(y, V, mods = ~ g, random = ~ 1 | st / eff,
          data = data.frame(y, st, eff = seq_along(y), g), sigma2 = fit$sigma2))
        cs <- clubSandwich::linear_contrast(rmafit, vcov = "CR2", contrasts = matrix(c(1, 1), 1L), test = "Satterthwaite")
        expect_equal(cp$SE, cs$SE, tolerance = 1e-5)
      }
    }
  }

  # 2. General proportional flat ridge (c = 1/3, where slope depends on arbitrary ridge position) stops cleanly.
  X_ridge <- cbind(intrcpt = 1, x = 0:2)
  expect_equal(ns$metaUI_che_flat_ridge(qr(X_ridge), c(1L, 1L, 2L), c(2L, 1L)), 1 / 3, tolerance = 1e-8)
  expect_error(ns$metaUI_che_reml(c(2, -3, 4), rep(.1, 3), c(1, 1, 2), 1:3, X_ridge, rho = 0.6), "flat likelihood ridge")

  # 3. Standalone code export detects metafor and Matrix when author model calls metaUI_che_vcov().
  expect_true(all(c("metafor", "Matrix") %in% ns$metaUI_code_packages(c(
    'metaUI_pkg("metafor", "vcalc")(v)', 'methods::getClass("dgCMatrix", where = asNamespace("Matrix"))'))))
  expect_true("weightr" %in% ns$metaUI_code_packages('getExportedValue("weightr", "weightfunct")(y, v)'))

  # 4. LOO preserves distinct numeric study IDs that print alike (0.1 + 0.2 vs 0.3) and rejects relabeled studies.
  df_loo <- data.frame(
    metaUI__study_id = c(0.1 + 0.2, 0.3, 1, 2), metaUI__effect_id = 1:4,
    metaUI__effect_size = c(0.1, 0.4, 0.2, 0.3), metaUI__variance = rep(0.05, 4),
    metaUI__se = rep(sqrt(0.05), 4), stringsAsFactors = FALSE
  )
  fit_loo <- ns$metaUI_multilevel_fit(df_loo, rho = 0.6)
  rep_val <- c(c(fit_loo$b), fit_loo$ci.lb, fit_loo$ci.ub)
  loo <- ns$metaUI_loo_blocks(fit_loo, df_loo, rep_val)
  expect_null(loo$reason)
  est_loo <- ns$metaUI_loo_estimates(loo, leave = TRUE)
  expect_identical(nrow(est_loo), 4L)
  expect_identical(est_loo$studies, rep(1L, 4L))
  df_relabel <- df_loo; df_relabel$metaUI__study_id <- c(10, 20, 30, 40)
  expect_match(ns$metaUI_loo_blocks(fit_loo, df_relabel, rep_val)$reason, "could not be matched")
  df_badv <- df_loo; df_badv$metaUI__variance[1] <- 0.5
  expect_match(ns$metaUI_loo_blocks(fit_loo, df_badv, rep_val)$reason, "could not be matched")

  # 5. predict.metaUI_che() supports transf and named newmods; logLik(REML = FALSE) stops cleanly.
  p_tr <- stats::predict(fit_loo, transf = exp)
  expect_equal(p_tr$pred, exp(c(fit_loo$b)), tolerance = 1e-12)
  expect_true(is.na(p_tr$se))
  expect_error(stats::logLik(fit_loo, REML = FALSE), "REML = FALSE")
  X2 <- cbind(intrcpt = 1, a = c(0, 1, 0, 1, 0, 1), b = c(0, 0, 1, 1, 2, 2))
  fit_m <- ns$metaUI_che_reml(c(0.2, 0.5, 0.1, 0.8, -0.1, 0.9), rep(0.04, 6), c(1, 1, 2, 2, 3, 3), 1:6, X2, rho = 0.6)
  expect_equal(stats::predict(fit_m, newmods = cbind(b = 2, a = 1))$pred,
    stats::predict(fit_m, newmods = cbind(a = 1, b = 2))$pred, tolerance = 1e-12)
  expect_error(stats::predict(fit_m, newmods = cbind(c = 1, a = 2)), "uniquely match")

  # 6. Extreme precision v = c(1e-17, rep(1, 5)): exact typical variance (0.5) and finite LOO without study 1.
  v_ext <- c(1e-17, rep(1, 5)); y_ext <- c(0.1, 0.0, 0.02, 0.04, 0.06, 0.08)
  for (rh in c(0, 0.6)) {
    f_ext <- ns$metaUI_che_reml(y_ext, v_ext, 1:6, 1:6, rho = rh)
    expect_equal(f_ext$typical, 0.5, tolerance = 1e-10, info = rh)
    df_ext <- data.frame(metaUI__study_id = 1:6, metaUI__effect_id = 1:6, metaUI__effect_size = y_ext, metaUI__variance = v_ext)
    loo_ext <- ns$metaUI_loo_blocks(f_ext, df_ext, c(c(f_ext$b), f_ext$ci.lb, f_ext$ci.ub))
    expect_null(loo_ext$reason)
    out_ext <- ns$metaUI_loo_estimates(loo_ext, leave = TRUE)
    expect_equal(out_ext$es[1], mean(y_ext[-1]), tolerance = 1e-8)
    expect_equal(out_ext$se[1], sqrt(1 / 5), tolerance = 1e-8)
  }

  # 7. Near-one correlation (1 - 1e-8) succeeds for singleton studies and still errors for multi-effect studies.
  f_near1 <- ns$metaUI_che_reml(c(0.1, 0.3, 0.2, 0.4), rep(0.05, 4), 1:4, 1:4, rho = 1 - 1e-8)
  expect_true(is.finite(c(f_near1$b)))
  expect_error(ns$metaUI_che_reml(c(0.1, 0.3, 0.2, 0.4), rep(0.05, 4), c(1, 1, 2, 2), 1:4, rho = 1 - 1e-8), "nearly.*singular")

  # 8. Dominant-study CR2 Satterthwaite df and HTZ test avoid s - d / d^2 - d^2 cancellation.
  set.seed(1)
  m_d <- 8L; st_d <- rep(seq_len(m_d), each = 2L); g_d <- factor(rep(c("A", "B"), m_d))
  v_d <- c(1e-9, 1e-9, rep(1, 2L * (m_d - 1L)))
  y_d <- c(0.1, 0.3, rep(c(0.1, 0.3), m_d - 1L) + stats::rnorm(2L * (m_d - 1L), 0, 1e-4))
  fit_d <- ns$metaUI_che_reml(y_d, v_d, st_d, seq_along(y_d), stats::model.matrix(~ g_d), rho = 0)
  cr_d <- ns$metaUI_che_cr2(fit_d)
  cp_d <- ns$metaUI_che_contrasts(cr_d, matrix(c(1, 1), nrow = 1L))
  expect_equal(cp_d$df, 1, tolerance = 1e-4)
  expect_lt(cp_d$CI_U - cp_d$CI_L, 0.01)
  htz_d <- ns$metaUI_che_htz(cr_d, matrix(c(0, 1), nrow = 1L))
  expect_equal(htz_d$df_denom, 1, tolerance = 1e-4)
  expect_lt(htz_d$p_value, 1e-5)

  # 9. Nearly constant effects with positive empirical CR2 variance keep finite SE and df (not suppressed as degenerate).
  set.seed(7)
  y_const <- c(rep(0.2, 8L), rep(0.5, 8L)) + stats::rnorm(16L, 0, 2e-8)
  st_c <- rep(1:8, 2L); g_c <- factor(rep(c("A", "B"), each = 8L))
  fit_c <- ns$metaUI_che_reml(y_const, rep(0.05, 16L), st_c, seq_along(y_const), stats::model.matrix(~ g_c), rho = 0)
  cr_c <- ns$metaUI_che_cr2(fit_c)
  lc_c <- ns$metaUI_che_contrasts(cr_c, rbind(c(1, 0), c(1, 1)))
  expect_true(all(is.finite(lc_c$SE) & lc_c$SE > 0))
  expect_equal(lc_c$df, c(7, 7), tolerance = 1e-5)

  # 10. LOO refit preserves distinct numeric IDs that print alike (0.1 + 0.2 vs 0.3), and LOO row guard rejects
  #     filled-in missing variances and relative tiny-variance changes (5e-14 -> 5e-13).
  spec_ml <- metaui_default_models()[1, , drop = FALSE]
  refit_loo <- ns$metaUI_loo_refit(df_loo, spec_ml, correlation = 0.6, aggregation = "unweighted")
  expect_identical(nrow(refit_loo), 4L)
  expect_identical(refit_loo$studies, rep(1L, 4L))
  expect_identical(refit_loo$effects, rep(1L, 4L))
  df_na_v <- df_loo; df_na_v$metaUI__variance[1] <- NA_real_
  fit_na_v <- suppressWarnings(ns$metaUI_multilevel_fit(df_na_v, rho = 0.6))
  expect_match(ns$metaUI_loo_blocks(fit_na_v, df_loo, c(c(fit_na_v$b), fit_na_v$ci.lb, fit_na_v$ci.ub))$reason, "could not be matched")
  df_tiny <- df_loo; df_tiny$metaUI__variance <- rep(5e-14, 4L)
  fit_tiny <- ns$metaUI_multilevel_fit(df_tiny, rho = 0.6)
  df_tiny2 <- df_tiny; df_tiny2$metaUI__variance[1] <- 5e-13
  expect_match(ns$metaUI_loo_blocks(fit_tiny, df_tiny2, c(c(fit_tiny$b), fit_tiny$ci.lb, fit_tiny$ci.ub))$reason, "could not be matched")

  # 11. predict.metaUI_che() supports metafor-style targs and explicit transf = FALSE.
  expect_equal(stats::predict(fit_loo, transf = FALSE)$pred, c(fit_loo$b), tolerance = 1e-12)
  expect_equal(stats::predict(fit_loo, transf = function(x, a = 0) x + a, targs = 4)$pred, c(fit_loo$b) + 4, tolerance = 1e-12)
  p_ztor_che <- stats::predict(fit_loo, transf = metafor::transf.ztor.int, targs = list(tau2 = .2))
  expect_equal(p_ztor_che$pred, metafor::transf.ztor.int(c(fit_loo$b), targs = list(tau2 = .2)), tolerance = 1e-12)
  expect_null(p_ztor_che$pi.lb); expect_null(p_ztor_che$pi.ub)

  # 12. Grouped typical variance matches singleton typical variance at rho = 0 under v = c(1e-17, rep(1, 5)),
  #     and fast LOO stays O(m) on centered alternating equal-weight studies.
  f_grp0 <- ns$metaUI_che_reml(y_ext, v_ext, c(1, 1, 1, 2, 3, 4), 1:6, rho = 0)
  expect_equal(f_grp0$typical, 0.5, tolerance = 1e-10)
  n_lin <- 2000L
  b_lin <- data.frame(study = as.character(seq_len(n_lin)), key = sprintf("g:%d", seq_len(n_lin)),
    n = rep(1L, n_lin), a = rep(1, n_lin), c = rep(c(-1, 1), length.out = n_lin), d = rep(1, n_lin))
  expect_lt(system.time(ns$metaUI_loo_estimates(list(blocks = b_lin, test = "t", df = "studies", level = 0.05, centre = 0)))[["user.self"]], 2)
})
