# The default estimators agree with their reference packages; failures never look like estimates.
skip_without_app_packages()

test_that("the multilevel (CHE) model and RVE match metafor and robumeta at the declared correlation", {
  x <- fixture(); d <- prepared(x); r <- fit(d)$table
  V <- metafor::vcalc(vi, cluster = study, obs = id, rho = .6, data = x)
  ref <- metafor::rma.mv(yi, V = V, random = ~ 1 | study/id, data = x, method = "REML", test = "t", dfs = "contain", sparse = TRUE)
  rve <- robumeta::robu(yi ~ 1, data = x, studynum = study, var.eff.size = vi, rho = .6, small = TRUE)
  expect_equal(r$status, c("ok", "ok"))
  expect_equal(r$fit_es, c(as.numeric(ref$b), as.numeric(rve$reg_table$b.r)), tolerance = 1e-8)
  expect_equal(r$fit_LCL, c(ref$ci.lb, rve$reg_table$CI.L), tolerance = 1e-8)
  expect_equal(r$PI_LCL[1], as.numeric(predict(ref)$pi.lb), tolerance = 1e-8)
  # Another declared correlation reaches RVE, and the prediction level reaches the multilevel model.
  rve3 <- robumeta::robu(yi ~ 1, data = x, studynum = study, var.eff.size = vi, rho = .3, small = TRUE)
  expect_equal(metaUI:::metaUI_fit_models(d, metaui_default_models()[2, ], correlation = .3)$table$fit_LCL, rve3$reg_table$CI.L, tolerance = 1e-8)
  at80 <- metaUI:::metaUI_fit_models(d, metaui_default_models()[1, ], prediction_level = 80)$table
  expect_equal(at80$PI_UCL, as.numeric(predict(ref, level = 80)$pi.ub), tolerance = 1e-8)
  expect_equal(at80$LCL, r$LCL[1])
  # Large data switch to sparse matrices without changing the estimates.
  set.seed(2)
  large <- prepare_data(data.frame(study = rep(1:130, each = 2), id = rep(1:2, 130), yi = rnorm(260, .2, .2), vi = .02),
    "study", "yi", variance = "vi", es_id = "id")
  sparse <- metaUI:::metaUI_multilevel_fit(large)
  expect_true(sparse$sparse)
  dense <- metafor::rma.mv(large$metaUI__effect_size, V = metafor::vcalc(large$metaUI__variance, cluster = large$metaUI__study_id, obs = large$metaUI__effect_id, rho = .6),
    random = ~ 1 | metaUI__study_id/metaUI__effect_id, data = large, test = "t", dfs = "contain", method = "REML", sparse = FALSE)
  expect_equal(c(sparse$b, sparse$sigma2), c(dense$b, dense$sigma2), tolerance = 1e-6)
})

test_that("with one effect per study, the default is metafor's random-effects model with Hartung-Knapp", {
  set.seed(2); x <- data.frame(study = paste0("S", 1:12), yi = rnorm(12, .3, .2), vi = runif(12, .01, .05))
  d <- prepare_data(x, "study", "yi", variance = "vi")
  models <- metaui_default_models(one_effect_per_study = TRUE)
  expect_identical(models$name[1], "Random-Effects Model")
  result <- metaUI:::metaUI_fit_models(d, models)
  reference <- metafor::rma.uni(x$yi, x$vi, method = "REML", test = "knha")
  expect_equal(unname(unlist(result$table[1, c("es", "LCL", "UCL")])), c(as.numeric(reference$b), reference$ci.lb, reference$ci.ub), tolerance = 1e-8)
  het <- metaUI:::metaUI_heterogeneity(result$components[[1]], d)
  expect_equal(het$study_variance, reference$tau2, tolerance = 1e-8)
  expect_equal(het$I2, reference$I2, tolerance = 1e-8)
})

test_that("I-squared of the CHE model uses the full sampling covariance, as metafor's recipe", {
  set.seed(3)
  x <- data.frame(study = rep(1:12, each = 3), id = rep(1:3, 12), vi = runif(36, .01, .06))
  x$yi <- rnorm(12, .3, .2)[x$study] + rnorm(36, 0, .1) + rnorm(36, 0, sqrt(x$vi))
  d <- prepare_data(x, "study", "yi", variance = "vi", es_id = "id")
  model <- metaUI:::metaUI_multilevel_fit(d)
  W <- solve(as.matrix(model$V)); X <- model.matrix(model)
  P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
  reference <- 100 * sum(model$sigma2) / (sum(model$sigma2) + (model$k - model$p) / sum(diag(P)))
  het <- metaUI:::metaUI_heterogeneity(model, d)
  expect_equal(het$I2, reference, tolerance = 1e-10)
  expect_equal(het$I2_study + het$I2_effect, het$I2, tolerance = 1e-10)
})

test_that("directional models need a declared direction and match puniform and weightr on oriented data", {
  d <- prepared(); m <- metaui_default_models()
  r <- fit(d, m)$table
  expect_equal(r$status[4:5], c("unsupported", "unsupported"))
  expect_match(r$reason[4], "explicit")
  x <- fixture(); x$yi <- x$yi + .45
  d <- prepared(x, direction = "positive"); a <- metaUI:::metaUI_aggregate(d)
  plus <- fit(d, m[4:5, ])$table
  ref_p <- puniform::puni_star(yi = a$metaUI__effect_size, vi = a$metaUI__variance, alpha = .05, side = "right", method = "ML", boot = FALSE)
  ref_s <- suppressWarnings(weightr::weightfunct(a$metaUI__effect_size, a$metaUI__variance, steps = c(.025, 1), fe = FALSE))
  expect_equal(plus$fit_es, c(ref_p$est, ref_s$output_adj$par[2]), tolerance = 1e-8)
  # Reflected data with the reflected direction give reflected estimates, whatever the rows are called.
  x$yi <- -x$yi
  renamed <- m[4:5, ]; renamed$name <- c("My p-uniform", "My selection model")
  minus <- fit(prepared(x, direction = "negative"), renamed)$table
  expect_equal(minus$status, plus$status)
  expect_equal(minus$es, -plus$es, tolerance = 1e-8)
  expect_equal(minus$LCL, -plus$UCL, tolerance = 1e-8)
  # PET and PEESE reflect too, without needing a direction.
  pet <- fit(prepared(fixture()), m[6:7, ])$table
  x <- fixture(); x$yi <- -x$yi
  expect_equal(fit(prepared(x), m[6:7, ])$table$es, -pet$es, tolerance = 1e-8)
})

test_that("PET-PEESE reports PEESE only when PET's intercept shows an effect", {
  models <- metaui_default_models()
  models <- models[models$name %in% c("Precision Effect Test", "Precision Effect Estimate using Standard Error"), ]
  se <- seq(.05, .4, length.out = 20)
  one_per_study <- function(yi, direction) prepare_data(data.frame(study = paste0("S", seq_along(yi)), yi = yi, vi = se^2),
    "study", "yi", variance = "vi", direction = direction)
  genuine <- metaUI:::metaUI_fit_models(one_per_study(.5 + rep(c(-.05, .05), 10), "positive"), models)$table
  pet_fit <- lm(yi ~ se, weights = 1 / se^2, data = data.frame(yi = .5 + rep(c(-.05, .05), 10), se = se))
  expect_equal(genuine$pet_intercept_p[genuine$Model == "Precision Effect Test"],
    pt(summary(pet_fit)$coefficients[1, "t value"], pet_fit$df.residual, lower.tail = FALSE))
  expect_identical(genuine$Model[genuine$pet_peese_selected], "Precision Effect Estimate using Standard Error")
  null <- metaUI:::metaUI_fit_models(one_per_study(2 * se + rep(c(-.05, .05), 10), "unspecified"), models)$table
  expect_identical(null$Model[null$pet_peese_selected], "Precision Effect Test")
})

test_that("trim-and-fill and Egger's test reproduce meta's estimators", {
  skip_if_not_installed("meta", "8.5.0")
  y <- c(-.7, -.3, -.2, .1, .4, .6, 1.2)
  se <- c(.1, .15, .2, .25, .3, .35, .4)
  d <- data.frame(metaUI__effect_size = y, metaUI__se = se)
  m <- meta::metagen(y, se, common = FALSE, method.tau = "ML", method.random.ci = "HK")
  a <- meta::trimfill(m); b <- metaUI:::metaUI_trimfill(d)
  expect_equal(as.numeric(b$b), a$TE.random, tolerance = 1e-8)
  expect_equal(c(b$ci.lb, b$ci.ub), c(a$lower.random, a$upper.random), tolerance = 1e-8)
  expect_equal(c(b$k0, b$left), c(sum(a$trimfill), a$left))
  # Ties at the centre and the iteration limit follow meta too.
  ties <- c(-1, -1, 0, 0, 1, 1); tse <- sqrt(seq(.01, .1, length.out = 6))
  a <- meta::trimfill(meta::metagen(ties, tse, common = FALSE, method.tau = "ML", method.random.ci = "HK"), n.iter.max = 1L)
  b <- metaUI:::metaUI_trimfill(data.frame(metaUI__effect_size = ties, metaUI__se = tse), n.iter.max = 1L)
  expect_equal(c(b$k0, as.numeric(b$b)), c(sum(a$trimfill), a$TE.random), tolerance = 1e-8)
  a <- meta::metabias(m, k.min = 3, method.bias = "Egger")
  b <- metaUI:::metaUI_egger(y, se)
  expect_equal(c(unname(b$estimate), b$statistic, b$p.value), c(unname(a$estimate), unname(a$statistic), a$p.value), tolerance = 1e-8)
  expect_error(metaUI:::metaUI_egger(y, rep(.2, length(y))), "same precision")
  # Trim-and-fill counts studies; RVE counts effects.
  set.seed(4)
  x <- data.frame(study = rep(paste0("S", 1:12), each = 2), v = runif(24, .005, .08))
  x$g <- .3 + 2 * sqrt(x$v) + rnorm(24, 0, sqrt(x$v))
  models <- metaui_default_models()
  table <- metaUI:::metaUI_fit_models(prepare_data(x, "study", "g", "v", direction = "positive"), models[models$name %in% c("Robust Variance Estimation", "Trim-and-fill"), ])$table
  expect_equal(table$k, c(24, 12))
  expect_identical(table$k_unit, c("effects", "studies"))
})

test_that("p-curve takes the declared direction, never imputes N, and keeps the reference results", {
  x <- fixture(); x$yi <- rep(c(.35, .2, -.3, .2), 4)
  expect_error(metaUI:::metaUI_pcurve_data(prepared(x)), "explicit effect direction")
  plus <- metaUI:::metaUI_pcurve_data(prepared(x, direction = "positive"))
  expect_equal(c(attr(plus, "direction_exclusions"), attr(plus, "selection_exclusions")), c(4, 8))
  expect_true(all(plus$TE > 0)); expect_true(all(is.na(plus$n)))
  expect_error(metaUI:::metaUI_pcurve_data(prepared(x, direction = "positive"), require_N = TRUE), "valid N")
  x$yi <- -x$yi
  expect_identical(metaUI:::metaUI_pcurve_data(prepared(x, direction = "negative")), plus)
  # The optimised p-curve gives the original code's results, and restores the session's options.
  reference <- readRDS(test_path("fixtures", "pcurve-before.rds"))
  pdf(NULL); on.exit(dev.off(), add = TRUE)
  scipen <- getOption("scipen")
  for (case in reference$cases) {
    if (!is.null(case$output$error)) expect_error(metaUI:::pcurve(case$input, effect.estimation = FALSE), case$output$error)
    else expect_identical(metaUI:::pcurve(case$input, effect.estimation = FALSE), case$output)
  }
  expect_identical(getOption("scipen"), scipen)
  # Effect estimates take their sign from the declared direction; impossible searches fail.
  rows <- tibble::tibble(name = c("Renamed first", "Renamed last"), aggregated = FALSE,
    es = "mod$dEstimate", LCL = NA_character_, UCL = NA_character_, k = "mod$kAnalyzed",
    code = unname(metaUI:::metaUI_default_code[c("P-Curve (first value)", "P-Curve (last value)")]))
  run <- function(yi, direction) {
    y <- data.frame(study = sprintf("S%02d", seq_along(yi)), id = 1L, yi = yi, vi = .04, N = 100)
    fit(prepare_data(y, "study", "yi", variance = "vi", es_id = "id", sample_size = "N", direction = direction), rows)$table
  }
  yi <- seq(.45, 1, length.out = 30)
  positive <- run(yi, "positive")
  expect_true(all(positive$status == "ok") && all(positive$es > 0))
  expect_identical(run(-yi, "negative")$es, -positive$es)
  expect_equal(run(-yi, "positive")$status, c("unsupported", "unsupported"))
  bunched <- run(c(seq(.405, .415, length.out = 57), rep(.6, 3)), "positive")
  expect_equal(bunched$status, c("failed", "failed"))
  expect_match(bunched$reason, "below zero")
})

test_that("the Bayesian grid posterior agrees with an independent adaptive integration", {
  # Marginal posterior of tau (mu integrated out under its flat prior), by stats::integrate on geometric segments.
  reference <- function(y, sigma, s) {
    logp <- function(t) vapply(t, function(tt) { w <- 1 / (sigma^2 + tt^2); m <- sum(w * y) / sum(w)
      -.5 * (tt / s)^2 + .5 * sum(log(w)) - .5 * log(sum(w)) - .5 * sum(w * (y - m)^2) }, numeric(1))
    brk <- c(0, 10^seq(-6, 2, by = .25)); c0 <- max(logp(brk))
    dens <- function(t) exp(logp(t) - c0)
    seg <- function(f, upper = Inf) sum(vapply(seq_len(length(brk) - 1), function(i) if (brk[i] >= upper) 0 else
      integrate(f, brk[i], min(brk[i + 1], upper), rel.tol = 1e-10, abs.tol = 0)$value, numeric(1)))
    z <- seg(dens)
    cdf <- function(q) seg(function(t) dens(t) * vapply(t, function(tt) { w <- 1 / (sigma^2 + tt^2)
      pnorm((q - sum(w * y) / sum(w)) * sqrt(sum(w))) }, numeric(1))) / z
    r <- range(y) + c(-1, 1) * 3 * max(sigma)
    list(mu = vapply(c(.025, .5, .975), function(a) uniroot(function(q) cdf(q) - a, r, tol = 1e-12)$root, numeric(1)),
      tau = vapply(c(.025, .5, .975), function(a) exp(uniroot(function(lt) seg(dens, exp(lt)) / z - a, log(c(1e-6, 100)), tol = 1e-12)$root), numeric(1)))
  }
  cases <- list(
    list(y = c(-.2, .1, .4, .7), sigma = c(.1, .15, .2, .25), s = .5),
    list(y = c(.3, .1, .9, -.4, .2), sigma = c(.01, .1, .3, 1, .05), s = .5),   # SE ratio 1:100
    list(y = c(.2, .25, .22, 1.8, .19, .3), sigma = rep(.1, 6), s = .025))     # outlier, prior far below the data
  for (case in cases) {
    grid <- metaUI:::metaUI_bayesian_grid(case$y, case$sigma, case$s); ref <- reference(case$y, case$sigma, case$s)
    expect_lt(max(abs(grid$qposterior(mu.p = c(.025, .5, .975)) - ref$mu)) / grid$summary["sd", "mu"], 1e-6)
    expect_lt(max(abs(grid$qposterior(tau.p = c(.025, .5, .975)) - ref$tau)) / grid$summary["sd", "tau"], 1e-3)
  }
  o <- metaUI:::metaUI_bayesian_options(list(enabled = TRUE), "SMD")
  result <- fit(prepared(), metaUI:::metaUI_bayesian_spec(o))
  expect_identical(result$table$status, "ok")
  expect_equal(result$table$k, 8)
  expect_match(metaUI:::metaUI_interval_assessment(result$table, .5)$interval, "credible")
  expect_error(metaUI:::metaUI_bayesian_options(list(tau_scale = -1), "SMD"), "positive")
})

test_that("failed fits and missing intervals never look like estimates", {
  broken <- metaui_default_models()[1, ]; broken$code <- 'stop("reference failure")'
  r <- fit(prepared(), broken)$table
  expect_equal(c(r$status, r$reason), c("failed", "reference failure"))
  infinite <- metaui_default_models()[1, ]; infinite$UCL <- "Inf"
  r <- fit(prepared(), infinite)$table
  expect_equal(r$status, "failed"); expect_true(is.na(r$es) && is.na(r$fit_es))
  missing <- metaui_model("No interval", fit = metaUI_rve_fit(df), extract = "robu", LCL = as.numeric(NA), UCL = as.numeric(NA))
  r <- fit(prepared(), missing)$table
  expect_false(identical(r$status, "ok"))
  expect_true(is.na(r$es))
  # Too few studies for RVE's small-sample correction: a warning the visitor reads as "unreliable".
  expect_warning(rve <- metaUI:::metaUI_rve_fit(prepared(fixture()[1:6, ])), "below 4")
  expect_match(metaUI:::metaUI_visitor_message("Small-sample degrees of freedom below 4 (df = 1.6)"), "unreliable")
})

test_that("every default model gives a 90% interval nested in its 95% interval, assessed against strict bounds", {
  set.seed(4)
  x <- prepare_data(data.frame(study = rep(1:25, each = 2), es = rnorm(50, .25, .3), se = runif(50, .1, .3)), "study", "es", se = "se", direction = "positive")
  t <- metaUI:::metaUI_fit_models(x, metaui_default_models())$table
  expect_identical(t$status, rep("ok", nrow(t)))
  expect_true(all(t$LCL < t$LCL90 & t$LCL90 < t$es & t$es < t$UCL90 & t$UCL90 < t$UCL))
  agg <- metaUI:::metaUI_aggregate(x, .6)
  mod <- puniform::puni_star(yi = agg$metaUI__effect_size, vi = agg$metaUI__variance, alpha = .05, side = "right", method = "ML", boot = FALSE)
  expect_equal(metaUI:::metaUI_puni_star_interval(mod, agg, .95), c(mod$ci.lb, mod$ci.ub), tolerance = 1e-3)
  intervals <- data.frame(Model = letters[1:6], status = c(rep("ok", 5), "failed"),
    LCL90 = c(-.1, .21, -.4, -.2, .05, NA), UCL90 = c(.1, .4, -.21, .2, .1, NA))
  a <- metaUI:::metaUI_interval_assessment(intervals, .2)
  expect_equal(a$assessment, c("Interval within bounds", "Exceeds positive bound", "Exceeds negative bound", "Inconclusive", "Interval within bounds", "Not assessed"))
  # Correlations and ratios are judged on their own scales.
  z <- intervals; z$LCL90 <- atanh(intervals$LCL90); z$UCL90 <- atanh(intervals$UCL90)
  expect_identical(metaUI:::metaUI_interval_assessment(intervals, .2, "r")$assessment, metaUI:::metaUI_interval_assessment(z, atanh(.2))$assessment)
  ratios <- data.frame(Model = c("a", "b", "c", "d"), status = "ok", LCL90 = c(.85, 1.3, .5, .4), UCL90 = c(1.2, 1.5, .7, 1.1))
  expect_equal(metaUI:::metaUI_interval_assessment(ratios, 1.25, "OR")$assessment, c("Interval within bounds", "Exceeds upper bound", "Exceeds lower bound", "Inconclusive"))
  expect_equal(metaUI:::metaUI_interval_assessment(ratios, .8, "OR")$assessment, metaUI:::metaUI_interval_assessment(ratios, 1.25, "OR")$assessment)
  # The 95% interval is never used in its place.
  expect_identical(metaUI:::metaUI_interval_assessment(data.frame(Model = "a", status = "ok", LCL = -.1, UCL = .1), .2)$assessment, "Not assessed")
})

test_that("the session cache returns a fit only for identical data, models and settings", {
  env <- new.env(parent = asNamespace("metaUI"))
  env$count <- new.env(); env$count$n <- 0L
  cache_factory <- metaUI:::metaUI_fit_cache; environment(cache_factory) <- env
  fitter <- metaUI:::metaUI_fit_models; environment(fitter) <- env; env$metaUI_fit_models <- fitter
  cache <- cache_factory(3)
  model <- metaui_default_models()[1, ]
  model$code <- 'count$n <- count$n + 1L; list(b = mean(df$metaUI__effect_size), ci.lb = -.1, ci.ub = 1, k = nrow(df))'
  d <- prepared()
  expect_false(cache(d, model)$cache_hit); expect_true(cache(d, model)$cache_hit)
  expect_equal(env$count$n, 1L)
  changed <- list(effect = d, variance = d, attribute = d, direction = d)
  changed$effect$metaUI__effect_size[1] <- .123
  changed$variance$metaUI__variance[1] <- .05; changed$variance$metaUI__se[1] <- sqrt(.05)
  attr(changed$attribute, "new_provenance") <- "changed"
  changed$direction$metaUI__direction <- "negative"
  for (altered in changed) expect_false(cache(altered, model)$cache_hit)
  expect_false(cache(d, model, .5)$cache_hit)
  expect_false(cache(d, model, .5, "first")$cache_hit)
  edited <- model; edited$code <- paste0(edited$code, " # author edit")
  expect_false(cache(d, edited)$cache_hit)
  # Diagnostics reuse a fit only when the code, data and orientation are the same.
  models <- metaui_default_models()[1:2, ]; result <- fit(d, models)
  expect_identical(metaUI:::metaUI_reuse_fit(result, models, metaUI:::metaUI_code_multilevel, d, function() stop("unexpected refit")), result$fits[[1]])
  other <- d; other$metaUI__effect_size[1] <- .4
  expect_identical(metaUI:::metaUI_reuse_fit(result, models, metaUI:::metaUI_code_multilevel, other, function() "fallback"), "fallback")
})

test_that("the shipped CC-BY example keeps its membership and reproduces the source's reference fit", {
  root <- system.file("examples", "dannheim", package = "metaUI")
  x <- read.csv(file.path(root, "mental-health.csv"))
  provenance <- jsonlite::read_json(file.path(root, "provenance.json"), simplifyVector = TRUE)
  expect_setequal(x$row_uid, provenance$member_ids)
  d <- prepare_data(x, "study", "g", se = "se_g", es_id = "row_uid", es_type = "SMD")
  env <- new.env(); sys.source(file.path(root, "models.R"), env)
  expect_equal(env$models_to_run[1:7, names(metaui_default_models())], metaui_default_models())
  actual <- metaUI:::metaUI_fit_models(d, env$models_to_run[8, ])$table
  reference <- metafor::rma(yi = x$g, sei = x$se_g, method = "REML", test = "knha")
  expect_equal(c(actual$fit_es, actual$fit_LCL, actual$fit_UCL), c(as.numeric(reference$b), reference$ci.lb, reference$ci.ub), tolerance = 1e-8)
  expect_lt(abs(actual$es - as.numeric(provenance$gate$replicated_r)), 5e-5)
})
