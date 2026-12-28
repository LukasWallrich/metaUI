# The default estimators agree with their reference packages; failures never look like estimates.
skip_without_app_packages()

test_that("multilevel (CHE), RVE and one-effect random-effects models match metafor and robumeta", {
  x <- fixture(); d <- prepared(x); res <- fit(d); r <- res$table
  V <- metafor::vcalc(vi, cluster = study, obs = id, rho = .6, data = x)
  ref <- metafor::rma.mv(yi, V = V, random = ~ 1 | study/id, data = x, method = "REML", test = "t", dfs = "contain", sparse = TRUE)
  rve <- robumeta::robu(yi ~ 1, data = x, studynum = study, var.eff.size = vi, rho = .6, small = TRUE)
  expect_equal(r$status, c("ok", "ok"))
  expect_equal(c(r$fit_es, r$fit_LCL, r$PI_LCL[1]), c(as.numeric(ref$b), as.numeric(rve$reg_table$b.r), ref$ci.lb, rve$reg_table$CI.L, as.numeric(predict(ref)$pi.lb)), tolerance = 1e-8)
  rve3 <- robumeta::robu(yi ~ 1, data = x, studynum = study, var.eff.size = vi, rho = .3, small = TRUE)
  expect_equal(metaUI:::metaUI_fit_models(d, metaui_default_models()[2, ], correlation = .3)$table$fit_LCL, rve3$reg_table$CI.L, tolerance = 1e-8)
  at80 <- metaUI:::metaUI_fit_models(d, metaui_default_models()[1, ], prediction_level = 80)$table
  expect_equal(c(at80$PI_UCL, at80$LCL), c(as.numeric(predict(ref, level = 80)$pi.ub), r$LCL[1]), tolerance = 1e-8)
  model <- metaUI:::metaUI_multilevel_fit(d); W <- solve(as.matrix(model$V)); X <- model.matrix(model)
  P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
  het <- metaUI:::metaUI_heterogeneity(res$components[[1]], d)
  expect_null(res$fits[[1]])
  expect_equal(c(het$I2, het$I2_study + het$I2_effect), rep(100 * sum(model$sigma2) / (sum(model$sigma2) + (model$k - model$p) / sum(diag(P))), 2), tolerance = 1e-10)
  # One effect per study defaults to metafor's random-effects model with Hartung-Knapp.
  set.seed(2); ind <- data.frame(study = paste0("S", 1:12), yi = rnorm(12, .3, .2), vi = runif(12, .01, .05))
  d1 <- prepare_data(ind, "study", "yi", variance = "vi", direction = "unspecified"); m1 <- metaui_default_models(one_effect_per_study = TRUE)
  res1 <- metaUI:::metaUI_fit_models(d1, m1[1, ]); ref1 <- metafor::rma.uni(ind$yi, ind$vi, method = "REML", test = "knha")
  het1 <- metaUI:::metaUI_heterogeneity(res1$components[[1]], d1)
  expect_identical(m1$name[1], "Random-Effects Model")
  expect_equal(c(unname(unlist(res1$table[1, c("es", "LCL", "UCL")])), het1$study_variance, het1$I2),
    c(as.numeric(ref1$b), ref1$ci.lb, ref1$ci.ub, ref1$tau2, ref1$I2), tolerance = 1e-8)
  # Above 250 effects the multilevel model switches to sparse matrices without changing the estimates.
  set.seed(2)
  large <- prepare_data(data.frame(study = rep(1:130, each = 2), id = rep(1:2, 130), yi = rnorm(260, .2, .2), vi = .02), "study", "yi", variance = "vi", es_id = "id", direction = "unspecified")
  sparse <- metaUI:::metaUI_multilevel_fit(large)
  dense <- metafor::rma.mv(large$metaUI__effect_size, V = metafor::vcalc(large$metaUI__variance, cluster = large$metaUI__study_id, obs = large$metaUI__effect_id, rho = .6),
    random = ~ 1 | metaUI__study_id/metaUI__effect_id, data = large, test = "t", dfs = "contain", method = "REML", sparse = FALSE)
  expect_true(sparse$sparse)
  expect_equal(c(sparse$b, sparse$sigma2), c(dense$b, dense$sigma2), tolerance = 1e-6)
})

test_that("the direct sparse sampling covariance matches vcalc() and falls back to it otherwise", {
  # Studies of 1 to 12 effects with uneven variances, interleaved rows, and effect ids that repeat across studies.
  set.seed(4)
  k <- sample(c(1:4, 12), 150, replace = TRUE)
  df <- data.frame(metaUI__study_id = sprintf("S%03d", rep(seq_along(k), k)), metaUI__effect_id = sequence(k))
  df <- df[sample(nrow(df)), ]
  df$metaUI__variance <- exp(runif(nrow(df), log(.001), log(.5))); df$metaUI__effect_size <- rnorm(nrow(df), .2, .3)
  ref_v <- function(df, rho) metafor::vcalc(df$metaUI__variance, cluster = df$metaUI__study_id, obs = df$metaUI__effect_id, rho = rho, sparse = nrow(df) > 250)
  for (rho in c(.05, .6, .95)) {
    got <- metaUI:::metaUI_che_vcov(df, rho); ref <- ref_v(df, rho)
    expect_false(is.null(metaUI:::metaUI_che_vcov_sparse(df$metaUI__variance, df$metaUI__study_id, df$metaUI__effect_id, rho)))
    expect_identical(attributes(got)[c("class", "Dim", "Dimnames", "i", "p")], attributes(ref)[c("class", "Dim", "Dimnames", "i", "p")])
    expect_lt(max(abs(got@x - ref@x) / abs(ref@x)), 1e-13)
  }
  attr(df, "metaUI_correlation") <- .6
  expect_identical(metaUI:::metaUI_che_vcov(df), metaUI:::metaUI_che_vcov(df, .6))
  # Shuffled rows give the shuffled matrix, and the fit agrees with the vcalc() fit in either order.
  o <- sample(nrow(df))
  expect_equal(metaUI:::metaUI_che_vcov(df[o, ], .6), metaUI:::metaUI_che_vcov(df, .6)[o, o], tolerance = 0)
  parts <- function(m) {
    interval <- predict(m)
    c(m$b, m$se, m$ci.lb, m$ci.ub, interval$pi.lb, interval$pi.ub, m$sigma2)
  }
  for (rows in list(seq_len(nrow(df)), o)) {
    d <- df[rows, ]; attr(d, "metaUI_correlation") <- .6
    reference <- metafor::rma.mv(d$metaUI__effect_size, V = ref_v(d, .6), random = ~ 1 | metaUI__study_id/metaUI__effect_id,
      data = d, test = "t", dfs = "contain", method = "REML", sparse = TRUE)
    expect_lt(max(abs(parts(metaUI:::metaUI_multilevel_fit(d)) - parts(reference))), 1e-9)
  }
  # Every other input gets vcalc()'s own result, warnings and errors.
  outcome <- function(expr) {
    warnings <- character()
    value <- tryCatch(withCallingHandlers(expr, warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") }),
      error = function(e) paste("Error:", conditionMessage(e)))
    list(value, warnings)
  }
  dup <- df; dup$metaUI__effect_id[dup$metaUI__study_id == dup$metaUI__study_id[1]] <- 1L
  na_var <- df; na_var$metaUI__variance[3] <- NA
  zero_var <- df; zero_var$metaUI__variance[3] <- 0
  numeric_ids <- data.frame(metaUI__study_id = rep(c(1e15, 1e15 + 1), 126),
    metaUI__effect_id = seq_len(252), metaUI__variance = .04)
  cases <- list(list(numeric_ids, .6), list(df, 0), list(df, 1), list(df, 1 - .Machine$double.eps), list(df, matrix(.6)), list(df, -.2), list(df, c(.3, .6)), list(df, NA_real_), list(dup, .6),
    list(na_var, .6), list(zero_var, .6), list(df[1:200, ], .6))
  for (case in cases) {
    if (nrow(case[[1]]) > 250) expect_null(metaUI:::metaUI_che_vcov_sparse(case[[1]]$metaUI__variance, case[[1]]$metaUI__study_id, case[[1]]$metaUI__effect_id, case[[2]]))
    expect_identical(outcome(metaUI:::metaUI_che_vcov(case[[1]], case[[2]])), outcome(ref_v(case[[1]], case[[2]])))
  }
  expect_true(any(lengths(lapply(cases, function(case) outcome(ref_v(case[[1]], case[[2]]))[[2]])) > 0))
  # One study with 1,200 effects: vcalc() needed 125 MB and 52 s; the direct build about 55 MB for a 17 MB result.
  set.seed(5)
  block <- data.frame(metaUI__study_id = rep(c("a", "b"), c(1200, 2)), metaUI__effect_id = seq_len(1202), metaUI__variance = runif(1202, .01, .1))
  peak_mb <- function() gc()["Vcells", "max used"] * 8 / 2^20
  invisible(gc(reset = TRUE)); base <- peak_mb()
  V <- metaUI:::metaUI_che_vcov(block, .6)
  expect_lt(peak_mb() - base, 90)
  s <- sqrt(block$metaUI__variance[1:1200]); expected <- .6 * outer(s, s); diag(expected) <- block$metaUI__variance[1:1200]
  expect_equal(as.matrix(V[1:1200, 1:1200]), expected, tolerance = 1e-14)
  expect_identical(Matrix::nnzero(V), 1440004L)
})

test_that("the study-by-study RVE gives robumeta::robu()'s estimates without effects-by-effects matrices", {
  same <- function(x, rho, X = NULL, label) {
    ref <- if (is.null(X)) robumeta::robu(yi ~ 1, data = x, studynum = study, var.eff.size = vi, rho = rho, small = TRUE)
      else robumeta::robu(yi ~ z, data = x, studynum = study, var.eff.size = vi, rho = rho, small = TRUE)
    got <- if (is.null(X)) metaUI:::metaUI_rve_ce(x$yi, x$vi, x$study, rho) else metaUI:::metaUI_rve_ce(x$yi, x$vi, x$study, rho, X)
    cols <- c("b.r", "SE", "t", "dfs", "prob", "CI.L", "CI.U")
    expect_equal(unname(as.matrix(got$reg_table[cols])), unname(as.matrix(ref$reg_table[cols])), tolerance = 1e-10, label = label)
    expect_equal(c(got$mod_info$tau.sq, got$mod_info$I.2, sum(got$k), got$N), c(ref$mod_info$tau.sq, ref$mod_info$I.2, sum(ref$k), ref$N), tolerance = 1e-10, label = label)
    expect_identical(got$reg_table$sig, ref$reg_table$sig, label = label)
  }
  for (seed in 1:6) {
    set.seed(seed)
    n_studies <- c(3, 8, 25, 60, 12, 40)[seed]
    k <- sample(1:6, n_studies, replace = TRUE)
    x <- data.frame(study = sample(sprintf("S%03d", seq_len(n_studies)))[rep(seq_len(n_studies), k)])
    x$yi <- rnorm(nrow(x), .2, c(.02, .3)[seed %% 2 + 1]); x$vi <- runif(nrow(x), .005, .08); x$z <- rnorm(nrow(x))
    for (rho in c(0, .6, .9)) same(x, rho, label = paste("seed", seed, "rho", rho))
    if (n_studies > 5) same(x, .6, cbind(X.Intercept. = 1, z = x$z), label = paste("covariate, seed", seed))
  }
  # Memory grows linearly: 5,000 effects in 3,000 studies would need 190 MB for one effects-by-effects
  # matrix and 69 MB for an effects-by-studies one; the whole fit stays far below either.
  set.seed(9)
  big <- data.frame(study = rep(seq_len(3000), c(rep(1, 2000), rep(3, 1000))))
  big$yi <- rnorm(nrow(big), .1, .2); big$vi <- runif(nrow(big), .01, .05)
  # Peak vector memory in MB, read by column name: gc() adds a "limit (Mb)" column where R has a memory limit.
  peak_mb <- function() gc()["Vcells", "max used"] * 8 / 2^20
  invisible(gc(reset = TRUE)); base <- peak_mb()
  big_fit <- metaUI:::metaUI_rve_ce(big$yi, big$vi, big$study, .6)
  expect_lt(peak_mb() - base, 40)
  expect_true(is.finite(big_fit$reg_table$dfs) && big_fit$reg_table$dfs > 100)
  expect_identical(environment(big_fit$ml), baseenv())
  expect_lt(length(serialize(big_fit, NULL)), 50000L)
  # The app's fit: same object parts, read the same way, and printable with robumeta's method.
  d <- prepared(fixture())
  fit <- metaUI:::metaUI_rve_fit(d)
  expect_s3_class(fit, "robu")
  expect_output(print(fit), "RVE: Correlated Effects Model")
})

test_that("directional models need a declared direction and match puniform and weightr on oriented data", {
  m <- metaui_default_models()
  expect_equal(fit(prepared(), m[4:5, ])$table$status, c("unsupported", "unsupported"))
  x <- fixture(); x$yi <- x$yi + .45
  d <- prepared(x, direction = "positive"); a <- metaUI:::metaUI_aggregate(d)
  plus <- fit(d, m[4:5, ])$table
  # On these eight studies weightr cannot compute every standard error ("NaNs produced"), so the
  # selection model fails with no estimate; identified fits are compared in test-selection-egger.R.
  ref_s <- suppressWarnings(weightr::weightfunct(a$metaUI__effect_size, a$metaUI__variance, steps = c(.025, 1), fe = FALSE))
  expect_false(all(is.finite(c(ref_s$adj_se, ref_s$unadj_se))))
  expect_identical(plus$status[2], "failed")
  expect_match(plus$reason[2], "Hessian is not positive definite|not maximised")
  expect_true(is.na(plus$fit_es[2]))
  if (requireNamespace("puniform", quietly = TRUE)) {
    ref_p <- puniform::puni_star(yi = a$metaUI__effect_size, vi = a$metaUI__variance, alpha = .05, side = "right", method = "ML", boot = FALSE)
    expect_equal(plus$fit_es[1], ref_p$est, tolerance = 1e-8)
    expect_equal(metaUI:::metaUI_puni_star_interval(ref_p, a, .95), c(ref_p$ci.lb, ref_p$ci.ub), tolerance = 1e-3)
  }
  x$yi <- -x$yi; renamed <- m[4:5, ]; renamed$name <- c("My p-uniform", "My selection model")
  minus <- fit(prepared(x, direction = "negative"), renamed)$table
  expect_equal(minus$status, plus$status)
  expect_equal(c(minus$es, minus$LCL), c(-plus$es, -plus$UCL), tolerance = 1e-8)
})

test_that("vectorized ML p-uniform* matches puniform::puni_star across sides, alpha, and edge cases", {
  skip_if_not_installed("puniform")
  fields <- c("est", "ci.lb", "ci.ub", "L.0", "pval.0", "tau2", "tau2.lb", "tau2.ub", "L.het", "pval.het", "ksig", "k")
  check_case <- function(yi, vi, side = "right", alpha = 0.05) {
    df <- data.frame(metaUI__effect_size = yi, metaUI__variance = vi)
    ref <- suppressWarnings(puniform::puni_star(yi = yi, vi = vi, alpha = alpha, side = side, method = "ML", boot = FALSE))
    got <- suppressWarnings(metaUI:::metaUI_puni_star_fit(df, alpha = alpha, side = side))
    expect_s3_class(got, "puni_staroutput")
    expect_lt(length(serialize(got, NULL)), 20000L)
    for (f in fields) {
      if (is.na(ref[[f]])) expect_true(is.na(got[[f]]), info = f)
      else expect_equal(got[[f]], ref[[f]], tolerance = 1e-10, info = f)
    }
    if (is.finite(ref$ci.lb) && is.finite(ref$ci.ub)) {
      expect_equal(metaUI:::metaUI_puni_star_interval(got, df, level = .95, alpha = alpha),
        c(ref$ci.lb, ref$ci.ub), tolerance = 1e-6)
    }
    got
  }
  set.seed(42)
  yi_het <- rnorm(20, 0.4, 0.25); vi_het <- runif(20, 0.01, 0.08)
  check_case(yi_het, vi_het, side = "right", alpha = 0.05)
  check_case(-yi_het, vi_het, side = "left", alpha = 0.05)
  check_case(yi_het, vi_het, side = "right", alpha = 0.10)
  check_case(rnorm(12, 0.5, 0.01), rep(0.05, 12), side = "right", alpha = 0.05) # tau2 = 0 boundary
  check_case(rep(-0.1, 10) + rnorm(10, 0, 0.05), rep(0.05, 10))                  # 0 significant studies
  check_case(rep(1.2, 10) + rnorm(10, 0, 0.05), rep(0.02, 10))                   # all significant studies
  check_case(rep(0.3, 10), rep(0.04, 10))                                        # constant yi (NA upper CI)
  # Legacy puniform::puni_star() specs still resolve to the built-in P-uniform star role.
  legacy_spec <- metaui_model("Legacy P-uniform", aggregated = TRUE,
    fit = puniform::puni_star(yi = df$metaUI__effect_size, vi = df$metaUI__variance, alpha = .05, side = "right", method = "ML", boot = FALSE),
    es = mod$est, LCL = mod$ci.lb, UCL = mod$ci.ub, k = mod$k)
  expect_identical(metaUI:::metaUI_model_role(legacy_spec), "P-uniform star")
  # Edge guards for metaUI_puni_star_fit() and metaUI_puni_star_interval().
  expect_error(metaUI:::metaUI_puni_star_fit(data.frame(metaUI__effect_size = 0.2, metaUI__variance = 0.04)), "at least two")
  df_small <- data.frame(metaUI__effect_size = (1:6) / 10, metaUI__variance = rep(0.04, 6))
  fit_a10 <- suppressWarnings(metaUI:::metaUI_puni_star_fit(df_small, alpha = 0.10))
  # Default interval extraction must inherit the fit's alpha = 0.10 rather than silently profiling 0.05.
  expect_equal(metaUI:::metaUI_puni_star_interval(fit_a10, df_small),
    metaUI:::metaUI_puni_star_interval(fit_a10, df_small, level = .90, alpha = 0.10), tolerance = 1e-12)
  expect_gt(abs(metaUI:::metaUI_puni_star_interval(fit_a10, df_small)[1] -
    metaUI:::metaUI_puni_star_interval(fit_a10, df_small, level = .90, alpha = 0.05)[1]), 0.05)
  expect_error(metaUI:::metaUI_puni_star_interval(fit_a10, df_small, alpha = NA_real_), "alpha")
  expect_error(metaUI:::metaUI_puni_star_interval(fit_a10, df_small, level = NA_real_), "level")
  expect_identical(metaUI:::metaUI_puni_star_interval(list(est = NA_real_, tau2 = 0),
    data.frame(metaUI__effect_size = c(0.2, 0.3), metaUI__variance = c(0.04, 0.05))), c(NA_real_, NA_real_))
})

test_that("PET-PEESE matches WLS and reports PEESE only when PET's intercept shows an effect", {
  models <- metaui_default_models()[6:7, ]; se <- seq(.05, .4, length.out = 20)
  make <- function(yi, dir) prepare_data(data.frame(study = paste0("S", seq_along(yi)), yi = yi, vi = se^2), "study", "yi", variance = "vi", direction = dir)
  yi <- .5 + rep(c(-.05, .05), 10)
  genuine <- metaUI:::metaUI_fit_models(make(yi, "positive"), models)$table
  pet_fit <- lm(yi ~ se, weights = 1 / se^2)
  expect_equal(genuine$pet_intercept_p[1], pt(summary(pet_fit)$coefficients[1, "t value"], pet_fit$df.residual, lower.tail = FALSE))
  expect_identical(genuine$Model[genuine$pet_peese_selected], "Precision Effect Estimate using Standard Error")
  null <- metaUI:::metaUI_fit_models(make(2 * se + rep(c(-.05, .05), 10), "unspecified"), models)$table
  expect_identical(null$Model[null$pet_peese_selected], "Precision Effect Test")
})

test_that("trim-and-fill and Egger's test reproduce meta's estimators", {
  skip_if_not_installed("meta", "8.5.0")
  y <- c(-.7, -.3, -.2, .1, .4, .6, 1.2); se <- c(.1, .15, .2, .25, .3, .35, .4)
  m <- meta::metagen(y, se, common = FALSE, method.tau = "ML", method.random.ci = "HK")
  a <- meta::trimfill(m); b <- metaUI:::metaUI_trimfill(data.frame(metaUI__effect_size = y, metaUI__se = se))
  expect_equal(c(as.numeric(b$b), b$ci.lb, b$ci.ub, b$k0, b$left), c(a$TE.random, a$lower.random, a$upper.random, sum(a$trimfill), a$left), tolerance = 1e-8)
  # Ties at the centre and the iteration limit follow meta too.
  ties <- c(-1, -1, 0, 0, 1, 1); tse <- sqrt(seq(.01, .1, length.out = 6))
  at <- meta::trimfill(meta::metagen(ties, tse, common = FALSE, method.tau = "ML", method.random.ci = "HK"), n.iter.max = 1L)
  bt <- metaUI:::metaUI_trimfill(data.frame(metaUI__effect_size = ties, metaUI__se = tse), n.iter.max = 1L)
  expect_equal(c(bt$k0, as.numeric(bt$b)), c(sum(at$trimfill), at$TE.random), tolerance = 1e-8)
  ae <- meta::metabias(m, k.min = 3, method.bias = "Egger"); be <- metaUI:::metaUI_egger(y, se)
  expect_equal(c(unname(be$estimate), be$statistic, be$p.value), c(unname(ae$estimate), unname(ae$statistic), ae$p.value), tolerance = 1e-8)
  expect_error(metaUI:::metaUI_egger(y, rep(.2, length(y))), "same precision")
})

test_that("p-curve takes the declared direction, never imputes N, and keeps the reference results", {
  x <- fixture(); x$yi <- rep(c(.35, .2, -.3, .2), 4)
  expect_error(metaUI:::metaUI_pcurve_data(prepared(x)), "explicit effect direction")
  plus <- metaUI:::metaUI_pcurve_data(prepared(x, direction = "positive"))
  expect_true(all(plus$TE > 0) && all(is.na(plus$n)))
  expect_error(metaUI:::metaUI_pcurve_data(prepared(x, direction = "positive"), require_N = TRUE), "valid N")
  x$yi <- -x$yi; expect_identical(metaUI:::metaUI_pcurve_data(prepared(x, direction = "negative")), plus)
  # The first- and last-value variants take each study's first or last effect.
  two <- prepare_data(data.frame(study = rep(c("A", "B", "C"), each = 2), yi = c(.5, .7, .6, .8, .55, .9), vi = .01), "study", "yi", variance = "vi", direction = "positive")
  expect_equal(list(metaUI:::metaUI_pcurve_data(two)$TE, metaUI:::metaUI_pcurve_data(two, "last")$TE), list(c(.5, .6, .55), c(.7, .8, .9)))
  reference <- readRDS(test_path("fixtures", "pcurve-before.rds"))
  pdf(NULL); on.exit(dev.off(), add = TRUE); scipen <- getOption("scipen")
  for (case in reference$cases) {
    if (!is.null(case$output$error)) expect_error(metaUI:::pcurve(case$input, effect.estimation = FALSE), case$output$error)
    else expect_identical(metaUI:::pcurve(case$input, effect.estimation = FALSE), case$output)
  }
  expect_identical(getOption("scipen"), scipen)
  row <- tibble::tibble(name = "P-Curve", aggregated = FALSE, es = "mod$dEstimate", LCL = NA_character_, UCL = NA_character_,
    k = "mod$kAnalyzed", code = unname(metaUI:::metaUI_default_code["P-Curve (first value)"]))
  run <- function(yi, dir) fit(prepare_data(data.frame(study = sprintf("S%02d", seq_along(yi)), id = 1L, yi = yi, vi = .04, N = 100),
    "study", "yi", variance = "vi", es_id = "id", sample_size = "N", direction = dir), row)$table
  yi <- seq(.45, 1, length.out = 30); pos <- run(yi, "positive")
  expect_true(pos$status == "ok" && pos$es > 0)
  expect_identical(c(run(-yi, "negative")$es, run(-yi, "positive")$status), c(-pos$es, "unsupported"))
})

test_that("the Bayesian grid posterior agrees with an independent adaptive integration", {
  y <- c(.3, .1, .9, -.4, .2); sigma <- c(.01, .1, .3, 1, .05); s <- .5
  logp <- function(t) vapply(t, function(tt) { w <- 1 / (sigma^2 + tt^2); m <- sum(w * y) / sum(w)
    -.5 * (tt / s)^2 + .5 * sum(log(w)) - .5 * log(sum(w)) - .5 * sum(w * (y - m)^2) }, numeric(1))
  brk <- c(0, 10^seq(-6, 2, by = .25)); c0 <- max(logp(brk)); dens <- function(t) exp(logp(t) - c0)
  seg <- function(f, upper = Inf) sum(vapply(seq_len(length(brk) - 1), function(i) if (brk[i] >= upper) 0 else
    integrate(f, brk[i], min(brk[i + 1], upper), rel.tol = 1e-10, abs.tol = 0)$value, numeric(1)))
  z <- seg(dens)
  cdf <- function(q) seg(function(t) dens(t) * vapply(t, function(tt) { w <- 1 / (sigma^2 + tt^2)
    pnorm((q - sum(w * y) / sum(w)) * sqrt(sum(w))) }, numeric(1))) / z
  r <- range(y) + c(-1, 1) * 3 * max(sigma)
  ref_mu <- vapply(c(.025, .5, .975), function(a) uniroot(function(q) cdf(q) - a, r, tol = 1e-12)$root, numeric(1))
  ref_tau <- vapply(c(.025, .5, .975), function(a) exp(uniroot(function(lt) seg(dens, exp(lt)) / z - a, log(c(1e-6, 100)), tol = 1e-12)$root), numeric(1))
  grid <- metaUI:::metaUI_bayesian_grid(y, sigma, s)
  expect_lt(max(abs(grid$qposterior(mu.p = c(.025, .5, .975)) - ref_mu)) / grid$summary["sd", "mu"], 1e-6)
  expect_lt(max(abs(grid$qposterior(tau.p = c(.025, .5, .975)) - ref_tau)) / grid$summary["sd", "tau"], 1e-3)
  res <- fit(prepared(), metaUI:::metaUI_bayesian_spec(metaUI:::metaUI_bayesian_options(list(enabled = TRUE), "SMD")))
  expect_identical(c(res$table$status, as.character(res$table$k)), c("ok", "8"))
  expect_match(metaUI:::metaUI_interval_assessment(res$table, .5)$interval, "credible")
  expect_error(metaUI:::metaUI_bayesian_options(list(tau_scale = -1), "SMD"), "positive")
})

test_that("failed fits and missing intervals never look like estimates; bounds assess 90% intervals only", {
  # Every default model gives a 90% interval nested in its 95% interval; equivalence verdicts rest on it.
  set.seed(4)
  x <- prepare_data(data.frame(study = rep(1:25, each = 2), es = rnorm(50, .25, .3), se = runif(50, .1, .3)), "study", "es", se = "se", direction = "positive")
  t <- metaUI:::metaUI_fit_models(x, metaui_default_models())$table
  expect_identical(t$status, rep("ok", nrow(t)))
  expect_true(all(t$LCL < t$LCL90 & t$LCL90 < t$es & t$es < t$UCL90 & t$UCL90 < t$UCL))
  broken <- metaui_default_models()[1, ]; broken$code <- 'stop("reference failure")'
  expect_equal(unlist(fit(prepared(), broken)$table[c("status", "reason")], use.names = FALSE), c("failed", "reference failure"))
  infinite <- metaui_default_models()[1, ]; infinite$UCL <- "Inf"
  r <- fit(prepared(), infinite)$table; expect_true(r$status == "failed" && is.na(r$es) && is.na(r$fit_es))
  missing <- metaui_model("No interval", fit = metaUI_rve_fit(df), extract = "robu", LCL = as.numeric(NA), UCL = as.numeric(NA))
  r <- fit(prepared(), missing)$table; expect_true(!identical(r$status, "ok") && is.na(r$es))
  expect_warning(metaUI:::metaUI_rve_fit(prepared(fixture()[1:6, ])), "below 4")
  ratios <- data.frame(Model = letters[1:4], status = "ok", LCL90 = c(.85, 1.3, .5, .4), UCL90 = c(1.2, 1.5, .7, 1.1))
  expect_equal(metaUI:::metaUI_interval_assessment(ratios, 1.25, "OR")$assessment, c("Interval within bounds", "Exceeds upper bound", "Exceeds lower bound", "Inconclusive"))
  expect_identical(metaUI:::metaUI_interval_assessment(data.frame(Model = "a", status = "ok", LCL = -.1, UCL = .1), .2)$assessment, "Not assessed")
})

test_that("the session cache and fit reuse return a fit only for identical data, models and settings", {
  env <- new.env(parent = asNamespace("metaUI")); env$count <- new.env(); env$count$n <- 0L
  cache_factory <- metaUI:::metaUI_fit_cache; environment(cache_factory) <- env
  fitter <- metaUI:::metaUI_fit_models; environment(fitter) <- env; env$metaUI_fit_models <- fitter
  cache <- cache_factory(3)
  model <- metaui_default_models()[1, ]
  model$code <- 'count$n <- count$n + 1L; list(b = mean(df$metaUI__effect_size), ci.lb = -.1, ci.ub = 1, k = nrow(df))'
  d <- prepared()
  expect_false(cache(d, model)$cache_hit); expect_true(cache(d, model)$cache_hit); expect_equal(env$count$n, 1L)
  changed <- list(effect = d, variance = d, attribute = d, direction = d)
  changed$effect$metaUI__effect_size[1] <- .123
  changed$variance$metaUI__variance[1] <- .05; changed$variance$metaUI__se[1] <- sqrt(.05)
  attr(changed$attribute, "new_provenance") <- "changed"
  changed$direction$metaUI__direction <- "negative"
  # Each change is checked against a cache that still holds the unchanged fit.
  primed <- function(...) { fresh <- cache_factory(3); fresh(d, model, ...); fresh }
  for (altered in changed) expect_false(primed()(altered, model)$cache_hit)
  expect_false(primed()(d, model, .5)$cache_hit)
  expect_false(primed(.5)(d, model, .5, "first")$cache_hit)
  edited <- model; edited$code <- paste0(edited$code, " # author edit")
  expect_false(primed()(d, edited)$cache_hit)
  expect_true(primed(.5, "first")(d, model, .5, "first")$cache_hit)
  models <- metaui_default_models()[1:2, ]; result <- fit(d, models)
  expect_identical(metaUI:::metaUI_reuse_fit(result, models, metaUI:::metaUI_code_multilevel, d, function() stop("unexpected refit")), result$components[[1]])
  other <- d; other$metaUI__effect_size[1] <- .4
  expect_identical(metaUI:::metaUI_reuse_fit(result, models, metaUI:::metaUI_code_multilevel, other, function() "fallback"), "fallback")
  # Custom extractors reading mod$data columns keep the full data frame, and slim aggregates keep metaUI__es_z for P-curve.
  d_coh <- d; d_coh$cohort <- rep(1:4, length.out = nrow(d_coh))
  custom_k <- metaui_default_models()[1, ]; custom_k$k <- "length(unique(mod$data$cohort))"
  expect_identical(metaUI:::metaUI_fit_models(d_coh, custom_k)$table$k, 4)
  pdf(NULL); on.exit(dev.off(), add = TRUE)
  pc_x <- data.frame(study = sprintf("S%02d", 1:20), id = 1L, yi = seq(.45, 1, length.out = 20), vi = .04, N = 100)
  pc_d <- suppressMessages(prepare_data(pc_x, "study", "yi", variance = "vi", es_id = "id", sample_size = "N", direction = "positive"))
  pc_m <- tibble::tibble(name = "P-Curve (first value)", aggregated = TRUE, es = "mod$dEstimate",
    LCL = NA_character_, UCL = NA_character_, k = "mod$kAnalyzed",
    code = unname(metaUI:::metaUI_default_code["P-Curve (first value)"]))
  pc_res <- metaUI:::metaUI_fit_models(pc_d, pc_m, aggregation = "first")
  expect_identical(pc_res$table$status, "ok")
  expect_true("metaUI__es_z" %in% names(pc_res$df_agg))
})

test_that("rows reused from session fits equal a fresh metaUI_fit_models() table, missing values and order included", {
  set.seed(4)
  d <- prepare_data(data.frame(study = rep(1:25, each = 2), es = rnorm(50, .25, .3), se = runif(50, .1, .3)), "study", "es", se = "se", direction = "positive")
  broken <- metaui_default_models()[1, ]; broken$name <- "Broken"; broken$code <- 'stop("reference failure")'
  models <- rbind(metaui_default_models(), broken)
  fresh <- metaUI:::metaUI_fit_models(d, models)$table
  expect_true(any(fresh$pet_peese_selected) && anyNA(fresh$es) && anyNA(fresh$PI_LCL))
  same <- function(table, hits) {
    expect_identical(table$cache_hit, hits)
    expect_identical(table[setdiff(names(table), c("fit_seconds", "cache_hit"))], fresh[setdiff(names(fresh), "fit_seconds")])
  }
  # The cache holds the odd-numbered models in reverse order. Reuse PEESE and fit PET.
  done <- rev(seq(1, nrow(models), by = 2))
  cache <- metaUI:::metaUI_fit_cache(3); cache(d, models[done, ])
  peek <- attr(cache, "peek_model")
  same(metaUI:::metaUI_fit_rows(d, models, peekers = list(peek)), seq_len(nrow(models)) %in% done)
  same(metaUI:::metaUI_fit_rows(d, models), rep(FALSE, nrow(models)))
  # A row is reused only for identical data and settings.
  other <- d; other$metaUI__effect_size[1] <- .4
  expect_false(any(metaUI:::metaUI_fit_rows(other, models[1:2, ], peekers = list(peek))$cache_hit))
  expect_false(any(metaUI:::metaUI_fit_rows(d, models[1:2, ], correlation = .5, peekers = list(peek))$cache_hit))
  # With every row reused, nothing is fitted.
  cache(d, models)
  rows <- metaUI:::metaUI_fit_rows
  environment(rows) <- list2env(list(metaUI_fit_models = function(...) stop("unexpected fit")), parent = asNamespace("metaUI"))
  same(rows(d, models, peekers = list(function(...) NULL, peek)), rep(TRUE, nrow(models)))
})

test_that("the shipped CC-BY example keeps its membership and reproduces the source's reference fit", {
  root <- system.file("examples", "dannheim", package = "metaUI")
  x <- read.csv(file.path(root, "mental-health.csv"))
  provenance <- jsonlite::read_json(file.path(root, "provenance.json"), simplifyVector = TRUE)
  expect_setequal(x$row_uid, provenance$member_ids)
  d <- prepare_data(x, "study", "g", se = "se_g", es_id = "row_uid", es_type = "SMD", direction = "unspecified")
  env <- new.env(); sys.source(file.path(root, "models.R"), env)
  expect_equal(env$models_to_run[1:7, names(metaui_default_models())], metaui_default_models())
  actual <- metaUI:::metaUI_fit_models(d, env$models_to_run[8, ])$table
  reference <- metafor::rma(yi = x$g, sei = x$se_g, method = "REML", test = "knha")
  expect_equal(c(actual$fit_es, actual$fit_LCL, actual$fit_UCL), c(as.numeric(reference$b), reference$ci.lb, reference$ci.ub), tolerance = 1e-8)
  expect_lt(abs(actual$es - as.numeric(provenance$gate$replicated_r)), 5e-5)
})

test_that("metaUI_fit_models() and metaUI_fit_cache() report progress only on cache misses", {
  d <- prepared()
  models <- metaui_default_models()[1:2, ]
  seen <- character()
  cache <- metaUI:::metaUI_fit_cache(2L)
  cb <- function(i, total, name) seen <<- c(seen, sprintf("%d/%d:%s", i, total, name))
  first <- cache(d, models, progress = cb)
  expect_false(first$cache_hit)
  expect_identical(seen, paste0(1:2, "/2:", models$name))
  seen <- character()
  second <- cache(d, models, progress = cb)
  expect_true(second$cache_hit)
  expect_identical(seen, character())
})

test_that("pure-R Woodbury CHE and univariate ML/REML solvers match metafor and support predict, heterogeneity and LOO", {
  x <- fixture(); d <- prepared(x)
  ref_che <- metaUI:::metaUI_multilevel_fit(d, rho = .6)
  fast_che <- metaUI:::metaUI_che_reml_fast(d, rho = .6)
  expect_s3_class(fast_che, c("metaUI_che", "rma.mv", "rma"))
  expect_equal(c(as.numeric(fast_che$b), fast_che$se, fast_che$ci.lb, fast_che$ci.ub, fast_che$QE, fast_che$QEp),
    c(as.numeric(ref_che$b), ref_che$se, ref_che$ci.lb, ref_che$ci.ub, ref_che$QE, ref_che$QEp), tolerance = 1e-6)
  expect_equal(fast_che$sigma2, ref_che$sigma2, tolerance = 1e-5)
  p_ref <- stats::predict(ref_che, level = 80); p_fast <- stats::predict(fast_che, level = 80)
  expect_equal(c(p_fast$ci.lb, p_fast$ci.ub, p_fast$pi.lb, p_fast$pi.ub),
    c(p_ref$ci.lb, p_ref$ci.ub, p_ref$pi.lb, p_ref$pi.ub), tolerance = 1e-6)
  expect_equal(metaUI:::metaUI_heterogeneity(fast_che, d)$I2, metaUI:::metaUI_heterogeneity(ref_che, d)$I2, tolerance = 1e-5)
  loo_ref <- metaUI:::metaUI_loo_blocks(ref_che, d, c(as.numeric(ref_che$b), ref_che$ci.lb, ref_che$ci.ub))
  loo_fast <- metaUI:::metaUI_loo_blocks(fast_che, d, c(as.numeric(fast_che$b), fast_che$ci.lb, fast_che$ci.ub))
  expect_equal(loo_fast$blocks[, c("a", "c", "d")], loo_ref$blocks[, c("a", "c", "d")], tolerance = 1e-5)
  # Edge cases fall back cleanly (NULL).
  expect_null(metaUI:::metaUI_che_reml_fast(d, rho = 0))
  expect_null(metaUI:::metaUI_che_reml_fast(d, rho = 1))

  for (meth in c("ML", "REML")) {
    ref_u <- metafor::rma.uni(yi = x$yi, sei = sqrt(x$vi), method = meth, test = "knha")
    fast_u <- metaUI:::metaUI_uni_fast(x$yi, sqrt(x$vi), method = meth)
    expect_s3_class(fast_u, c("metaUI_uni", "rma.uni", "rma"))
    expect_equal(c(as.numeric(fast_u$b), fast_u$se, fast_u$ci.lb, fast_u$ci.ub, fast_u$tau2, fast_u$QE, fast_u$I2),
      c(as.numeric(ref_u$b), ref_u$se, ref_u$ci.lb, ref_u$ci.ub, ref_u$tau2, ref_u$QE, ref_u$I2), tolerance = 1e-5)
    pu_ref <- stats::predict(ref_u, level = 90); pu_fast <- stats::predict(fast_u, level = 90)
    expect_equal(c(pu_fast$ci.lb, pu_fast$ci.ub, pu_fast$pi.lb, pu_fast$pi.ub),
      c(pu_ref$ci.lb, pu_ref$ci.ub, pu_ref$pi.lb, pu_ref$pi.ub), tolerance = 1e-5)
  }
  expect_null(metaUI:::metaUI_uni_fast(x$yi[1], sqrt(x$vi[1]), method = "REML"))
})
