# Moderator tests and leave-one-out analyses agree with metafor and clubSandwich.
skip_without_app_packages()

test_that("moderator tests extend the primary model and use clubSandwich's HTZ test", {
  skip_if_not_installed("clubSandwich")
  mods <- ~ `metaUI__filter_g`
  che <- 'metafor::rma.mv(yi = metaUI__effect_size, V = metafor::vcalc(vi = metaUI__variance, cluster = metaUI__study_id, obs = metaUI__effect_id, rho = .6, data = df),
    random = ~ 1 | metaUI__study_id/metaUI__effect_id, test = "t", dfs = "contain", data = df, method = "REML")'
  wrapped <- metaUI:::metaUI_moderator_code(paste0("metafor::robust(", che, ", cluster = df$metaUI__study_id)"), mods)
  expect_identical(metaUI:::metaUI_call_name(wrapped[[1]]), "rma.mv")
  expect_null(metaUI:::metaUI_moderator_code("my_helper(df)", mods))
  x <- fixture(); x$g <- factor(rep(c("a", "b"), each = 8))
  d <- prepared(x, filters = c(g = "g"))
  fitted <- metaUI:::metaUI_moderator_fit(d, "metaUI__filter_g", list(name = "CHE", code = che))
  expect_identical(fitted$working, "primary")
  expect_true(fitted$robust)
  levels <- metaUI:::metaUI_moderator_levels(fitted$model, c("a", "b"))
  expect_equal(levels$b, c(unname(fitted$model$b[1]), sum(fitted$model$b)))
  expect_identical(metaUI:::metaUI_moderator_fit(d, "metaUI__filter_g")$working, "default")
  # A primary with its own weights takes clubSandwich's HTZ test itself (the fast route assumes inverse-variance weights).
  weighted <- 'metafor::rma.mv(metaUI__effect_size, metaUI__variance, W = diag(1 / df$metaUI__variance), random = ~ 1 | metaUI__study_id/metaUI__effect_id, data = df)'
  fitted <- metaUI:::metaUI_moderator_fit(d, "metaUI__filter_g", list(name = "Weighted", code = weighted))
  expect_true(fitted$omnibus)
  env <- new.env(); env$df <- d
  plain <- eval(metaUI:::metaUI_moderator_code(weighted, ~ `metaUI__filter_g`), env)
  ref <- clubSandwich::Wald_test(plain, clubSandwich::constrain_zero(2), vcov = "CR2", cluster = d$metaUI__study_id, test = "HTZ")
  expect_equal(fitted$model$QMp, ref$p_val, tolerance = 1e-8)
  # The fast omnibus test equals clubSandwich's, also with many categories.
  set.seed(1)
  y <- data.frame(study = rep(1:40, each = 3), effect = 1:120)
  y$g <- factor(rep(rep(letters[1:10], length.out = 40), each = 3))
  y$yi <- rnorm(40, sd = .2)[y$study] + rnorm(120, sd = .1)
  y$vi <- runif(120, .01, .05)
  model <- metafor::rma.mv(yi, metafor::vcalc(vi, cluster = study, obs = effect, rho = .6, data = y), mods = ~ g, random = ~ 1 | study/effect, data = y, test = "t", dfs = "contain")
  stock <- clubSandwich::Wald_test(model, constraints = clubSandwich::constrain_zero(2:10),
    vcov = clubSandwich::vcovCR(model, cluster = y$study, type = "CR2"), test = "HTZ")
  fast <- metaUI:::metaUI_moderator_omnibus(model, y$study)
  expect_equal(c(fast$statistic, fast$df_denom, fast$p_value), c(stock$Fstat, stock$df_denom, stock$p_val), tolerance = 1e-8)
  # Single-study categories are left out of the robust test; level intervals use their own df.
  x$g <- factor(c(rep("a", 6), rep("b", 6), rep("c", 2), rep("d", 2)))
  d <- prepared(x, filters = c(g = "g"))
  fitted <- metaUI:::metaUI_moderator_fit(d, "metaUI__filter_g")
  env <- new.env(); env$df <- d
  call <- metaUI:::metaUI_default_moderator_call; call$mods <- ~ `metaUI__filter_g`
  plain <- eval(call, env)
  ref <- clubSandwich::Wald_test(plain, matrix(c(0, 1, 0, 0), 1), vcov = "CR2", cluster = d$metaUI__study_id, test = "HTZ")
  expect_equal(fitted$model$QMp, ref$p_val, tolerance = 1e-8)
  lc <- clubSandwich::linear_contrast(plain, vcov = "CR2", cluster = d$metaUI__study_id, contrasts = cbind(1, rbind(0, diag(3))))
  expect_equal(fitted$levels$df, lc$df, tolerance = 1e-8)
})

test_that("independent effects get the Hartung-Knapp meta-regression, with treatment coding whatever the contrasts", {
  set.seed(4)
  x <- data.frame(study = paste0("S", 1:10), yi = rnorm(10, .3, .2), vi = runif(10, .01, .05), g = factor(rep(c("a", "b", "c"), c(2, 4, 4))))
  d <- prepare_data(x, "study", "yi", variance = "vi", filters = c(g = "g"))
  ref <- metafor::rma(yi, vi, mods = ~ g, data = x, test = "knha")
  old <- options(contrasts = c("contr.sum", "contr.poly")); on.exit(options(old))
  fitted <- metaUI:::metaUI_moderator_fit(d, "metaUI__filter_g")
  expect_identical(fitted$method, "knha")
  expect_equal(fitted$model$QMp, ref$QMp, tolerance = 1e-8)
  expect_equal(fitted$levels$b, as.numeric(predict(ref, newmods = rbind(c(0, 0), c(1, 0), c(0, 1)))$pred), tolerance = 1e-8)
})

loo_fixture <- function() {
  set.seed(4)
  x <- data.frame(study = rep(paste0("S", 1:9), times = c(1, 2, 3, 2, 1, 4, 2, 1, 2)))
  x$id <- stats::ave(seq_len(nrow(x)), x$study, FUN = seq_along)
  x$yi <- round(stats::rnorm(nrow(x), .3, .25), 3)
  x$vi <- round(stats::runif(nrow(x), .01, .06), 4)
  x$yi[x$study == "S6"] <- x$yi[x$study == "S6"] + .8
  # Source A reports S1 and S6; every other study is its own source.
  x$source <- ifelse(x$study %in% c("S1", "S6"), "A", paste("Source", x$study))
  x
}

test_that("the fast leave-one-out route equals metafor without each study, variance components held fixed", {
  d <- prepare_data(loo_fixture(), "study", "yi", variance = "vi", es_id = "id", article_label = "source")
  model <- metaUI:::metaUI_multilevel_fit(d)
  loo <- metaUI:::metaUI_loo_blocks(model, d, c(model$b, model$ci.lb, model$ci.ub))
  expect_null(loo$reason)
  fixed_without <- function(left_out) {
    rest <- d[!d$metaUI__study_id %in% left_out, ]
    metafor::rma.mv(metaUI__effect_size, V = metafor::vcalc(metaUI__variance, cluster = metaUI__study_id, obs = metaUI__effect_id, rho = .6, data = rest),
      random = ~ 1 | metaUI__study_id/metaUI__effect_id, data = rest, test = "t", dfs = "contain", sigma2 = model$sigma2)
  }
  row <- metaUI:::metaUI_loo_estimates(loo); row <- row[row$study == "S6", ]
  ref <- fixed_without("S6")
  expect_equal(c(row$es, row$LCL, row$UCL), c(as.numeric(ref$b), ref$ci.lb, ref$ci.ub), tolerance = 1e-8)
  # Leaving out a source drops all of its studies.
  groups <- unique(data.frame(study = as.character(d$metaUI__study_id), source = d$metaUI__article_label))
  groups <- stats::setNames(groups$source, groups$study)
  row <- metaUI:::metaUI_loo_estimates(loo, groups = groups); row <- row[row$study == "A", ]
  ref <- fixed_without(c("S1", "S6"))
  expect_equal(c(row$studies, row$effects), c(2L, 5L))
  expect_equal(c(row$es, row$LCL, row$UCL), c(as.numeric(ref$b), ref$ci.lb, ref$ci.ub), tolerance = 1e-8)
  # Models the shortcut cannot reproduce are declined, not approximated.
  mods <- metafor::rma.mv(metaUI__effect_size, metaUI__variance, mods = ~ metaUI__se, random = ~ 1 | metaUI__study_id/metaUI__effect_id, data = d)
  expect_match(metaUI:::metaUI_loo_blocks(mods, d, c(mods$b[1], mods$ci.lb[1], mods$ci.ub[1]))$reason, "moderators")
  robust <- metafor::robust(model, cluster = d$metaUI__study_id)
  expect_match(metaUI:::metaUI_loo_blocks(robust, d, c(robust$b, robust$ci.lb, robust$ci.ub))$reason, "model-based")
  expect_match(metaUI:::metaUI_loo_blocks(model, d, c(model$b, model$ci.lb - .1, model$ci.ub))$reason, "reproduced")
  tf <- metaUI:::metaUI_trimfill(metaUI:::metaUI_aggregate(d))
  expect_false(is.null(metaUI:::metaUI_loo_blocks(tf, d, c(as.numeric(tf$b), tf$ci.lb, tf$ci.ub))$reason))
  # With one effect per study, the random-effects model (Hartung-Knapp) is left out with tau2 held fixed.
  x <- loo_fixture(); x <- x[!duplicated(x$study), ]
  d <- prepare_data(x, "study", "yi", variance = "vi", es_id = "id")
  models <- metaui_default_models(one_effect_per_study = TRUE)
  i <- which(models$code == metaUI:::metaUI_code_random & !models$aggregated)
  fits <- metaUI:::metaUI_fit_models(d, models[i, ])
  expect_null(fits$loo[[1]]$reason)
  full <- metaUI:::metaUI_univariate(d$metaUI__effect_size, d$metaUI__se, method = "REML")
  ref <- metafor::rma.uni(d$metaUI__effect_size[-1], sei = d$metaUI__se[-1], tau2 = full$tau2, test = "knha")
  row <- metaUI:::metaUI_loo_estimates(fits$loo[[1]])[1, ]
  expect_equal(c(row$es, row$LCL, row$UCL), c(as.numeric(ref$b), ref$ci.lb, ref$ci.ub), tolerance = 1e-8)
})

test_that("leave-one-out refits equal refitting the model, and flags mark changed conclusions", {
  d <- prepare_data(loo_fixture(), "study", "yi", variance = "vi", es_id = "id")
  slow <- metaUI:::metaUI_loo_refit(d, metaui_default_models()[1, ], studies = c("S6", "S2"))
  for (s in c("S6", "S2")) {
    refit <- metaUI:::metaUI_multilevel_fit(d[d$metaUI__study_id != s, ])
    expect_equal(unlist(slow[slow$study == s, c("es", "LCL", "UCL")], use.names = FALSE), c(as.numeric(refit$b), refit$ci.lb, refit$ci.ub), tolerance = 1e-8)
  }
  expect_equal(metaUI:::metaUI_loo_refit(d, metaui_default_models()[2, ], correlation = .6, studies = "S1")$status, "ok")
  estimates <- data.frame(study = c("a", "b", "c"), effects = 1:3, es = c(.30, .12, .22), LCL = c(.10, -.02, .05), UCL = c(.50, .26, .40))
  out <- metaUI:::metaUI_leave_one_out(estimates, c(es = .2, LCL = .03, UCL = .37), data.frame(metaUI__es_type = "SMD"), bound = .15)
  expect_equal(out$change, c(.1, -.08, .02))
  expect_equal(out$significance_changes, c(FALSE, TRUE, FALSE))
  expect_equal(out$crosses_bound, c(FALSE, TRUE, FALSE))
  # Odds ratios are judged against 1 and against 1/b to b.
  ratios <- data.frame(study = c("a", "b"), effects = 1:2, es = log(c(1.30, 1.10)), LCL = log(c(1.05, .95)), UCL = log(c(1.60, 1.30)))
  table <- metaUI:::metaUI_leave_one_out(ratios, c(es = log(1.2), LCL = log(1.02), UCL = log(1.4)), data.frame(metaUI__es_type = "OR"), bound = 1.25)
  expect_equal(table$significance_changes, c(FALSE, TRUE))
  expect_equal(table$crosses_bound, c(TRUE, FALSE))
})
