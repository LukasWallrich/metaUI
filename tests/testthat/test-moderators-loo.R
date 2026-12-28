# Moderator tests and leave-one-out analyses agree with metafor and clubSandwich.
skip_without_app_packages()

test_that("moderator tests extend the primary model, match clubSandwich HTZ, and use knha when independent", {
  skip_if_not_installed("clubSandwich")
  mods <- ~ `metaUI__filter_g`
  che <- 'metafor::rma.mv(yi = metaUI__effect_size, V = metafor::vcalc(vi = metaUI__variance, cluster = metaUI__study_id, obs = metaUI__effect_id, rho = .6, data = df),
    random = ~ 1 | metaUI__study_id/metaUI__effect_id, test = "t", dfs = "contain", data = df, method = "REML")'
  expect_identical(metaUI:::metaUI_call_name(metaUI:::metaUI_moderator_code(paste0("metafor::robust(", che, ", cluster = df$metaUI__study_id)"), mods)[[1]]), "rma.mv")
  expect_null(metaUI:::metaUI_moderator_code("my_helper(df)", mods))
  x <- fixture(); x$g <- factor(rep(c("a", "b"), each = 8)); d <- prepared(x, filters = c(g = "g"))
  fitted <- metaUI:::metaUI_moderator_fit(d, "metaUI__filter_g", list(name = "CHE", code = che))
  expect_true(identical(fitted$working, "primary") && isTRUE(fitted$robust))
  expect_equal(metaUI:::metaUI_moderator_levels(fitted$model, c("a", "b"))$b, c(unname(fitted$model$b[1]), sum(fitted$model$b)))
  # Custom weights take clubSandwich's own HTZ test rather than the inverse-variance fast route.
  weighted <- 'metafor::rma.mv(metaUI__effect_size, metaUI__variance, W = diag(1 / df$metaUI__variance), random = ~ 1 | metaUI__study_id/metaUI__effect_id, data = df)'
  wfit <- metaUI:::metaUI_moderator_fit(d, "metaUI__filter_g", list(name = "Weighted", code = weighted))
  env <- new.env(); env$df <- d; plain <- eval(metaUI:::metaUI_moderator_code(weighted, mods), env)
  expect_equal(wfit$model$QMp, clubSandwich::Wald_test(plain, clubSandwich::constrain_zero(2), vcov = "CR2", cluster = d$metaUI__study_id, test = "HTZ")$p_val, tolerance = 1e-8)
  # Multi-category fast omnibus test matches clubSandwich's HTZ Wald test.
  set.seed(1); y <- data.frame(study = rep(1:20, each = 2), effect = 1:40, g = factor(rep(rep(letters[1:5], length.out = 20), each = 2)))
  y$yi <- rnorm(20, sd = .2)[y$study] + rnorm(40, sd = .1); y$vi <- runif(40, .01, .05)
  model <- metafor::rma.mv(yi, metafor::vcalc(vi, cluster = study, obs = effect, rho = .6, data = y), mods = ~ g, random = ~ 1 | study/effect, data = y, test = "t", dfs = "contain")
  stock <- clubSandwich::Wald_test(model, constraints = clubSandwich::constrain_zero(2:5), vcov = clubSandwich::vcovCR(model, cluster = y$study, type = "CR2"), test = "HTZ")
  fast <- metaUI:::metaUI_moderator_omnibus(model, y$study)
  expect_equal(c(fast$statistic, fast$df_denom, fast$p_value), c(stock$Fstat, stock$df_denom, stock$p_val), tolerance = 1e-8)
  # Single-study categories are omitted from the robust test; level intervals keep their own df.
  x$g <- factor(c(rep("a", 6), rep("b", 6), rep("c", 2), rep("d", 2))); d2 <- prepared(x, filters = c(g = "g"))
  f2 <- metaUI:::metaUI_moderator_fit(d2, "metaUI__filter_g")
  env$df <- d2; call <- metaUI:::metaUI_default_moderator_call; call$mods <- mods; p2 <- eval(call, env)
  expect_equal(f2$model$QMp, clubSandwich::Wald_test(p2, matrix(c(0, 1, 0, 0), 1), vcov = "CR2", cluster = d2$metaUI__study_id, test = "HTZ")$p_val, tolerance = 1e-8)
  expect_equal(f2$levels$df, clubSandwich::linear_contrast(p2, vcov = "CR2", cluster = d2$metaUI__study_id, contrasts = cbind(1, rbind(0, diag(3))))$df, tolerance = 1e-8)
  # Independent effects use Hartung-Knapp meta-regression with treatment coding regardless of options(contrasts).
  set.seed(4); ind <- data.frame(study = paste0("S", 1:10), yi = rnorm(10, .3, .2), vi = runif(10, .01, .05), g = factor(rep(c("a", "b", "c"), c(2, 4, 4))))
  ref_k <- metafor::rma(yi, vi, mods = ~ g, data = ind, test = "knha")
  old <- options(contrasts = c("contr.sum", "contr.poly")); on.exit(options(old))
  fk <- metaUI:::metaUI_moderator_fit(prepare_data(ind, "study", "yi", variance = "vi", filters = c(g = "g"), direction = "unspecified"), "metaUI__filter_g")
  expect_identical(fk$method, "knha")
  expect_equal(c(fk$model$QMp, fk$levels$b), c(ref_k$QMp, as.numeric(predict(ref_k, newmods = rbind(c(0, 0), c(1, 0), c(0, 1)))$pred)), tolerance = 1e-8)
})

# Dependent effects with a moderator: J studies of 1 to kmax effects; categorical with nlev levels, else numeric.
moderator_case <- function(J, kmax, nlev = NULL, struct = "ml", sparse = FALSE, seed = 1, level = 95) {
  set.seed(seed)
  k <- sample(seq_len(kmax), J, replace = TRUE); study <- rep(seq_len(J), k); n <- length(study)
  dat <- data.frame(study = study, es = seq_len(n), vi = runif(n, .01, .1))
  dat$x <- if (is.null(nlev)) rnorm(J, 2000, 8)[study] + rnorm(n) else factor(sample(sprintf("L%02d", seq_len(nlev)), J, replace = TRUE)[study])
  dat$yi <- rnorm(J, 0, .2)[study] + rnorm(n, 0, sqrt(dat$vi) + .1)
  V <- metafor::vcalc(vi, cluster = study, obs = es, rho = .6, data = dat, sparse = sparse)
  model <- suppressWarnings(switch(struct,
    ml = metafor::rma.mv(yi, V, mods = ~ x, random = ~ 1 | study/es, data = dat, test = "t", dfs = "contain", sparse = sparse, level = level),
    cs = metafor::rma.mv(yi, V, mods = ~ x, random = ~ factor(es %% 2) | study, struct = "CS", data = dat, sparse = sparse, level = level)))
  list(dat = dat, model = model)
}

test_that("bounded CR2 df match clubSandwich for coefficients, levels and the numeric line, and keep robust() coherent", {
  skip_if_not_installed("clubSandwich")
  ns <- asNamespace("metaUI")
  rel <- function(a, b) max(abs(a - b) / abs(a))
  cases <- list(cat = list(30, 4, 5), cat_cs = list(30, 4, 4, "cs"), cat_sparse = list(90, 5, 8, "ml", TRUE),
    num = list(40, 5, NULL), num_few = list(4, 3, NULL), num_sparse = list(90, 5, NULL, "ml", TRUE))
  for (name in names(cases)) {
    a <- cases[[name]]
    case <- moderator_case(a[[1]], a[[2]], a[[3]], if (length(a) > 3) a[[4]] else "ml", if (length(a) > 4) a[[5]] else FALSE,
      level = if (name %in% c("cat", "num")) 90 else 95)
    model <- case$model; cl <- case$dat$study
    if (grepl("sparse", name)) expect_gt(model$k, 250)
    ref <- suppressWarnings(metafor::robust(model, cluster = cl, clubSandwich = TRUE, wald_test = "Naive-Fp"))
    expect_no_warning(new <- ns$metaUI_moderator_robust(model, cl))
    # Same robust object apart from the df, which agree to rounding error; the cheap Wald slots are untouched.
    expect_identical(new[c("beta", "se", "zval", "vb", "QM", "QMdf", "QMp", "coef_test", "conf_test")], ref[c("beta", "se", "zval", "vb", "QM", "QMdf", "QMp", "coef_test", "conf_test")], info = name)
    expect_identical(list(class(new), sort(names(new))), list(class(ref), sort(names(ref))), info = name)
    for (part in c("coef_test", "conf_int")) {
      attrs <- attributes(ref$sandwiches[[part]])
      expect_identical(attributes(new$sandwiches[[part]])[names(attrs)], attrs, info = name)
      expect_equal(new$sandwiches[[part]], ref$sandwiches[[part]], tolerance = 1e-8, info = name)
    }
    expect_identical(is.finite(new$ddf), is.finite(ref$ddf), info = name)
    ok <- is.finite(ref$ddf)
    expect_lt(rel(ref$ddf[ok], new$ddf[ok]), 1e-8)
    expect_lt(rel(ref$sandwiches$coef_test$df_Satt[ok], new$ddf[ok]), 1e-8)
    expect_lt(max(abs(c(ref$ci.lb - new$ci.lb, ref$ci.ub - new$ci.ub, ref$pval - new$pval))[ok]), 1e-10)
    p <- ncol(model$X)
    if (is.null(a[[3]])) {
      # The numeric moderator's centre and 40-point line equal predict() on clubSandwich's robust fit, and so does
      # predict() on the new fit, which still reads coef_test.
      line <- ns$metaUI_moderator_line(new, case$dat$x)
      grid <- seq(min(case$dat$x), max(case$dat$x), length.out = 40)
      pr <- suppressWarnings(as.data.frame(stats::predict(ref, newmods = grid)))
      centre <- suppressWarnings(as.data.frame(stats::predict(ref, newmods = mean(case$dat$x))))
      expect_equal(line$grid, cbind(pr[c("pred", "ci.lb", "ci.ub")], mod = grid), tolerance = 1e-10, info = name)
      expect_equal(unlist(line$centre), unlist(centre[c("pred", "ci.lb", "ci.ub")]), tolerance = 1e-10, info = name)
      expect_equal(suppressWarnings(as.data.frame(stats::predict(new, newmods = grid)))[c("ci.lb", "ci.ub")], pr[c("ci.lb", "ci.ub")], tolerance = 1e-10, info = name)
    } else {
      # Category estimates: df and intervals of clubSandwich's linear_contrast() for categories with two or more studies.
      L <- cbind(1, rbind(0, diag(p - 1)))
      studies <- vapply(split(cl, case$dat$x), function(s) length(unique(s)), 1L)
      lc0 <- suppressWarnings(as.data.frame(clubSandwich::linear_contrast(model, vcov = ref$vb, contrasts = L, test = "Satterthwaite")))
      lc <- ns$metaUI_moderator_contrasts(new, L)
      m <- studies >= 2L
      expect_identical(is.finite(lc$df[m]), is.finite(lc0$df[m]), info = name)
      expect_equal(c(lc$Est, lc$SE), c(lc0$Est, lc0$SE), tolerance = 1e-10, info = name)
      expect_lt(rel(lc0$df[m], lc$df[m]), 1e-8)
      expect_lt(max(abs(c(lc0$CI_L - lc$CI_L, lc0$CI_U - lc$CI_U)[m])), 1e-10)
    }
  }
  # Custom weights are outside the bounded route: they keep clubSandwich's own df.
  case <- moderator_case(12, 3, 3)
  wmodel <- suppressWarnings(metafor::rma.mv(yi, vi, W = diag(1 / case$dat$vi), mods = ~ x, random = ~ 1 | study/es, data = case$dat))
  wref <- suppressWarnings(metafor::robust(wmodel, cluster = case$dat$study, clubSandwich = TRUE, wald_test = "Naive-Fp"))
  expect_identical(ns$metaUI_moderator_robust(wmodel, case$dat$study)[c("ddf", "ci.lb", "sandwiches")], wref[c("ddf", "ci.lb", "sandwiches")])
  expect_error(ns$metaUI_cr2_contrast_df(wref, wref$vb, diag(3)), "inverse-variance")
})

test_that("moderator fits keep their overall test and categories, and bounded df stay within 100 MB for 30 categories", {
  skip_if_not_installed("clubSandwich")
  ns <- asNamespace("metaUI")
  set.seed(3); J <- 600; k <- sample(1:4, J, replace = TRUE); study <- rep(seq_len(J), k)
  x <- data.frame(study = sprintf("S%03d", study), id = seq_along(study), yi = rnorm(J, .2, .2)[study] + rnorm(length(study), 0, .15), vi = runif(length(study), .01, .05))
  x$g <- factor(sample(sprintf("L%02d", 1:30), J, replace = TRUE)[study])
  d <- prepare_data(x, "study", "yi", variance = "vi", es_id = "id", filters = c(g = "g"), direction = "unspecified")
  df <- d; df$metaUI__filter_g <- factor(droplevels(df$metaUI__filter_g), ordered = FALSE)
  stats::contrasts(df$metaUI__filter_g) <- stats::contr.treatment(30)
  attr(df, "metaUI_correlation") <- .6
  call <- ns$metaUI_default_moderator_call; call$mods <- ~ metaUI__filter_g
  env <- new.env(parent = ns); env$df <- df
  model <- eval(call, env)
  # Peak vector memory in MB, read by column name, in a fresh R process: "max used" also counts garbage awaiting
  # collection, which grows with the heap that earlier tests leave. The inference stage needs about 55 MB;
  # clubSandwich's df route (robust() with coef_test and conf_int, then linear_contrast() for the categories)
  # peaks near 290 MB here and grows with studies squared.
  skip_if_not_installed("callr")
  measured <- callr::r(function(code, model, cluster) {
    env <- new.env(); sys.source(code, env)
    peak_mb <- function() gc()["Vcells", "max used"] * 8 / 2^20
    loadNamespace("metafor"); loadNamespace("clubSandwich")
    invisible(gc(reset = TRUE)); base <- peak_mb()
    robust <- env$metaUI_moderator_robust(model, cluster)
    lc <- env$metaUI_moderator_contrasts(robust, cbind(1, rbind(0, diag(29))))
    list(mb = peak_mb() - base, df = lc$df)
  }, list(code = system.file("template_code", "analysis.R", package = "metaUI"), model = model, cluster = df$metaUI__study_id),
    libpath = .libPaths(), env = c(callr::rcmd_safe_env(), OPENBLAS_NUM_THREADS = "1"))
  expect_lt(measured$mb, 100)
  robust <- ns$metaUI_moderator_robust(model, df$metaUI__study_id)
  lc <- ns$metaUI_moderator_contrasts(robust, cbind(1, rbind(0, diag(29))))
  expect_identical(measured$df, lc$df)
  expect_true(all(is.finite(lc$df)))
  # Through the moderator fit: robust() parts as clubSandwich gives them, and the same overall test as before.
  fitted <- ns$metaUI_moderator_fit(d, "metaUI__filter_g")
  expect_true(isTRUE(fitted$robust) && isTRUE(fitted$omnibus))
  vc <- clubSandwich::vcovCR(model, cluster = df$metaUI__study_id, type = "CR2")
  omnibus <- ns$metaUI_moderator_omnibus(model, df$metaUI__study_id, vcov = vc)
  expect_identical(c(fitted$model$QM, fitted$model$QMdf, fitted$model$QMp), c(omnibus$statistic, omnibus$df_num, omnibus$df_denom, omnibus$p_value))
  expect_equal(fitted$levels$b, lc$Est, tolerance = 1e-12)
  expect_equal(fitted$levels[c("ci.lb", "ci.ub", "df")], stats::setNames(lc[c("CI_L", "CI_U", "df")], c("ci.lb", "ci.ub", "df")), tolerance = 1e-12)
  expect_identical(fitted$model$coef_test, "Satterthwaite")
})

test_that("the app's numeric moderator line and category intervals equal predict() and linear_contrast() on clubSandwich's robust fit", {
  skip_on_cran(); skip_if_not_installed("clubSandwich")
  set.seed(11); x <- data.frame(study = rep(sprintf("S%02d", 1:30), each = 3), id = 1:90)
  x$yi <- rnorm(30, .2, .2)[as.integer(factor(x$study))] + rnorm(90, 0, .1); x$vi <- runif(90, .01, .05)
  x$year <- rep(1991:2020, each = 3) + rep(c(0, 0, 1), 30); x$group <- factor(rep(rep(c("A", "B", "C"), length.out = 30), each = 3))
  d <- prepared(transform(x, label = "effect"), filters = c(Year = "year", Group = "group"))
  path <- tempfile("metaui-mod-line-"); on.exit(unlink(path, recursive = TRUE), add = TRUE)
  suppressMessages(generate_shiny(d, "ModLine", primary_model = "Random-Effects Multilevel Model",
    options = list(opening_results = FALSE), save_to_folder = path, launch_app = FALSE))
  env <- local_app(path)
  # Keep the robust fit the app makes (in the generated app's own environment) to compare clubSandwich on it.
  fits <- list(); fit_moderator <- env$metaUI_moderator_fit
  env$metaUI_moderator_fit <- function(...) { out <- fit_moderator(...); fits[[length(fits) + 1L]] <<- out; out }
  shiny::testServer(env$server, {
    init <- default_inputs(env); init$moderator <- "metaUI__filter_Year"
    do.call(session$setInputs, c(init, list(metaui_tabs = "Moderation", go = 1)))
    expect_no_warning(fit <- moderator_fit())
    robust <- fits[[length(fits)]]$model
    expect_true(inherits(robust, "robust.rma") && identical(robust$coef_test, "Satterthwaite"))
    yr <- metaUI:::metaUI_moderator_rows(df_filtered(), "metaUI__filter_Year")$metaUI__filter_Year
    grid <- seq(min(yr), max(yr), length.out = 40)
    # predict() on the robust fit runs clubSandwich's linear_contrast() with Satterthwaite df.
    pr <- suppressWarnings(as.data.frame(stats::predict(robust, newmods = grid)))
    expect_equal(fit$grid, cbind(pr[c("pred", "ci.lb", "ci.ub")], mod = grid), tolerance = 1e-10)
    expect_equal(unlist(fit$centre[c("pred", "ci.lb", "ci.ub")]), unlist(as.data.frame(suppressWarnings(stats::predict(robust, newmods = mean(yr))))[c("pred", "ci.lb", "ci.ub")]), tolerance = 1e-10)
    ct <- clubSandwich::conf_int(robust, vcov = robust$vb, test = "Satterthwaite")
    expect_equal(c(fit$ci.lb, fit$ci.ub), c(ct$CI_L, ct$CI_U), tolerance = 1e-10)
    session$setInputs(moderator = "metaUI__filter_Group")
    expect_no_warning(fit <- moderator_fit())
    robust <- fits[[length(fits)]]$model
    lc <- suppressWarnings(as.data.frame(clubSandwich::linear_contrast(robust, vcov = robust$vb, contrasts = cbind(1, rbind(0, diag(2))), test = "Satterthwaite")))
    weak <- !is.finite(lc$df) | lc$df < 4
    expect_equal(fit$b, lc$Est, tolerance = 1e-12)
    expect_equal(fit$ci.lb, ifelse(weak, NA_real_, lc$CI_L), tolerance = 1e-10)
    expect_equal(fit$ci.ub, ifelse(weak, NA_real_, lc$CI_U), tolerance = 1e-10)
    expect_true(any(!weak))
  })
})

test_that("the fast leave-one-out route equals metafor with fixed variance components, and flags changed conclusions", {
  set.seed(4); x <- data.frame(study = rep(paste0("S", 1:9), times = c(1, 2, 3, 2, 1, 4, 2, 1, 2)))
  x$id <- stats::ave(seq_len(nrow(x)), x$study, FUN = seq_along)
  x$yi <- round(stats::rnorm(nrow(x), .3, .25), 3); x$vi <- round(stats::runif(nrow(x), .01, .06), 4)
  x$yi[x$study == "S6"] <- x$yi[x$study == "S6"] + .8; x$source <- ifelse(x$study %in% c("S1", "S6"), "A", paste("Source", x$study))
  d <- prepare_data(x, "study", "yi", variance = "vi", es_id = "id", article_label = "source", direction = "unspecified")
  model <- metaUI:::metaUI_multilevel_fit(d)
  loo <- metaUI:::metaUI_loo_blocks(model, d, c(model$b, model$ci.lb, model$ci.ub)); expect_null(loo$reason)
  fixed_without <- function(left_out) {
    rest <- d[!d$metaUI__study_id %in% left_out, ]
    metafor::rma.mv(metaUI__effect_size, V = metafor::vcalc(metaUI__variance, cluster = metaUI__study_id, obs = metaUI__effect_id, rho = .6, data = rest),
      random = ~ 1 | metaUI__study_id/metaUI__effect_id, data = rest, test = "t", dfs = "contain", sigma2 = model$sigma2)
  }
  row <- metaUI:::metaUI_loo_estimates(loo); row <- row[row$study == "S6", ]; ref <- fixed_without("S6")
  expect_equal(c(row$es, row$LCL, row$UCL), c(as.numeric(ref$b), ref$ci.lb, ref$ci.ub), tolerance = 1e-8)
  groups <- unique(data.frame(study = as.character(d$metaUI__study_id), source = d$metaUI__article_label))
  src <- metaUI:::metaUI_loo_estimates(loo, groups = stats::setNames(groups$source, groups$study)); src <- src[src$study == "A", ]; ref_a <- fixed_without(c("S1", "S6"))
  expect_equal(c(src$studies, src$effects, src$es, src$LCL, src$UCL), c(2, 5, as.numeric(ref_a$b), ref_a$ci.lb, ref_a$ci.ub), tolerance = 1e-8)
  mods <- metafor::rma.mv(metaUI__effect_size, metaUI__variance, mods = ~ metaUI__se, random = ~ 1 | metaUI__study_id/metaUI__effect_id, data = d)
  expect_match(metaUI:::metaUI_loo_blocks(mods, d, c(mods$b[1], mods$ci.lb[1], mods$ci.ub[1]))$reason, "moderators")
  robust <- metafor::robust(model, cluster = d$metaUI__study_id)
  expect_match(metaUI:::metaUI_loo_blocks(robust, d, c(robust$b, robust$ci.lb, robust$ci.ub))$reason, "model-based")
  # Models the fast route declines are refitted without each study.
  slow <- metaUI:::metaUI_loo_refit(d, metaui_default_models()[1, ], studies = "S6")
  refit <- metaUI:::metaUI_multilevel_fit(d[d$metaUI__study_id != "S6", ])
  expect_equal(unlist(slow[slow$study == "S6", c("es", "LCL", "UCL")], use.names = FALSE), c(as.numeric(refit$b), refit$ci.lb, refit$ci.ub), tolerance = 1e-8)
  # One effect per study: Hartung-Knapp random-effects model left out with tau2 fixed.
  d1 <- prepare_data(x[!duplicated(x$study), ], "study", "yi", variance = "vi", es_id = "id", direction = "unspecified")
  fits1 <- metaUI:::metaUI_fit_models(d1, metaui_default_models(one_effect_per_study = TRUE)[1, ])
  full <- metaUI:::metaUI_univariate(d1$metaUI__effect_size, d1$metaUI__se, method = "REML")
  ref1 <- metafor::rma.uni(d1$metaUI__effect_size[-1], sei = d1$metaUI__se[-1], tau2 = full$tau2, test = "knha")
  r1 <- metaUI:::metaUI_loo_estimates(fits1$loo[[1]])[1, ]
  expect_equal(c(r1$es, r1$LCL, r1$UCL), c(as.numeric(ref1$b), ref1$ci.lb, ref1$ci.ub), tolerance = 1e-8)
  # Conclusion-change flags (SMD and OR).
  out <- metaUI:::metaUI_leave_one_out(data.frame(study = c("a", "b"), effects = 1:2, es = c(.30, .12), LCL = c(.10, -.02), UCL = c(.50, .26)),
    c(es = .2, LCL = .03, UCL = .37), data.frame(metaUI__es_type = "SMD"), bound = .15)
  ratios <- metaUI:::metaUI_leave_one_out(data.frame(study = c("a", "b"), effects = 1:2, es = log(c(1.30, 1.10)), LCL = log(c(1.05, .95)), UCL = log(c(1.60, 1.30))),
    c(es = log(1.2), LCL = log(1.02), UCL = log(1.4)), data.frame(metaUI__es_type = "OR"), bound = 1.25)
  expect_equal(list(out$change, out$significance_changes, out$crosses_bound, ratios$significance_changes, ratios$crosses_bound),
    list(c(.1, -.08), c(FALSE, TRUE), c(FALSE, TRUE), c(FALSE, TRUE), c(TRUE, FALSE)))
})

test_that("updating filters on non-Summary tabs flushes first, then fits Summary in the background cleanly", {
  skip_on_cran()
  x <- fixture(); x$group <- factor(rep(c("A", "B"), each = 8)); x$year <- rep(2015:2022, each = 2)
  d <- prepared(x, filters = c(Group = "group", Year = "year"))
  path <- tempfile("metaui-bg-mod-"); on.exit(unlink(path, recursive = TRUE), add = TRUE)
  suppressMessages(generate_shiny(d, "BgMod", primary_model = "Random-Effects Multilevel Model",
    options = list(primary_note = "as in paper"), save_to_folder = path, launch_app = FALSE))
  env <- local_app(path)
  shiny::testServer(env$server, {
    init <- default_inputs(env)
    init$moderator <- "metaUI__filter_Group"
    do.call(session$setInputs, c(init, list(metaui_tabs = "Summary", go = 1)))
    # Switch to Moderation and change a filter: visible tab flushes first without blocking on Summary.
    session$setInputs(metaui_tabs = "Moderation", metaUI__filter_Year = c(2016, 2022), go = 2)
    df2 <- df_filtered()
    expect_null(attr(fit_cached, "peek")(df2, env$models_to_run, env$correlation_dependent, env$aggregation_method[1]))
    expect_true(isTRUE(bg_state$active))
    # moderation_reference() is non-blocking before model 1 finishes in the background.
    expect_null(moderation_reference())
    expect_match(output$calculation_status, "Summary models are fitting in the background", fixed = TRUE)
    tbl_initial <- output$moderation_table
    expect_true(nzchar(tbl_initial))
    # Advance until model 1 finishes in the background; moderation_reference() then updates without refitting.
    deadline <- proc.time()[["elapsed"]] + 15
    while (is.null(bg_state$parts[[1]]) && proc.time()[["elapsed"]] < deadline) {
      later::run_now(0.05)
    }
    session$flushReact()
    tbl <- output$moderation_table
    expect_match(tbl, "Random-Effects Multilevel Model (as in paper)", fixed = TRUE)
    ref_val <- moderation_reference()$es
    # Forest plot, Publication bias, and Outlier LOO reactives also work while Summary fits in the background.
    expect_true(nrow(forest_rows()) > 0)
    expect_true(nrow(bias_agg()) > 0)
    expect_true(is.null(loo_source()$error))
    expect_true(isTRUE(state_values$ever_analyzed))

    # Advance later callbacks until background Summary fitting completes.
    deadline <- proc.time()[["elapsed"]] + 30
    while (isTRUE(bg_state$active) && proc.time()[["elapsed"]] < deadline) {
      later::run_now(0.05)
    }
    session$flushReact()
    expect_false(isTRUE(bg_state$active))
    expect_false(is.null(attr(fit_cached, "peek")(df2, env$models_to_run, env$correlation_dependent, env$aggregation_method[1])))
    expect_match(output$calculation_status, "^Fitted in ", perl = TRUE)

    # Opening Summary afterwards reuses the completed background fit immediately and preserves the status line.
    session$setInputs(metaui_tabs = "Summary")
    sum_val <- estimatesfiltered()$es[estimatesfiltered()$Model == "Random-Effects Multilevel Model"]
    expect_equal(ref_val, sum_val, tolerance = 1e-12)
    expect_match(output$calculation_status, "^Fitted in ", perl = TRUE)

    # Changing filters mid-background-fit cancels the stale generation so old selections never populate fit_cached.
    session$setInputs(metaui_tabs = "Moderation", metaUI__filter_Year = c(2017, 2022), go = 3)
    df3 <- df_filtered()
    gen3 <- bg_state$gen
    later::run_now(0.1) # run first step of df3
    session$setInputs(metaUI__filter_Year = c(2018, 2022), go = 4)
    df4 <- df_filtered()
    expect_gt(bg_state$gen, gen3)
    deadline <- proc.time()[["elapsed"]] + 30
    while (isTRUE(bg_state$active) && proc.time()[["elapsed"]] < deadline) {
      later::run_now(0.05)
    }
    session$flushReact()
    expect_null(attr(fit_cached, "peek")(df3, env$models_to_run, env$correlation_dependent, env$aggregation_method[1]))
    expect_false(is.null(attr(fit_cached, "peek")(df4, env$models_to_run, env$correlation_dependent, env$aggregation_method[1])))

    # Opening Summary midway reuses already-finished background parts and finishes only the remaining models.
    session$setInputs(metaui_tabs = "Moderation", metaUI__filter_Year = c(2015, 2021), go = 5)
    df5 <- df_filtered()
    deadline <- proc.time()[["elapsed"]] + 10
    while (isTRUE(bg_state$active) && !any(!vapply(bg_state$parts, is.null, logical(1))) && proc.time()[["elapsed"]] < deadline) {
      later::run_now(0.05)
    }
    done_before <- sum(!vapply(bg_state$parts, is.null, logical(1)))
    expect_gte(done_before, 1L)
    session$setInputs(metaui_tabs = "Summary")
    res5 <- estimatesfiltered()
    expect_false(isTRUE(bg_state$active))
    expect_equal(nrow(res5), nrow(env$models_to_run))
    expect_false(is.null(attr(fit_cached, "peek")(df5, env$models_to_run, env$correlation_dependent, env$aggregation_method[1])))
  })
})

test_that("background Summary refitting respects fit_cache_entries = 0 and clears status on background error", {
  skip_on_cran()
  x <- fixture(); x$group <- factor(rep(c("A", "B"), each = 8)); x$year <- rep(2015:2022, each = 2)
  d <- prepared(x, filters = c(Group = "group", Year = "year"))
  path <- tempfile("metaui-bg-nocache-"); on.exit(unlink(path, recursive = TRUE), add = TRUE)
  suppressMessages(generate_shiny(d, "BgNoCache", primary_model = "Random-Effects Multilevel Model",
    models = metaui_default_models()[1:2, ],
    options = list(fit_cache_entries = 0L), save_to_folder = path, launch_app = FALSE))
  env <- local_app(path)
  shiny::testServer(env$server, {
    init <- default_inputs(env)
    init$moderator <- "metaUI__filter_Group"
    do.call(session$setInputs, c(init, list(metaui_tabs = "Summary", go = 1)))
    # Fit selection A in background on Moderation.
    session$setInputs(metaui_tabs = "Moderation", metaUI__filter_Year = c(2016, 2022), go = 2)
    deadline <- proc.time()[["elapsed"]] + 20
    while (isTRUE(bg_state$active) && proc.time()[["elapsed"]] < deadline) later::run_now(0.05)
    session$flushReact()
    expect_false(is.null(bg_state$latest))
    # Return to opening selection (intervening update clears bg_state$latest).
    session$setInputs(metaUI__filter_Year = c(2015, 2022), go = 3)
    expect_null(bg_state$latest)
    # Reapplying selection A must start a fresh background fit instead of reusing the prior one.
    session$setInputs(metaUI__filter_Year = c(2016, 2022), go = 4)
    expect_true(isTRUE(bg_state$active))
    # Switching moderator mid-fit yields the queued generation so the moderator runs first, then resumes.
    gen_before_mod <- bg_state$gen
    session$setInputs(moderator = "metaUI__filter_Year")
    expect_gt(bg_state$gen, gen_before_mod)
    expect_true(isTRUE(bg_state$active))
    expect_match(output$calculation_status, "Summary models are fitting in the background", fixed = TRUE)
    deadline <- proc.time()[["elapsed"]] + 20
    while (isTRUE(bg_state$active) && proc.time()[["elapsed"]] < deadline) later::run_now(0.05)
    session$flushReact()
    expect_false(isTRUE(bg_state$active))
    expect_match(output$calculation_status, "^Fitted in ", perl = TRUE)
    # Inject a preparation error before the next update and verify status exits "fitting" cleanly.
    orig_prepare <- env$metaUI_fit_prepare
    on.exit({ env$metaUI_fit_prepare <- orig_prepare }, add = TRUE)
    env$metaUI_fit_prepare <- function(...) stop("simulated prep failure")
    session$setInputs(metaUI__filter_Year = c(2017, 2022), go = 5)
    deadline <- proc.time()[["elapsed"]] + 10
    while (isTRUE(bg_state$active) && proc.time()[["elapsed"]] < deadline) later::run_now(0.05)
    session$flushReact()
    expect_false(isTRUE(bg_state$active))
    expect_match(output$calculation_status, "Summary models will fit when you open Summary", fixed = TRUE)
    # Restore and confirm foreground Summary retry works.
    env$metaUI_fit_prepare <- orig_prepare
    session$setInputs(metaui_tabs = "Summary")
    expect_equal(nrow(estimatesfiltered()), 2L)
    expect_match(output$calculation_status, "^Fitted in ", perl = TRUE)
    # With fit_cache_entries = 0, downloading after Summary completes reuses the active result without refitting.
    env$metaUI_fit_prepare <- function(...) stop("estimates_table_sync must not refit completed Summary")
    expect_identical(estimates_table_sync(), estimatesfiltered())
    env$metaUI_fit_prepare <- orig_prepare
  })
})

test_that("heterogeneity and LOO fall back cleanly when custom models omit primary and unaggregated multilevel/RE", {
  skip_on_cran()
  x <- fixture(); x$year <- rep(2015:2022, each = 2)
  d <- prepared(x, filters = c(Year = "year"))
  agg_only <- metaui_model(
    "Aggregated FE",
    fit = metafor::rma.uni(yi = df$metaUI__effect_size, vi = df$metaUI__variance, method = "FE"),
    extract = "rma",
    aggregated = TRUE
  )
  path <- tempfile("metaui-lazy-aggonly-"); on.exit(unlink(path, recursive = TRUE), add = TRUE)
  suppressMessages(generate_shiny(d, "AggOnly", models = agg_only, save_to_folder = path, launch_app = FALSE))
  env <- local_app(path)
  shiny::testServer(env$server, {
    init <- default_inputs(env)
    init$metaUI__filter_Year <- c(2016, 2022)
    do.call(session$setInputs, c(init, list(metaui_tabs = "Outlier diagnostics", go = 1)))
    expect_null(attr(fit_cached, "peek")(df_filtered(), env$models_to_run, env$correlation_dependent, env$aggregation_method[1]))
    het <- heterogeneity_source()
    expect_equal(het$model, "Random-Effects Multilevel Model")
    expect_false(inherits(het$fit, "error"))
    loo <- loo_source()
    expect_null(loo$error)
    expect_equal(loo$model, "Random-Effects Multilevel Model")
    expect_null(loo$refit)
    expect_false(loo_result()$pending)
    expect_false(any(loo_result()$table$exact))
    session$setInputs(metaui_tabs = "Summary")
    tbl <- estimatesfiltered()
    expect_equal(tbl$Model, "Aggregated FE")
    expect_equal(tbl$status, "ok")
  })
})

test_that("apps generated without filters initialize subset_fit_cache for uploads and tabs", {
  skip_on_cran()
  x <- fixture()
  d <- prepared(x)
  path <- tempfile("metaui-nofilters-"); on.exit(unlink(path, recursive = TRUE), add = TRUE)
  suppressMessages(generate_shiny(d, "NoFilters", models = metaui_default_models()[1:2, ], save_to_folder = path, launch_app = FALSE))
  env <- local_app(path)
  shiny::testServer(env$server, {
    expect_true(is.function(subset_fit_cache))
    expect_no_error(attr(subset_fit_cache, "clear")())
    init <- default_inputs(env)
    do.call(session$setInputs, c(init, list(metaui_tabs = "Outlier diagnostics", go = 1)))
    expect_null(bg_seed_from_subset(df_filtered(), 1L))
    # Multi-model subset cache entries (such as Forest, Heterogeneity, or Publication bias)
    # are decomposed per model by bg_seed_from_subset().
    subset_fit_cache(df_filtered(), env$models_to_run, env$correlation_dependent, env$aggregation_method[1], env$prediction_level)
    seeded2 <- bg_seed_from_subset(df_filtered(), 2L)
    expect_false(is.null(seeded2))
    expect_equal(seeded2$row$Model, env$models_to_run$name[2])
  })
})

test_that("background subprocess worker orders models, harvests parts cleanly, and matches synchronous fits", {
  skip_on_cran()
  models <- metaui_default_models()
  ord <- metaUI:::metaUI_bg_order(models, primary_model = "Random-Effects Multilevel Model")
  expect_identical(models$name[ord[1]], "Random-Effects Multilevel Model")
  expect_identical(models$name[ord[length(ord)]], "P-uniform star")

  x <- fixture(); x$year <- rep(2015:2022, each = 2)
  d <- prepared(x, filters = c(Year = "year"))
  path <- tempfile("metaui-bg-proc-"); on.exit(unlink(path, recursive = TRUE), add = TRUE)
  m2 <- metaui_default_models()[1:2, ]
  suppressMessages(generate_shiny(d, "BgProc", primary_model = "Random-Effects Multilevel Model",
    models = m2, save_to_folder = path, launch_app = FALSE))
  proc <- metaUI:::metaUI_bg_spawn(d, m2, correlation = 0.6, aggregation = "unweighted",
    prediction_level = 95, order_idx = c(1L, 2L), done_idx = integer(), app_dir = path)
  on.exit(metaUI:::metaUI_bg_stop(proc, remove_dir = TRUE), add = TRUE)
  parts <- vector("list", 2L)
  agg <- NULL
  deadline <- proc.time()[["elapsed"]] + 30
  repeat {
    h <- metaUI:::metaUI_bg_harvest(proc, 2L, parts)
    parts <- h$parts
    if (!is.null(h$agg)) agg <- h$agg
    if (!is.null(h$error) || isTRUE(h$done) || (!any(vapply(parts, is.null, logical(1))) && !is.null(agg))) break
    if (proc.time()[["elapsed"]] >= deadline) break
    Sys.sleep(0.05)
  }
  expect_null(h$error)
  expect_false(any(vapply(parts, is.null, logical(1))))
  expect_false(is.null(agg$df_agg))
  ctx <- metaUI:::metaUI_fit_prepare(d, 0.6, "unweighted")
  assembled <- metaUI:::metaUI_fit_assemble(ctx, parts, m2, agg = agg)
  direct <- metaUI:::metaUI_fit_models(d, m2, 0.6, "unweighted", 95)
  expect_equal(assembled$table$es, direct$table$es, tolerance = 1e-10)
  expect_equal(assembled$table$LCL, direct$table$LCL, tolerance = 1e-10)
  expect_equal(assembled$df_agg$metaUI__effect_size, direct$df_agg$metaUI__effect_size, tolerance = 1e-12)
  expect_equal(assembled$df_agg$metaUI__variance, direct$df_agg$metaUI__variance, tolerance = 1e-12)
  # Worker function wrapper guarantees exited.txt is written on normal exit and PID verification rejects unrelated PIDs.
  exited_deadline <- proc.time()[["elapsed"]] + 5
  while (!file.exists(file.path(proc$dir, "exited.txt")) && proc.time()[["elapsed"]] < exited_deadline) Sys.sleep(0.05)
  expect_true(file.exists(file.path(proc$dir, "exited.txt")))
  expect_false(metaUI:::metaUI_bg_alive(proc))
  expect_false(metaUI:::metaUI_bg_pid_matches(Sys.getpid(), proc$dir))
  # The same worker can fit a queue of omissions instead of Summary models.
  job <- metaUI:::metaUI_bg_spawn(d, m2[1, ], app_dir = path, loo = list(studies = c("C", "B"), budget = 0))
  on.exit(metaUI:::metaUI_bg_stop(job, remove_dir = TRUE), add = TRUE)
  deadline <- proc.time()[["elapsed"]] + 30
  while (metaUI:::metaUI_bg_alive(job) && proc.time()[["elapsed"]] < deadline) Sys.sleep(.05)
  checked <- readRDS(file.path(job$dir, "loo.rds"))
  expect_identical(checked$study, "C")
  expect_equal(checked$es, metaUI:::metaUI_loo_refit(d, m2[1, ], studies = "C")$es)
  # Custom author models AND built-in fits with custom extractors are excluded from subprocess execution
  # so parent options and metaUI__df stay exact.
  custom_m <- metaui_model(
    "Custom Offset",
    fit = list(est = getOption("metaui.test.offset", 0) + nrow(metaUI__df) / 100, se = 0.1, k = nrow(df)),
    es = mod$est, LCL = mod$est - 0.2, UCL = mod$est + 0.2, k = mod$k
  )
  custom_extractor_m <- metaui_model(
    "Multilevel Custom Extract",
    fit = metaUI_multilevel_fit(df),
    es = mod$b + getOption("metaui.test.offset", 0),
    LCL = mod$ci.lb, UCL = mod$ci.ub, k = nrow(metaUI__df)
  )
  backtick_extractor_m <- metaui_model(
    "Multilevel Backtick Symbol",
    fit = metaUI_multilevel_fit(df),
    extract = "rma",
    es = `mod$b`
  )
  expect_identical(backtick_extractor_m$es, "`mod$b`")
  mixed <- dplyr::bind_rows(m2, custom_m, custom_extractor_m, backtick_extractor_m)
  builtin_idx <- metaUI:::metaUI_bg_builtin_indices(mixed)
  expect_identical(builtin_idx, c(1L, 2L))
  # Verify mixed execution: worker runs only built-in rows without sourcing author models.R,
  # while excluded custom rows run in-process with parent options and metaUI__df intact.
  writeLines('stop("author models.R must not run in background worker")', file.path(path, "models.R"))
  mix_proc <- metaUI:::metaUI_bg_spawn(d, mixed, correlation = 0.6, aggregation = "unweighted",
    prediction_level = 95, order_idx = builtin_idx, done_idx = integer(), app_dir = path)
  on.exit(metaUI:::metaUI_bg_stop(mix_proc, remove_dir = TRUE), add = TRUE)
  mix_deadline <- proc.time()[["elapsed"]] + 30
  mix_parts <- vector("list", nrow(mixed))
  repeat {
    mh <- metaUI:::metaUI_bg_harvest(mix_proc, nrow(mixed), mix_parts)
    mix_parts <- mh$parts
    if (isTRUE(mh$done) || !is.null(mh$error) || proc.time()[["elapsed"]] > mix_deadline) break
    Sys.sleep(0.05)
  }
  expect_null(mh$error)
  expect_true(isTRUE(mh$done))
  expect_false(is.null(mix_parts[[1]]))
  expect_false(is.null(mix_parts[[2]]))
  expect_true(all(vapply(mix_parts[3:5], is.null, logical(1))))
  old_opt <- options(metaui.test.offset = 0.25)
  on.exit(options(old_opt), add = TRUE)
  parent_env <- new.env(parent = asNamespace("metaUI"))
  parent_env$metaUI__df <- d
  parent_env[["mod$b"]] <- 0.16
  mix_ctx <- metaUI:::metaUI_fit_prepare(d, 0.6, "unweighted")
  for (i in setdiff(seq_len(nrow(mixed)), builtin_idx)) {
    mix_parts[[i]] <- metaUI:::metaUI_fit_one_model(mixed[i, , drop = FALSE], mix_ctx, 0.6, 95, parent_env = parent_env)
  }
  expect_identical(vapply(mix_parts[3:5], function(p) p$row$status, character(1)), c("ok", "ok", "ok"))
  expect_equal(mix_parts[[3]]$row$fit_es, 0.25 + nrow(d) / 100, tolerance = 1e-6)
  expect_equal(mix_parts[[4]]$row$fit_es, mix_parts[[1]]$row$fit_es + 0.25, tolerance = 1e-6)
  expect_equal(mix_parts[[4]]$row$k, nrow(d))
  expect_equal(mix_parts[[5]]$row$fit_es, 0.16, tolerance = 1e-6)
  # All default models (both multi-effect and one-effect-per-study) qualify as built-in.
  all_def <- metaui_default_models(FALSE)
  expect_identical(metaUI:::metaUI_bg_builtin_indices(all_def), seq_len(nrow(all_def)))
  one_def <- metaui_default_models(TRUE)
  expect_identical(metaUI:::metaUI_bg_builtin_indices(one_def), seq_len(nrow(one_def)))
  # Vectorized unweighted aggregation does not overflow integer k * k at >46,340 effects in one study.
  big_k <- 46341L
  big_df <- data.frame(
    metaUI__study_id = rep("S_big", big_k),
    metaUI__effect_size = rep(0.2, big_k),
    metaUI__variance = rep(0.04, big_k),
    metaUI__se = rep(0.2, big_k),
    metaUI__pvalue = rep(0.05, big_k),
    metaUI__N = rep(50, big_k),
    stringsAsFactors = FALSE
  )
  big_agg <- metaUI:::metaUI_aggregate(big_df, correlation = 0.6, method = "unweighted")
  expect_true(is.finite(big_agg$metaUI__variance))
  expected_v <- (0.6 * (big_k * 0.2)^2 + 0.4 * big_k * 0.04) / (as.numeric(big_k)^2)
  expect_equal(big_agg$metaUI__variance, expected_v, tolerance = 1e-12)
})

test_that("estimates_table_sync recovers cleanly after mid-fit Summary validation yield", {
  skip_on_cran()
  x <- fixture(); x$year <- rep(2015:2022, each = 2)
  d <- prepared(x, filters = c(Year = "year"))
  path <- tempfile("metaui-sync-dl-"); on.exit(unlink(path, recursive = TRUE), add = TRUE)
  m2 <- metaui_default_models()[1:2, ]
  suppressMessages(generate_shiny(d, "SyncDl", primary_model = "Random-Effects Multilevel Model",
    models = m2, save_to_folder = path, launch_app = FALSE))
  env <- local_app(path)
  shiny::testServer(env$server, {
    init <- default_inputs(env)
    init$metaUI__filter_Year <- c(2016, 2022)
    init$sesoi <- 0.2
    do.call(session$setInputs, c(init, list(metaui_tabs = "Moderation", go = 1)))
    df1 <- df_filtered()
    # Clear any pre-completed fit (the session's and the one its app shares across sessions) and
    # simulate an active background subprocess before done.txt lands.
    attr(fit_cached, "clear")()
    env$metaUI_shared_fits$clear()
    bg_state$latest <- NULL
    fake_dir <- tempfile("metaui-bg-fake-")
    dir.create(fake_dir, recursive = TRUE)
    on.exit(unlink(fake_dir, recursive = TRUE), add = TRUE)
    bg_state$df <- df1
    bg_state$parts <- vector("list", 2L)
    bg_state$active <- TRUE
    bg_state$proc <- list(dir = fake_dir, started = proc.time()[["elapsed"]], pid = NULL)
    session$setInputs(metaui_tabs = "Summary")
    # Mid-fit Summary yields a non-blocking validation message rather than blocking.
    err <- tryCatch({ estimatesfiltered(); NULL }, error = function(e) e)
    expect_true(inherits(err, "shiny.silent.error"))
    expect_match(conditionMessage(err), "Finishing ", fixed = TRUE)
    # Explicit download helper completes synchronously AND invalidates estimatesreactive() for Summary & equivalence.
    tbl <- estimates_table_sync()
    expect_equal(nrow(tbl), 2L)
    session$flushReact()
    expect_equal(nrow(estimatesfiltered()), 2L)
    expect_true(is.data.frame(interval_assessment()))
  })
})

test_that("metaUI_bg_worker_supported respects cgroup CPU/memory quotas, MemTotal, and option overrides", {
  local_mocked_bindings(detectCores = function(...) 4L, .package = "parallel")
  app_dir <- tempfile("metaui-cg-app-")
  dir.create(app_dir, recursive = TRUE)
  on.exit(unlink(app_dir, recursive = TRUE), add = TRUE)
  writeLines("", file.path(app_dir, "helpers.R"))
  writeLines("", file.path(app_dir, "analysis.R"))
  no_mem <- file.path(app_dir, "missing-meminfo")
  low_mem <- file.path(app_dir, "meminfo_low")
  hi_mem <- file.path(app_dir, "meminfo_hi")
  writeLines("MemTotal:       1048576 kB", low_mem)
  writeLines("MemTotal:       4194304 kB", hi_mem)

  # Non-existent cgroup root and meminfo returns unlimited; MemTotal still gates low-RAM hosts without cgroups.
  lim_none <- metaUI:::metaUI_bg_cgroup_limits(file.path(app_dir, "missing"), file.path(app_dir, "missing-proc"), no_mem)
  expect_identical(lim_none, list(cpus = Inf, memory_bytes = Inf))
  lim_low_host <- metaUI:::metaUI_bg_cgroup_limits(file.path(app_dir, "missing"), file.path(app_dir, "missing-proc"), low_mem)
  expect_equal(lim_low_host, list(cpus = Inf, memory_bytes = 1048576 * 1024))
  expect_false(metaUI:::metaUI_bg_worker_supported(app_dir = app_dir,
    cgroup_root = file.path(app_dir, "missing"), proc_cgroup = file.path(app_dir, "missing-proc"), proc_meminfo = low_mem))
  if (!grepl("emscripten", R.version$os) && nzchar(metaUI:::metaUI_bg_rscript())) {
    expect_true(metaUI:::metaUI_bg_worker_supported(app_dir = app_dir,
      cgroup_root = file.path(app_dir, "missing"), proc_cgroup = file.path(app_dir, "missing-proc"), proc_meminfo = hi_mem))
  }

  # cgroup v2 nested pod hierarchy: 1 vCPU / 8 GiB -> disabled.
  cg2 <- tempfile("metaui-cg2-")
  pod_dir <- file.path(cg2, "kubepods", "pod1")
  dir.create(pod_dir, recursive = TRUE)
  on.exit(unlink(cg2, recursive = TRUE), add = TRUE)
  proc2 <- file.path(app_dir, "proc_cgroup_v2")
  writeLines("0::/kubepods/pod1", proc2)
  writeLines("max 100000", file.path(cg2, "cpu.max"))
  writeLines("100000 100000", file.path(pod_dir, "cpu.max"))
  writeLines("8589934592", file.path(pod_dir, "memory.max"))
  lim1 <- metaUI:::metaUI_bg_cgroup_limits(cg2, proc2, no_mem)
  expect_equal(lim1$cpus, 1)
  expect_equal(lim1$memory_bytes, 8589934592)
  expect_false(metaUI:::metaUI_bg_worker_supported(app_dir = app_dir, cgroup_root = cg2, proc_cgroup = proc2, proc_meminfo = hi_mem))

  # Explicit TRUE override enables worker despite 1 vCPU cgroup when Rscript and app files exist.
  old_opt <- options(metaUI.background_worker = TRUE)
  on.exit(options(old_opt), add = TRUE)
  if (!grepl("emscripten", R.version$os) && nzchar(metaUI:::metaUI_bg_rscript())) {
    expect_true(metaUI:::metaUI_bg_worker_supported(app_dir = app_dir, cgroup_root = cg2, proc_cgroup = proc2, proc_meminfo = low_mem))
  }
  options(metaUI.background_worker = NULL)

  # 2 vCPU / 1 GiB -> disabled for memory safety.
  writeLines("200000 100000", file.path(pod_dir, "cpu.max"))
  writeLines("1073741824", file.path(pod_dir, "memory.max"))
  lim_lowmem <- metaUI:::metaUI_bg_cgroup_limits(cg2, proc2, hi_mem)
  expect_equal(lim_lowmem$cpus, 2)
  expect_equal(lim_lowmem$memory_bytes, 1073741824)
  expect_false(metaUI:::metaUI_bg_worker_supported(app_dir = app_dir, cgroup_root = cg2, proc_cgroup = proc2, proc_meminfo = hi_mem))

  # 2 vCPU / 2 GB (SI decimal) -> allowed; FALSE override still disables.
  writeLines("2000000000", file.path(pod_dir, "memory.max"))
  lim_ok <- metaUI:::metaUI_bg_cgroup_limits(cg2, proc2, hi_mem)
  expect_equal(lim_ok$cpus, 2)
  expect_equal(lim_ok$memory_bytes, 2e9)
  if (!grepl("emscripten", R.version$os) && nzchar(metaUI:::metaUI_bg_rscript())) {
    expect_true(metaUI:::metaUI_bg_worker_supported(app_dir = app_dir, cgroup_root = cg2, proc_cgroup = proc2, proc_meminfo = hi_mem))
  }
  options(metaUI.background_worker = FALSE)
  expect_false(metaUI:::metaUI_bg_worker_supported(app_dir = app_dir, cgroup_root = cg2, proc_cgroup = proc2, proc_meminfo = hi_mem))
  options(metaUI.background_worker = NULL)

  # Unlimited cpu.max / memory.max with cpuset.cpus.effective pinning.
  writeLines("max 100000", file.path(pod_dir, "cpu.max"))
  writeLines("max", file.path(pod_dir, "memory.max"))
  writeLines("0", file.path(pod_dir, "cpuset.cpus.effective"))
  expect_equal(metaUI:::metaUI_bg_cgroup_limits(cg2, proc2, no_mem), list(cpus = 1, memory_bytes = Inf))
  expect_false(metaUI:::metaUI_bg_worker_supported(app_dir = app_dir, cgroup_root = cg2, proc_cgroup = proc2, proc_meminfo = hi_mem))
  writeLines("0,2-3", file.path(pod_dir, "cpuset.cpus.effective"))
  expect_equal(metaUI:::metaUI_bg_cgroup_limits(cg2, proc2, no_mem), list(cpus = 3, memory_bytes = Inf))

  # cgroup v1 hierarchy (cpu,cpuacct + memory, including unlimited sentinel).
  cg1 <- tempfile("metaui-cg1-")
  cpu1_dir <- file.path(cg1, "cpu,cpuacct", "docker", "c1")
  mem1_dir <- file.path(cg1, "memory", "docker", "c1")
  dir.create(cpu1_dir, recursive = TRUE)
  dir.create(mem1_dir, recursive = TRUE)
  on.exit(unlink(cg1, recursive = TRUE), add = TRUE)
  proc1 <- file.path(app_dir, "proc_cgroup_v1")
  writeLines(c("4:cpu,cpuacct:/docker/c1", "5:memory:/docker/c1"), proc1)
  writeLines("-1", file.path(cg1, "cpu,cpuacct", "cpu.cfs_quota_us"))
  writeLines("100000", file.path(cg1, "cpu,cpuacct", "cpu.cfs_period_us"))
  writeLines("100000", file.path(cpu1_dir, "cpu.cfs_quota_us"))
  writeLines("100000", file.path(cpu1_dir, "cpu.cfs_period_us"))
  writeLines("9223372036854771712", file.path(mem1_dir, "memory.limit_in_bytes"))
  lim_v1 <- metaUI:::metaUI_bg_cgroup_limits(cg1, proc1, no_mem)
  expect_equal(lim_v1, list(cpus = 1, memory_bytes = Inf))
  expect_false(metaUI:::metaUI_bg_worker_supported(app_dir = app_dir, cgroup_root = cg1, proc_cgroup = proc1, proc_meminfo = hi_mem))
  writeLines("-1", file.path(cpu1_dir, "cpu.cfs_quota_us"))
  expect_equal(metaUI:::metaUI_bg_cgroup_limits(cg1, proc1, no_mem), list(cpus = Inf, memory_bytes = Inf))
})

test_that("Outlier diagnostics updates LOO heading for source mode, places Show all/CSV above table, and omits kbd overlay", {
  skip_on_cran()
  x <- data.frame(
    study = paste0("Study ", seq_len(22)),
    source = paste0("Source ", rep(seq_len(11), each = 2)),
    r = c(rep(0.10, 10), rep(0.14, 10), -0.88, 0.91),
    vr = rep(0.02, 22),
    n = rep(100, 22),
    stringsAsFactors = FALSE
  )
  d <- prepare_data(x, "study", "r", variance = "vr", es_type = "COR", direction = "unspecified",
    variance_scale = "r", fitting_scale = "r", sample_size = "n", article_label = "source")
  path <- tempfile("metaui-r7-loo-"); on.exit(unlink(path, recursive = TRUE), add = TRUE)
  m2 <- metaui_default_models()[1:2, ]
  suppressMessages(generate_shiny(d, "R7Loo", primary_model = "Random-Effects Multilevel Model",
    models = m2, save_to_folder = path, launch_app = FALSE))
  env <- local_app(path)
  shiny::testServer(env$server, {
    init <- default_inputs(env)
    do.call(session$setInputs, c(init, list(metaui_tabs = "Outlier diagnostics", go = 1)))
    # Violin renders inline SVG + JSON without Plotly.
    v_html <- as.character(output$violin$html)
    expect_match(v_html, 'class="metaui-dist-svg"', fixed = TRUE)
    expect_match(v_html, 'data-n="2"', fixed = TRUE)
    # Outlier list omits per-dot keyboard button overlay and uses stacked mobile table markup.
    ol_html <- as.character(output$outlier_list$html)
    expect_no_match(ol_html, "metaui-outlier-kbd", fixed = TRUE)
    expect_match(ol_html, "metaui-outliers metaui-stack metaui-stack-named", fixed = TRUE)
    expect_match(ol_html, 'data-label="Details"', fixed = TRUE)
    # LOO heading matches study mode initially, then switches to multi-study source mode cleanly.
    h_study <- as.character(output$loo_heading$html)
    expect_match(h_study, "Leave-one-study-out sensitivity", fixed = TRUE)
    session$setInputs(loo_unit = "source")
    h_src <- as.character(output$loo_heading$html)
    expect_match(h_src, "Leave-one-source-out sensitivity", fixed = TRUE)
    # Show all / CSV controls exist and sit ABOVE the LOO table both collapsed and expanded.
    p_collapsed <- as.character(output$loo_panel$html)
    pos_all_c <- regexpr('id="loo_all"', p_collapsed, fixed = TRUE)[1]
    pos_csv_c <- regexpr('id="loo_csv"', p_collapsed, fixed = TRUE)[1]
    pos_tbl_c <- regexpr('metaui-loo"', p_collapsed, fixed = TRUE)[1]
    expect_gt(pos_all_c, 0L)
    expect_gt(pos_csv_c, 0L)
    expect_gt(pos_tbl_c, 0L)
    expect_lt(pos_all_c, pos_tbl_c)
    expect_lt(pos_csv_c, pos_tbl_c)
    session$setInputs(loo_all = 1)
    p_expanded <- as.character(output$loo_panel$html)
    expect_match(p_expanded, "Show the largest changes", fixed = TRUE)
    pos_all_e <- regexpr('id="loo_all"', p_expanded, fixed = TRUE)[1]
    pos_csv_e <- regexpr('id="loo_csv"', p_expanded, fixed = TRUE)[1]
    pos_tbl_e <- regexpr('metaui-loo"', p_expanded, fixed = TRUE)[1]
    expect_gt(pos_all_e, 0L)
    expect_gt(pos_csv_e, 0L)
    expect_gt(pos_tbl_e, 0L)
    expect_lt(pos_all_e, pos_tbl_e)
    expect_lt(pos_csv_e, pos_tbl_e)
    expect_match(p_expanded, 'id="loo_all_bottom"', fixed = TRUE)
  })
})

test_that("near-null checks rank both endpoints on the log ratio scale before clipping", {
  x <- data.frame(study = letters[1:6], es = 1, LCL = c(.18, -2, -.02, 0, NA, .21),
    UCL = c(2.18, -.10, 1, 0, 1, 2.21))
  expect_identical(metaUI:::metaUI_loo_near(x, data.frame(metaUI__es_type = "OR")), c("c", "b", "a"))
  expect_identical(metaUI:::metaUI_loo_near(x, data.frame(metaUI__es_type = "COR")), c("c", "b", "a"))
})

test_that("only successful checks replace shortcut rows before ranking and flagging", {
  x <- data.frame(study = letters[1:3], effects = 1, es = c(.11, .14, .12), se = .05,
    LCL = c(.01, -.01, .01), UCL = .22)
  exact <- x[c(2, 3, 1), ]
  exact$status <- c("ok", "failed", "ok")
  exact$LCL <- c(.02, NA, -.02)
  exact$es <- c(.12, NA, .03)
  rows <- metaUI:::metaUI_loo_merge(x, exact)
  expect_equal(rows$es, c(.03, .12, .12))
  expect_identical(rows$exact, c(TRUE, TRUE, FALSE))
  expect_false(any(metaUI:::metaUI_loo_merge(x, NULL)$exact))
  result <- metaUI:::metaUI_leave_one_out(rows, c(es = .1, LCL = -.01, UCL = .2, se = .05),
    data.frame(metaUI__es_type = "OR"))
  expect_identical(result$study, letters[1:3])
  expect_equal(result$es, exp(rows$es))
  expect_identical(result$significance_changes, c(FALSE, TRUE, TRUE))
  expect_null(result$tau)
})

test_that("near-null checks publish together and reuse successes after a timeout or failure", {
  x <- fixture()[rep(1:16, 5), ]
  x$study <- rep(paste0("s", 1:40), each = 2)
  x$source <- rep(LETTERS[1:20], each = 4)
  d <- prepared(x, article_label = "source")
  path <- build_fixture_app(d, models = metaui_default_models()[1, ], primary_model = "Random-Effects Multilevel Model")
  env <- local_app(path)
  # Four studies fit the automatic budget, twelve sources require a click.
  env$metaUI_opening$fit$value$table$fit_seconds <- 2
  env$metaUI_loo_near <- function(estimates, df) head(estimates$study, if (nrow(estimates) == 40) 4 else 12)
  calls <- character()
  env$metaUI_loo_refit <- function(df, spec, correlation, aggregation, studies, ...) {
    calls <<- c(calls, studies)
    rows <- metaUI:::metaUI_loo_refit(df, spec, correlation, aggregation, studies, ...)
    if (identical(studies, "B") && sum(calls == "B") == 1) rows$status <- "failed"
    if (length(calls) == 1) attr(rows, "seconds") <- 11
    rows
  }
  shiny::testServer(env$server, {
    finish_checks <- function() {
      deadline <- proc.time()[["elapsed"]] + 15
      while (isTRUE(loo_result()$pending) && proc.time()[["elapsed"]] < deadline) later::run_now(.1)
      session$flushReact()
      expect_false(loo_result()$pending)
    }
    do.call(session$setInputs, c(default_inputs(env), list(metaui_tabs = "Outlier diagnostics", go = 1)))
    finish_checks()
    expect_length(calls, 1)
    expect_false(any(loo_result()$table$exact))
    expect_equal(loo_result()$unchecked, 4)
    expect_match(output$loo_panel$html, "Retry intervals near 0")
    session$setInputs(loo_unit = "source")
    expect_false(loo_result()$pending)
    expect_match(output$loo_panel$html, "Check intervals near 0")
    before <- loo_result()$table
    session$setInputs(loo_check_all = 1)
    expect_true(loo_result()$pending)
    expect_false(bg_state$active)
    finish_checks()
    expect_identical(loo_result()$table, before)
    expect_equal(loo_result()$unchecked, 12)
    expect_equal(calls[-1], LETTERS[1:12])
    session$setInputs(loo_check_all = 2)
    finish_checks()
    expect_equal(calls[-1], c(LETTERS[1:12], "B"))
    expect_equal(sum(loo_result()$table$exact), 12)
    expect_equal(loo_result()$unchecked, 0)
    expect_match(output$loo_panel$html, "effects? \u00b7 exact refit")
    expect_no_match(output$loo_panel$html, "Across omissions|ends close|loo_check_all")
    session$setInputs(loo_refit = 1)
    expect_true(loo_result()$refit)
    expect_equal(calls[-1], c(LETTERS[1:12], "B", LETTERS[13:20]))
  })
})

test_that("browser apps fit Summary models between flushes and give the same results", {
  skip_on_cran()
  x <- fixture(); x$year <- rep(2015:2022, each = 2)
  d <- prepared(x, filters = c(Year = "year"))
  path <- tempfile("metaui-small-stack-"); on.exit(unlink(path, recursive = TRUE), add = TRUE)
  suppressMessages(generate_shiny(d, "SmallStack", primary_model = "Random-Effects Multilevel Model",
    models = metaui_default_models()[1:2, ],
    options = list(fit_cache_entries = 0L), save_to_folder = path, launch_app = FALSE))
  fitted <- list()
  old <- options(metaUI.small_stack = NULL); on.exit(options(old), add = TRUE)
  for (small in c(TRUE, FALSE)) {
    options(metaUI.small_stack = small)
    env <- local_app(path)
    shiny::testServer(env$server, {
      do.call(session$setInputs, c(default_inputs(env), list(metaui_tabs = "Summary", go = 1)))
      session$setInputs(metaUI__filter_Year = c(2016, 2022), go = 2)
      deadline <- proc.time()[["elapsed"]] + 20
      while (isTRUE(bg_state$active) && proc.time()[["elapsed"]] < deadline) later::run_now(0.05)
      session$flushReact()
      fitted[[length(fitted) + 1L]] <<- estimatesfiltered()[c("Model", "es", "LCL", "UCL", "status")]
      if (small) {
        # Summary shows its progress while a fit is under way.
        progress <- character()
        fit_one <- env$metaUI_fit_one_model
        env$metaUI_fit_one_model <- function(...) {
          progress <<- c(progress, tryCatch({ isolate(estimatesreactive()); "" }, error = conditionMessage))
          fit_one(...)
        }
        session$setInputs(metaUI__filter_Year = c(2017, 2022), go = 3)
        deadline <- proc.time()[["elapsed"]] + 20
        while (isTRUE(bg_state$active) && proc.time()[["elapsed"]] < deadline) later::run_now(0.05)
        env$metaUI_fit_one_model <- fit_one
        expect_match(progress[1], "0 of 2 models complete", fixed = TRUE)
        # A download during a fit finishes the rest itself.
        bg_state$latest <- NULL; bg_state$df <- df_filtered(); bg_state$ctx <- NULL
        bg_state$parts <- vector("list", 2L); bg_state$active <- TRUE
        expect_true(all(estimates_table_sync()$status == "ok"))
        expect_false(bg_state$active)
        # A failed preparation is reported on Summary, not left as progress.
        prepare <- env$metaUI_fit_prepare
        env$metaUI_fit_prepare <- function(...) stop("simulated prep failure")
        session$setInputs(metaUI__filter_Year = c(2018, 2022), go = 4)
        deadline <- proc.time()[["elapsed"]] + 20
        while (isTRUE(bg_state$active) && proc.time()[["elapsed"]] < deadline) later::run_now(0.05)
        expect_error(estimatesreactive(), "simulated prep failure")
        env$metaUI_fit_prepare <- prepare
      }
    })
  }
  expect_equal(fitted[[1]], fitted[[2]])
})
