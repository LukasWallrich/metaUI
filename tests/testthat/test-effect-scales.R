# Correlations (Fisher z or r) and ratios (logs): fitted on one scale, shown on another, exactly once.
skip_without_app_packages()

test_that("Fisher-z fits match metafor and robumeta and are shown as r", {
  x <- fixture()
  d <- prepare_data(x, "study", "yi", variance = "vi", es_id = "id", es_type = "ZCOR", variance_scale = "z", direction = "negative")
  r <- fit(d)$table
  ref <- metafor::rma.mv(yi, V = metafor::vcalc(vi, cluster = study, obs = id, rho = .6, data = x), random = ~ 1 | study/id, data = x, method = "REML", test = "t", sparse = TRUE)
  rve <- robumeta::robu(yi ~ 1, data = x, studynum = study, var.eff.size = vi, rho = .6, small = FALSE)
  expect_equal(r$fit_es, c(as.numeric(ref$b), rve$reg_table$b.r), tolerance = 1e-6)
  expect_equal(c(r$es, r$LCL), tanh(c(r$fit_es, r$fit_LCL)), tolerance = 1e-10)
  y <- fixture(); y$yi <- y$yi / 2; z <- y; z$yi <- atanh(y$yi); z$vi <- y$vi / (1 - y$yi^2)^2
  expect_equal(fit(prepared(y, es_type = "COR", variance_scale = "r"))$table$es, fit(prepared(z, es_type = "ZCOR", variance_scale = "z"))$table$es, tolerance = 1e-8)
})

test_that("fitting_scale = \"r\" keeps r including r = 1, fits r directly, and runs bias analyses on Fisher z without r = 1", {
  x <- data.frame(study = paste0("S", rep(1:10, each = 2)), id = rep(1:2, 10),
    r = c(.10, .25, .32, .41, .05, .18, .55, .62, .21, .30, .44, .38, .12, .27, 1, .40, .35, .29, .48, .52),
    N = rep(c(40, 80, 120, 60, 200), 4))
  x$vi <- (1 - pmin(x$r^2, .99))^2 / (x$N - 1)
  bad <- x; bad$r[3] <- 1.2
  d_bad <- suppressWarnings(prepare_data(bad, "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", es_id = "id", fitting_scale = "r", direction = "unspecified"))
  expect_identical(unique(d_bad$metaUI__es_type), "COR")
  expect_equal(d_bad$metaUI__effect_size, bad$r[-3])
  expect_warning(z <- prepare_data(x, "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", es_id = "id", direction = "unspecified"), "fitting_scale = \"r\" keeps it", fixed = TRUE)
  expect_identical(unique(z$metaUI__es_type), "ZCOR")
  expect_error(prepare_data(x, "study", "r", variance = "vi", es_id = "id", fitting_scale = "r", direction = "unspecified"), "applies only to es_type")
  d <- prepare_data(x, "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", es_id = "id", fitting_scale = "r", direction = "positive")
  result <- metaUI:::metaUI_fit_models(d, metaui_default_models()[c(1, 3), ])
  reference <- metafor::rma.mv(x$r, metafor::vcalc(x$vi, cluster = x$study, obs = x$id, rho = .6), random = ~ 1 | study/id, data = x, test = "t", dfs = "contain", method = "REML")
  ml <- result$table[1, ]
  expect_equal(c(ml$es, ml$LCL, ml$fit_es), c(as.numeric(reference$b), reference$ci.lb, ml$es), tolerance = 1e-6)
  # Bias models average Fisher z after dropping r = 1; S8 keeps only r = .40.
  keep <- abs(x$r) < 1
  zx <- data.frame(study = x$study[keep], yi = atanh(x$r[keep]), vi = x$vi[keep] / (1 - x$r[keep]^2)^2)
  z_ref <- do.call(rbind, lapply(split(zx, zx$study), function(s) {
    V <- .6 * sqrt(outer(s$vi, s$vi)); diag(V) <- s$vi
    data.frame(metaUI__effect_size = mean(s$yi), metaUI__se = sqrt(sum(V)) / nrow(s))
  }))
  expect_setequal(as.character(result$bias_agg$metaUI__study_id), unique(x$study))
  expect_equal(result$bias_agg$metaUI__effect_size[result$bias_agg$metaUI__study_id == "S8"], atanh(.40))
  tf <- metaUI:::metaUI_trimfill(z_ref[match(result$bias_agg$metaUI__study_id, rownames(z_ref)), ])
  row <- result$table[2, ]
  expect_identical(c(row$status, as.character(row$bias_excluded_rows)), c("ok", "1"))
  expect_equal(c(row$fit_es, row$es), c(as.numeric(tf$b), tanh(as.numeric(tf$b))), tolerance = 1e-6)
  pc <- metaUI:::metaUI_pcurve_data(d); first <- x[keep, ]; first <- first[!duplicated(first$study), ]
  expected <- first[match(pc$studlab, first$study), ]
  expect_equal(c(pc$TE[pc$studlab == "S8"], pc$TE, pc$seTE), c(atanh(.40), atanh(expected$r), sqrt(expected$vi) / (1 - expected$r^2)), tolerance = 1e-10)
  x$r2 <- pmin(x$r * 1.1, 1)
  alt <- prepare_data(x, "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", es_id = "id", fitting_scale = "r", direction = "unspecified",
    alternatives = list(Corrected = list(es_field = "r2", variance = "vi", es_type = "COR", variance_scale = "r", justification = "Attenuation-corrected.")))
  expect_equal(metaUI:::metaUI_select_computation(alt, "alt1")$metaUI__effect_size, x$r2)
  expect_null(attr(alt, "metaUI_validation")$primary_justification)
  described <- prepare_data(x, "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", es_id = "id", fitting_scale = "r", direction = "unspecified",
    primary_label = "Reported", primary_justification = "As reported.",
    alternatives = list(Corrected = list(es_field = "r2", variance = "vi", es_type = "COR", variance_scale = "r", justification = "Attenuation-corrected.")))
  expect_identical(attr(described, "metaUI_validation")$primary_justification, "As reported.")
  expect_error(prepare_data(x, "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", es_id = "id", fitting_scale = "r", direction = "unspecified",
    primary_justification = "", alternatives = list(Corrected = list(es_field = "r2", variance = "vi", es_type = "COR", variance_scale = "r", justification = "x"))),
    "primary_justification")
})

test_that("ratio models are fitted on the log scale, as metafor fits them, and shown exponentiated", {
  bcg <- data.frame(trial = 1:13,
    tpos = c(4, 6, 3, 62, 33, 180, 8, 505, 29, 17, 186, 5, 27), tneg = c(119, 300, 228, 13536, 5036, 1361, 2537, 87886, 7470, 1699, 50448, 2493, 16886),
    cpos = c(11, 29, 11, 248, 47, 372, 10, 499, 45, 65, 141, 3, 29), cneg = c(128, 274, 209, 12619, 5761, 1079, 619, 87892, 7232, 1600, 27197, 2338, 17825))
  d <- suppressMessages(prepare_data(bcg, "trial", counts = c(ai = "tpos", bi = "tneg", ci = "cpos", di = "cneg"), es_type = "OR", direction = "negative"))
  table <- metaUI:::metaUI_fit_models(d, metaui_default_models())$table
  ml <- metafor::rma.mv(d$metaUI__effect_size, d$metaUI__variance, random = ~ 1 | metaUI__study_id/metaUI__effect_id,
    data = d, test = "t", dfs = "contain", method = "REML", sparse = TRUE)
  row <- table[table$Model == "Random-Effects Multilevel Model", ]; pred <- predict(ml)
  expect_equal(c(row$fit_es, row$fit_LCL, row$fit_UCL), c(as.numeric(ml$b), ml$ci.lb, ml$ci.ub), tolerance = 1e-8)
  expect_equal(c(row$es, row$LCL, row$UCL, row$PI_LCL, row$PI_UCL), exp(c(ml$b, ml$ci.lb, ml$ci.ub, pred$pi.lb, pred$pi.ub)), tolerance = 1e-8)
  expect_true(all(table$status == "ok"), info = paste(table$Model, table$reason))
  expect_equal(table$es, exp(table$fit_es))
  pc <- metaUI:::metaUI_pcurve_data(d)
  expect_equal(pc$TE / pc$seTE, (-d$metaUI__effect_size / d$metaUI__se)[match(pc$studlab, d$metaUI__study_id)])
})

test_that("correlations fitted on r show interval limits truncated at -1 and 1, while downloads keep the computed limits", {
  skip_on_cran()
  x <- data.frame(study = paste0("S", 1:4), r = c(.82, .9, .95, .7), vi = .2)
  d <- prepare_data(x, "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", fitting_scale = "r", direction = "unspecified")
  path <- build_fixture_app(d, "Wide", options = list(opening_results = FALSE), models = metaui_default_models(one_effect_per_study = TRUE)[1, ], primary_model = "Random-Effects Model")
  env <- local_app(path)
  shiny::testServer(env$server, {
    do.call(session$setInputs, default_inputs(env)); session$setInputs(sesoi = NA, go = 1) # a browser sends NA for the empty bound
    computed <- estimatesfiltered()
    expect_gt(computed$UCL[1], 1)
    headline <- as.character(output$primary_estimate$html)
    expect_match(headline, "1.00]", fixed = TRUE)
    expect_match(headline, "truncated to [\u22121, 1] for display; downloads keep the computed limits.", fixed = TRUE)
    expect_match(output$effectestimate, "truncated to [\u22121, 1] for display; downloads keep the computed limits.", fixed = TRUE)
    expect_match(output$foreststudies, "truncated to [\u22121, 1] for display; downloads keep the computed limits.", fixed = TRUE)
    expect_true(all(forest_shown()$UCL <= 1) && any(forest_rows()$UCL > 1))
    # Equal variances give equal markers, truncated or not.
    sizes <- regmatches(output$foreststudies, gregexpr(";width:[0-9.]+px;height", output$foreststudies))[[1]]
    expect_true(length(sizes) >= 4L && length(unique(sizes)) == 1L)
    summary <- data_list()$summary
    expect_equal(summary$UCL, computed$UCL)
    expect_match(summary$interval_note[1], "are as computed", fixed = TRUE)
  })
})

test_that("interval truncation leaves other scales alone", {
  plain <- data.frame(LCL = -2, UCL = 3)
  expect_false(isTRUE(attr(metaUI:::metaUI_truncate(plain, NULL), "truncated")))
  expect_identical(metaUI:::metaUI_truncation_note(metaUI:::metaUI_truncate(plain, NULL)), "")
})
