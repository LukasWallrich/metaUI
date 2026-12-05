# Correlations (Fisher z or r) and ratios (logs): fitted on one scale, shown on another, exactly once.
skip_without_app_packages()

test_that("Fisher-z fits match metafor and robumeta and are shown as r", {
  x <- fixture()
  d <- prepare_data(x, "study", "yi", variance = "vi", es_id = "id", es_type = "ZCOR", variance_scale = "z", direction = "negative")
  r <- fit(d)$table
  ref <- metafor::rma.mv(yi, V = metafor::vcalc(vi, cluster = study, obs = id, rho = .6, data = x), random = ~ 1 | study/id, data = x, method = "REML", test = "t", sparse = TRUE)
  rve <- robumeta::robu(yi ~ 1, data = x, studynum = study, var.eff.size = vi, rho = .6, small = FALSE)
  expect_equal(r$fit_es, c(as.numeric(ref$b), rve$reg_table$b.r), tolerance = 1e-6)
  expect_equal(r$es, tanh(r$fit_es), tolerance = 1e-10)
  expect_equal(r$LCL, tanh(r$fit_LCL), tolerance = 1e-10)
  # r supplied on the r scale gives the same result as the same data on z.
  y <- fixture(); y$yi <- y$yi / 2
  z <- y; z$yi <- atanh(y$yi); z$vi <- y$vi / (1 - y$yi^2)^2
  expect_equal(fit(prepared(y, es_type = "COR", variance_scale = "r"))$table$es, fit(prepared(z, es_type = "ZCOR", variance_scale = "z"))$table$es, tolerance = 1e-8)
})

r_data <- function() {
  x <- data.frame(study = paste0("S", rep(1:10, each = 2)), id = rep(1:2, 10),
    r = c(.10, .25, .32, .41, .05, .18, .55, .62, .21, .30, .44, .38, .12, .27, 1, .40, .35, .29, .48, .52),
    N = rep(c(40, 80, 120, 60, 200), 4))
  x$vi <- (1 - pmin(x$r^2, .99))^2 / (x$N - 1)
  x
}

test_that("fitting_scale = \"r\" keeps r as supplied, including r = 1, and is checked", {
  x <- r_data(); x$r[3] <- 1.2
  d <- suppressWarnings(prepare_data(x, "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", es_id = "id", fitting_scale = "r"))
  expect_identical(unique(d$metaUI__es_type), "COR")
  expect_equal(d$metaUI__effect_size, x$r[-3])
  expect_equal(d$metaUI__variance, x$vi[-3])
  expect_identical(attr(d, "metaUI_validation")$exclusions$reason, "COR outside [-1, 1]")
  # On Fisher's z, r = 1 has no transform and is left out, with a pointer to fitting_scale.
  expect_warning(z <- prepare_data(r_data(), "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", es_id = "id"), "fitting_scale = \"r\" keeps it", fixed = TRUE)
  expect_identical(unique(z$metaUI__es_type), "ZCOR")
  expect_error(prepare_data(r_data(), "study", "r", variance = "vi", es_id = "id", fitting_scale = "r"), "applies only to es_type")
  expect_error(prepare_data(r_data(), "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", es_id = "id", fitting_scale = "raw"), "must be \"z\"")
})

test_that("on the r scale, models fit r directly and the bias analyses use Fisher z without r = 1", {
  x <- r_data()
  d <- prepare_data(x, "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", es_id = "id", fitting_scale = "r", direction = "positive")
  result <- metaUI:::metaUI_fit_models(d, metaui_default_models())
  table <- result$table
  reference <- metafor::rma.mv(x$r, metafor::vcalc(x$vi, cluster = x$study, obs = x$id, rho = .6), random = ~ 1 | study/id, data = x, test = "t", dfs = "contain", method = "REML")
  ml <- table[table$Model == "Random-Effects Multilevel Model", ]
  expect_equal(c(ml$es, ml$LCL), c(as.numeric(reference$b), reference$ci.lb), tolerance = 1e-6)
  expect_equal(ml$fit_es, ml$es)
  # Trim-and-fill on study averages of Fisher z: r = 1 is left out before averaging.
  keep <- abs(x$r) < 1
  zx <- data.frame(study = x$study[keep], yi = atanh(x$r[keep]), vi = x$vi[keep] / (1 - x$r[keep]^2)^2)
  z <- do.call(rbind, lapply(split(zx, zx$study), function(s) {
    V <- .6 * sqrt(outer(s$vi, s$vi)); diag(V) <- s$vi
    data.frame(metaUI__effect_size = mean(s$yi), metaUI__se = sqrt(sum(V)) / nrow(s))
  }))
  # Every study survives; S8 keeps only its r = .40.
  expect_setequal(as.character(result$bias_agg$metaUI__study_id), unique(x$study))
  expect_equal(result$bias_agg$metaUI__effect_size[result$bias_agg$metaUI__study_id == "S8"], atanh(.40))
  tf <- metaUI:::metaUI_trimfill(z[match(result$bias_agg$metaUI__study_id, rownames(z)), ])
  row <- table[table$Model == "Trim-and-fill", ]
  expect_identical(row$status, "ok")
  expect_equal(c(row$fit_es, row$es), c(as.numeric(tf$b), tanh(as.numeric(tf$b))), tolerance = 1e-6)
  expect_equal(row$bias_excluded_rows, 1L)
  pc <- metaUI:::metaUI_pcurve_data(d)
  first <- x[keep, ]; first <- first[!duplicated(first$study), ]
  expect_equal(pc$TE[pc$studlab == "S8"], atanh(.40))
  expect_equal(pc$TE, atanh(first$r[match(pc$studlab, first$study)]))
  # Alternatives follow the fitting scale.
  x$r2 <- pmin(x$r * 1.1, 1)
  alt <- prepare_data(x, "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", es_id = "id", fitting_scale = "r",
    alternatives = list(Corrected = list(es_field = "r2", variance = "vi", es_type = "COR", variance_scale = "r", justification = "Attenuation-corrected.")))
  expect_equal(metaUI:::metaUI_select_computation(alt, "alt1")$metaUI__effect_size, x$r2)
})

test_that("ratio models are fitted on the log scale, as metafor fits them, and shown exponentiated", {
  bcg <- data.frame(trial = 1:13,
    tpos = c(4, 6, 3, 62, 33, 180, 8, 505, 29, 17, 186, 5, 27), tneg = c(119, 300, 228, 13536, 5036, 1361, 2537, 87886, 7470, 1699, 50448, 2493, 16886),
    cpos = c(11, 29, 11, 248, 47, 372, 10, 499, 45, 65, 141, 3, 29), cneg = c(128, 274, 209, 12619, 5761, 1079, 619, 87892, 7232, 1600, 27197, 2338, 17825))
  d <- suppressMessages(prepare_data(bcg, "trial", counts = c(ai = "tpos", bi = "tneg", ci = "cpos", di = "cneg"), es_type = "OR", direction = "negative"))
  result <- metaUI:::metaUI_fit_models(d, metaui_default_models())
  table <- result$table
  ml <- metafor::rma.mv(d$metaUI__effect_size, d$metaUI__variance, random = ~ 1 | metaUI__study_id/metaUI__effect_id,
    data = d, test = "t", dfs = "contain", method = "REML", sparse = TRUE)
  row <- table[table$Model == "Random-Effects Multilevel Model", ]
  expect_equal(c(row$fit_es, row$fit_LCL, row$fit_UCL), c(as.numeric(ml$b), ml$ci.lb, ml$ci.ub), tolerance = 1e-8)
  pred <- predict(ml)
  expect_equal(c(row$es, row$LCL, row$UCL, row$PI_LCL, row$PI_UCL), exp(c(ml$b, ml$ci.lb, ml$ci.ub, pred$pi.lb, pred$pi.ub)), tolerance = 1e-8)
  expect_true(all(table$status == "ok"), info = paste(table$Model, table$reason))
  expect_equal(table$es, exp(table$fit_es))
  # P-curve's tests work from the Wald z of the log ratios, oriented by the declared direction.
  pc <- metaUI:::metaUI_pcurve_data(d)
  expect_equal(pc$TE / pc$seTE, (-d$metaUI__effect_size / d$metaUI__se)[match(pc$studlab, d$metaUI__study_id)])
})
