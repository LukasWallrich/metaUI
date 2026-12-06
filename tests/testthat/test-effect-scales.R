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
  d_bad <- suppressWarnings(prepare_data(bad, "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", es_id = "id", fitting_scale = "r"))
  expect_identical(unique(d_bad$metaUI__es_type), "COR")
  expect_equal(d_bad$metaUI__effect_size, bad$r[-3])
  expect_warning(z <- prepare_data(x, "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", es_id = "id"), "fitting_scale = \"r\" keeps it", fixed = TRUE)
  expect_identical(unique(z$metaUI__es_type), "ZCOR")
  expect_error(prepare_data(x, "study", "r", variance = "vi", es_id = "id", fitting_scale = "r"), "applies only to es_type")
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
  alt <- prepare_data(x, "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", es_id = "id", fitting_scale = "r",
    alternatives = list(Corrected = list(es_field = "r2", variance = "vi", es_type = "COR", variance_scale = "r", justification = "Attenuation-corrected.")))
  expect_equal(metaUI:::metaUI_select_computation(alt, "alt1")$metaUI__effect_size, x$r2)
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

test_that("correlations fitted on r are drawn within -1 and 1, with arrows where intervals pass them", {
  scale <- metaUI:::metaUI_track_scale(c(-1.08, -0.08, 0.92, 0.3), bounds = c(-1, 1))
  expect_identical(scale$limits[1], -1)
  row <- metaUI:::metaUI_track_row(scale, -0.08, -1.08, 0.92, diamond = TRUE)
  expect_match(row, "metaui-track-arrow-left", fixed = TRUE)
  expect_no_match(row, "metaui-track-arrow-right|metaui-track-diamond")
  expect_no_match(row, "left:-")
  # Unbounded scales are unchanged.
  expect_lt(metaUI:::metaUI_track_scale(c(-1.08, 0.92))$limits[1], -1.08)
  rows <- data.frame(kind = c("Model summary", "Selected effect", "Selected effect"), label = c("Model", "A", "B"), study = c(NA, "A", "B"),
    es = c(-0.08, 0.5, -0.4), LCL = c(-1.08, 0.1, -1.6), UCL = c(0.92, 0.9, 0.8))
  plot <- metaUI:::metaUI_forest_plot(rows, "r", limits = range(c(rows$LCL, rows$UCL)))
  built <- ggplot2::ggplot_build(plot)
  expect_equal(built$layout$panel_params[[1]]$x$limits[1], -1)
  arrows <- Filter(function(layer) !is.null(layer$geom_params$arrow), plot$layers)
  expect_length(arrows, 2L) # the effects' and the clipped summary diamond's
  expect_true(all(unlist(lapply(built$data, function(d) c(d$x, d$xend)[is.finite(c(d$x, d$xend))])) >= -1))
  # An estimate beyond 1 still gets its arrow, drawn just inside the end.
  beyond <- data.frame(kind = c("Model summary", "Selected effect"), label = c("Model", "A"), study = c(NA, "A"), es = c(1.1, .5), LCL = c(.7, .1), UCL = c(1.5, .9))
  plot <- metaUI:::metaUI_forest_plot(beyond, "r", limits = c(.1, 1.5))
  arrow <- suppressWarnings(ggplot2::ggplot_build(plot))$data[[which(vapply(plot$layers, function(l) !is.null(l$geom_params$arrow), logical(1)))]]
  expect_equal(nrow(arrow), 1L)
  expect_true(arrow$x < 1 && arrow$xend == 1)
})
