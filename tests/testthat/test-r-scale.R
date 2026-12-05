# Correlations fitted on the r scale (prepare_data(fitting_scale = "r")); bias analyses stay on Fisher's z.

r_data <- function() {
  data.frame(study = paste0("S", rep(1:10, each = 2)), id = rep(1:2, 10),
    r = c(.10, .25, .32, .41, .05, .18, .55, .62, .21, .30, .44, .38, .12, .27, 1, .40, .35, .29, .48, .52),
    N = rep(c(40, 80, 120, 60, 200), 4))
}
with_vi <- function(x) { x$vi <- (1 - pmin(x$r^2, .99))^2 / (x$N - 1); x }

test_that("fitting_scale = \"r\" keeps correlations and variances as supplied, including r = 1", {
  x <- with_vi(r_data()); x$r[3] <- 1.2
  d <- suppressWarnings(prepare_data(x, "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", es_id = "id", fitting_scale = "r"))
  expect_identical(unique(d$metaUI__es_type), "COR")
  expect_identical(unique(d$metaUI__display_scale), "r")
  kept <- x[-3, ]
  expect_equal(d$metaUI__effect_size, kept$r)
  expect_equal(d$metaUI__variance, kept$vi)
  expect_true(1 %in% d$metaUI__effect_size)
  report <- attr(d, "metaUI_validation")
  expect_identical(report$exclusions$reason, "COR outside [-1, 1]")
  expect_identical(report$fitting_scale, "COR")
})

test_that("on Fisher's z, r = 1 is left out with a note that fitting_scale = \"r\" keeps it", {
  x <- with_vi(r_data())
  expect_warning(d <- prepare_data(x, "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", es_id = "id"),
    "1 is a correlation of exactly -1 or 1, whose Fisher z is infinite; fitting_scale = \"r\" keeps it", fixed = TRUE)
  expect_identical(unique(d$metaUI__es_type), "ZCOR")
  expect_identical(unique(attr(d, "metaUI_validation")$exclusions$reason), "COR of -1 or 1 (infinite Fisher z)")
  expect_match(metaUI:::metaUI_exclusions_html(attr(d, "metaUI_validation")), "a correlation of −1 or 1, which has no Fisher z", fixed = TRUE)
})

test_that("fitting_scale is checked", {
  x <- with_vi(r_data())
  expect_error(prepare_data(x, "study", "r", variance = "vi", es_id = "id", fitting_scale = "r"), "applies only to es_type")
  expect_error(prepare_data(x, "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", es_id = "id", fitting_scale = "raw"), "must be \"z\"")
})

test_that("models fit r directly, and bias analyses use Fisher's z without r = 1", {
  skip_without_app_packages()
  x <- with_vi(r_data())
  d <- prepare_data(x, "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", es_id = "id", fitting_scale = "r", direction = "positive")
  models <- metaui_default_models()
  result <- metaUI:::metaUI_fit_models(d, models)
  table <- result$table
  # The multilevel model on r, as metafor fits it from the supplied values.
  V <- metafor::vcalc(x$vi, cluster = x$study, obs = x$id, rho = .6)
  reference <- metafor::rma.mv(x$r, V, random = ~ 1 | study/id, data = x, test = "t", dfs = "contain", method = "REML")
  ml <- table[table$Model == "Random-Effects Multilevel Model", ]
  expect_equal(ml$es, as.numeric(reference$b), tolerance = 1e-6)
  expect_equal(ml$LCL, reference$ci.lb, tolerance = 1e-6)
  expect_equal(ml$fit_es, ml$es)
  # Trim-and-fill on study averages of Fisher z: r = 1 is left out before averaging, so its study averages only r = .40.
  keep <- abs(x$r) < 1
  zx <- data.frame(study = x$study[keep], yi = atanh(x$r[keep]), vi = x$vi[keep] / (1 - x$r[keep]^2)^2)
  z <- do.call(rbind, lapply(split(zx, zx$study), function(s) {
    V <- 0.6 * sqrt(outer(s$vi, s$vi)); diag(V) <- s$vi
    data.frame(metaUI__effect_size = mean(s$yi), metaUI__se = sqrt(sum(V)) / nrow(s))
  }))
  expect_equal(result$bias_agg$metaUI__effect_size[result$bias_agg$metaUI__study_id == "S8"], atanh(.40))
  tf <- metaUI:::metaUI_trimfill(z[match(result$bias_agg$metaUI__study_id, rownames(z)), ])
  row <- table[table$Model == "Trim-and-fill", ]
  expect_identical(row$status, "ok")
  expect_equal(row$fit_es, as.numeric(tf$b), tolerance = 1e-6)
  expect_equal(row$es, tanh(as.numeric(tf$b)), tolerance = 1e-6)
  expect_equal(row$analysis_rows, 10)
  # A selection of only r = 1, as a plain data frame (uploads, code export), leaves the bias analyses nothing.
  ones <- metaUI:::metaUI_bias_data(as.data.frame(d)[d$metaUI__effect_size == 1, ])
  expect_identical(nrow(ones), 0L)
  # P-curve's inputs are Fisher z too.
  pc <- metaUI:::metaUI_pcurve_data(d)
  first <- x[abs(x$r) < 1, ]; first <- first[!duplicated(first$study), ]
  expect_equal(pc$TE, atanh(first$r[match(pc$studlab, first$study)]))
  expect_equal(pc$TE[pc$studlab == "S8"], atanh(.40))
  expect_equal(row$bias_excluded_rows, 1L)
  expect_equal(row$collapsed_rows, nrow(x) - 1L - 10L)
})

test_that("alternatives of correlations follow the fitting scale", {
  x <- with_vi(r_data()); x$r2 <- pmin(x$r * 1.1, 1)
  d <- prepare_data(x, "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", es_id = "id", fitting_scale = "r",
    alternatives = list(Corrected = list(es_field = "r2", variance = "vi", es_type = "COR", variance_scale = "r", justification = "Attenuation-corrected.")))
  alt <- metaUI:::metaUI_select_computation(d, "alt1")
  expect_equal(alt$metaUI__effect_size, x$r2)
  expect_identical(unique(alt$metaUI__es_type), "COR")
  back <- metaUI:::metaUI_select_computation(alt, "primary", contract = d)
  expect_equal(back$metaUI__effect_size, x$r)
})

test_that("an app fitted on r says so and draws the bias analyses on Fisher z", {
  skip_on_cran() # builds an app; CI runs it
  skip_without_app_packages()
  x <- with_vi(r_data())
  d <- prepare_data(x, "study", "r", variance = "vi", es_type = "COR", variance_scale = "r", es_id = "id", fitting_scale = "r", direction = "positive")
  path <- tempfile(); on.exit(unlink(path, recursive = TRUE))
  suppressMessages(generate_shiny(d, "On r", primary_model = "Random-Effects Multilevel Model", save_to_folder = path, launch_app = FALSE))
  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(path)
  env <- new.env(parent = globalenv()); suppressMessages(sys.source("global.R", env))
  defaults <- metaUI:::static_default_inputs(env); attr(defaults, "z_slider") <- NULL
  shiny::testServer(env$server, {
    do.call(session$setInputs, defaults)
    session$setInputs(go = 1)
    expect_match(output$primary_estimate$html, "<i>r</i> = <b>", fixed = TRUE)
    expect_match(output$scale_note$html, "Correlations are fitted on the r scale", fixed = TRUE)
    expect_identical(bias_agg()$metaUI__es_type[1], "ZCOR")
    expect_match(output$funnel_key$html, "Positions follow the Fisher <i>z</i> scale", fixed = TRUE)
    # Z-curve runs on Fisher z; this small selection has too few significant results, and nothing else may fail.
    zc <- zcurve_fit()$result
    if (inherits(zc, "error")) expect_match(conditionMessage(zc), "There must be at least 10 (informative )?z-scores in the fitting range")
    code <- reproduction_code("R")
    expect_match(code, "Correlations are fitted on the r scale", fixed = TRUE)
    # Leaving out studies from a bias model, fitted on Fisher z, shows its refits as r from z; other models stay on r.
    expect_identical(loo_scale("Random-Effects Multilevel Model", df_filtered()), df_filtered())
    spec <- env$models_to_run[env$models_to_run$name == "Trim-and-fill", , drop = FALSE]
    refits <- metaUI_loo_refit(df_filtered(), spec, studies = c("S1", "S2"))
    full <- estimatesreactive()$table[estimatesreactive()$table$Model == "Trim-and-fill", ]
    loo <- metaUI_leave_one_out(refits, c(es = full$fit_es, LCL = full$fit_LCL, UCL = full$fit_UCL), loo_scale("Trim-and-fill", df_filtered()))
    expect_equal(sort(loo$es), sort(tanh(refits$es)))
    expect_equal(loo$change, loo$es - full$es)
  })
})
