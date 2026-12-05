# Study-level aggregation for the bias models: unweighted (BHHR), GLS and first effect.

test_that("unweighted and GLS aggregation match metafor::aggregate.escalc; first keeps the first row", {
  coles <- utils::read.csv(system.file("extdata", "coles2019.csv", package = "metaUI"))
  d <- suppressMessages(prepare_data(coles, "study_id", "yi", variance = "vi", es_id = "es_id", direction = "positive"))
  es <- metafor::escalc(yi = yi, vi = vi, data = coles)
  for (rho in c(0, .8)) {
    for (method in c("unweighted", "gls")) {
      a <- metaUI:::metaUI_aggregate(d, correlation = rho, method = method)
      ref <- as.data.frame(metafor::aggregate.escalc(es, cluster = study_id, struct = "CS", rho = rho, weighted = method == "gls"))
      ref <- ref[match(as.character(a$metaUI__study_id), as.character(ref$study_id)), ]
      expect_equal(a$metaUI__effect_size, ref$yi, tolerance = 1e-11)
      expect_equal(a$metaUI__variance, ref$vi, tolerance = 1e-11)
    }
  }
  # Explicit covariance algebra for one study with two effects at rho = .6.
  d <- prepared()
  idx <- which(d$metaUI__study_id == "B")
  vi <- d$metaUI__variance[idx]; y <- d$metaUI__effect_size[idx]
  V <- diag(sqrt(vi)) %*% matrix(c(1, .6, .6, 1), 2) %*% diag(sqrt(vi))
  u <- metaUI:::metaUI_aggregate(d, .6)
  expect_equal(c(u$metaUI__effect_size[2], u$metaUI__variance[2]), c(mean(y), sum(V) / 4), tolerance = 1e-10)
  g <- metaUI:::metaUI_aggregate(d, .6, method = "gls")
  expect_equal(g$metaUI__variance[2], 1 / sum(solve(V)), tolerance = 1e-10)
  f <- metaUI:::metaUI_aggregate(d, .6, "first")
  first <- !duplicated(d$metaUI__study_id)
  expect_equal(f$metaUI__effect_size, d$metaUI__effect_size[first])
  expect_equal(f$metaUI__variance, d$metaUI__variance[first])
  expect_equal(f$metaUI__se, sqrt(d$metaUI__variance[first]))
  expect_error(metaUI:::metaUI_aggregate(d, 1), "correlation")
  expect_error(metaUI:::metaUI_aggregate(d, .6, method = "aggregate"), "Unknown aggregation method")
})

test_that("GLS flags negative weights, and a non-converging bias model recovers with a damped retry", {
  skip_without_app_packages()
  coles <- utils::read.csv(system.file("extdata", "coles2019.csv", package = "metaUI"))
  d <- suppressMessages(prepare_data(coles, "study_id", "yi", variance = "vi", es_id = "es_id", direction = "positive"))
  g8 <- metaUI:::metaUI_aggregate(d, correlation = .8, method = "gls")
  diagnostics <- attr(g8, "metaUI_aggregation_diagnostics")
  expect_identical(c(diagnostics$multi_effect_studies, diagnostics$n_negative_weights, diagnostics$n_out_of_range), c(61L, 11L, 7L))
  expect_true("117" %in% diagnostics$negative_weight_studies)
  # Study 117: the unweighted average is positive; GLS at rho = .8 flips its sign.
  u8 <- metaUI:::metaUI_aggregate(d, correlation = .8, method = "unweighted")
  expect_equal(u8$metaUI__effect_size[as.character(u8$metaUI__study_id) == "117"], .7343598, tolerance = 1e-5)
  expect_equal(g8$metaUI__effect_size[as.character(g8$metaUI__study_id) == "117"], -1.323668, tolerance = 1e-5)
  aksayli <- utils::read.csv(system.file("extdata", "aksayli2019.csv", package = "metaUI"))
  d <- suppressMessages(prepare_data(aksayli, "study_id", "yi", variance = "vi", es_id = "es_id", direction = "positive"))
  agg <- metaUI:::metaUI_aggregate(d, correlation = .6, method = "unweighted")
  expect_error(metafor::rma.uni(yi = agg$metaUI__effect_size, sei = agg$metaUI__se, method = "ML", test = "knha"), "did not converge")
  tf <- metaUI:::metaUI_fit_models(d, metaui_default_models()[3, ], correlation = .6, aggregation = "unweighted")$table
  reference <- metaUI:::metaUI_trimfill(agg, control = list(stepadj = .5, maxiter = 1000))
  expect_identical(tf$status, "ok")
  expect_equal(tf$es, as.numeric(reference$b), tolerance = 1e-10)
})
