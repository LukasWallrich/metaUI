# Study-level aggregation for bias models: unweighted (BHHR), GLS and first effect.

test_that("unweighted, GLS and first aggregation match metafor::aggregate.escalc and flag negative weights", {
  coles <- utils::read.csv(system.file("extdata", "coles2019.csv", package = "metaUI"))
  d <- suppressMessages(prepare_data(coles, "study_id", "yi", variance = "vi", es_id = "es_id", direction = "positive"))
  es <- metafor::escalc(yi = yi, vi = vi, data = coles)
  check_agg <- function(dat, esc, study_col, rho, method) {
    a <- metaUI:::metaUI_aggregate(dat, correlation = rho, method = method)
    ref <- as.data.frame(metafor::aggregate.escalc(esc, cluster = esc[[study_col]], struct = "CS", rho = rho, weighted = method == "gls"))
    ref <- ref[match(as.character(a$metaUI__study_id), as.character(ref[[study_col]])), ]
    expect_equal(c(a$metaUI__effect_size, a$metaUI__variance, a$metaUI__se), c(ref$yi, ref$vi, sqrt(ref$vi)), tolerance = 1e-11)
    a
  }
  u8 <- check_agg(d, es, "study_id", .8, "unweighted")
  g8 <- check_agg(d, es, "study_id", .8, "gls")
  diag8 <- attr(g8, "metaUI_aggregation_diagnostics")
  expect_identical(c(diag8$multi_effect_studies, diag8$n_negative_weights, diag8$n_out_of_range), c(61L, 11L, 7L))
  expect_true("117" %in% diag8$negative_weight_studies)
  expect_equal(c(u8$metaUI__effect_size[as.character(u8$metaUI__study_id) == "117"],
    g8$metaUI__effect_size[as.character(g8$metaUI__study_id) == "117"]), c(.7343598, -1.323668), tolerance = 1e-5)
  p <- prepared(); esp <- metafor::escalc(yi = yi, vi = vi, data = fixture())
  for (method in c("unweighted", "gls")) check_agg(p, esp, "study", 0, method)
  f <- metaUI:::metaUI_aggregate(p, .6, "first"); first <- !duplicated(p$metaUI__study_id)
  expect_equal(list(f$metaUI__effect_size, f$metaUI__variance, f$metaUI__se),
    list(p$metaUI__effect_size[first], p$metaUI__variance[first], sqrt(p$metaUI__variance[first])))
  expect_error(metaUI:::metaUI_aggregate(p, 1), "correlation")
  expect_error(metaUI:::metaUI_aggregate(p, .6, method = "aggregate"), "Unknown aggregation method")
})
