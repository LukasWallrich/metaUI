# prepare_data(): what enters the analysis, and what it refuses.

test_that("invalid required values, variance/SE disagreement and post-prep tampering are caught", {
  x <- fixture(); x$vi[2] <- 0; x$yi[4] <- Inf
  expect_warning(d <- prepared(x), "2 rows excluded")
  expect_equal(attr(d, "metaUI_validation")$exclusions$row, c(2L, 4L))
  expect_error(prepared(x, na.rm = FALSE), "Invalid required")
  x <- fixture(); x$id[2] <- 1; expect_error(prepared(x), "unique within study")
  expect_error(prepared(es_type = "MD"), "Supported metrics")
  expect_error(prepare_data(fixture(), "study", "yi", variance = "vi"), "direction is required")
  expect_error(prepare_data(fixture(), "study", "yi", variance = "vi", direction = NULL), "direction is required")
  expect_error(prepare_data(fixture(), "study", "yi", variance = "vi", direction = NA_character_), "direction is required")
  expect_error(prepare_data(fixture(), "study", "yi", variance = "vi", direction = "up"), "direction is required")
  expect_error(prepare_data(fixture(), "study", "yi", variance = "vi", direction = c("positive", "negative")), "direction is required")
  expect_error(prepare_data(fixture(), "study", "yi", direction = "unspecified"), "Supply variance")
  expect_error(prepare_data(fixture(), "study", "yi", variance = "vi", url = "study", direction = "unspecified"), "Column mappings must be distinct")
  expect_error(prepare_data(fixture(), "study", "yi", variance = "vi", url = "missing_col", direction = "unspecified"), "Mapped URL column not found")
  # A 100-fold variance/SE disagreement is caught even at tiny absolute values.
  x <- fixture(); x$vi <- 1e-10; x$se <- 1e-4
  expect_error(prepare_data(x, "study", "yi", se = "se", variance = "vi", direction = "unspecified"), "disagree")
  x <- fixture(); x$p <- NA_real_; x$p[2] <- 2
  d <- prepare_data(x, "study", "yi", variance = "vi", pvalue = "p", direction = "unspecified")
  expect_equal(c(nrow(d), attr(d, "metaUI_validation")$optional_inputs$invalid_p, length(unique(d$metaUI__effect_id))), c(16, 1, 16))
  bad <- prepared(); bad$metaUI__es_type[2] <- "ZCOR"; expect_error(fit(bad), "Mixed or missing")
  bad <- prepared(); bad$metaUI__effect_id[2] <- bad$metaUI__effect_id[1]; expect_error(fit(bad), "unique within study")
  bad <- prepared(); bad$metaUI__variance[1] <- -1; expect_error(fit(bad), "contract failed")
  expect_error(fit(prepared()[0, ]), "No eligible rows")
})

test_that("filters keep unmapped NAs, distinct unambiguous IDs and explicit categories", {
  x <- fixture(); x$grp <- factor(rep(c("a", "b"), 8)); x$grp[3] <- NA; x$dose <- c(1:15, NA); x$unused <- c(NA, rep(1, 15))
  expect_warning(d <- prepared(x, filters = c(Group = "grp", Dose = "dose"), na.rm = TRUE), "2 rows excluded")
  expect_equal(nrow(d), 14L)
  expect_identical(levels(prepared(x, filters = c(Group = "grp", Dose = "dose"))$metaUI__filter_Group), c("a", "b", "(Missing)"))
  x$kind <- factor(rep(c("x", "y"), each = 8)); x$none <- NA_real_; x$txt <- rep(c("b", "a"), 8)
  expect_error(prepared(x, filters = c("A B" = "grp", A_B = "kind")), "differ only in spaces or symbols")
  expect_error(prepared(x, filters = c(Dose = "dose", "Dose include NA" = "grp")), "missing-value checkbox")
  expect_no_error(prepared(x, filters = c(Group = "grp", Group_include_NA = "kind")))
  expect_error(prepared(x, filters = "none"), "has no values")
  ids <- metaUI:::metaUI_filter_id(c("metaUI__filter_Größe", "metaUI__filter_Grüße", "metaUI__filter_国家", "metaUI__filter_Dose (mg)"))
  expect_true(anyDuplicated(ids) == 0L && all(grepl("^[A-Za-z0-9_-]+$", ids)))
  expect_message(dt <- prepared(x, filters = c(Group = "txt")), "used as categories")
  expect_identical(levels(dt$metaUI__filter_Group), c("a", "b"))
})

test_that("correlations transform once, check variance scale against N, and se.from.p() matches Altman-Bland", {
  x <- fixture(); x$yi <- x$yi / 2
  expect_error(prepared(x, es_type = "COR", variance_scale = "z"), "COR takes r-scale variances")
  expect_error(prepared(es_type = "OR", variance_scale = "r"), "log ratios")
  d <- prepared(x, es_type = "COR", variance_scale = "r")
  expect_equal(list(d$metaUI__effect_size, d$metaUI__variance), list(atanh(x$yi), x$vi / (1 - x$yi^2)^2))
  set.seed(4); N <- round(runif(12, 40, 200)); r <- runif(12, .3, .6)
  y <- data.frame(study = paste0("S", 1:12), N = N, r = r, v_r = (1 - r^2)^2 / (N - 1), v_z = 1 / (N - 3))
  cor <- function(v, ...) prepare_data(y, "study", "r", variance = v, sample_size = "N", es_type = "COR", direction = "unspecified", ...)
  expect_no_warning(cor("v_r")); expect_warning(cor("v_z"), "closer to Fisher's z scale")
  expect_identical(attr(expect_no_warning(cor("v_z", variance_scale = "r")), "metaUI_validation")$variance_scale$source, "stated by the authors")
  res <- se.from.p(effect.size = c(.5, -.5, .4), p = c(.02, .02, NA), N = c(80, 80, 100), effect.size.type = "difference")
  expect_equal(res$StandardError[1], .5 / (-.862 + sqrt(.743 - 2.404 * log(.02))), tolerance = 1e-10)
  expect_true(all(res$LLCI[1:2] < res$ULCI[1:2]) && isTRUE(all.equal(res$LLCI[2], -res$ULCI[1])) && is.na(res$StandardError[3]))
  g <- se.from.p(effect.size = .5, p = .02, N = 80, calculate.g = TRUE)
  expect_equal(c(g$Hedges.g, g$StandardError), c(.5, res$StandardError[1]) * (1 - 3 / (4 * 80 - 9)))
  ratio <- se.from.p(effect.size = c(1.5, NA), p = c(.04, .05), N = c(100, 100), effect.size.type = "ratio")
  expect_true(is.finite(ratio$logStandardError[1]) && is.na(ratio$logStandardError[2]))
})

test_that("2x2 counts match metafor::escalc and exclude impossible, empty-group and double-zero tables", {
  bcg <- data.frame(trial = 1:6, tpos = c(4, 6, 3, 62, 33, 180), tneg = c(119, 300, 228, 13536, 5036, 1361),
    cpos = c(11, 29, 11, 248, 47, 372), cneg = c(128, 274, 209, 12619, 5761, 1079))
  counts <- c(ai = "tpos", bi = "tneg", ci = "cpos", di = "cneg")
  for (measure in c("OR", "RR")) {
    d <- suppressMessages(prepare_data(bcg, "trial", counts = counts, es_type = measure, direction = "unspecified"))
    e <- metafor::escalc(measure, ai = tpos, bi = tneg, ci = cpos, di = cneg, data = bcg)
    expect_equal(c(d$metaUI__effect_size, d$metaUI__variance), c(as.numeric(e$yi), as.numeric(e$vi)), tolerance = 1e-12)
  }
  # Row 1 has no events and row 5 only events in both groups: kept on request, excluded by default.
  x <- data.frame(id = 1:5, e1 = c(0, 4, 10, 2, 20), n1 = c(20, 30, 40, 50, 20), e2 = c(0, 1, 12, 3, 25), n2 = c(25, 30, 40, 50, 25))
  groups <- c(ai = "e1", n1i = "n1", ci = "e2", n2i = "n2")
  expect_equal(prepare_data(x, "id", counts = groups, es_type = "OR", double_zero = "keep", direction = "unspecified")$metaUI__effect_size,
    as.numeric(metafor::escalc("OR", ai = e1, n1i = n1, ci = e2, n2i = n2, data = x)$yi))
  expect_warning(dropped <- prepare_data(x, "id", counts = groups, es_type = "OR", direction = "unspecified"), "2 rows excluded")
  expect_equal(dropped$metaUI__study_id, 2:4)
  bad <- x[1:4, ]; bad$e1[2] <- 40
  expect_warning(d <- prepare_data(bad, "id", counts = groups, es_type = "RR", double_zero = "keep", direction = "unspecified"), "1 rows excluded")
  expect_match(attr(d, "metaUI_validation")$exclusions$reason, "impossible counts")
  empty <- data.frame(study = c("a", "b", "c"), ai = c(0, 3, 4), bi = c(0, 7, 6), ci = c(4, 5, 2), di = c(6, 5, 8))
  expect_warning(d <- prepare_data(empty, "study", es_type = "OR", counts = c(ai = "ai", bi = "bi", ci = "ci", di = "di"), direction = "unspecified"), "1 rows excluded")
  expect_match(attr(d, "metaUI_validation")$exclusions$reason, "a group with no participants")
})

test_that("alternatives and uploads recompute derived columns and reject invalid values", {
  x <- fixture(); x$corrected <- x$yi * .9; x$vc <- x$vi * .81
  args <- list(Corrected = list(es_field = "corrected", variance = "vc", es_type = "SMD", justification = "Illustrative"))
  d <- prepared(x, alternatives = args)
  a <- metaUI:::metaUI_select_computation(d, "alt1")
  expect_equal(list(a$metaUI__effect_size, a$metaUI__es_z, metaUI:::metaUI_select_computation(a)$metaUI__effect_size), list(x$corrected, d$metaUI__es_z, x$yi))
  x$corrected[2] <- NA; expect_error(prepared(x, alternatives = args), "invalid for retained")
  d <- prepared(); upload <- as.data.frame(d); attr(upload, "metaUI_validation") <- NULL
  edited <- upload; edited$metaUI__effect_size[1] <- .9; edited$metaUI__es_z <- 100
  checked <- metaUI:::metaUI_validate_upload(edited, d)
  expect_equal(list(checked$metaUI__effect_size, checked$metaUI__es_z), list(d$metaUI__effect_size, d$metaUI__es_z), tolerance = 1e-10)
  new <- upload[1, ]; new[] <- NA; new$metaUI__study_id <- "added"; new$metaUI__input_effect <- .4; new$metaUI__input_variance <- .04
  last <- tail(metaUI:::metaUI_validate_upload(rbind(upload, new), d), 1)
  expect_true(isTRUE(all.equal(c(last$metaUI__effect_size, last$metaUI__variance), c(.4, .04))) && !is.na(last$metaUI__effect_id))
  text <- upload; text$metaUI__input_effect <- as.character(text$metaUI__input_effect); text$metaUI__input_effect[3] <- "n/a"
  expect_error(metaUI:::metaUI_validate_upload(text, d), "metaUI__input_effect .*row 4")
  scale <- upload; scale$metaUI__es_type[2] <- "COR"; expect_error(metaUI:::metaUI_validate_upload(scale, d), "metaUI__es_type must be")
  rr <- prepare_data(data.frame(id = 1:3, a = c(4, 6, 3), b = c(119, 300, 228), c = c(11, 29, 11), d = c(128, 274, 209)),
    "id", counts = c(ai = "a", bi = "b", ci = "c", di = "d"), es_type = "RR", direction = "unspecified")
  counts <- as.data.frame(rr); counts$metaUI__ai[1] <- 8; counts$metaUI__input_effect <- NA
  expect_equal(metaUI:::metaUI_validate_upload(counts, rr)$metaUI__effect_size[1], as.numeric(metafor::escalc("RR", ai = 8, bi = 119, ci = 11, di = 128)$yi))
  counts$metaUI__ai[1] <- -1; expect_error(metaUI:::metaUI_validate_upload(counts, rr), "Counts must be whole numbers")
})

test_that("selection links restore exact categories and say what no longer fits after a data update", {
  x <- fixture(); x$group <- factor(rep(c("a, b", "Über & ?"), 8)); x$year <- 2001:2016
  d <- prepared(x, filters = c("group", "year"))
  filters <- list(list(id = "metaUI__filter_group", col = "metaUI__filter_group", type = "categorical"),
    list(id = "metaUI__filter_year", col = "metaUI__filter_year", type = "numeric"))
  r <- data.frame(id = c(rep("outliers_z_scores", 2), "metaUI__filter_group", rep("metaUI__filter_year", 2), "metaUI__filter_year_include_NA"),
    selection = c(-1.8, 2.2, "Über & ?", 2002, 2010, "TRUE"))
  q <- metaUI:::metaUI_selection_query(r, "abc", .3, d, filters)
  parsed <- metaUI:::metaUI_parse_selection(q, "abc", d, filters)
  expect_equal(list(parsed$filters$metaUI__filter_group$selection, as.numeric(parsed$filters$metaUI__filter_year$selection), parsed$sesoi, parsed$stale),
    list("Über & ?", c(2002, 2010), .3, FALSE))
  # Against the same build, a damaged or unknown value is an error, not a silent change.
  expect_error(metaUI:::metaUI_parse_selection(sub("group=[^&]*", "group=Uber", q), "abc", d, filters), "Unknown")
  expect_error(metaUI:::metaUI_parse_selection(paste0(q, "&zz"), "abc", d, filters), "incomplete or damaged")
  old <- metaUI:::metaUI_parse_selection("?metaui=old&group=a%2C+b,gone&year=1990,2005", "abc", d, filters)
  expect_equal(list(old$stale, old$filters$metaUI__filter_group$selection, as.numeric(old$filters$metaUI__filter_year$selection)), list(TRUE, "a, b", c(2001, 2005)))
  expect_match(old$adjusted, "gone no longer in the data", all = FALSE)
})
