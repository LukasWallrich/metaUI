# prepare_data(): what enters the analysis, and what it refuses.

test_that("invalid required values are excluded with a report; ambiguous inputs are refused", {
  d <- prepared()
  expect_equal(nrow(d), 16)
  expect_true(all(is.na(d$metaUI__N)) && all(is.na(d$metaUI__pvalue)))
  expect_s3_class(d, "tbl_df")
  x <- fixture(); x$vi[2] <- 0; x$yi[4] <- Inf
  expect_warning(d <- prepared(x), "2 rows excluded")
  expect_equal(attr(d, "metaUI_validation")$exclusions$row, c(2L, 4L))
  expect_error(prepared(x, na.rm = FALSE), "Invalid required")
  x <- fixture(); x$id[2] <- 1
  expect_error(prepared(x), "unique within study")
  expect_error(prepared(es_type = "MD"), "Supported metrics")
  expect_error(prepare_data(fixture(), "study", "yi"), "Supply variance")
  # A 100-fold disagreement is caught even at tiny absolute values.
  x <- fixture(); x$vi <- 1e-10; x$se <- 1e-4
  expect_error(prepare_data(x, "study", "yi", se = "se", variance = "vi"), "disagree")
  expect_error(prepare_data(fixture(), "study", "yi", variance = "vi", url = "study"), "Column mappings must be distinct")
  expect_error(prepare_data(fixture(), "study", "yi", variance = "vi", url = "missing_col"), "Mapped URL column not found")
  # Invalid optional values are counted, not used, and do not remove the row.
  x <- fixture(); x$p <- NA_real_; x$N <- 100; x$N[1] <- NA; x$p[2] <- 2
  d <- prepare_data(x, "study", "yi", variance = "vi", pvalue = "p", sample_size = "N")
  expect_equal(nrow(d), 16)
  expect_equal(attr(d, "metaUI_validation")$optional_inputs$invalid_p, 1)
  # Without es_id, every row is its own effect.
  d2 <- prepare_data(fixture(), "study", "yi", variance = "vi", es_label = "label")
  expect_equal(length(unique(d2$metaUI__effect_id)), 16)
})

test_that("na.rm = TRUE drops rows missing a mapped filter, but not an unmapped column", {
  x <- fixture()
  x$grp <- factor(rep(c("a", "b"), 8)); x$grp[3] <- NA
  x$dose <- c(1:15, NA)
  x$unused <- c(NA, rep(1, 15))
  expect_warning(d <- prepared(x, filters = c(Group = "grp", Dose = "dose"), na.rm = TRUE), "2 rows excluded")
  expect_equal(nrow(d), 14)
  expect_true(1 %in% d$metaUI__effect_id[d$metaUI__study_id == "A"])
  kept <- prepared(x, filters = c(Group = "grp", Dose = "dose"))
  expect_equal(nrow(kept), 16)
  expect_identical(levels(kept$metaUI__filter_Group), c("a", "b", "(Missing)"))
})

test_that("filters get distinct, unambiguous IDs and explicit categories", {
  x <- fixture(); x$grp <- factor(rep(c("a", "b"), 8)); x$kind <- factor(rep(c("x", "y"), each = 8))
  expect_error(prepared(x, filters = c("A B" = "grp", A_B = "kind")), "differ only in spaces or symbols")
  expect_error(prepared(x, filters = c(G = "grp", G = "kind")), "must be distinct")
  x$none <- NA_real_
  expect_error(prepared(x, filters = "none"), "has no values")
  ids <- metaUI:::metaUI_filter_id(c("metaUI__filter_Größe", "metaUI__filter_Grüße", "metaUI__filter_国家", "metaUI__filter_Dose (mg)"))
  expect_false(anyDuplicated(ids) > 0)
  expect_true(all(grepl("^[A-Za-z0-9_-]+$", ids)))
  # Text filters become categories in alphabetical order, and the author is told.
  x <- fixture(); x$grp <- rep(c("b", "a"), 8)
  expect_message(d <- prepared(x, filters = c(Group = "grp")), "used as categories")
  expect_identical(levels(d$metaUI__filter_Group), c("a", "b"))
  expect_silent(prepared(x, filters = c(Group = "grp"), categorical_filters = "grp"))
})

test_that("correlations are transformed once, and their variances are checked against N", {
  x <- fixture(); x$yi <- x$yi / 2
  expect_error(prepared(x, es_type = "COR", variance_scale = "z"), "COR takes r-scale variances")
  expect_error(prepared(es_type = "OR", variance_scale = "r"), "log ratios")
  d <- prepared(x, es_type = "COR", variance_scale = "r")
  expect_equal(d$metaUI__effect_size, atanh(x$yi))
  expect_equal(d$metaUI__variance, x$vi / (1 - x$yi^2)^2)
  z <- x; z$yi <- atanh(x$yi); z$vi <- x$vi / (1 - x$yi^2)^2
  expect_equal(prepared(z, es_type = "ZCOR", variance_scale = "z")$metaUI__effect_size, z$yi)
  # Variances on the wrong scale would give wrong weights: the scale is checked against N.
  set.seed(4)
  N <- round(runif(12, 40, 200)); r <- runif(12, .3, .6)
  y <- data.frame(study = paste0("S", 1:12), N = N, r = r, v_r = (1 - r^2)^2 / (N - 1), v_z = 1 / (N - 3))
  cor <- function(variance, ...) prepare_data(y, "study", "r", variance = variance, sample_size = "N", es_type = "COR", ...)
  expect_no_warning(cor("v_r"))
  expect_warning(cor("v_z"), "closer to Fisher's z scale")
  expect_no_warning(confirmed <- cor("v_z", variance_scale = "r"))
  expect_identical(attr(confirmed, "metaUI_validation")$variance_scale$source, "stated by the authors")
})

test_that("2x2 counts give metafor::escalc's log ratios; empty and double-zero tables follow stated rules", {
  bcg <- data.frame(trial = 1:6, tpos = c(4, 6, 3, 62, 33, 180), tneg = c(119, 300, 228, 13536, 5036, 1361),
    cpos = c(11, 29, 11, 248, 47, 372), cneg = c(128, 274, 209, 12619, 5761, 1079))
  counts <- c(ai = "tpos", bi = "tneg", ci = "cpos", di = "cneg")
  for (measure in c("OR", "RR")) {
    d <- suppressMessages(prepare_data(bcg, "trial", counts = counts, es_type = measure))
    e <- metafor::escalc(measure, ai = tpos, bi = tneg, ci = cpos, di = cneg, data = bcg)
    expect_equal(d$metaUI__effect_size, as.numeric(e$yi), tolerance = 1e-12)
    expect_equal(d$metaUI__variance, as.numeric(e$vi), tolerance = 1e-12)
  }
  expect_error(prepare_data(bcg, "trial", "tpos", variance = "tneg", counts = counts, es_type = "OR"), "leave es_field")
  expect_error(prepare_data(bcg, "trial", counts = c(ai = "tpos", ci = "cpos"), es_type = "OR"), "counts must name")
  # A zero cell gets 0.5 added to every cell; impossible or empty-group tables are left out with a reason.
  x <- data.frame(id = 1:4, e1 = c(0, 4, 10, 2), n1 = c(20, 30, 40, 50), e2 = c(0, 1, 12, 3), n2 = c(25, 30, 40, 50))
  groups <- c(ai = "e1", n1i = "n1", ci = "e2", n2i = "n2")
  kept <- prepare_data(x, "id", counts = groups, es_type = "OR", double_zero = "keep")
  expect_equal(kept$metaUI__effect_size, as.numeric(metafor::escalc("OR", ai = e1, n1i = n1, ci = e2, n2i = n2, data = x)$yi))
  expect_warning(dropped <- prepare_data(x, "id", counts = groups, es_type = "OR"), "1 rows excluded")
  expect_equal(dropped$metaUI__study_id, 2:4)
  bad <- x; bad$e1[2] <- 40
  expect_warning(d <- prepare_data(bad, "id", counts = groups, es_type = "RR", double_zero = "keep"), "1 rows excluded")
  expect_match(attr(d, "metaUI_validation")$exclusions$reason, "impossible counts")
  empty <- data.frame(study = c("a", "b", "c"), ai = c(0, 3, 4), bi = c(0, 7, 6), ci = c(4, 5, 2), di = c(6, 5, 8))
  expect_warning(d <- prepare_data(empty, "study", es_type = "OR", counts = c(ai = "ai", bi = "bi", ci = "ci", di = "di")), "1 rows excluded")
  expect_match(attr(d, "metaUI_validation")$exclusions$reason, "a group with no participants")
})

test_that("alternative computations keep each effect's identity and enforce their own scales", {
  x <- fixture(); x$corrected <- x$yi * .9; x$vc <- x$vi * .81
  args <- list(Corrected = list(es_field = "corrected", variance = "vc", es_type = "SMD", justification = "Illustrative correction"))
  d <- prepared(x, alternatives = args, primary_label = "Original")
  a <- metaUI:::metaUI_select_computation(d, "alt1")
  expect_equal(a$metaUI__effect_size, x$corrected)
  expect_equal(a$metaUI__variance, x$vc)
  expect_identical(a$metaUI__effect_id, d$metaUI__effect_id)
  expect_identical(a$metaUI__es_z, d$metaUI__es_z)
  expect_equal(metaUI:::metaUI_select_computation(a)$metaUI__effect_size, x$yi)
  args$Corrected$justification <- NA_character_
  expect_error(prepared(x, alternatives = args), "justification")
  args$Corrected$justification <- "Illustrative correction"
  x$corrected[2] <- NA
  expect_error(prepared(x, alternatives = args), "invalid for retained")
})

test_that("uploads recompute derived columns and refuse values that would change the analysis silently", {
  d <- prepared()
  upload <- as.data.frame(d); attr(upload, "metaUI_validation") <- NULL
  # Edits to derived columns are ignored; they follow the source columns.
  edited <- upload; edited$metaUI__effect_size[1] <- .9; edited$metaUI__es_z <- 100
  checked <- metaUI:::metaUI_validate_upload(edited, d)
  expect_equal(checked$metaUI__effect_size, d$metaUI__effect_size)
  expect_equal(checked$metaUI__es_z, d$metaUI__es_z, tolerance = 1e-10)
  # New rows are taken, with new IDs; invalid cells are named by row.
  new <- upload[1, ]; new[] <- NA
  new$metaUI__study_id <- "added study"; new$metaUI__input_effect <- .4; new$metaUI__input_variance <- .04
  last <- tail(metaUI:::metaUI_validate_upload(rbind(upload, new), d), 1)
  expect_equal(c(last$metaUI__effect_size, last$metaUI__variance), c(.4, .04))
  expect_false(is.na(last$metaUI__effect_id))
  text <- upload; text$metaUI__input_effect <- as.character(text$metaUI__input_effect); text$metaUI__input_effect[3] <- "n/a"
  expect_error(metaUI:::metaUI_validate_upload(text, d), "metaUI__input_effect .*row 4")
  scale <- upload; scale$metaUI__es_type[2] <- "COR"
  expect_error(metaUI:::metaUI_validate_upload(scale, d), "metaUI__es_type must be")
  # Ratio effects are recomputed from edited counts.
  x <- data.frame(id = 1:3, a = c(4, 6, 3), b = c(119, 300, 228), c = c(11, 29, 11), d = c(128, 274, 209))
  rr <- prepare_data(x, "id", counts = c(ai = "a", bi = "b", ci = "c", di = "d"), es_type = "RR")
  counts <- as.data.frame(rr); counts$metaUI__ai[1] <- 8; counts$metaUI__input_effect <- NA
  expect_equal(metaUI:::metaUI_validate_upload(counts, rr)$metaUI__effect_size[1], as.numeric(metafor::escalc("RR", ai = 8, bi = 119, ci = 11, di = 128)$yi))
  counts$metaUI__ai[1] <- -1
  expect_error(metaUI:::metaUI_validate_upload(counts, rr), "Counts must be whole numbers")
})

test_that("data edited after preparation cannot mix scales or IDs into a fit", {
  d <- prepared(); d$metaUI__es_type[2] <- "ZCOR"
  expect_error(fit(d), "Mixed or missing")
  d <- prepared(); d$metaUI__effect_id[2] <- d$metaUI__effect_id[1]
  expect_error(fit(d), "unique within study")
  d <- prepared(); d$metaUI__variance[1] <- -1
  expect_error(fit(d), "contract failed")
  expect_error(fit(prepared()[0, ]), "No eligible rows")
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
  expect_equal(parsed$filters$metaUI__filter_group$selection, "Über & ?")
  expect_equal(as.numeric(parsed$filters$metaUI__filter_year$selection), c(2002, 2010))
  expect_equal(parsed$sesoi, .3)
  expect_false(parsed$stale)
  # Against the same build, a damaged or unknown value is an error, not a silent change.
  expect_error(metaUI:::metaUI_parse_selection(sub("group=[^&]*", "group=Uber", q), "abc", d, filters), "Unknown")
  expect_error(metaUI:::metaUI_parse_selection(paste0(q, "&zz"), "abc", d, filters), "incomplete or damaged")
  # A link made for earlier data applies what still fits and says what changed.
  old <- metaUI:::metaUI_parse_selection("?metaui=old&group=a%2C+b,gone&year=1990,2005", "abc", d, filters)
  expect_true(old$stale)
  expect_equal(old$filters$metaUI__filter_group$selection, "a, b")
  expect_equal(as.numeric(old$filters$metaUI__filter_year$selection), c(2001, 2005))
  expect_match(old$adjusted, "gone no longer in the data", all = FALSE)
})

test_that("the default z-score range encloses every effect, so no extreme is filtered silently", {
  for (x in list(c(-1.817429, 1.689891), c(-.001817, 0, .0021), c(0, 1817.429), 2001:2016, prepared()$metaUI__es_z)) {
    spec <- metaUI:::metaUI_slider_spec(x, integer = all(x == round(x)))
    expect_true(spec$min <= min(x) && spec$max >= max(x))
  }
  # A range widened for uploaded values still holds them once stored as text.
  z <- c(.3, 5.0493668538738605, -2.0000000000000004)
  widened <- as.numeric(as.character(metaUI:::metaUI_widen_range(c(-1.8, 2.2), z, FALSE)))
  expect_true(all(z >= widened[1] & z <= widened[2]))
})

test_that("se.from.p() gives standard errors and ordered intervals, and leaves missing inputs missing", {
  res <- se.from.p(effect.size = c(.5, -.5, .4), p = c(.02, .02, NA), N = c(80, 80, 100), effect.size.type = "difference")
  # Altman and Bland's (2011) approximation of z from p.
  expect_equal(res$StandardError[1], .5 / (-.862 + sqrt(.743 - 2.404 * log(.02))), tolerance = 1e-10)
  expect_true(all(res$LLCI[1:2] < res$ULCI[1:2]))
  expect_equal(res$LLCI[2], -res$ULCI[1])
  expect_true(is.na(res$StandardError[3]))
  # With calculate.g, d is first corrected to Hedges' g (J = 1 - 3 / (4N - 9)).
  g <- se.from.p(effect.size = .5, p = .02, N = 80, calculate.g = TRUE)
  expect_equal(g$Hedges.g, .5 * (1 - 3 / (4 * 80 - 9)))
  expect_equal(g$StandardError, res$StandardError[1] * (1 - 3 / (4 * 80 - 9)))
  ratio <- se.from.p(effect.size = c(1.5, NA), p = c(.04, .05), N = c(100, 100), effect.size.type = "ratio")
  expect_true(is.finite(ratio$logStandardError[1]) && is.na(ratio$logStandardError[2]))
})
