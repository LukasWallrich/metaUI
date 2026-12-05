# What readers see: the Summary table, interval labels, the forest rows and study information.

estimates <- function(...) data.frame(Model = c("Study A", "Effect B", "Primary", "Effect C"), es = c(.1, .2, .3, .4), LCL = c(0, .1, .2, .3), UCL = c(.2, .3, .4, .5),
  k = 5, status = "ok", reason = "", warnings = "", aggregated = c(TRUE, FALSE, FALSE, FALSE), interval_type = "Confidence interval", ...)

test_that("the Summary table leads with the primary model and never clips its interval", {
  html <- metaUI:::metaUI_estimates_html(estimates(), 3L)
  at <- function(x) regexpr(x, html, fixed = TRUE)[[1]]
  expect_true(at(">Primary") < at(">Effect B") && at(">Effect C") < at(">Study A"))
  expect_match(html, "95% CI", fixed = TRUE)
  # An interval far wider than the rest is clipped with an arrow, unless it is the primary one.
  wide <- data.frame(Model = c("Primary", "Other", "PET"), es = c(.3, .25, 0), LCL = c(.1, .05, -13.6), UCL = c(.5, .45, 13.3),
    k = 3, status = "ok", reason = "", warnings = "", aggregated = c(FALSE, TRUE, TRUE), interval_type = "Confidence interval")
  expect_identical(metaUI:::metaUI_clipped_rows(wide, 1L), 3L)
  expect_match(metaUI:::metaUI_estimates_html(wide, 1L), "[−13.60, 13.30]", fixed = TRUE)
  wide$LCL[1] <- -20; wide$UCL[1] <- 20; wide$LCL[3] <- -.5; wide$UCL[3] <- .5
  expect_identical(metaUI:::metaUI_clipped_rows(wide, 1L), integer())
  # Ratios are clipped by their width on the log scale.
  ratios <- data.frame(Model = letters[1:4], es = c(.5, .6, .55, .5), LCL = c(.4, .45, .42, .001), UCL = c(.62, .8, .72, 250),
    k = 5, status = "ok", reason = "", warnings = "", aggregated = FALSE, interval_type = "Confidence interval")
  expect_identical(metaUI:::metaUI_clipped_rows(ratios, 1L, ratio = TRUE), 4L)
})

test_that("intervals are called confidence intervals only when they are", {
  credible <- estimates(); credible$interval_type <- "95% central credible interval (prior-dependent)"
  expect_no_match(metaUI:::metaUI_estimates_html(credible[2:3, ], 2L), "its 95% CI", fixed = TRUE)
  rows <- data.frame(kind = c("Selected effect", "Model summary"), study = c("A", NA), effect_id = c("1", NA), label = c("A: 1", "Mine"), es = .2, LCL = .1, UCL = .3)
  attr(rows, "interval_types") <- c(Mine = "95% central credible interval (prior-dependent)")
  html <- metaUI:::metaUI_forest_html(rows, "g")
  expect_match(html, "95% central credible interval", fixed = TRUE)
  expect_no_match(html, "95% CI", fixed = TRUE)
  author <- estimates(); author$interval_type[1] <- "Author-defined interval (type and coverage unknown)"
  expect_match(metaUI:::metaUI_estimates_html(author), "Author-defined interval", fixed = TRUE)
  expect_equal(metaUI:::metaUI_loo_interval_label("95% central credible interval (prior-dependent)"), "95% interval")
  # The author checklist names custom models whose label states no coverage.
  models <- dplyr::bind_rows(metaui_default_models(),
    data.frame(name = c("Mine", "Copied", "Labelled"), code = c("fit_a(df)", "fit_b(df)", "fit_c(df)"),
      interval_type = c(NA, "Confidence interval (coverage model-dependent)", "90 % interval")))
  expect_identical(metaUI:::metaUI_uncovered_intervals(models), c("Mine", "Copied"))
})

test_that("forest rows keep each effect's interval, the summary models, and numeric study order", {
  d <- prepared()
  table <- fit(d)$table
  rows <- metaUI:::metaUI_forest_rows(d, table)
  expect_equal(nrow(rows), nrow(d) + 2L)
  expect_equal(rows$LCL[rows$kind == "Model summary"], table$LCL)
  expect_equal(rows$fit_UCL[1], d$metaUI__effect_size[1] + qnorm(.975) * d$metaUI__se[1])
  # A declared primary model leads the summaries.
  summary <- function(...) { r <- metaUI:::metaUI_forest_rows(d, table, ...); r$label[r$kind == "Model summary"] }
  expect_equal(summary(primary = "Robust Variance Estimation"), c("Robust Variance Estimation", "Random-Effects Multilevel Model"))
  # Correlations are shown as r.
  x <- fixture(); x$yi <- x$yi / 2
  z <- prepared(x, es_type = "COR", variance_scale = "r")
  r <- metaUI:::metaUI_forest_rows(z, fit(z)$table)
  expect_equal(c(r$es, r$LCL), tanh(c(r$fit_es, r$fit_LCL)))
  # Numeric study IDs sort as numbers, text IDs alphabetically.
  mixed <- prepare_data(data.frame(study = c("Zeta", "10", "Alpha", "2"), yi = .2, vi = .02), "study", "yi", variance = "vi")
  empty <- data.frame(Model = character(), status = character(), aggregated = logical(), fit_es = numeric(), fit_LCL = numeric(),
    fit_UCL = numeric(), es = numeric(), LCL = numeric(), UCL = numeric())
  expect_identical(metaUI:::metaUI_forest_order(metaUI:::metaUI_forest_rows(mixed, empty)), c("2", "10", "Alpha", "Zeta"))
})

crossref_json <- function(doi, licence = NULL, version = "vor", start = "2020-01-01T00:00:00Z") {
  message <- list(DOI = doi, title = list("A <i>tidy</i> title &amp; more"),
    author = list(list(given = "Ada", family = "Lovelace"), list(given = "Alan", family = "Turing")),
    `container-title` = list("Journal of Tests"), volume = "4", issue = "2", page = "1-9",
    issued = list(`date-parts` = list(list(2021, 5))),
    abstract = "<jats:p>First &lt;para&gt;.</jats:p><jats:p>Second para.</jats:p>")
  if (!is.null(licence)) message$license <- list(list(URL = licence, `content-version` = version, start = list(`date-time` = start)))
  as.character(jsonlite::toJSON(list(status = "ok", message = message), auto_unbox = TRUE))
}

test_that("abstracts are kept only under an open licence for the published version", {
  decide <- function(..., abstracts = "open_licence") metaUI:::metaUI_apply_abstract_policy(metaUI:::metaUI_parse_crossref(
    jsonlite::fromJSON(crossref_json("10.1/x", ...), simplifyVector = FALSE)$message, abstracts, "2026-10-30"), abstracts)
  open <- decide(licence = "http://creativecommons.org/licenses/by/4.0/")
  expect_identical(open$title, "A tidy title & more")
  expect_identical(open$authors, "Lovelace, Ada; Turing, Alan")
  expect_identical(open$abstract, "First <para>.\n\nSecond para.")
  for (args in list(list(), list(licence = "https://www.elsevier.com/tdm/userlicense/1.0/"),
                    list(licence = "https://creativecommons.org/licenses/by/4.0/", start = "2030-01-01T00:00:00Z"),
                    list(licence = "https://creativecommons.org/licenses/by/4.0/", version = "tdm"))) {
    closed <- do.call(decide, args)
    expect_true(is.na(closed$abstract))
    expect_identical(closed$abstract_note, "No openly licensed abstract found.")
  }
  expect_true(is.na(decide(licence = "https://creativecommons.org/licenses/by-nc-nd/4.0/", abstracts = "exclude_nc")$abstract))
  expect_true(is.na(decide(licence = "https://creativecommons.org/licenses/by/4.0/", abstracts = "none")$abstract))
})

test_that("fetch_study_metadata() reports unmatched DOIs, never guesses, keeps keys private and reuses its cache", {
  calls <- character()
  local_mocked_bindings(metaUI_http_get = function(url, headers) {
    calls <<- c(calls, url)
    if (grepl("openalex", url)) {
      expect_false(grepl("author@example.org", paste(headers, collapse = " "), fixed = TRUE))
      return(as.character(jsonlite::toJSON(list(locations = list(list(license = "cc-by", version = "publishedVersion"))), auto_unbox = TRUE)))
    }
    if (grepl("missing", url)) stop("cannot open URL: HTTP status was '404 Not Found'")
    doi <- utils::URLdecode(sub("^.*/works/([^?]*).*$", "\\1", url))
    crossref_json(doi, licence = if (doi != "10.1234/one") "https://creativecommons.org/licenses/by/4.0/")
  })
  x <- data.frame(study = c("A", "A", "B", "C", "D", "G", "G"),
    doi = c("https://doi.org/10.1234/ABC", "10.1234/abc", "doi:10.1234/missing", "not a doi", NA, "10.1234/one", "10.1234/two"))
  cache <- tempfile(fileext = ".csv"); on.exit(unlink(cache))
  fetch <- function(...) fetch_study_metadata(x, mailto = "author@example.org", openalex_key = "test-key", cache = cache, pause = 0, ...)
  info <- suppressMessages(fetch())
  expect_identical(info$status, c("found", "not_found", "invalid_doi", "no_doi", "conflicting_dois"))
  expect_true(all(is.na(info$title[-1])))
  expect_false(any(grepl("test-key", c(calls, readLines(cache)), fixed = TRUE)))
  calls <- character()
  again <- suppressMessages(fetch())
  expect_length(calls, 1) # the found DOI is reused; the failure is retried
  expect_identical(again$title, info$title)
})

test_that("study information is escaped wherever it is shown", {
  info <- data.frame(study = c("A", "B"), title = c("<script>alert(1)</script> Title", NA), reference = c(NA, "Baker & Co (2001)."),
    authors = c("Doe, Jane", NA), year = c("2020", NA), doi = c("10.1234/a", NA), url = c(NA, "https://example.org/b"))
  details <- metaUI:::metaUI_study_details(info)
  expect_false(grepl("<script>", details[1], fixed = TRUE))
  expect_match(details[1], "&lt;script&gt;alert(1)&lt;/script&gt; Title", fixed = TRUE)
  expect_match(details[2], "Baker &amp; Co (2001).", fixed = TRUE)
  d <- prepared(transform(fixture(), doi = "10.1234/a"), url = "doi")
  expect_error(generate_shiny(d, "x", study_info = transform(info[1, 1:2], colour = "red"), launch_app = FALSE), "Unknown study_info columns")
  expect_error(generate_shiny(d, "x", study_info = data.frame(study = "Z", title = "T"), launch_app = FALSE), "do not match")
})
