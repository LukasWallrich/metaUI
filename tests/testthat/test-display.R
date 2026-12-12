# Interval labels and study-information safeguards (open-licence abstracts, HTML escaping, private keys).

test_that("intervals are called confidence intervals only when they are", {
  base <- data.frame(Model = c("Study A", "Effect B", "Primary"), es = c(.1, .2, .3), LCL = c(0, .1, .2), UCL = c(.2, .3, .4),
    k = 5, status = "ok", reason = "", warnings = "", aggregated = c(TRUE, FALSE, FALSE),
    interval_type = "95% central credible interval (prior-dependent)")
  expect_no_match(metaUI:::metaUI_estimates_html(base[2:3, ], 2L), "its 95% CI", fixed = TRUE)
  rows <- data.frame(kind = c("Selected effect", "Model summary"), study = c("A", NA), effect_id = c("1", NA), label = c("A: 1", "Mine"), es = .2, LCL = .1, UCL = .3)
  attr(rows, "interval_types") <- c(Mine = "95% central credible interval (prior-dependent)")
  html <- metaUI:::metaUI_forest_html(rows, "g")
  expect_true(grepl("95% central credible interval", html, fixed = TRUE) && !grepl("95% CI", html, fixed = TRUE))
  base$interval_type[1] <- "Author-defined interval (type and coverage unknown)"
  expect_match(metaUI:::metaUI_estimates_html(base), "Author-defined interval", fixed = TRUE)
  expect_equal(metaUI:::metaUI_loo_interval_label("95% central credible interval (prior-dependent)"), "95% interval")
  models <- dplyr::bind_rows(metaui_default_models(),
    data.frame(name = c("Mine", "Copied", "Labelled"), code = c("fit_a(df)", "fit_b(df)", "fit_c(df)"),
      interval_type = c(NA, "Confidence interval (coverage model-dependent)", "90 % interval")))
  expect_identical(metaUI:::metaUI_uncovered_intervals(models), c("Mine", "Copied"))
})

test_that("study metadata keeps only open-licence abstracts and escapes HTML", {
  decide <- function(licence = NULL, version = "vor", start = "2020-01-01T00:00:00Z", abstracts = "open_licence") {
    msg <- list(DOI = "10.1/x", title = list("A <i>tidy</i> title"), author = list(list(given = "Ada", family = "Lovelace")),
      issued = list(`date-parts` = list(list(2021, 5))), abstract = "<jats:p>First &lt;para&gt;.</jats:p>")
    if (!is.null(licence)) msg$license <- list(list(URL = licence, `content-version` = version, start = list(`date-time` = start)))
    metaUI:::metaUI_apply_abstract_policy(metaUI:::metaUI_parse_crossref(msg, abstracts, "2026-10-30"), abstracts)
  }
  expect_identical(decide("http://creativecommons.org/licenses/by/4.0/")$abstract, "First <para>.")
  expect_true(all(is.na(c(decide()$abstract, decide("https://www.elsevier.com/tdm/userlicense/1.0/")$abstract,
    decide("https://creativecommons.org/licenses/by/4.0/", version = "tdm")$abstract,
    decide("https://creativecommons.org/licenses/by-nc-nd/4.0/", abstracts = "exclude_nc")$abstract))))
  details <- metaUI:::metaUI_study_details(data.frame(study = "A", title = "<script>alert(1)</script> & Co"))
  expect_true(!grepl("<script>", details, fixed = TRUE) && grepl("&lt;script&gt;alert(1)&lt;/script&gt; &amp; Co", details, fixed = TRUE))
  expect_error(generate_shiny(prepared(), "x", study_info = data.frame(study = "Z", title = "T"), launch_app = FALSE), "do not match")
})

test_that("study details formatted at build are reused only while study_info.rds and helpers.R are unchanged", {
  skip_without_app_packages()
  info <- data.frame(study = LETTERS[1:8], title = paste("Paper <", 1:8), authors = "Smith, A.", year = "2020",
    doi = paste0("10.1000/x", 1:8), abstract = c("First para.\n\nSecond & last.", rep(NA, 7)),
    abstract_licence = "https://creativecommons.org/licenses/by/4.0/", reference = c(NA, "Own wording", rep(NA, 6)),
    stringsAsFactors = FALSE)
  d <- prepared()
  path <- build_fixture_app(d, study_info = info, options = list(opening_results = FALSE))
  artifact <- file.path(path, "study_details.rds")
  expect_true(file.exists(artifact) && "study_details.rds" %in% names(jsonlite::read_json(file.path(path, ".metaui-generated.json"))))
  saved_info <- readRDS(file.path(path, "study_info.rds"))
  expected <- list(details = metaUI:::metaUI_study_details(saved_info), reference = metaUI:::metaUI_study_reference(saved_info))
  expect_identical(readRDS(artifact)[c("details", "reference")], expected)
  env <- local_app(path)
  expect_identical(list(details = env$metaUI_study_details_html, reference = env$metaUI_study_reference_text), expected)
  # The app uses the saved strings, not fresh ones, while the key matches.
  load <- env$metaUI_study_details_load
  saved <- readRDS(artifact); marked <- saved; marked$details[1] <- "saved"; saveRDS(marked, artifact)
  expect_identical(load(".", saved_info)$details[1], "saved")
  # Missing, unreadable, malformed or wrong-length files fall back to fresh formatting.
  unlink(artifact); expect_identical(load(".", saved_info), expected)
  writeLines("not an rds", artifact); expect_identical(load(".", saved_info), expected)
  saveRDS(list(key = saved$key, details = saved$details[-1], reference = saved$reference), artifact)
  expect_identical(load(".", saved_info), expected)
  saveRDS(list(key = saved$key, details = 1:8, reference = saved$reference), artifact)
  expect_identical(load(".", saved_info), expected)
  saveRDS(marked, artifact)
  # Editing study_info.rds or helpers.R without rebuilding formats afresh.
  edited <- saved_info; edited$title[1] <- "Edited title"; saveRDS(edited, "study_info.rds")
  expect_identical(load(".", edited), list(details = metaUI:::metaUI_study_details(edited),
    reference = metaUI:::metaUI_study_reference(edited)))
  expect_match(local_app(".")$metaUI_study_details_html[1], "Edited title", fixed = TRUE)
  saveRDS(saved_info, "study_info.rds"); expect_identical(load(".", saved_info)$details[1], "saved")
  cat("\n# author edit\n", file = "helpers.R", append = TRUE)
  expect_identical(load(".", saved_info), expected)
  # Without study details the app formats nothing; an old app without the file still works.
  expect_identical(load(".", NULL), list(details = character(), reference = character()))
  # A rebuild writes identical bytes, so the manifest sees no edit; a build without study_info removes the file.
  suppressMessages(generate_shiny(d, "Fixture", save_to_folder = path, launch_app = FALSE, overwrite = TRUE,
    study_info = info, options = list(opening_results = FALSE)))
  first <- unname(tools::md5sum(artifact))
  suppressMessages(generate_shiny(d, "Fixture", save_to_folder = path, launch_app = FALSE, study_info = info,
    options = list(opening_results = FALSE)))
  expect_identical(unname(tools::md5sum(artifact)), first)
  suppressMessages(generate_shiny(d, "Fixture", save_to_folder = path, launch_app = FALSE, options = list(opening_results = FALSE)))
  expect_false(any(file.exists(file.path(path, c("study_details.rds", "study_info.rds")))))
  expect_identical(local_app(path)$metaUI_study_details_html, character())
})

test_that("fetch_study_metadata() reports unmatched DOIs, never guesses, keeps keys private and reuses its cache", {
  calls <- character()
  local_mocked_bindings(metaUI_http_get = function(url, headers) {
    calls <<- c(calls, url)
    if (grepl("openalex", url)) {
      expect_false(grepl("author@example.org", paste(headers, collapse = " "), fixed = TRUE))
      return(as.character(jsonlite::toJSON(list(locations = list()), auto_unbox = TRUE)))
    }
    if (grepl("missing", url)) stop("cannot open URL: HTTP status was '404 Not Found'")
    doi <- utils::URLdecode(sub("^.*/works/([^?]*).*$", "\\1", url))
    as.character(jsonlite::toJSON(list(status = "ok", message = list(DOI = doi, title = list("A title"),
      author = list(list(given = "Ada", family = "Lovelace")), issued = list(`date-parts` = list(list(2021))))), auto_unbox = TRUE))
  })
  x <- data.frame(study = c("A", "A", "B", "C", "D", "G", "G"),
    doi = c("https://doi.org/10.1234/ABC", "10.1234/abc", "doi:10.1234/missing", "not a doi", NA, "10.1234/one", "10.1234/two"))
  cache <- tempfile(fileext = ".csv"); on.exit(unlink(cache))
  fetch <- function() suppressMessages(fetch_study_metadata(x, mailto = "author@example.org", openalex_key = "test-key", cache = cache, pause = 0))
  info <- fetch()
  expect_identical(info$status, c("found", "not_found", "invalid_doi", "no_doi", "conflicting_dois"))
  expect_true(all(is.na(info$title[-1])))
  expect_false(any(grepl("test-key", c(calls, readLines(cache)), fixed = TRUE)))
  calls <- character(); again <- fetch()
  expect_length(calls, 1) # the found DOI is reused; the failure is retried
  expect_identical(again$title, info$title)
})

test_that("Methods describes only the package models an app contains, and small numbers keep their sign and digits", {
  help <- metaUI:::metaUI_default_model_help
  all <- help()
  expect_match(all, "<dt>Random-Effects Multilevel Model</dt>.*<dt>Robust Variance Estimation</dt>")
  expect_match(all, "<dt>Trim-and-fill</dt>.*<dt>P-uniform\\*.*<dt>Precision Effect Test")
  no_multilevel <- help(present = setdiff(metaui_default_models()$name, "Random-Effects Multilevel Model"))
  expect_no_match(no_multilevel, "<dt>Random-Effects Multilevel Model")
  expect_match(no_multilevel, "<dt>Robust Variance Estimation</dt>")
  expect_match(help(present = "Hedges-Vevea Selection Model"), "<dt>P-uniform\\* and the Hedges-Vevea")
  expect_no_match(help(present = "Hedges-Vevea Selection Model"), "Trim-and-fill|Precision Effect Test|Random-Effects|Robust Variance Estimation")
  expect_identical(help(present = character()), "")
  expect_match(help(present = character(), bayesian = TRUE), "<dt>Bayesian normal-normal model")
  # Leave-one-out: a flagged bound that would round onto zero gets more decimals; sources are named as such.
  loo <- metaUI:::metaUI_leave_one_out(data.frame(study = c("a", "b"), effects = 1:2, es = c(.012, .02), LCL = c(.0004, .01), UCL = c(.024, .03)),
    c(es = .015, LCL = -.0003, UCL = .03), data.frame(metaUI__es_type = "SMD"))
  html <- metaUI:::metaUI_loo_html(loo, c(es = .015, LCL = -.0003, UCL = .03), unit = "source")
  expect_match(html, "None (all sources)", fixed = TRUE)
  expect_match(html, "[0.0004, 0.0240]", fixed = TRUE)
  expect_match(html, "[−0.0003, 0.0300]", fixed = TRUE)
  # Trim-and-fill states when it imputes no studies.
  table <- data.frame(Model = "Trim-and-fill", es = .2, LCL = .1, UCL = .3, k = 8, status = "ok", reason = "", warnings = "", trimfill_imputed = 0L, interval_type = "Confidence interval", aggregated = TRUE)
  expect_match(metaUI:::metaUI_estimates_html(table), "0 studies imputed", fixed = TRUE)
})

test_that("forest plot CSV includes marked combined study rows for multi-effect studies only", {
  x <- data.frame(study = c("S1", "S1", "S2"), yi = c(0.2, 0.4, 0.5), vi = c(0.02, 0.03, 0.04))
  d <- prepare_data(x, "study", "yi", variance = "vi", direction = "unspecified")
  models <- metaui_default_models()[1, ]
  fit <- metaUI:::metaUI_fit_models(d, models)
  rows <- metaUI:::metaUI_forest_rows(d, fit$table, models)
  studies <- metaUI:::metaUI_forest_studies(fit$df_agg)
  csv <- metaUI:::metaUI_forest_csv_rows(rows, studies)
  expect_identical(csv$kind, c("Combined study", "Selected effect", "Selected effect", "Selected effect", "Model summary"))
  expect_identical(csv$study, c("S1", "S1", "S1", "S2", NA))
  expect_true(is.na(csv$effect_id[1]))
  expect_equal(csv$es[1], studies$es[studies$study == "S1"], tolerance = 1e-12)
  expect_equal(csv$fit_es[1], studies$fit_es[studies$study == "S1"], tolerance = 1e-12)
  expect_identical(csv$row, rev(seq_len(nrow(csv))))
  # Single-effect datasets emit no combined rows.
  d1 <- prepare_data(x[c(1, 3), ], "study", "yi", variance = "vi", direction = "unspecified")
  m1 <- metaui_default_models(one_effect_per_study = TRUE)[1, ]
  f1 <- metaUI:::metaUI_fit_models(d1, m1)
  c1 <- metaUI:::metaUI_forest_csv_rows(metaUI:::metaUI_forest_rows(d1, f1$table, m1), metaUI:::metaUI_forest_studies(f1$df_agg))
  expect_false("Combined study" %in% c1$kind)
})

test_that("visitors read failed models in plain words, while downloads and authors keep R's message", {
  d <- prepared()
  che <- metaui_model("Our CHE model", fit = { V <- metafor::vcalc(metaUI__variance, cluster = metaUI__study_id, obs = metaUI__effect_id, data = df, rho = .6)
    metafor::rma.mv(metaUI__effect_size, V, random = ~ 1 | metaUI__study_id/metaUI__effect_id, data = df) }, extract = "rma")
  one <- metaUI:::metaUI_fit_models(d[1, ], che)$table
  expect_identical(one$status, "failed")
  expect_match(one$reason, "k = 1", fixed = TRUE) # downloads keep R's message
  expect_identical(metaUI:::metaUI_visitor_reason(one$reason, one$warnings), "Needs at least two effects.")
  # A message metaUI does not know becomes a general sentence; a known warning explains a raw failure in a footnote.
  raw <- "Cannot find the object/variable ('vi') specified for the 'V' argument."
  table <- data.frame(Model = c("Our CHE model", "Hedges-Vevea Selection Model"), es = NA_real_, LCL = NA_real_, UCL = NA_real_, k = NA_real_,
    status = "failed", reason = c(raw, "non-finite finite-difference value [1]"),
    warnings = c("", "One of your p-value intervals contains three or fewer effect sizes, which may lead to estimation problems."),
    aggregated = c(FALSE, TRUE), interval_type = NA_character_)
  html <- metaUI:::metaUI_estimates_html(table)
  expect_no_match(html, "Cannot find|finite-difference")
  expect_match(html, "likely because there are too few studies or too little variation", fixed = TRUE)
  expect_match(html, "could not be fitted to so few or so similar effects.", fixed = TRUE)
  expect_match(html, "Hedges-Vevea Selection Model<sup", fixed = TRUE)
  expect_match(html, "Few studies fall in one of the p-value ranges", fixed = TRUE)
  # A warning that says what is missing replaces the reason, so it needs no footnote.
  needs <- metaUI:::metaUI_visitor_explanation("optim failed", "Minimal number of three studies required")
  expect_true(needs$from_warning)
  expect_identical(needs$text, "Needs at least three studies.")
  # A failed row's footnotes keep only warnings in plain words, apart from the one already given as its reason.
  raw_warning <- metaUI:::metaUI_visitor_warnings("Ratio of largest to smallest sampling variance extremely large.", failed = TRUE)
  expect_identical(raw_warning, "")
  footnote <- metaUI:::metaUI_visitor_footnote("optim failed", "Minimal number of three studies required; NaNs produced; Single-level factor(s) found in 'random'", TRUE)
  expect_identical(footnote, "There is only one study, so the variance between studies cannot be estimated and is set to 0.")
  # Without any recorded reason, a failed row still says why in general terms.
  expect_identical(metaUI:::metaUI_visitor_reason("", ""), metaUI:::metaUI_visitor_general)
  old <- options(metaUI.author = TRUE); on.exit(options(old), add = TRUE)
  expect_match(metaUI:::metaUI_author_reason(one$reason), "original message: \u201cProcessing terminated since k = 1", fixed = TRUE)
  expect_match(metaUI:::metaUI_author_reason(raw), "original message: \u201cCannot find", fixed = TRUE)
})

test_that("BibTeX export escapes LaTeX specials and HTML entities without breaking URLs, math or existing escapes", {
  info <- data.frame(
    study = c("syn", "raw", "quoted", "clean"),
    authors = c("Smith, A.; Lee & Co, B.", NA, NA, NA),
    title = c("50% of R&D #1 cost $10_000 &amp; &#37; &#35; &#36; &#95; &amp;lt;", NA, NA, NA),
    year = c("2020", NA, NA, NA),
    journal = c("Journal of A & B", NA, NA, NA),
    doi = c("10.1000/a_b#1", NA, NA, NA),
    url = c("https://doi.org/10.1108%2Ffoo_bar#1&x=2", NA, NA, NA),
    bibtex = c(
      NA,
      paste0("@article{smith_2020,\n  title = {R&D at 50% #1 with $p < .05$ and $\\text{CO}_2$ and foo_bar and $100},\n",
        "  journal = {A &amp; B and {\\&}amp$\\mathsemicolon$ C},\n",
        "  url = {https://doi.org/10.1108%2Ffoo_bar#1&x=2},\n  doi = {10.1000/a_b#1}\n}"),
      "@misc{z_2021,\n  title = \"100% &quot;quoted&quot; A & B \\& C\",\n  note = {See \\url{https://example.org/a_b%20c#d&e=1} for 5%}\n}",
      "@article{esc_2022,\n  title = {Already \\& \\% \\# \\_ \\$ escaped}\n}"
    ),
    stringsAsFactors = FALSE
  )
  out <- metaUI:::metaUI_study_bibtex(info)
  # Synthesized entry escapes text fields but keeps DOI and URL verbatim.
  expect_match(out[1], "author = \\{Smith, A\\. and Lee \\\\& Co, B\\.\\}", perl = TRUE)
  expect_match(out[1], "title = \\{50\\\\% of R\\\\&D \\\\#1 cost \\\\\\$10\\\\_000 \\\\& \\\\% \\\\# \\\\\\$ \\\\_ \\\\&lt;\\}", perl = TRUE)
  expect_match(out[1], "journal = \\{Journal of A \\\\& B\\}", perl = TRUE)
  expect_match(out[1], "doi = \\{10\\.1000/a_b#1\\}", perl = TRUE)
  expect_match(out[1], "url = \\{https://doi\\.org/10\\.1108%2Ffoo_bar#1&x=2\\}", perl = TRUE)
  # Author-supplied entry escapes raw specials & entities, keeps key, math, URL and DOI intact.
  expect_match(out[2], "@article\\{smith_2020,", perl = TRUE)
  expect_match(out[2], "title = \\{R\\\\&D at 50\\\\% \\\\#1 with \\$p < \\.05\\$ and \\$\\\\text\\{CO\\}_2\\$ and foo\\\\_bar and \\\\\\$100\\}", perl = TRUE)
  expect_match(out[2], "journal = \\{A \\\\& B and \\\\& C\\}", perl = TRUE)
  expect_match(out[2], "url = \\{https://doi\\.org/10\\.1108%2Ffoo_bar#1&x=2\\}", perl = TRUE)
  expect_match(out[2], "doi = \\{10\\.1000/a_b#1\\}", perl = TRUE)
  # Quoted values keep quotes balanced and \url{...} stays untouched.
  expect_match(out[3], 'title = "100\\\\% \\{"\\}quoted\\{"\\} A \\\\& B \\\\& C"', perl = TRUE)
  expect_match(out[3], "note = \\{See \\\\url\\{https://example\\.org/a_b%20c#d&e=1\\} for 5\\\\%\\}", perl = TRUE)
  # Already-escaped entries are unchanged and escaping is idempotent.
  expect_identical(out[4], info$bibtex[4])
  expect_identical(metaUI:::metaUI_escape_bibtex_entry(out[2]), out[2])

  # Regression checks: braced {\&amp;}, crossref keys, \url{...&amp;...}, display math $$...$$,
  # leading-zero/Unicode entities, howpublished prose, parenthesized entries and @comment headers.
  extra <- data.frame(study = c("b1", "b2"), bibtex = c(
    paste0("@comment{title = {ignored & 10%}}\n@article(paren_2020,\n",
      "  title = {A {\\&amp;} B with $$x_i & y_j$$ and &#0038; &#233;},\n",
      "  crossref = {parent_2020},\n",
      "  howpublished = {R&D 50% at \\url{https://ex.org/?a=1&amp;b=2_3%20#x}},\n",
      "  year = {2020}\n)"),
    NA
  ), authors = c(NA, "Doe, J."), title = c(NA, "See \\url{https://ex.org/a_b%20#1&x=2} & 50%"),
  year = c(NA, "2021"), stringsAsFactors = FALSE)
  res <- metaUI:::metaUI_study_bibtex(extra)
  expect_match(res[1], "@comment\\{title = \\{ignored & 10%\\}\\}", perl = TRUE)
  expect_match(res[1], "title = \\{A \\\\& B with \\$\\$x_i & y_j\\$\\$ and \\\\& \u00e9\\}", perl = TRUE)
  expect_match(res[1], "crossref = \\{parent_2020\\}", perl = TRUE)
  expect_match(res[1], "howpublished = \\{R\\\\&D 50\\\\% at \\\\url\\{https://ex\\.org/\\?a=1&amp;b=2_3%20#x\\}\\}", perl = TRUE)
  expect_match(res[1], "year = \\{2020\\}", perl = TRUE)
  expect_match(res[2], "title = \\{See \\\\url\\{https://ex\\.org/a_b%20#1&x=2\\} \\\\& 50\\\\%\\}", perl = TRUE)

  # Round-2/3/4 edge cases: brace-safe numeric entities, math spanning \href, \url with space,
  # adjacent inline math, concatenated math spans, and parenthesized directives.
  edge <- data.frame(study = "e1", bibtex = paste0(
    "@string(ex = \"A {\"}) @article{fake, title = {A & B}} end\")\n",
    "@article{real_2022,\n",
    "  title = {A &#125; B: &#36;10 with $2 xy$, $2 - xy$ plus $x_i$$y_j$, $$x_i + \\href{https://ex.org/a_b}{y_j}$$ and \\url {https://ex.org/c_d}},\n",
    "  note = {$x_i} # {+ y_j$ & 5%},\n",
    "  journal = {X & Y}\n}"), stringsAsFactors = FALSE)
  eout <- metaUI:::metaUI_study_bibtex(edge)
  expect_match(eout, "@string\\(ex = \"A \\{\"\\}\\) @article\\{fake, title = \\{A & B\\}\\} end\"\\)", perl = TRUE)
  expect_match(eout, "A \\\\textbraceright\\{\\} B: \\\\\\$10 with \\$2 xy\\$, \\$2 - xy\\$ plus \\$x_i\\$\\$y_j\\$, \\$\\$x_i \\+ \\\\href\\{https://ex\\.org/a_b\\}\\{y_j\\}\\$\\$ and \\\\url \\{https://ex\\.org/c_d\\}", perl = TRUE)
  expect_match(eout, "note = \\{\\$x_i\\} # \\{\\+ y_j\\$ \\\\& 5\\\\%\\}", perl = TRUE)
  expect_match(eout, "journal = \\{X \\\\& Y\\}", perl = TRUE)
  # Non-dollar LaTeX math spans: \(...\), \[...\] and \ensuremath{...}.
  nd <- data.frame(study = "nd1", bibtex = paste0(
    "@article{nd_2023,\n",
    "  title = {Estimating \\(x_i\\), \\[a_1 & b_2\\] and \\ensuremath{z_k} with A & B, p &lt; .05 &gt; 0}\n}"),
    stringsAsFactors = FALSE)
  ndout <- metaUI:::metaUI_study_bibtex(nd)
  expect_match(ndout, "Estimating \\\\\\(x_i\\\\\\), \\\\\\[a_1 & b_2\\\\\\] and \\\\ensuremath\\{z_k\\} with A \\\\& B, p \\\\textless\\{\\} \\.05 \\\\textgreater\\{\\} 0", perl = TRUE)
})

test_that("p-curve point labels stay next to their points, clear of the observed curve and each other", {
  check_curve <- function(observed, width) {
    height <- if (width < 600) 380 else 400
    d <- data.frame(p = c(.01, .02, .03, .04, .05), observed = observed,
      power = c(43.9, 20.5, 15.1, 13.4, 10.03), flat = rep(20, 5))
    top <- min(110, max(d$observed, d$power, d$flat) * 1.16 + 4)
    spots <- metaUI:::metaUI_pcurve_label_spots(d, top, width, height)
    box <- attr(spots, "box")
    expect_identical(nrow(spots), 5L)
    expect_true(all(spots$y - box$h / 2 >= -box$h / 4 & spots$y + box$h / 2 <= top))
    # Check full label boxes against dense samples of the observed curve, not just label centres.
    xs <- unlist(lapply(1:4, function(i) seq(d$p[i], d$p[i + 1L], length.out = 40L)))
    obs_y <- unlist(lapply(1:4, function(i) seq(d$observed[i], d$observed[i + 1L], length.out = 40L)))
    xpx <- 0.041 / (width - 160)
    # Boxes match the drawn labels (about 7 px per character at 12 px type, plus padding),
    # independent of the plot width.
    expect_true(all(box$w / xpx >= 20 & box$w / xpx <= 40), info = paste("width", width))
    expect_true(box$h / (top / (height - 64)) >= 12 && box$h / (top / (height - 64)) <= 18)
    for (i in seq_len(5L)) {
      w <- box$w[i]; h <- box$h
      info <- sprintf("curve=%s width=%d point=%d", paste(round(observed), collapse = ","), width, i)
      expect_equal(sum(abs(xs - spots$x[i]) <= w / 2 & abs(obs_y - spots$y[i]) <= h / 2), 0L, info = info)
      # Within about 45 px of its point, so it reads as that point's value.
      expect_lt(sqrt(((spots$x[i] - d$p[i]) / xpx)^2 + ((spots$y[i] - d$observed[i]) / (h / 15))^2), 45, label = info)
      if (i > 1L) for (j in seq_len(i - 1L)) {
        expect_false(abs(spots$x[i] - spots$x[j]) < (w + box$w[j]) / 2 && abs(spots$y[i] - spots$y[j]) < h,
          info = sprintf("label overlap %s points=%d,%d", info, i, j))
      }
    }
  }
  for (width in c(420, 760, 1100)) {
    check_curve(c(74, 10, 6, 5, 5), width)
    check_curve(c(40, 5, 45, 5, 5), width)
    check_curve(c(24, 3, 2, 1, 1) / 31 * 100, width)
    check_curve(c(69.5, 5.9, 9.3, 10.2, 5.1), width)
    check_curve(c(30, 22, 18, 16, 14), width)
  }
  rows <- data.frame(kind = c("Selected effect", "Model summary"), study = c("A", NA),
    effect_id = c("1", NA), label = c("A: 1", "Random-Effects Model"), es = .2, LCL = .1, UCL = .3)
  html <- metaUI:::metaUI_forest_html(rows, "g")
  expect_match(html, ">study</button>", fixed = TRUE)
  expect_match(html, ">largest</button>", fixed = TRUE)
  expect_match(html, ">smallest</button>", fixed = TRUE)
})

test_that("options$primary_note labels a package primary model without duplicating it", {
  skip_on_cran()
  skip_without_app_packages()
  d <- prepared()
  expect_error(generate_shiny(d, "NoPrimary", options = list(primary_note = "as in paper"), launch_app = FALSE), "requires primary_model")
  expect_error(generate_shiny(d, "BlankNote", primary_model = "Random-Effects Multilevel Model", options = list(primary_note = "  "), launch_app = FALSE), "nonempty scalar string")
  path <- tempfile("metaui-primary-note-"); on.exit(unlink(path, recursive = TRUE), add = TRUE)
  suppressMessages(generate_shiny(d, "Primary Note Fixture",
    primary_model = "Random-Effects Multilevel Model",
    options = list(primary_note = "as in paper"),
    save_to_folder = path, launch_app = FALSE))
  report <- jsonlite::read_json(file.path(path, "validation.json"))
  expect_identical(report$primary_model, "Random-Effects Multilevel Model")
  expect_identical(report$primary_note, "as in paper")
  expect_false(isTRUE(report$authoring$custom_models))
  expect_identical(report$performance$fit_cache_entries, 3L)
  # No duplicate-model warning in build checklist.
  checks <- metaUI:::metaUI_author_checks(path)
  expect_false(any(grepl("same estimate and interval", unlist(checks), fixed = TRUE)))
  env <- local_app(path)
  expect_identical(env$primary_model, "Random-Effects Multilevel Model")
  expect_identical(env$primary_note, "as in paper")
  # Methods shows the note next to the single default entry, without adding a custom-models section.
  help_html <- as.character(env$model_help)
  expect_match(help_html, "Random-Effects Multilevel Model <span class='metaui-primary-note'>\\(as in paper\\)</span></dt>", perl = TRUE)
  expect_no_match(help_html, "Models added by the authors", fixed = TRUE)
  # Summary, estimates table, forest plot, equivalence table and code export all show the note while keeping canonical names internally.
  shiny::testServer(env$server, {
    do.call(session$setInputs, default_inputs(env)); session$setInputs(go = 1, sesoi = 0.2)
    expect_match(as.character(output$primary_estimate$html), "Estimated effect:", fixed = TRUE)
    expect_no_match(as.character(output$primary_estimate$html), "Primary analysis:", fixed = TRUE)
    expect_match(output$effectestimate, 'Random-Effects Multilevel Model <span class="metaui-primary-note">\\(as in paper\\)</span>', perl = TRUE)
    expect_match(output$foreststudies, 'Random-Effects Multilevel Model <span class="metaui-primary-note">\\(as in paper\\)</span>', perl = TRUE)
    expect_match(output$equivalence, "Random-Effects Multilevel Model \\(as in paper\\)", perl = TRUE)
    code <- paste(reproduction_code("R"), collapse = "\n")
    expect_match(code, 'primary_model <- "Random-Effects Multilevel Model"', fixed = TRUE)
    expect_match(code, '"Random-Effects Multilevel Model" (as in paper)', fixed = TRUE)
    # Quarto export normalizes newlines and escapes markup characters in primary_note so Pandoc renders literal text.
    old_note <- env$primary_note
    env$primary_note <- "<draft> *note*\n\n# heading"
    qmd <- paste(reproduction_code("qmd"), collapse = "\n")
    env$primary_note <- old_note
    expect_match(qmd, "\\\\<draft\\\\> \\\\\\*note\\\\\\* \\\\# heading", perl = TRUE)
    expect_no_match(qmd, "\n# heading", fixed = TRUE)
    # Downloadable forest plot PNG uses forest_plot_for(); PDF uses base-R A4 layout with the primary note.
    captured_labels <- list()
    orig_plot_for <- get("forest_plot_for", envir = session$env)
    assign("forest_plot_for", function(...) {
      p <- orig_plot_for(...)
      captured_labels[[length(captured_labels) + 1L]] <<- p$data$label
      p
    }, envir = session$env)
    on.exit(assign("forest_plot_for", orig_plot_for, envir = session$env), add = TRUE)
    pdf_path <- output$forest_pdf
    png_path <- output$forest_png
    expect_length(captured_labels, 1L)
    expect_true(any(grepl("Random-Effects Multilevel Model \\(as in paper\\)", captured_labels[[1L]])))
    expect_true(file.exists(pdf_path) && file.info(pdf_path)$size > 0)
    expect_true(file.exists(png_path) && file.info(png_path)$size > 0)
    pdf_raw <- readBin(pdf_path, "raw", n = 5L)
    expect_identical(rawToChar(pdf_raw), "%PDF-")
    if (requireNamespace("pdftools", quietly = TRUE)) {
      pdf_txt <- gsub("\u2212", "-", paste(pdftools::pdf_text(pdf_path), collapse = "\n"), fixed = TRUE)
      expect_match(pdf_txt, "Random-Effects Multilevel Model \\(as in paper\\)")
      pages_sz <- pdftools::pdf_pagesize(pdf_path)
      expect_true(all(abs(sort(c(pages_sz$width[1L], pages_sz$height[1L])) - c(595.28, 841.89)) <= 1))
    }
    png_raw <- readBin(png_path, "raw", n = 8L)
    expect_identical(paste(sprintf("%02x", as.integer(png_raw)), collapse = ""), "89504e470d0a1a0a")
  })
  # Methods: exact Bayesian match (not prefix), shared PET/PEESE & P-uniform*/Hedges-Vevea placement,
  # custom primary with no description still gets its heading and note.
  bayes_custom <- metaUI:::metaUI_default_model_help(bayesian = TRUE, primary_model = "Bayesian custom primary", primary_note = "as in paper")
  expect_no_match(bayes_custom, "Bayesian normal-normal model <span", fixed = TRUE)
  bayes_builtin <- metaUI:::metaUI_default_model_help(bayesian = TRUE, primary_model = "Bayesian normal-normal model", primary_note = "as in paper")
  expect_match(bayes_builtin, "Bayesian normal-normal model <span class='metaui-primary-note'>\\(as in paper\\)</span></dt>", perl = TRUE)
  pet_help <- metaUI:::metaUI_default_model_help(primary_model = "Precision Effect Test", primary_note = "main")
  expect_match(pet_help, "Precision Effect Test \\(PET\\) <span class='metaui-primary-note'>\\(main\\)</span>; PEESE</dt>", perl = TRUE)
  peese_help <- metaUI:::metaUI_default_model_help(present = c("Precision Effect Test", "Precision Effect Estimate using Standard Error"), primary_model = "Precision Effect Estimate using Standard Error", primary_note = "main")
  expect_match(peese_help, "Precision Effect Test \\(PET\\); PEESE <span class='metaui-primary-note'>\\(main\\)</span></dt>", perl = TRUE)
  puni_help <- metaUI:::metaUI_default_model_help(present = c("P-uniform star", "Hedges-Vevea Selection Model"), primary_model = "P-uniform star", primary_note = "main")
  expect_match(puni_help, "P-uniform\\* <span class='metaui-primary-note'>\\(main\\)</span> and the Hedges-Vevea selection model</dt>", perl = TRUE)
  # A custom model reusing a default name that is not in `present` must not annotate the default entry.
  custom_reuse <- metaUI:::metaUI_default_model_help(present = "Precision Effect Test", primary_model = "Precision Effect Estimate using Standard Error", primary_note = "custom")
  expect_no_match(custom_reuse, "metaui-primary-note", fixed = TRUE)
  # Custom primary without description still appears in Methods with its note.
  custom_nodesc <- metaUI:::metaUI_custom_model_help(TRUE, c("Undescribed Primary" = NA_character_), primary_model = "Undescribed Primary", primary_note = "as in paper")
  expect_match(custom_nodesc, "<dt>Undescribed Primary <span class='metaui-primary-note'>\\(as in paper\\)</span></dt>", perl = TRUE)
  # Mixed custom + built-in Bayesian primary shows the Bayesian heading and note only once in Methods.
  mix_dir <- tempfile("metaui-mixed-bayes-"); on.exit(unlink(mix_dir, recursive = TRUE), add = TRUE)
  extra_mod <- metaui_model("Extra custom model", fit = metafor::rma.uni(yi = metaUI__effect_size, vi = metaUI__variance, data = df), extract = "rma", description = "An extra model.")
  suppressMessages(generate_shiny(d, "Mixed Bayes Primary",
    models = dplyr::bind_rows(extra_mod, metaui_default_models()),
    bayesian = list(enabled = TRUE, tau_scale = 0.5),
    primary_model = "Bayesian normal-normal model",
    options = list(primary_note = "as in paper"),
    save_to_folder = mix_dir, launch_app = FALSE))
  mix_help <- as.character(local_app(mix_dir)$model_help)
  expect_identical(length(gregexpr("Bayesian normal-normal model", mix_help, fixed = TRUE)[[1]]), 1L)
  expect_match(mix_help, "Bayesian normal-normal model <span class='metaui-primary-note'>\\(as in paper\\)</span></dt>", perl = TRUE)
})

test_that("metaUI_bars_html does not count (Missing) as an empty category", {
  x <- factor(c("A", "A", "B"), levels = c("A", "B", "(Missing)"))
  counts <- metaUI:::summarise_categorical(x, "Group")
  html <- metaUI:::metaUI_bars_html(counts, "Group")
  expect_no_match(html, "no selected effects", fixed = TRUE)
  expect_match(html, "<td>A</td>", fixed = TRUE)
  expect_match(html, "<td>B</td>", fixed = TRUE)
  # When a substantive category is empty alongside (Missing), only the substantive category is counted.
  x2 <- factor(c("A", "A"), levels = c("A", "B", "C", "(Missing)"))
  counts2 <- metaUI:::summarise_categorical(x2, "Group")
  html2 <- metaUI:::metaUI_bars_html(counts2, "Group")
  expect_match(html2, "2 categories have no selected effects.", fixed = TRUE)
  x3 <- factor(c("A", "A"), levels = c("A", "B", "(Missing)"))
  html3 <- metaUI:::metaUI_bars_html(metaUI:::summarise_categorical(x3, "Group"), "Group")
  expect_match(html3, "1 category has no selected effects.", fixed = TRUE)
  # When (Missing) has selected effects, it is still shown as its own row.
  x4 <- factor(c("A", "(Missing)"), levels = c("A", "(Missing)"))
  html4 <- metaUI:::metaUI_bars_html(metaUI:::summarise_categorical(x4, "Group"), "Group")
  expect_match(html4, "<td>(Missing)</td>", fixed = TRUE)
  expect_no_match(html4, "no selected effects", fixed = TRUE)
})

test_that("moderator forest uses distinct marks and legend entries for hollow CI diamonds vs estimate-only levels", {
  html <- metaUI:::metaUI_moderator_html(
    levels = c("sig", "null", "few"),
    estimate = c(0.25, -0.022, -0.002),
    lcl = c(0.10, -0.050, NA_real_),
    ucl = c(0.40, 0.006, NA_real_),
    k = c(30L, 187L, 9L),
    effects = c("sig", "null", "few"),
    values = c(0.25, -0.022, -0.002),
    labels = c("A", "B", "C"),
    axis_title = "Correlation (r)",
    ref = 0,
    show_effects = FALSE
  )
  rows <- regmatches(html, gregexpr("<tr>.*?</tr>", html, perl = TRUE))[[1]]
  row_for <- function(lvl) {
    m <- rows[grepl(paste0(">", lvl, "<"), rows, fixed = TRUE)]
    expect_length(m, 1L)
    m
  }
  expect_match(row_for("sig"), "metaui-track-diamond", fixed = TRUE)
  expect_no_match(row_for("sig"), "metaui-track-hollow|metaui-track-bare", perl = TRUE)
  expect_match(row_for("null"), "metaui-track-hollow", fixed = TRUE)
  expect_no_match(row_for("null"), "metaui-track-bare", fixed = TRUE)
  expect_match(row_for("few"), "metaui-track-bare", fixed = TRUE)
  expect_no_match(row_for("few"), "metaui-track-hollow", fixed = TRUE)
  expect_match(row_for("few"), "metaui-track-zero", fixed = TRUE)
  expect_match(row_for("few"), "metaui-track-ref", fixed = TRUE)
  expect_match(html, "metaui-glyph-diamond-hollow", fixed = TRUE)
  expect_match(html, "metaui-glyph-tick", fixed = TRUE)
  expect_match(html, "Estimate only \\(too few studies\\)", perl = TRUE)
  expect_no_match(html, "Small grey outlined diamonds", fixed = TRUE)
  # When all levels have intervals, the estimate-only tick legend is omitted.
  html_full <- metaUI:::metaUI_moderator_html(
    levels = c("sig", "null"), estimate = c(0.25, -0.02), lcl = c(0.1, -0.05), ucl = c(0.4, 0.01),
    k = c(30L, 50L), effects = c("sig", "null"), values = c(0.25, -0.02), labels = c("A", "B"),
    axis_title = "Correlation (r)", show_effects = TRUE
  )
  expect_no_match(html_full, "metaui-glyph-tick", fixed = TRUE)
  expect_match(html_full, "metaui-glyph-slate-dot", fixed = TRUE)
  expect_match(html_full, "metaui-glyph-bar", fixed = TRUE)
})

test_that("Sample table keeps plain searchable labels and deduplicates by-source references by DOI/completeness", {
  info <- data.frame(
    study = c("Smith (2020) S1", "Smith (2020) S2", "DupRefA", "DupRefB"),
    title = c("Shared paper", "Shared paper", "Same short ref", "Same short ref"),
    authors = c("Smith, A.", "Smith, A.", "Doe, J.", "Doe, J."),
    year = c("2020", "2020", "2021", "2021"),
    doi = c("10.1000/smith", "10.1000/smith", "10.1000/doe-a", "10.1000/doe-b"),
    abstract = c(NA_character_, "Detailed abstract for shared paper.", NA_character_, NA_character_),
    stringsAsFactors = FALSE
  )
  details <- metaUI:::metaUI_study_details(info)
  refs <- metaUI:::metaUI_study_reference(info)
  # Study view keeps label plain (no embedded trigger HTML for server-side DT search).
  study_cells <- metaUI:::metaUI_study_cells(c("Smith (2020) S1", "Unknown"), c("Smith (2020) S1", "Unknown"), info, details, refs)
  expect_identical(study_cells$label, c("Smith (2020) S1", "Unknown"))
  expect_match(study_cells$ref_title[1], "Shared paper", fixed = TRUE)
  expect_match(study_cells$details[1], "https://doi.org/10.1000/smith", fixed = TRUE)
  expect_identical(study_cells$ref_title[2], "")
  expect_identical(study_cells$details[2], "")
  # By-source view deduplicates shared DOI keeping the entry with the abstract, while preserving distinct DOIs with identical short refs.
  src_cells <- metaUI:::metaUI_study_cells(
    c("Smith (2020)", "(Missing)", "NoRef"),
    list(c("Smith (2020) S1", "Smith (2020) S2"), c("DupRefA", "DupRefB"), c("OtherStudy")),
    info, details, refs
  )
  expect_identical(src_cells$label, c("Smith (2020)", "(Missing)", "NoRef"))
  expect_identical(length(gregexpr("Shared paper", src_cells$details[1], fixed = TRUE)[[1]]), 1L)
  expect_match(src_cells$details[1], "Detailed abstract for shared paper.", fixed = TRUE)
  expect_match(src_cells$details[2], "https://doi.org/10.1000/doe-a", fixed = TRUE)
  expect_match(src_cells$details[2], "https://doi.org/10.1000/doe-b", fixed = TRUE)
  expect_identical(src_cells$details[3], "")
  # Generated helper text uses the quote-mark icon prompt instead of the old boxed "ref" wording.
  opts_code <- paste(metaUI:::labels_and_options("Test"), collapse = "\n")
  expect_match(opts_code, "Select <span class='metaui-ref-hint-icon'", fixed = TRUE)
  expect_match(opts_code, "metaui-ref-hint-icon", fixed = TRUE)
  expect_no_match(opts_code, "Select <b>ref</b>", fixed = TRUE)
  # Sample-table desktop first-column width and desktop-only numeric-to-text gap (prevents 390px card indentation).
  css_lines <- readLines(system.file("template_code", "metaui.css", package = "metaUI"), warn = FALSE)
  css_text <- paste(css_lines, collapse = "\n")
  dt_gap_idx <- grep("td\\.dt-right \\+ td:not\\(\\.dt-right\\)", css_lines)
  expect_length(dt_gap_idx, 1L)
  expect_match(css_lines[dt_gap_idx], "^  #sample_table tbody td\\.dt-right", perl = TRUE)
  expect_true(any(grepl("^@media \\(min-width: 768px\\) \\{$", css_lines[seq_len(dt_gap_idx - 1L)])))
  expect_match(css_text, "@media \\(min-width: 768px\\) \\{\\n  #sample_table td:first-child, #sample_table th:first-child \\{ min-width: 14rem; \\}\\n  #sample_table tbody td\\.dt-right \\+ td:not\\(\\.dt-right\\).*padding-left: 24px !important;", perl = TRUE)
  expect_match(css_text, "@media \\(min-width: 1024px\\) \\{ #sample_table td:first-child, #sample_table th:first-child \\{ min-width: 16rem; \\} \\}", perl = TRUE)
})

test_that("metaUI_outlier_details formats reference, study, effect label, truncated CI, N and moderators safely", {
  raw <- data.frame(
    study = c("Alpha <1> (2020)", "Alpha <1> (2020)", "Beta (2021)"),
    source = c("Alpha Journal", "Alpha Journal", "Beta Journal"),
    es_lbl = c("Subscale <A>", "Subscale B", NA_character_),
    r = c(0.92, 0.12, 0.15),
    vr = c(0.04, 0.02, 0.02),
    n = c(1450, 80, 90),
    mod_cat = c("Personality", "Age", NA_character_),
    mod_num = c(2020, 2020, 2021),
    stringsAsFactors = FALSE
  )
  d <- prepare_data(raw, "study", "r", variance = "vr", es_type = "COR", direction = "unspecified",
    variance_scale = "r", fitting_scale = "r", sample_size = "n", article_label = "source",
    es_label = "es_lbl", filters = c(Domain = "mod_cat", Year = "mod_num"))
  info <- data.frame(
    study = "Alpha <1> (2020)",
    authors = "Alpha, A.",
    year = "2020",
    title = "An <b>Outlier</b> Study",
    journal = "Journal of Meta",
    doi = "10.1000/alpha",
    stringsAsFactors = FALSE
  )
  out <- metaUI:::metaUI_outlier_details(d[1, , drop = FALSE], d, scale_label = "Correlation (r)",
    value_bounds = c(-1, 1), study_info = info)
  expect_identical(out$title, "Alpha <1> (2020) \u2014 Effect: Subscale <A>")
  expect_identical(out$effect_label, "Effect: Subscale <A>")
  expect_match(out$summary, "N = 1,450", fixed = TRUE)
  # Compact hover tooltip holds study, effect label, estimate [CI] and N, without reference or moderators.
  expect_match(out$tooltip_html, "Alpha &lt;1&gt; (2020)", fixed = TRUE)
  expect_match(out$tooltip_html, "Effect: Subscale &lt;A&gt;", fixed = TRUE)
  expect_match(out$tooltip_html, "r = 0.92 [0.53, 1.00]", fixed = TRUE)
  expect_match(out$tooltip_html, "1,450", fixed = TRUE)
  expect_no_match(out$tooltip_html, "Personality", fixed = TRUE)
  expect_no_match(out$tooltip_html, "https://doi.org/10.1000/alpha", fixed = TRUE)
  # HTML escapes special characters, includes formatted reference + DOI link, truncated CI at 1.00, N, and moderators.
  expect_no_match(out$html, "<b>Outlier</b>", fixed = TRUE)
  expect_match(out$html, "An &lt;b&gt;Outlier&lt;/b&gt; Study", fixed = TRUE)
  expect_match(out$html, "https://doi.org/10.1000/alpha", fixed = TRUE)
  expect_match(out$html, "<dt>Effect</dt><dd>Subscale &lt;A&gt;</dd>", fixed = TRUE)
  expect_match(out$html, "0.92 [0.53, 1.00]", fixed = TRUE)
  expect_match(out$html, "1,450", fixed = TRUE)
  expect_match(out$html, "<dt>Domain</dt><dd>Personality</dd>", fixed = TRUE)
  expect_match(out$html, "<dt>Year</dt><dd>2020</dd>", fixed = TRUE)
  # Fallback without study_info shows source label with copy button and (Missing) for NA moderator.
  out2 <- metaUI:::metaUI_outlier_details(d[3, , drop = FALSE], d, scale_label = "Correlation (r)", value_bounds = c(-1, 1))
  expect_identical(out2$title, "Beta (2021)")
  expect_match(out2$html, "Beta Journal", fixed = TRUE)
  expect_match(out2$html, "metaui-copy-ref", fixed = TRUE)
  expect_match(out2$html, "<dt>Domain</dt><dd>(Missing)</dd>", fixed = TRUE)
  # Unsafe javascript: URLs and quoted reference URLs cannot inject attributes or executable links.
  bad_info <- data.frame(study = "Alpha <1> (2020)", title = "Unsafe", url = "javascript:alert(1)",
    reference = 'See https://example.org/?a=1"onclick="x', stringsAsFactors = FALSE)
  out_bad <- metaUI:::metaUI_outlier_details(d[1, , drop = FALSE], d, scale_label = "Correlation (r)", study_info = bad_info)
  expect_no_match(out_bad$html, "javascript:", fixed = TRUE)
  expect_no_match(out_bad$html, 'onclick="x"', fixed = TRUE)
  # A study_info row with no citation fields returns cleanly without error and falls back to source label.
  empty_info <- data.frame(study = "Beta (2021)", authors = NA_character_, title = NA_character_, stringsAsFactors = FALSE)
  out_empty <- metaUI:::metaUI_outlier_details(d[3, , drop = FALSE], d, scale_label = "Correlation (r)", value_bounds = c(-1, 1), study_info = empty_info)
  expect_match(out_empty$html, "Beta Journal", fixed = TRUE)
  expect_match(out_empty$html, "metaui-copy-ref", fixed = TRUE)
  # Auto-numbered effects (no author es_label) are labelled "effect <n>", never a bare number after a dash.
  raw_num <- data.frame(
    study = c(rep("Gamma (2022), sample 1", 5), "Delta (2023)"),
    r = c(0.10, 0.12, 0.14, -0.78, 0.11, 0.15),
    vr = rep(0.02, 6),
    n = c(80, 90, 85, 110, 95, 100),
    stringsAsFactors = FALSE
  )
  d_num <- prepare_data(raw_num, "study", "r", variance = "vr", es_type = "COR", direction = "unspecified",
    variance_scale = "r", fitting_scale = "r", sample_size = "n")
  out_num <- metaUI:::metaUI_outlier_details(d_num[c(4, 6), , drop = FALSE], d_num, scale_label = "Correlation (r)", value_bounds = c(-1, 1))
  expect_identical(out_num$title[1], "Gamma (2022), sample 1 \u2014 effect 4")
  expect_match(out_num$html[1], "<dt>Effect</dt><dd>effect 4</dd>", fixed = TRUE)
  expect_match(out_num$tooltip_html[1], ">effect 4</div>", fixed = TRUE)
  expect_identical(out_num$title[2], "Delta (2023)")
  # Forest plot HTML and CSV also distinguish numbered effects from author effect labels.
  m_one <- metaui_default_models()[1, ]
  f_lbl <- metaUI:::metaUI_fit_models(d, m_one)
  r_lbl <- metaUI:::metaUI_forest_rows(d, f_lbl$table, m_one)
  h_lbl <- metaUI:::metaUI_forest_html(r_lbl, "r", studies = metaUI:::metaUI_forest_studies(f_lbl$df_agg))
  expect_match(h_lbl, "Effect: Subscale &lt;A&gt;", fixed = TRUE)
  c_lbl <- metaUI:::metaUI_forest_csv_rows(r_lbl, metaUI:::metaUI_forest_studies(f_lbl$df_agg))
  expect_true(any(c_lbl$label == "Alpha <1> (2020) \u2014 Effect: Subscale <A>"))
  f_num <- metaUI:::metaUI_fit_models(d_num, m_one)
  r_num <- metaUI:::metaUI_forest_rows(d_num, f_num$table, m_one)
  c_num <- metaUI:::metaUI_forest_csv_rows(r_num, metaUI:::metaUI_forest_studies(f_num$df_agg))
  expect_true(any(c_num$label == "Gamma (2022), sample 1 \u2014 effect 4"))
  expect_true(any(c_num$label == "Delta (2023)"))
  # Numeric author es_label stays "Effect: 45" across upload round-trip and all forest renderers;
  # blank author labels fall back to effect_id without a dangling "Effect:", and singleton custom labels agree across HTML/CSV/PDF.
  raw_auth_num <- data.frame(
    study = c("NumStudy (2020)", "NumStudy (2020)", "SingleCustom (2021)"),
    eid = c("first", "second", "only"),
    es_code = c(45, NA, 99),
    r = c(0.40, 0.15, 0.25),
    vr = c(0.02, 0.02, 0.02),
    stringsAsFactors = FALSE
  )
  d_auth_num <- prepare_data(raw_auth_num, "study", "r", variance = "vr", es_type = "COR", direction = "unspecified",
    variance_scale = "r", fitting_scale = "r", es_id = "eid", es_label = "es_code")
  uploaded <- metaUI:::metaUI_validate_upload(as.data.frame(d_auth_num), d_auth_num)
  expect_true(is.na(uploaded$metaUI__es_label[2]))
  out_up <- metaUI:::metaUI_outlier_details(uploaded[1:2, , drop = FALSE], uploaded, scale_label = "Correlation (r)")
  expect_identical(out_up$title, c("NumStudy (2020) \u2014 Effect: 45", "NumStudy (2020) \u2014 effect second"))
  f_an <- metaUI:::metaUI_fit_models(uploaded, m_one)
  r_an <- metaUI:::metaUI_forest_rows(uploaded, f_an$table, m_one)
  h_an <- metaUI:::metaUI_forest_html(r_an, "r", studies = metaUI:::metaUI_forest_studies(f_an$df_agg))
  c_an <- metaUI:::metaUI_forest_csv_rows(r_an, metaUI:::metaUI_forest_studies(f_an$df_agg))
  p_an <- metaUI:::metaUI_forest_plot(r_an, "r")
  expect_match(h_an, "Effect: 45", fixed = TRUE)
  expect_match(h_an, "Effect second", fixed = TRUE)
  expect_no_match(h_an, "Effect: <", fixed = TRUE)
  expect_match(h_an, "SingleCustom (2021)", fixed = TRUE)
  expect_match(h_an, "Effect: 99", fixed = TRUE)
  expect_true(all(c("NumStudy (2020) \u2014 Effect: 45", "NumStudy (2020) \u2014 effect second", "SingleCustom (2021) \u2014 Effect: 99") %in% c_an$label))
  expect_true(all(c("NumStudy (2020), Effect: 45", "NumStudy (2020), effect second", "SingleCustom (2021), Effect: 99") %in% p_an$data$label))
})

test_that("metaUI_outlier_plot_html builds inline SVG + JSON, collapses newlines, escapes HTML comments, and handles 0/1/many outliers", {
  # Embedded newlines collapse to spaces (never raw <br />), and HTML comment/script sequences stay valid JSON.
  raw_nl <- data.frame(
    study = c(paste0("S", 1:10), "Study A (2020)", "Study B (2021)"),
    es_lbl = c(rep("Regular", 10), "First line\nsecond line", "literal <!-- comment </script>"),
    r = c(rep(0.05, 5), rep(0.08, 5), -0.92, 0.94),
    vr = rep(0.02, 12),
    n = rep(120, 12),
    mod = c(rep("A", 10), "Cognitive", "Social"),
    stringsAsFactors = FALSE
  )
  d_nl <- prepare_data(raw_nl, "study", "r", variance = "vr", es_type = "COR", direction = "unspecified",
    variance_scale = "r", fitting_scale = "r", sample_size = "n",
    es_label = "es_lbl", filters = c(Domain = "mod"))
  html_many <- metaUI:::metaUI_outlier_plot_html(d_nl, scale_label = "Correlation r", value_bounds = c(-1, 1))
  expect_match(html_many, 'class="metaui-dist-svg"', fixed = TRUE)
  expect_match(html_many, 'id="metaui-dist-plot" tabindex="0"', fixed = TRUE)
  expect_no_match(html_many, 'Viewed 0 of', fixed = TRUE)
  expect_no_match(html_many, 'Clear marks', fixed = TRUE)
  expect_match(html_many, '<tspan font-style="italic">r</tspan>', fixed = TRUE)
  expect_no_match(html_many, "Click for full details", fixed = TRUE)
  expect_no_match(html_many, "<br", ignore.case = TRUE)
  m <- regmatches(html_many, regexec('<script type="application/json" class="metaui-outlier-data">(.*?)</script>', html_many))[[1]]
  expect_length(m, 2L)
  expect_no_match(m[2], "<!--|</script", ignore.case = TRUE)
  payload <- jsonlite::fromJSON(m[2], simplifyVector = FALSE)
  expect_identical(payload$n, 2L)
  expect_length(payload$points, 2L)
  expect_identical(payload$points[[1]]$effect, "First line second line")
  expect_identical(payload$points[[2]]$effect, "literal &lt;!-- comment &lt;/script&gt;")
  expect_no_match(payload$points[[1]]$title, "[\r\n]|<br")
  expect_true(is.numeric(payload$stripY) && payload$stripY > 0)
  # Narrow plots swap in the short median label (metaui.css), which keeps clear of the dots at their larger text.
  expect_match(html_many, 'class="metaui-dist-med-long"[^>]*>middle 50%, median ')
  expect_match(html_many, 'class="metaui-dist-med-short"[^>]*>median ')

  # Single-outlier case keeps points as a JSON array of length 1 and singular label.
  d_one <- d_nl[-12, , drop = FALSE]
  html_one <- metaUI:::metaUI_outlier_plot_html(d_one, scale_label = "Correlation r", value_bounds = c(-1, 1))
  m1 <- regmatches(html_one, regexec('<script type="application/json" class="metaui-outlier-data">(.*?)</script>', html_one))[[1]]
  p1 <- jsonlite::fromJSON(m1[2], simplifyVector = FALSE)
  expect_identical(p1$n, 1L)
  expect_length(p1$points, 1L)
  expect_match(html_one, "1 effect beyond 1.5 IQR", fixed = TRUE)

  # Zero-outlier case omits tabindex and legend cleanly.
  d_zero <- d_nl[1:10, , drop = FALSE]
  html_zero <- metaUI:::metaUI_outlier_plot_html(d_zero, scale_label = "Correlation r", value_bounds = c(-1, 1))
  expect_match(html_zero, 'data-n="0"', fixed = TRUE)
  expect_no_match(html_zero, 'tabindex="0"', fixed = TRUE)
  expect_no_match(html_zero, 'metaui-dist-legend', fixed = TRUE)

  # Empty selection returns empty string with zero warnings.
  expect_identical(metaUI:::metaUI_outlier_plot_html(d_zero[0, , drop = FALSE], scale_label = "Correlation r"), "")
})

test_that("custom models show R code in Methods and message authors when description is omitted", {
  skip_on_cran()
  d <- prepared()
  models <- dplyr::bind_rows(
    metaui_model("Described CHE", fit = metafor::rma.mv(metaUI__effect_size, metaUI__variance, random = ~ 1 | metaUI__study_id/metaUI__effect_id, data = df), extract = "rma", description = "Plain-language explanation."),
    metaui_model("Undescribed RE", fit = metafor::rma(metaUI__effect_size, metaUI__variance, data = df), extract = "rma", aggregated = TRUE)
  )
  path <- tempfile("metaui-custom-code-"); on.exit(unlink(path, recursive = TRUE), add = TRUE)
  msgs <- character()
  withCallingHandlers(
    generate_shiny(d, "Custom Code", models = models, primary_model = "Described CHE", save_to_folder = path, launch_app = FALSE, options = list(opening_results = FALSE)),
    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }
  )
  expect_true(any(grepl('Custom model "Undescribed RE" lacks a description', msgs, fixed = TRUE)))
  expect_false(any(grepl("Described CHE.*lacks a description", msgs)))
  env <- local_app(path)
  help_html <- as.character(env$model_help)
  expect_match(help_html, "Plain-language explanation\\.", perl = TRUE)
  expect_match(help_html, "<details class='metaui-help metaui-model-code'><summary>Show model code</summary><pre><code>", fixed = TRUE)
  expect_match(help_html, "metafor::rma\\.mv", perl = TRUE)
  expect_match(help_html, "metafor::rma\\(", perl = TRUE)
  expect_no_match(help_html, "see models\\.R", ignore.case = TRUE)
})

test_that("direction = 'unspecified' omits default directional models and P-curve with an author message", {
  skip_on_cran()
  d_unspec <- prepared() # default direction = "unspecified"
  path <- tempfile("metaui-unspec-"); on.exit(unlink(path, recursive = TRUE), add = TRUE)
  msgs <- character()
  withCallingHandlers(
    generate_shiny(d_unspec, "Unspec", save_to_folder = path, launch_app = FALSE, options = list(opening_results = FALSE)),
    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }
  )
  expect_true(any(grepl('direction = "unspecified"', msgs, fixed = TRUE) & grepl("P-uniform star", msgs, fixed = TRUE) & grepl("P-curve", msgs, fixed = TRUE)))
  env <- local_app(path)
  expect_false("P-uniform star" %in% env$models_to_run$name)
  expect_false("Hedges-Vevea Selection Model" %in% env$models_to_run$name)
  ui_text <- paste(readLines(file.path(path, "ui.R"), warn = FALSE), collapse = "\n")
  expect_no_match(ui_text, 'plotOutput("pcurve"', fixed = TRUE)
  expect_no_match(as.character(env$model_help), "P-uniform\\*")
  checks <- unlist(lapply(metaUI:::metaUI_author_checks(path)$items, `[[`, "text"))
  expect_true(any(grepl("P-uniform star.*Hedges-Vevea Selection Model.*p-curve are omitted", checks)))
  expect_error(
    suppressMessages(generate_shiny(d_unspec, "UnspecPrimary", primary_model = "P-uniform star", save_to_folder = tempfile(), launch_app = FALSE, options = list(opening_results = FALSE))),
    "requires an expected direction"
  )

  # Specifying direction = "positive" keeps directional models and P-curve.
  d_pos <- prepare_data(fixture(), "study", "yi", variance = "vi", direction = "positive")
  path_pos <- tempfile("metaui-pos-"); on.exit(unlink(path_pos, recursive = TRUE), add = TRUE)
  suppressMessages(generate_shiny(d_pos, "Pos", save_to_folder = path_pos, launch_app = FALSE, options = list(opening_results = FALSE)))
  env_pos <- local_app(path_pos)
  expect_true(all(c("P-uniform star", "Hedges-Vevea Selection Model") %in% env_pos$models_to_run$name))
  ui_pos <- paste(readLines(file.path(path_pos, "ui.R"), warn = FALSE), collapse = "\n")
  expect_match(ui_pos, 'plotOutput("pcurve"', fixed = TRUE)
})

test_that("P-curve reports 50% and 33% binomial tests, bias switch toggles first/last, and Z-curve supports opt-in bootstrap CIs", {
  skip_on_cran()
  set.seed(42L)
  k_studies <- 16L
  raw <- data.frame(
    study = rep(paste0("Study ", seq_len(k_studies)), each = 2L),
    yi = as.vector(rbind(seq(0.55, 0.95, length.out = k_studies), seq(0.40, 0.80, length.out = k_studies))),
    vi = rep(c(0.03, 0.04), times = k_studies),
    stringsAsFactors = FALSE
  )
  d <- prepare_data(raw, "study", "yi", variance = "vi", direction = "positive")
  # Direct pcurve() compact table check: both Right-skewness (50% null) and Flatness (33% null) print p_Binomial.
  sel <- metaUI:::metaUI_pcurve_data(d, selection = "first")
  grDevices::pdf(NULL)
  pc <- tryCatch(metaUI:::pcurve(sel, effect.estimation = FALSE, compact = TRUE), finally = grDevices::dev.off())
  expect_identical(pc$stats$line[2:3], c("Null of no effect", "Null of 33% power"))
  expect_identical(pc$stats$test[2:3], c("Right-skewness", "Flatness"))
  expect_match(pc$stats$result[2], "<i>p</i><sub>Binomial</sub>", fixed = TRUE)
  expect_match(pc$stats$result[3], "<i>p</i><sub>Binomial</sub>", fixed = TRUE)
  binom_vals <- sub(".*<i>p</i><sub>Binomial</sub>\u00a0", "", pc$stats$result[2:3])
  expect_false(identical(binom_vals[1], binom_vals[2]))

  path <- build_fixture_app(d, "BiasTest", options = list(opening_results = FALSE))
  ui_text <- paste(readLines(file.path(path, "ui.R"), warn = FALSE), collapse = "\n")
  expect_match(ui_text, "metaui-bias-effect", fixed = TRUE)
  env <- local_app(path)
  shiny::testServer(env$server, {
    do.call(session$setInputs, default_inputs(env)); session$setInputs(go = 1)
    # First vs. last effect toggle drives both P-curve and Z-curve.
    expect_match(as.character(output$pcurve_selection$html), "Uses the first effect per study", fixed = TRUE)
    expect_match(as.character(output$zcurve_selection$html), "Uses the first effect per study", fixed = TRUE)
    z_first <- zcurve_z()
    expect_false(isTRUE(zcurve_active()$bootstrapped))
    expect_match(as.character(output$zcurve_bootstrap_ui$html), "Compute bootstrap 95% CIs \\(500 resamples\\)")
    expect_match(as.character(output$zcurve_reading$html), "skipped by default for speed", fixed = TRUE)

    # Trigger deterministic opt-in bootstrap CIs.
    session$setInputs(zcurve_bootstrap = 1)
    expect_true(isTRUE(zcurve_active()$bootstrapped))
    stats_boot <- as.character(output$zcurve_statistics$html)
    expect_equal(length(gregexpr("95% CI \\[", stats_boot)[[1]]), 3L)
    expect_match(as.character(output$zcurve_reading$html), "500 bootstrap resamples", fixed = TRUE)
    expect_null(output$zcurve_bootstrap_ui)

    # Toggling to last effect updates selection text, z-scores, and resets bootstrap state.
    session$setInputs(bias_effect_selection = "last")
    expect_match(as.character(output$pcurve_selection$html), "Uses the last effect per study", fixed = TRUE)
    expect_match(as.character(output$zcurve_selection$html), "Uses the last effect per study", fixed = TRUE)
    expect_false(identical(zcurve_z(), z_first))
    expect_false(isTRUE(zcurve_active()$bootstrapped))
    expect_match(as.character(output$zcurve_bootstrap_ui$html), "Compute bootstrap 95% CIs", fixed = TRUE)

    # Returning to first effect and re-running bootstrap yields identical CIs (fixed seed).
    session$setInputs(bias_effect_selection = "first")
    session$setInputs(zcurve_bootstrap = 2)
    expect_identical(as.character(output$zcurve_statistics$html), stats_boot)
  })
})

test_that("base-R Forest PDF uses A4 portrait/landscape adaptively, splits oversized studies, and falls back without Cairo", {
  mk_rows <- function(studies, eff_labels, scale = "SMD") {
    n <- length(studies)
    vals <- seq(-0.4, 0.8, length.out = n)
    if (scale %in% c("OR", "RR")) vals <- exp(vals)
    lcl <- if (scale %in% c("OR", "RR")) vals * 0.7 else vals - 0.2
    ucl <- if (scale %in% c("OR", "RR")) vals * 1.4 else vals + 0.2
    eff <- data.frame(
      label = paste0(studies, ": ", eff_labels), kind = "Selected effect",
      study = studies, effect_id = as.character(seq_len(n)),
      fit_es = vals, fit_LCL = lcl, fit_UCL = ucl, es = vals, LCL = lcl, UCL = ucl,
      stringsAsFactors = FALSE
    )
    sm <- data.frame(
      label = "Random-Effects Multilevel Model", kind = "Model summary",
      study = NA_character_, effect_id = NA_character_,
      fit_es = mean(vals), fit_LCL = mean(lcl), fit_UCL = mean(ucl),
      es = mean(vals), LCL = mean(lcl), UCL = mean(ucl),
      stringsAsFactors = FALSE
    )
    out <- rbind(eff, sm)
    attr(out, "author_es_label") <- TRUE
    out
  }
  a4_short <- 210 / 25.4; a4_long <- 297 / 25.4

  # 1. Short labels -> A4 portrait (NOT Letter).
  p_short <- tempfile(fileext = ".pdf"); on.exit(unlink(p_short), add = TRUE)
  r_short <- mk_rows(c("Alpha (2020)", "Alpha (2020)", "Beta (2021)"), c("Outcome A", "Outcome B", "Main effect"))
  info_short <- metaUI:::metaUI_forest_pdf_write(p_short, r_short, c("Alpha (2020)", "Beta (2021)"), "SMD",
    axis_title = "Hedges' g", primary_model = "Random-Effects Multilevel Model", primary_note = "primary")
  expect_false(info_short$landscape)
  expect_equal(c(info_short$width_in, info_short$height_in), c(a4_short, a4_long), tolerance = 1e-6)
  if (requireNamespace("pdftools", quietly = TRUE)) {
    sz <- pdftools::pdf_pagesize(p_short)
    expect_true(all(abs(c(sz$width[1L], sz$height[1L]) - c(595.28, 841.89)) <= 1))
    txt <- gsub("\u2212", "-", paste(pdftools::pdf_text(p_short), collapse = "\n"), fixed = TRUE)
    expect_match(txt, "Alpha \\(2020\\)")
    expect_match(txt, "Outcome A")
    expect_match(txt, "Random-Effects Multilevel Model \\(primary\\)")
  }

  # 2. Long labels (>48 chars p90) + mega-study -> A4 landscape + (continued) split + unbroken token elision.
  p_long <- tempfile(fileext = ".pdf"); on.exit(unlink(p_long), add = TRUE)
  long_lbls <- c(
    paste0("Long study outcome dimension with detailed methodological specification number ", sprintf("%02d", 1:54)),
    paste0(strrep("UnbrokenIdentifierSegment", 10), "_TAIL99")
  )
  r_long <- mk_rows(rep("Mega Study (2024)", 55L), long_lbls)
  info_long <- metaUI:::metaUI_forest_pdf_write(p_long, r_long, "Mega Study (2024)", "r",
    axis_title = "Correlation r", truncated_caption = TRUE)
  expect_true(info_long$landscape)
  expect_equal(c(info_long$width_in, info_long$height_in), c(a4_long, a4_short), tolerance = 1e-6)
  expect_gt(info_long$pages, 1L)
  if (requireNamespace("pdftools", quietly = TRUE)) {
    sz <- pdftools::pdf_pagesize(p_long)
    expect_true(all(abs(c(sz$width[1L], sz$height[1L]) - c(841.89, 595.28)) <= 1))
    txts <- gsub("\u2212", "-", pdftools::pdf_text(p_long), fixed = TRUE)
    expect_match(txts[2L], "Mega Study \\(2024\\) \\(continued\\)")
    expect_match(paste(txts, collapse = "\n"), "TAIL99", fixed = TRUE)
    expect_no_match(paste(txts, collapse = "\n"), paste0(strrep("UnbrokenIdentifierSegment", 10), "_TAIL99"), fixed = TRUE)
    expect_match(txts[1L], "truncated at -1 or 1", fixed = TRUE)
  }

  # 3. Ratio scale (OR), equal finite bounds, infinite CI bound, multiline label, numeric study == effect ID,
  #    and plain PDF fallback overriding user pdf.options(paper = "letter", onefile = FALSE).
  p_or <- tempfile(fileext = ".pdf"); on.exit(unlink(p_or), add = TRUE)
  r_or <- mk_rows(c("Clin (2022)", "Clin (2022)"), c("30-day\nmortality", "90-day mortality"), scale = "OR")
  r_or$es[1:2] <- c(20.09, 5); r_or$LCL[1:2] <- c(0, 5); r_or$UCL[1:2] <- c(Inf, 5)
  old_pdf_opts <- grDevices::pdf.options(paper = "letter", onefile = FALSE)
  on.exit(do.call(grDevices::pdf.options, old_pdf_opts), add = TRUE)
  expect_no_warning(expect_message(
    info_or <- metaUI:::metaUI_forest_pdf_write(p_or, r_or, "Clin (2022)", "OR", max_rows = 1, use_cairo = FALSE),
    "plain PDF device"
  ))
  expect_false(info_or$cairo)
  expect_identical(info_or$pages, 2L)
  expect_identical(rawToChar(readBin(p_or, "raw", n = 5L)), "%PDF-")
  if (requireNamespace("pdftools", quietly = TRUE)) {
    sz_or <- pdftools::pdf_pagesize(p_or)
    expect_identical(nrow(sz_or), 2L)
    expect_true(all(abs(c(sz_or$width[1L], sz_or$height[1L]) - c(595.28, 841.89)) <= 1))
    txt_or <- paste(pdftools::pdf_text(p_or), collapse = "\n")
    expect_match(txt_or, "20\\.09", perl = TRUE)
    expect_match(txt_or, "30[-\u2212]day mortality", perl = TRUE)
  }

  r_num <- data.frame(label = "4: 4", kind = "Selected effect", study = "4", effect_id = "4",
    fit_es = 0.2, fit_LCL = 0.0, fit_UCL = 0.4, es = 0.2, LCL = 0.0, UCL = 0.4, stringsAsFactors = FALSE)
  attr(r_num, "author_es_label") <- FALSE
  built_num <- metaUI:::metaUI_forest_pdf_build(r_num, "4")
  expect_match(built_num$groups[[1L]]$rows$label[1L], "Effect 4", fixed = TRUE)

  p_empty <- tempfile(fileext = ".pdf"); on.exit(unlink(p_empty), add = TRUE)
  r_sum_only <- r_short[r_short$kind == "Model summary", , drop = FALSE]
  expect_no_warning(info_empty <- metaUI:::metaUI_forest_pdf_write(p_empty, r_sum_only, character(), "SMD"))
  expect_identical(info_empty$pages, 1L)
})

test_that("inline SVG numeric moderation plot and base-R sample histograms replace plotly and ggplot2 cleanly", {
  skip_on_cran()
  x <- fixture()
  x$study[1:2] <- 'Alpha <2020> & "Co"'
  x$year <- rep(2015:2022, each = 2)
  d <- prepared(x, filters = c(Year = "year"))
  fit_mod <- metaUI:::metaUI_moderator_fit(d, "metaUI__filter_Year")
  fit_grid <- metaUI:::metaUI_moderator_line(fit_mod$model, d$metaUI__filter_Year)$grid

  # Deterministic jitter must preserve caller .Random.seed; uniform decimals & escaping must hold.
  set.seed(42L)
  seed_before <- get(".Random.seed", envir = .GlobalEnv)
  svg_light <- metaUI:::metaUI_moderation_svg_html(d, "metaUI__filter_Year", fit_grid,
    colours = metaUI:::metaUI_plot_colours(), axis_title = "Correlation r")
  expect_identical(get(".Random.seed", envir = .GlobalEnv), seed_before)
  expect_match(svg_light, "<svg viewBox=", fixed = TRUE)
  expect_match(svg_light, "<polygon points=", fixed = TRUE)
  expect_match(svg_light, "<polyline points=", fixed = TRUE)
  expect_match(svg_light, "<circle ", fixed = TRUE)
  expect_match(svg_light, 'Alpha &lt;2020&gt; &amp; "Co"', fixed = TRUE)
  expect_match(svg_light, 'Correlation <tspan font-style="italic">r</tspan>', fixed = TRUE)
  expect_false(grepl("NaN|NA", svg_light))

  # Decimal-comma locale (OutDec = ",") must still emit dot-decimal SVG geometry and accurate y-tick precision.
  old_dec <- options(OutDec = ","); on.exit(options(old_dec), add = TRUE)
  svg_comma <- metaUI:::metaUI_moderation_svg_html(d, "metaUI__filter_Year", fit_grid,
    colours = metaUI:::metaUI_plot_colours(), axis_title = "Correlation r")
  options(old_dec)
  expect_false(grepl('(x|y|x1|x2|y1|y2|cx|cy|r)="[^"]*,[^"]*"', svg_comma))
  expect_match(svg_comma, ">0\\.0</text>", perl = TRUE)

  # Missing middle CI bounds must split the ribbon into two polygons rather than bridging across the gap.
  g_gap <- data.frame(mod = c(2015, 2016, 2017, 2018, 2019), pred = c(.1, .2, .3, .4, .5),
    ci.lb = c(0, .1, NA, .3, .4), ci.ub = c(.2, .3, NA, .5, .6))
  svg_gap <- metaUI:::metaUI_moderation_svg_html(d, "metaUI__filter_Year", g_gap, axis_title = "Hedges' g")
  expect_identical(length(gregexpr("<polygon ", svg_gap, fixed = TRUE)[[1L]]), 2L)
  expect_identical(length(gregexpr("<polyline ", svg_gap, fixed = TRUE)[[1L]]), 1L)

  # Dark palette on a real OR fixture (log-scale plot, back-transformed hover) and empty/missing fitted grid.
  dark <- metaUI:::metaUI_plot_colours(accent = "#6cc4a1", ink = "#e3e7ea", grid = "#2c333a",
    background = "#191c20", slate = "#a1acb6")
  x_or <- data.frame(study = LETTERS[1:6], id = 1L, or = log(c(0.6, 0.9, 1.2, 1.8, 2.5, 3.0)),
    vi = rep(0.05, 6), year = 2017:2022)
  d_or <- suppressMessages(prepare_data(x_or, "study", "or", variance = "vi", es_id = "id",
    es_type = "OR", filters = c(Year = "year"), direction = "unspecified"))
  or_grid <- data.frame(mod = c(2017, 2022), pred = log(c(0.8, 2.5)), ci.lb = log(c(0.5, 1.5)), ci.ub = log(c(1.3, 4.0)))
  svg_dark <- metaUI:::metaUI_moderation_svg_html(d_or, "metaUI__filter_Year", or_grid,
    colours = dark, axis_title = "Odds ratio", ratio_scale = TRUE)
  expect_match(svg_dark, "background:#191c20", fixed = TRUE)
  expect_match(svg_dark, "<title>F: 3.00</title>", fixed = TRUE)
  expect_match(svg_dark, ">1</text>", fixed = TRUE)

  svg_nofit <- metaUI:::metaUI_moderation_svg_html(d, "metaUI__filter_Year", NULL,
    colours = metaUI:::metaUI_plot_colours(), axis_title = "Hedges' g")
  expect_match(svg_nofit, "<circle ", fixed = TRUE)
  expect_no_match(svg_nofit, "<polygon", fixed = TRUE)
  expect_identical(metaUI:::metaUI_moderation_svg_html(d[0, , drop = FALSE], "metaUI__filter_Year", NULL), "")

  # Base-R histogram handles normal, large-integer, constant (incl. 1e16), and empty inputs cleanly.
  png_path <- tempfile(fileext = ".png"); on.exit(unlink(png_path), add = TRUE)
  grDevices::png(png_path, width = 360, height = 240, bg = "transparent")
  png_dev <- grDevices::dev.cur()
  on.exit(if (png_dev %in% grDevices::dev.list()) grDevices::dev.off(png_dev), add = TRUE)
  h <- metaUI:::metaUI_hist_base(d$metaUI__filter_Year, metaUI:::metaUI_plot_colours())
  expect_identical(length(h$counts), 24L)
  expect_no_warning(metaUI:::metaUI_hist_base(c(-2000000000L, 2000000000L), metaUI:::metaUI_plot_colours()))
  expect_no_warning(metaUI:::metaUI_hist_base(rep(1e16, 2), metaUI:::metaUI_plot_colours()))
  expect_no_warning(metaUI:::metaUI_hist_base(c(NA_real_, Inf), metaUI:::metaUI_plot_colours()))
  grDevices::dev.off(png_dev)
  expect_true(file.exists(png_path) && file.info(png_path)$size > 0)

  # Generated app drops plotly dependency and renders SVG moderation plot + base histogram.
  path <- build_fixture_app(d, "SVG and Base Hist", options = list(opening_results = FALSE))
  deps <- utils::read.csv(file.path(path, "dependencies.csv"), stringsAsFactors = FALSE)$package
  expect_false("plotly" %in% deps)
  env <- local_app(path)
  shiny::testServer(env$server, {
    do.call(session$setInputs, default_inputs(env)); session$setInputs(go = 1, moderator = "metaUI__filter_Year")
    mod_html <- as.character(output$moderation_plot$html)
    expect_match(mod_html, "<svg viewBox=", fixed = TRUE)
    expect_match(mod_html, "<polygon points=", fixed = TRUE)
  })
})
