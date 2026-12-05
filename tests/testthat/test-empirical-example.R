skip_without_app_packages()

test_that("CC-BY example retains exact native-scale membership and reference fit", {
  root <- system.file("examples", "dannheim", package = "metaUI")
  x <- read.csv(file.path(root, "mental-health.csv"))
  provenance <- jsonlite::read_json(file.path(root, "provenance.json"), simplifyVector = TRUE)
  expect_setequal(x$row_uid, provenance$member_ids)
  expect_equal(nrow(x), 12)
  expect_equal(length(unique(x$study)), 12)
  expect_equal(x$se_g, (x$ci_upper - x$ci_lower) / (2 * qnorm(.975)), tolerance = 1e-11)
  d <- prepare_data(x, "study", "g", se = "se_g", es_id = "row_uid", es_type = "SMD")
  expect_identical(d$metaUI__effect_size, x$g)
  expect_true(all(is.na(d$metaUI__N)) && all(is.na(d$metaUI__pvalue)))
  env <- new.env(); sys.source(file.path(root, "models.R"), env)
  expect_equal(env$models_to_run[1:7, names(metaui_default_models())], metaui_default_models())
  source_spec <- env$models_to_run[8, ]
  actual <- metaUI:::metaUI_fit_models(d, source_spec)$table
  reference <- metafor::rma(yi = x$g, sei = x$se_g, method = "REML", test = "knha")
  expect_identical(actual$status, "ok")
  expect_equal(actual$fit_es, as.numeric(reference$b), tolerance = 1e-8)
  expect_equal(actual$fit_LCL, reference$ci.lb, tolerance = 1e-8)
  expect_equal(actual$fit_UCL, reference$ci.ub, tolerance = 1e-8)
  expect_lt(abs(actual$es - as.numeric(provenance$gate$replicated_r)), 5e-5)
  # Printed precision, not a claim of equality to unavailable unrounded inputs.
  expect_lt(abs(actual$es - (-.38)), as.numeric(provenance$gate$rounding_tol))
  expect_lt(abs(actual$LCL - (-.69)), .005)
  expect_lt(abs(actual$UCL - (-.08)), .005)
  repeated <- x; repeated$study[2] <- repeated$study[1]
  repeated <- prepare_data(repeated, "study", "g", se = "se_g", es_id = "row_uid")
  failed <- metaUI:::metaUI_fit_models(repeated, source_spec)$table
  expect_identical(failed$status, "failed")
  expect_match(failed$reason, "one effect per independent study")
})

test_that("model-file generation neither leaks state nor accepts stale globals", {
  path <- tempfile(); on.exit(unlink(path, recursive = TRUE))
  file <- tempfile(fileext = ".R"); on.exit(unlink(file), add = TRUE)
  writeLines("# deliberately no models_to_run", file)
  had_old <- exists("models_to_run", envir = globalenv(), inherits = FALSE)
  old <- get0("models_to_run", envir = globalenv(), inherits = FALSE)
  assign("models_to_run", metaui_default_models(), envir = globalenv())
  on.exit(if (had_old) assign("models_to_run", old, envir = globalenv()) else rm("models_to_run", envir = globalenv()), add = TRUE)
  expect_error(generate_shiny(prepared(), "invalid", models = file, save_to_folder = path, launch_app = FALSE), "does not create")
  expect_identical(get("models_to_run", envir = globalenv()), metaui_default_models())
})

test_that("shipped empirical example builds and runs its actual generated server", {
  source <- system.file("examples", "dannheim", package = "metaUI")
  root <- tempfile(); dir.create(root); on.exit(unlink(root, recursive = TRUE))
  file.copy(list.files(source, full.names = TRUE), root)
  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(root)
  sys.source("build.R", new.env(parent = globalenv()))
  setwd(file.path(root, "mental-health-app"))
  env <- new.env(parent = globalenv()); sys.source("global.R", env)
  x <- read.csv(file.path(root, "mental-health.csv"))
  reference <- metafor::rma(x$g, sei = x$se_g, method = "REML", test = "knha")
  shiny::testServer(env$server, {
    session$setInputs(outliers_z_scores = c(-10, 10), go = 1)
    table <- estimatesfiltered()
    expect_equal(nrow(table), 8)
    expect_identical(table$status[c(4, 5)], c("unsupported", "unsupported"))
    expect_true(all(grepl("direction", table$reason[c(4, 5)])))
    expect_identical(table$status[8], "ok")
    expect_equal(table$fit_es[8], as.numeric(reference$b), tolerance = 1e-8)
    # build.R declares the source-reference row as primary; it is shown first.
    card <- as.character(output$primary_estimate$html)
    expect_match(output$effectestimate, '<tr class="metaui-primary-row"><td>Source-reference: REML / Hartung-Knapp (rounded inputs)', fixed = TRUE)
    expect_match(card, "\u22120.38", fixed = TRUE); expect_match(card, "[\u22120.69, \u22120.08]", fixed = TRUE)
    expect_match(output$heterogeneity, "not identified")
    expect_error(output$pcurve, "Needs an expected direction")
    # The estimator rejects this sparse significant-z subset; report its actual
    # requirement instead of constructing an estimate or inventing a cutoff.
    expect_true(inherits(zcurve_fit()$result, "error"))
    # The plot stays empty; the plain reason sits under the heading.
    expect_error(output$zcurve)
    expect_match(output$zcurve_warnings, "^Not estimated: Needs at least 10 significant results")
  })
})
