skip_without_app_packages()

test_that("headless app loads and runs the generated server", {
  path <- tempfile("metaui-app-")
  on.exit(unlink(path, recursive = TRUE))
  d <- prepared()
  generate_shiny(d, "Tiny synthetic fixture", save_to_folder = path, launch_app = FALSE, date = "2026-10-05")
  expect_true(all(file.exists(file.path(path, c("global.R","ui.R","server.R","models.R","analysis.R","validation.json","dependencies.csv")))))
  expect_false(any(grepl("install.packages", readLines(file.path(path,"global.R")), fixed=TRUE)))
  expect_true(any(grepl('"Standardized mean difference"', readLines(file.path(path,"global.R")), fixed=TRUE)))
  report <- jsonlite::read_json(file.path(path,"validation.json"))
  expect_equal(report$retained_rows, 16)
  expect_equal(report$aggregation$correlation, .6)
  writeLines("# hand edit", file.path(path,"author.R"))
  original <- readLines(file.path(path,"server.R"))
  copyrights <- readLines(file.path(path, "COPYRIGHTS"))
  writeLines(c(copyrights, "# hand edit"), file.path(path, "COPYRIGHTS"))
  expect_error(generate_shiny(d, "again", save_to_folder=path, launch_app=FALSE), "changed since metaUI built the app there: COPYRIGHTS")
  expect_identical(readLines(file.path(path,"server.R")), original)
  writeLines(copyrights, file.path(path, "COPYRIGHTS"))
  expect_identical(readLines(file.path(path,"author.R")), "# hand edit")
  wd <- getwd(); on.exit(setwd(wd), add=TRUE); setwd(path)
  env <- new.env(parent = globalenv())
  sys.source("global.R", env)
  expect_s3_class(env$ui, "shiny.tag.list")
  # insertUI() fills a plain div; an unrendered uiOutput() would stay greyed out
  expect_match(as.character(env$ui), '<div id="z_score_filter"></div>', fixed = TRUE)
  server_code <- readLines("server.R")
  expect_true(any(grepl('targets("Effect size"), render = three_decimals', server_code, fixed = TRUE)))
  # need() evaluates its message eagerly, so condition messages must be built only on failure
  expect_false(any(grepl("need(!inherits(", server_code, fixed = TRUE) & grepl("attr(", server_code, fixed = TRUE)))
  expect_true(any(grepl("shiny::validate(shiny::need(FALSE, paste(", server_code, fixed = TRUE)))
  # The violin hover and the outlier list show the z the z-score filter uses
  expect_true(any(grepl("z <- outliers$metaUI__es_z", server_code, fixed = TRUE)))
  expect_true(any(grepl("z <- flagged$metaUI__es_z", server_code, fixed = TRUE)))
  expect_true(file.exists(file.path(path, "www", "metaui.css")))
  # The default multilevel model is CHE, with the app's within-study correlation of .6.
  ref <- metafor::rma.mv(d$metaUI__effect_size, V = metafor::vcalc(d$metaUI__variance, cluster = d$metaUI__study_id, obs = d$metaUI__effect_id, rho = .6),
    random = ~ 1 | metaUI__study_id/metaUI__effect_id, data = d, method = "REML", test = "t", sparse = TRUE)
  shiny::testServer(env$server, {
    expect_error(capture_filters(), class = "shiny.silent.error")
    z_range <- unlist(metaUI:::metaUI_slider_spec(d$metaUI__es_z, integer = FALSE)[c("min", "max")])
    session$setInputs(outliers_z_scores = z_range)
    expect_identical(output$apply_state, "")
    expect_error(output$selection_status, "No analysis yet")
    session$setInputs(go = 1)
    session$flushReact()
    expect_false(filters_changed())
    expect_identical(output$apply_state, "")
    table <- estimatesfiltered()
    expect_equal(table$status[1:2], c("ok","ok"))
    expect_equal(table$fit_es[1], as.numeric(ref$b), tolerance=1e-8)
    expect_true(nzchar(output$effectestimate))
    expect_true(nzchar(output$heterogeneity))
    expect_true(nzchar(output$foreststudies))
    # author.R above changed the app, so the precomputed results no longer apply.
    expect_false(estimatesreactive()$cache_hit)
    # Unapplied edits are flagged; displayed results keep the applied selection.
    session$setInputs(outliers_z_scores = c(0, z_range[2]))
    expect_true(filters_changed())
    expect_match(output$apply_state, "Update results to apply it")
    expect_equal(nrow(df_filtered()), 16)
    session$setInputs(outliers_z_scores = z_range)
    expect_false(filters_changed())
    session$setInputs(go = 2)
    expect_true(estimatesreactive()$cache_hit)
    expect_match(output$calculation_status, "Reused")
    expect_identical(estimatesfiltered()$fit_es, table$fit_es)
    expect_match(output$effectestimate, "95% CI")
  })
  # A separate visitor starts with a separate cache.
  shiny::testServer(env$server, {
    session$setInputs(outliers_z_scores = c(-10, 10), go = 1)
    expect_false(estimatesreactive()$cache_hit)
  })
})

test_that("uploaded data persist and invalidate session results", {
  skip_on_cran() # builds an app; CI runs it
  path <- tempfile(); on.exit(unlink(path, recursive = TRUE))
  d <- prepared()
  generate_shiny(d, "Upload fixture", save_to_folder = path, launch_app = FALSE)
  uploaded <- as.data.frame(d); attr(uploaded, "metaUI_validation") <- NULL
  uploaded$metaUI__effect_size[1] <- .93
  uploaded$metaUI__input_effect[1] <- .93
  upload_file <- tempfile(fileext = ".xlsx"); on.exit(unlink(upload_file), add = TRUE)
  writexl::write_xlsx(list(dataset = uploaded,
    filters = data.frame(id = "outliers_z_scores", selection = c(-10, 10))), upload_file)
  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(path)
  env <- new.env(parent = globalenv()); sys.source("global.R", env)
  shiny::testServer(env$server, {
    session$setInputs(outliers_z_scores = c(-10, 10), go = 1)
    original <- estimatesfiltered()$fit_es
    session$setInputs(go = 2); expect_true(estimatesreactive()$cache_hit)
    session$setInputs(uploadData = list(datapath = upload_file, name = "upload.xlsx"), executeUpload = 1)
    # Until the restored selection is analysed, the strip still describes the built results.
    expect_null(state_values$pending_upload_filters)
    expect_match(output$selection_status, "Built dataset")
    session$setInputs(go = 3)
    expect_match(output$selection_status, "Uploaded data")
    expect_false(estimatesreactive()$cache_hit)
    expect_equal(df_filtered()$metaUI__effect_size[1], .93)
    expect_false(identical(estimatesfiltered()$fit_es, original))
    session$setInputs(go = 4)
    expect_true(estimatesreactive()$cache_hit)
    expect_equal(df_filtered()$metaUI__effect_size[1], .93)
  })
})

test_that("uploads retain extreme/missing numeric inputs and restored picker selections", {
  skip_on_cran() # builds an app; CI runs it
  root <- tempfile(); on.exit(unlink(root, recursive = TRUE))
  x <- fixture(); x$year <- 2001:2016; x$group <- factor(rep(paste0("G", 1:8), each = 2))
  d <- prepare_data(x, "study", "yi", variance = "vi", es_id = "id",
    filters = c(Year = "year", Group = "group"))
  generate_shiny(d, "Upload extremes", save_to_folder = root, launch_app = FALSE)
  u <- as.data.frame(d); attr(u, "metaUI_validation") <- NULL
  u$metaUI__filter_Year[1] <- 1900; u$metaUI__filter_Year[2] <- NA_real_
  u$metaUI__es_z[1] <- 20
  u$metaUI__effect_size[1] <- mean(d$metaUI__effect_size) + 20 * sd(d$metaUI__effect_size)
  u$metaUI__input_effect[1] <- u$metaUI__effect_size[1]
  file <- tempfile(fileext = ".xlsx"); on.exit(unlink(file), add = TRUE)
  selections <- data.frame(id = c(rep("outliers_z_scores", 2), rep("metaUI__filter_Year", 2), rep("metaUI__filter_Group", 2)),
    selection = c(-100, 100, 1800, 2100, "G1", "G2"))
  writexl::write_xlsx(list(dataset = u, filters = selections), file)
  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(root)
  env <- new.env(parent = globalenv()); sys.source("global.R", env)
  ui_code <- paste(readLines("ui.R"), collapse = "\n")
  expect_match(ui_code, "metaUI__filter_Year_include_NA")
  # Integer filters get the data's whole-number range, steps and an integer grid.
  expect_match(ui_code, "spec = list(min = 2001, max = 2016, step = 1, ticks = 5)", fixed = TRUE)
  shiny::testServer(env$server, {
    session$setInputs(outliers_z_scores = c(-10, 10), metaUI__filter_Year = c(2001, 2016),
      metaUI__filter_Group = paste0("G", 1:8), metaUI__filter_Year_include_NA = TRUE)
    session$setInputs(uploadData = list(datapath = file, name = "extremes.xlsx"), executeUpload = 1)
    expect_false(is.null(state_values$pending_upload_filters))
    expect_match(output$selection_status, "Restoring saved filters")
    expect_error(data_list(), class = "shiny.silent.error")
    # Mock client applies the messages; real browser round trip verifies this too.
    session$setInputs(outliers_z_scores = c(-100, 100), metaUI__filter_Year = c(1800, 2100),
      metaUI__filter_Group = c("G1", "G2"), go = 2)
    expect_null(state_values$pending_upload_filters)
    expect_equal(nrow(df_filtered()), 4)
    expect_equal(df_filtered()$metaUI__es_z[1], 20)
    expect_true(is.na(df_filtered()$metaUI__filter_Year[2]))
    expect_equal(estimatesfiltered()$filtered_rows[1], 12)
    expect_match(output$selection_status, "Uploaded data")
    session$setInputs(metaUI__filter_Year_include_NA = FALSE, go = 3)
    expect_equal(nrow(df_filtered()), 3)
    saved <- data_list()$filters
    expect_identical(saved$selection[saved$id == "metaUI__filter_Year_include_NA"], "FALSE")
  })
})

test_that("restored filters disclose uploaded rows outside the saved selection", {
  skip_on_cran() # builds an app; CI runs it
  root <- tempfile(); on.exit(unlink(root, recursive = TRUE))
  x <- fixture(); x$year <- 2001:2016
  d <- prepare_data(x, "study", "yi", variance = "vi", es_id = "id", filters = c(Year = "year"))
  generate_shiny(d, "Saved-range disclosure", save_to_folder = root, launch_app = FALSE)
  u <- as.data.frame(d); attr(u, "metaUI_validation") <- NULL
  u$metaUI__filter_Year[1] <- 2020
  file <- tempfile(fileext = ".xlsx"); on.exit(unlink(file), add = TRUE)
  writexl::write_xlsx(list(dataset = u, filters = data.frame(
    id = c(rep("outliers_z_scores", 2), rep("metaUI__filter_Year", 2)), selection = c(-10, 10, 2002, 2016))), file)
  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(root)
  env <- new.env(parent = globalenv()); sys.source("global.R", env)
  shiny::testServer(env$server, {
    # A range the visitor narrowed keeps added rows outside it out, and says so.
    session$setInputs(outliers_z_scores = c(-10, 10), metaUI__filter_Year = c(2002, 2016), metaUI__filter_Year_include_NA = TRUE, go = 1)
    session$setInputs(uploadData = list(datapath = file, name = "new-year.xlsx"), executeUpload = 1, go = 2)
    expect_equal(nrow(df_filtered()), 15)
    expect_match(output$selection_status, "Excluded 1")
    expect_match(output$selection_status, "Year: 1")
    expect_false(grepl("metaUI__", output$selection_status))
    session$setInputs(metaUI__filter_Year = c(2000, 2030))
    expect_true(filters_changed())
    saved <- data_list()$filters
    expect_equal(as.numeric(saved$selection[saved$id == "metaUI__filter_Year"]), c(2002, 2016))
  })
  # A range at its full extent means "everything": it widens to take in the added year.
  full <- metaUI:::metaUI_full_selection(d, list(list(col = "metaUI__filter_Year", id = "metaUI__filter_Year", type = "numeric")))
  writexl::write_xlsx(list(dataset = u, filters = data.frame(
    id = c(rep("outliers_z_scores", 2), rep("metaUI__filter_Year", 2)), selection = c(-10, 10, full$metaUI__filter_Year))), file)
  shiny::testServer(env$server, {
    session$setInputs(outliers_z_scores = c(-10, 10), metaUI__filter_Year = full$metaUI__filter_Year, metaUI__filter_Year_include_NA = TRUE, go = 1)
    session$setInputs(uploadData = list(datapath = file, name = "new-year.xlsx"), executeUpload = 1)
    expect_equal(as.numeric(state_values$pending_upload_filters$metaUI__filter_Year$selection), c(full$metaUI__filter_Year[1], 2020))
  })
})

test_that("declarative builder is deterministic and refuses ambiguous config", {
  skip_on_cran() # builds an app; CI runs it
  root <- tempfile(); dir.create(root); on.exit(unlink(root, recursive=TRUE))
  file.copy(system.file("examples", "tiny.csv", package="metaUI"), root)
  config <- jsonlite::read_json(system.file("examples", "tiny.json", package="metaUI"))
  config$output <- "app"
  path <- file.path(root,"config.json"); jsonlite::write_json(config,path,auto_unbox=TRUE)
  build_app(path)
  expect_true(file.exists(file.path(root,"app","validation.json")))
  expect_true(file.exists(build_app(path))) # unedited: rebuilt in place
  cat("# hand edit\n", file = file.path(root, "app", "ui.R"), append = TRUE)
  expect_error(build_app(path), "build_app\\(\\.\\.\\., overwrite = TRUE\\)")
  expect_true(file.exists(build_app(path, overwrite = TRUE)))
  config$unknown <- TRUE
  expect_error(build_app(config), "Unknown configuration")
  config$unknown <- NULL; config$schema_version <- 99
  expect_error(build_app(config), "schema_version")
})

test_that("categorical CSV filters are explicitly mapped and deterministic", {
  skip_on_cran() # builds an app; CI runs it
  root <- tempfile(); dir.create(root); on.exit(unlink(root,recursive=TRUE))
  x <- fixture(); x$region <- rep(c("West","East"),8); x$year <- 2001:2016
  write.csv(x,file.path(root,"data.csv"),row.names=FALSE)
  config <- list(schema_version=1,data="data.csv",output="app",dataset_name="Categorical fixture",
                 mapping=list(study_label="study",es_field="yi",variance="vi",es_type="SMD",es_id="id",
                              filters=list(Region="region",Year="year"),categorical_filters=list("region")),about=list(date="2026-10-05"))
  path <- file.path(root,"config.json");jsonlite::write_json(config,path,auto_unbox=TRUE)
  build_app(path)
  d <- readRDS(file.path(root,"app","dataset.rds"))
  expect_identical(levels(d$metaUI__filter_Region),c("East","West"))
  expect_true(any(grepl("Explicit categorical",attr(d,"metaUI_validation")$derivations)))
  wd <- getwd(); on.exit(setwd(wd),add=TRUE);setwd(file.path(root,"app"))
  env<-new.env(parent=globalenv());sys.source("global.R",env)
  shiny::testServer(env$server, {
    session$setInputs(metaUI__filter_Region=c("East","West"),metaUI__filter_Year=c(2001,2016),outliers_z_scores=c(-10,10),go=1)
    session$flushReact()
    expect_equal(estimatesfiltered()$input_rows[1],16)
    expect_true(nzchar(output$summary_metaUI__filter_Region_table))
    expect_true(nzchar(output$summary_metaUI__filter_Year_table))
    expect_true(is.list(output$summary_metaUI__filter_Year_plot))
  })
})

test_that("stale reports and explicitly overwritten model files are handled", {
  skip_on_cran() # builds an app; CI runs it
  d<-prepared();expect_error(generate_shiny(d[1:4,],"subset",launch_app=FALSE),"stale")
  path<-tempfile();on.exit(unlink(path,recursive=TRUE))
  generate_shiny(d,"fixture",save_to_folder=path,launch_app=FALSE)
  modelpath<-tempfile(fileext=".R");on.exit(unlink(modelpath),add=TRUE)
  code<-metaUI:::metaUI_models_code(metaui_default_models()[1:2,])
  writeLines(c("# explicit replacement",code),modelpath)
  generate_shiny(d,"fixture",models=modelpath,save_to_folder=path,launch_app=FALSE,overwrite=TRUE)
  expect_identical(readLines(file.path(path,"models.R"))[1],"# explicit replacement")
})

test_that("literal quotes and braces in metadata generate parseable editable files", {
  skip_on_cran() # builds an app; CI runs it
  path<-tempfile();on.exit(unlink(path,recursive=TRUE))
  generate_shiny(prepared(), 'Study "A" {literal}', citation='Example "quoted" citation',
                 eff_size_type_label='A \'label\'',save_to_folder=path,launch_app=FALSE)
  for (file in c("global.R","ui.R","server.R","labels_and_options.R"))
    expect_silent(parse(file.path(path,file)))
})


test_that("downloaded empty category selections re-upload without losing their marker", {
  skip_on_cran() # builds an app; CI runs it
  root <- tempfile(); on.exit(unlink(root, recursive = TRUE))
  x <- fixture(); x$group <- factor(rep(c("A", "B"), each = 8))
  d <- prepare_data(x, "study", "yi", variance = "vi", es_id = "id", filters = c(Group = "group"))
  generate_shiny(d, "Empty filter round trip", save_to_folder = root, launch_app = FALSE)
  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(root)
  env <- new.env(parent = globalenv()); sys.source("global.R", env)
  shiny::testServer(env$server, {
    session$setInputs(outliers_z_scores = c(-10, 10), metaUI__filter_Group = character(), go = 1)
    file <- tempfile(fileext = ".xlsx"); on.exit(unlink(file), add = TRUE)
    writexl::write_xlsx(data_list(), file)
    session$setInputs(uploadData = list(datapath = file, name = "empty.xlsx"), executeUpload = 1)
    expect_false(is.null(state_values$uploaded_data))
    session$setInputs(metaUI__filter_Group = character(), go = 2)
    expect_equal(nrow(df_filtered()), 0)
    expect_match(output$selection_status, "Selected 0 of 16")
    expect_match(output$selection_status, "Excluded 16")
  })
})


test_that("authors can declare one primary model that is never substituted", {
  skip_on_cran() # builds an app; CI runs it
  d <- prepared()
  path <- tempfile(); on.exit(unlink(path, recursive = TRUE))
  expect_error(generate_shiny(d, "x", primary_model = "Not a model", save_to_folder = path, launch_app = FALSE),
    "primary_model must name exactly one model")
  expect_false(dir.exists(path))
  for (primary in c("Robust Variance Estimation", "P-uniform star")) {
    root <- tempfile(); on.exit(unlink(root, recursive = TRUE), add = TRUE)
    generate_shiny(d, "Primary fixture", primary_model = primary, save_to_folder = root, launch_app = FALSE)
    expect_identical(jsonlite::read_json(file.path(root, "validation.json"))$primary_model, primary)
    wd <- getwd(); setwd(root)
    env <- new.env(parent = globalenv()); sys.source("global.R", env)
    setwd(wd)
    expect_identical(env$primary_model, primary)
    shiny::testServer(env$server, {
      session$setInputs(outliers_z_scores = c(-10, 10), go = 1)
      card <- as.character(output$primary_estimate$html)
      table <- output$effectestimate
      # The headline names the model only when it has no estimate; otherwise the first table row does.
      # The declared model is listed first in the visitor table.
      expect_match(table, paste0('<tbody><tr class="metaui-primary-row"><td>', primary), fixed = TRUE)
      if (primary == "P-uniform star") {
        expect_match(card, "Not estimated for this selection: ")
        expect_match(card, "Primary analysis, chosen by the authors")
        expect_match(card, primary, fixed = TRUE)
        expect_match(card, "does not substitute another model")
        expect_false(grepl("CI \\[", card))
      } else {
        rve <- estimatesfiltered()[estimatesfiltered()$Model == primary, ]
        expect_match(card, metaUI:::metaUI_minus(formatC(rve$es, format = "f", digits = 2)), fixed = TRUE)
      }
      provenance <- data_list()$provenance
      expect_identical(provenance$value[provenance$field == "primary_model"], primary)
    })
  }
  root <- tempfile(); on.exit(unlink(root, recursive = TRUE), add = TRUE)
  generate_shiny(d, "No primary", save_to_folder = root, launch_app = FALSE)
  expect_null(jsonlite::read_json(file.path(root, "validation.json"))$primary_model)
  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(root)
  env <- new.env(parent = globalenv()); sys.source("global.R", env)
  shiny::testServer(env$server, {
    session$setInputs(outliers_z_scores = c(-10, 10), go = 1)
    expect_match(as.character(output$primary_estimate$html), "have not marked a primary model")
    expect_false(grepl("metaui-primary-row", output$effectestimate))
  })
})

test_that("the JSON config passes and validates a declared primary model", {
  skip_on_cran() # builds an app; CI runs it
  root <- tempfile(); dir.create(root); on.exit(unlink(root, recursive = TRUE))
  file.copy(system.file("examples", "tiny.csv", package = "metaUI"), root)
  config <- jsonlite::read_json(system.file("examples", "tiny.json", package = "metaUI"))
  config$output <- "app"; config$primary_model <- "Random-Effects Multilevel Model"
  path <- file.path(root, "config.json"); jsonlite::write_json(config, path, auto_unbox = TRUE)
  build_app(path)
  expect_identical(jsonlite::read_json(file.path(root, "app", "validation.json"))$primary_model, config$primary_model)
  config$output <- "other"; config$primary_model <- "Unknown"
  jsonlite::write_json(config, path, auto_unbox = TRUE)
  expect_error(build_app(path), "primary_model must name exactly one model")
  expect_false(dir.exists(file.path(root, "other")))
})

test_that("status and summaries show filter labels with spaces, not input IDs", {
  skip_on_cran() # builds an app; CI runs it
  root <- tempfile(); on.exit(unlink(root, recursive = TRUE))
  x <- fixture(); x$quality <- seq(0, 1, length.out = 16)
  d <- prepare_data(x, "study", "yi", variance = "vi", es_id = "id", filters = c("Risk of bias" = "quality"))
  generate_shiny(d, "Spaced labels", save_to_folder = root, launch_app = FALSE)
  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(root)
  env <- new.env(parent = globalenv()); sys.source("global.R", env)
  shiny::testServer(env$server, {
    session$setInputs(outliers_z_scores = c(-10, 10), `metaUI__filter_Risk_of_bias` = c(0, .9),
      `metaUI__filter_Risk_of_bias_include_NA` = TRUE, go = 1)
    # Only filters that excluded effects are listed, by their labels.
    expect_match(output$selection_status, "Risk of bias: 2", fixed = TRUE)
    expect_false(grepl("Risk_of_bias", output$summary_metaUI__filter_Risk_of_bias_table, fixed = TRUE))
  })
})

test_that("filters with quoted levels and URL columns generate a working app", {
  skip_on_cran() # builds an app; CI runs it
  path <- tempfile("metaui-app-")
  on.exit(unlink(path, recursive = TRUE))
  x <- fixture(); x$group <- factor(rep(c("a", '"quoted" b'), 8))
  x$url <- rep(c("10.1234/abc", "https://example.org/?a=1&b=2"), 8)
  x$age <- seq(20.25, by = 1.5, length.out = 16)
  x$p <- seq(.01, .5, length.out = 16)
  generate_shiny(prepared(x, filters = c(Group = "group", Age = "age"), url = "url", pvalue = "p"), "Tiny synthetic fixture",
    save_to_folder = path, launch_app = FALSE, date = "2026-10-05")
  server_code <- readLines(file.path(path, "server.R"))
  # dom = "t" hides the pager, so paging would silently drop levels beyond the 10th
  expect_true(any(grepl("metaUI_moderator_html(", server_code, fixed = TRUE)))
  # URL and Study cells are built (and escaped) with htmltools and must not be re-escaped
  expect_true(any(grepl('escape = setdiff(names(out), c("URL", "Study", "Source", "metaUI__details"))', server_code, fixed = TRUE)))
  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(path)
  env <- new.env(parent = globalenv())
  sys.source("global.R", env) # fails to parse if a level is written unescaped
  expect_match(as.character(env$ui), "&quot;quoted&quot; b", fixed = TRUE)
  shiny::testServer(env$server, {
    session$setInputs(outliers_z_scores = c(-10, 10), metaUI__filter_Group = c("a", '"quoted" b'),
      metaUI__filter_Age = c(0, 100), metaUI__filter_Age_include_NA = TRUE, go = 1)
    expect_equal(nrow(df_filtered()), 16)
    # Numeric moderators are rounded to 2 decimals, effect sizes to 3
    expect_match(output$sample_table, "toFixed(2)", fixed = TRUE)
    # The p column is labelled plainly: authors may have computed it rather than taken it from the report.
    expect_match(output$sample_table, "<th>p<\\/th>", fixed = TRUE)
    expect_no_match(output$sample_table, "Reported p", fixed = TRUE)
  })
})

test_that("an unedited app folder is rebuilt in place; edited generated files are protected", {
  skip_on_cran() # builds an app; CI runs it
  skip_without_app_packages()
  root <- tempfile(); on.exit(unlink(root, recursive = TRUE))
  d <- prepared()
  suppressMessages(generate_shiny(d, "First", save_to_folder = root, launch_app = FALSE))
  expect_true(file.exists(file.path(root, ".metaui-generated.json")))
  writeLines("notes", file.path(root, "notes.txt"))
  suppressMessages(generate_shiny(d, "Second", save_to_folder = root, launch_app = FALSE))
  expect_match(paste(readLines(file.path(root, "labels_and_options.R")), collapse = "\n"), "Second")
  expect_identical(readLines(file.path(root, "notes.txt")), "notes")
  # An edited models.R passed back as the models file is input, not an edit to protect.
  cat("\n# author edit\n", file = file.path(root, "models.R"), append = TRUE)
  suppressMessages(generate_shiny(d, "Third", models = file.path(root, "models.R"), save_to_folder = root, launch_app = FALSE))
  cat("\n# author edit\n", file = file.path(root, "ui.R"), append = TRUE)
  expect_error(suppressMessages(generate_shiny(d, "Fourth", save_to_folder = root, launch_app = FALSE)),
    "changed since metaUI built the app there: ui.R")
  suppressMessages(generate_shiny(d, "Fourth", save_to_folder = root, launch_app = FALSE, overwrite = TRUE))
  # Folders without a record of a build are still refused.
  other <- tempfile(); dir.create(other); on.exit(unlink(other, recursive = TRUE), add = TRUE)
  writeLines("x", file.path(other, "ui.R"))
  expect_error(generate_shiny(d, "Other", save_to_folder = other, launch_app = FALSE), "holds no app built")
})

test_that("a filter labelled p keeps its column next to the p-values", {
  skip_on_cran() # builds an app; CI runs it
  skip_without_app_packages()
  path <- tempfile("metaui-app-"); on.exit(unlink(path, recursive = TRUE))
  x <- fixture(); x$grp <- rep(c("a", "b"), 8); x$pv <- seq(.01, .5, length.out = 16)
  suppressMessages(generate_shiny(prepared(x, filters = c(p = "grp"), pvalue = "pv"), "P filter", save_to_folder = path, launch_app = FALSE))
  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(path)
  env <- new.env(parent = globalenv()); suppressMessages(sys.source("global.R", env))
  defaults <- metaUI:::static_default_inputs(env); attr(defaults, "z_slider") <- NULL
  shiny::testServer(env$server, {
    do.call(session$setInputs, defaults)
    session$setInputs(go = 1)
    expect_match(output$sample_table, "<th>p<\\/th>", fixed = TRUE)
    expect_match(output$sample_table, "<th>p-value<\\/th>", fixed = TRUE)
  })
})
