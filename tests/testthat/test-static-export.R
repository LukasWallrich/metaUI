# Static (shinylive) export. The full export downloads ~100 MB, so it runs only with METAUI_TEST_SHINYLIVE=1.

fake_app <- function(root) {
  app <- file.path(root, "app")
  dir.create(file.path(app, "www"), recursive = TRUE)
  for (f in c("global.R", "ui.R", "server.R", "www/metaui.js")) writeLines("", file.path(app, f))
  app
}

test_that("export_static() writes a static site with the bridge and notices", {
  skip_on_cran()
  skip_if(Sys.getenv("METAUI_TEST_SHINYLIVE") != "1", "Set METAUI_TEST_SHINYLIVE=1 to run the shinylive export")
  skip_if_not_installed("shinylive")
  app <- tempfile(); site <- tempfile(); one_step <- tempfile(); editable <- tempfile()
  on.exit(unlink(c(app, site, one_step, editable), recursive = TRUE), add = TRUE)
  generate_shiny(prepared(), "Static export fixture", save_to_folder = app, launch_app = FALSE)
  before <- tools::md5sum(file.path(app, c("www/metaui.js", "ui.R")))
  out <- export_static(app, site, subdir = "fixture")
  expect_true(all(file.exists(file.path(out, c("index.html", "app.json", "STATIC-NOTICE.md", "bundled-packages.csv")))))
  expect_true(file.exists(file.path(site, "shinylive-sw.js")))
  expect_identical(tools::md5sum(file.path(app, c("www/metaui.js", "ui.R"))), before)
  files <- jsonlite::read_json(file.path(out, "app.json"))
  js <- Filter(function(f) f$name == "www/metaui.js", files)[[1]]$content
  expect_match(js, "Static hosting (shinylive)", fixed = TRUE)
  bundled <- utils::read.csv(file.path(out, "bundled-packages.csv"))
  expect_true(all(c("metafor", "shiny", "bslib") %in% bundled$package))
  ui <- Filter(function(f) f$name == "ui.R", files)[[1]]$content
  expect_silent(parse(text = ui))
  expect_true(file.exists(file.path(out, "metaui-preview/index.html")))
  expect_error(export_static(app, site, subdir = "fixture"), "Destination exists")
  result <- generate_shiny(prepared(), "One-step static fixture", save_to_folder = editable, static_folder = one_step)
  expect_identical(result, normalizePath(one_step))
  expect_true(all(file.exists(file.path(result, c("app.json", "index.html", "metaui-preview/provenance.json")))))
})

test_that("export_static() never writes into the app, outside the destination, or over other files", {
  skip_if_not_installed("shinylive")
  root <- tempfile(); on.exit(unlink(root, recursive = TRUE))
  app <- fake_app(root); site <- file.path(root, "site")
  expect_error(export_static(tempdir(), tempfile()), "created by generate_shiny")
  for (dest in list(app, file.path(app, "site"), root))
    expect_error(export_static(app, dest, overwrite = TRUE), "separate from app_dir")
  dir.create(site); writeLines("keep", file.path(site, "keep.txt"))
  for (subdir in c("../outside", ".", "/absolute"))
    expect_error(export_static(app, site, subdir = subdir, overwrite = TRUE), "strictly inside dest_dir")
  local_mocked_bindings(export = function(...) stop("simulated download failure"), .package = "shinylive")
  expect_error(export_static(app, site, overwrite = TRUE, precompute = FALSE), "empty or previous-export folder")
  # A failed export restores the previous site.
  writeLines("", file.path(site, "shinylive-sw.js"))
  expect_error(export_static(app, site, overwrite = TRUE, precompute = FALSE), "simulated download failure")
  expect_identical(readLines(file.path(site, "keep.txt")), "keep")
  expect_true(file.exists(file.path(app, "global.R")))
})

test_that("generate_shiny() and build_app() check a static destination before writing anything", {
  root <- tempfile(); dir.create(root); on.exit(unlink(root, recursive = TRUE))
  app <- file.path(root, "app")
  local_mocked_bindings(requireNamespace = function(...) FALSE, .package = "base")
  expect_error(generate_shiny(NULL, "Static", save_to_folder = app, static_folder = file.path(root, "site")), "requires the shinylive package")
  local_mocked_bindings(requireNamespace = function(...) TRUE, .package = "base")
  for (site in c(app, file.path(app, "site"), root))
    expect_error(generate_shiny(NULL, "Static", save_to_folder = app, static_folder = site), "separate from save_to_folder")
  expect_error(generate_shiny(NULL, "Static", static_folder = ""), "nonempty scalar string")
  local_mocked_bindings(fetch_study_metadata = function(...) stop("lookup ran"), .package = "metaUI")
  cfg <- list(schema_version = 2, data = "does-not-exist.csv", output = app, dataset_name = "Early validation",
    static_folder = file.path(app, "site"), study_info = list(cache = file.path(root, "cache.csv")))
  expect_error(build_app(cfg), "separate from save_to_folder")
  expect_length(list.files(root), 0)
})

test_that("copyleft packages get exact-version source links", {
  bundled <- data.frame(package = c("gpl", "lgpl", "mit", "httpuv"), version = c(rep("1.2.3", 3), "1.6.6.9000"),
    license = c("GPL (>= 2)", "LGPL-2.1", "MIT", "GPL (>= 2)"))
  plan <- metaUI:::static_source_plan(bundled, "9.8.7", "6.5.4")
  expect_equal(vapply(plan, `[[`, "", "package"), c("gpl", "lgpl", "httpuv", "R", "webR"))
  expect_equal(plan[[1]]$urls, c("https://cloud.r-project.org/src/contrib/gpl_1.2.3.tar.gz",
    "https://cloud.r-project.org/src/contrib/Archive/gpl/gpl_1.2.3.tar.gz"))
  expect_equal(plan[[4]]$urls, "https://cloud.r-project.org/src/base/R-9/R-9.8.7.tar.gz")
})

test_that("the static runtime starts, recovers and downloads without a browser", {
  node <- Sys.which("node")
  skip_if(!nzchar(node), "Node.js is needed for browser-free JavaScript checks")
  for (script in c("static-startup.cjs", "static-download.cjs")) {
    result <- system2(node, c(shQuote(test_path("fixtures", script)), shQuote(system.file("template_code", package = "metaUI"))), stdout = TRUE, stderr = TRUE)
    expect_null(attr(result, "status"), info = paste(script, paste(result, collapse = "\n")))
  }
})
