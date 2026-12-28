# The faster start of exported apps (R/static_startup.R). None of these tests needs shinylive or the network.

entry <- function(name, content, type = "text") list(name = name, content = content, type = type)
app_entries <- function(app) lapply(setdiff(list.files(app, recursive = TRUE), c("opening_results.rds", "deploy_packages.R")), function(name) {
  path <- file.path(app, name)
  if (grepl("[.](R|css|js|csv|json|svg|txt)$|LICENSE|COPYRIGHTS", name)) entry(name, paste(readLines(path, warn = FALSE), collapse = "\n"))
  else entry(name, jsonlite::base64_enc(readBin(path, "raw", file.size(path))), "binary")
})
# As shinylive writes the files in the browser.
write_entries <- function(files, dir) for (f in files) {
  path <- file.path(dir, f$name)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  if (identical(f$type, "binary")) writeBin(jsonlite::base64_dec(f$content), path) else writeLines(f$content, path, useBytes = TRUE)
}
read_image <- function(path) {
  index <- jsonlite::read_json(paste0(path, ".js.metadata"), simplifyVector = TRUE)
  raw <- memDecompress(readBin(paste0(path, ".data.gz"), "raw", 1e8), "gzip")
  stats::setNames(lapply(seq_len(nrow(index$files)), function(i) rawToChar(raw[seq_len(index$files$end[i] - index$files$start[i]) + index$files$start[i]])),
    index$files$filename)
}

test_that("files that a running app reads, and licence files, stay in the library", {
  kept <- c("pkg/DESCRIPTION", "pkg/LICENSE", "pkg/COPYRIGHTS", "pkg/NAMESPACE", "pkg/R/pkg.rdb", "pkg/libs/pkg.so", "pkg/Meta/package.rds",
    "pkg/www/html/page.html", "pkg/htmlwidgets/lib/a.min.js", "pkg/data/Rdata.rdb", "/pkg/extdata/x.csv", "pkg/www/help/icon.png")
  dropped <- c("pkg/help/AnIndex", "/pkg/doc/guide.html", "pkg/html/00Index.html", "pkg/tests/a.R", "pkg/NEWS.md", "pkg/README.md", "pkg/www/app.min.js.map",
    "pkg/Meta/vignette.rds")
  expect_identical(static_unused_files(kept), rep(FALSE, length(kept)))
  expect_identical(static_unused_files(dropped), rep(TRUE, length(dropped)))
})

test_that("package archives become one library image and return for a later export", {
  webr <- tempfile("webr-"); source <- tempfile("source-"); on.exit(unlink(c(webr, source), recursive = TRUE))
  write_package <- function(name) {
    dir.create(file.path(source, name, "help"), recursive = TRUE)
    writeLines(paste("Package:", name), file.path(source, name, "DESCRIPTION")); writeLines("x", file.path(source, name, "help", "AnIndex"))
    dir.create(file.path(webr, "packages", name), recursive = TRUE)
    archive <- file.path(webr, "packages", name, paste0(name, "_1.tgz"))
    withr_dir <- setwd(source); on.exit(setwd(withr_dir)); utils::tar(archive, name, "gzip", tar = "internal")
    list(name = name, type = "package", cached = TRUE, assets = list(1), path = paste0("packages/", name, "/", name, "_1.tgz"))
  }
  listed <- list(one = write_package("one"), two = write_package("two"))
  saveRDS(listed, file.path(webr, "packages", "metadata.rds"))
  expect_true(static_bundle_library(webr))
  expect_identical(read_image(file.path(webr, "packages", "metaui-library")), list(`/one/DESCRIPTION` = "Package: one\n", `/two/DESCRIPTION` = "Package: two\n"))
  image <- readRDS(file.path(webr, "packages", "metadata.rds"))
  expect_length(image, 1L)
  expect_identical(c(image[[1]]$type, image[[1]]$path), c("library", "packages/metaui-library.data.gz"))
  # The inventory still finds every archive, and shinylive its own list.
  expect_length(list.files(file.path(webr, "packages"), "[.]tgz$", recursive = TRUE), 2L)
  static_restore_packages(webr)
  expect_identical(readRDS(file.path(webr, "packages", "metadata.rds")), listed)
  # A bundle in an unknown format is left as shinylive made it.
  saveRDS(c(listed, list(other = list(name = "other", type = "library", path = "other.data"))), file.path(webr, "packages", "metadata.rds"))
  expect_false(static_bundle_library(webr))
  # webR's own library loses only unused files.
  static_write_image(list(`/shiny/DESCRIPTION` = charToRaw("Package: shiny"), `/shiny/help/x` = raw(3), `/shiny/www/a.js` = charToRaw("js")), file.path(webr, "library"))
  expect_true(static_slim_base_library(webr))
  expect_identical(read_image(file.path(webr, "library")), list(`/shiny/DESCRIPTION` = "Package: shiny", `/shiny/www/a.js` = "js"))
  expect_false(static_slim_base_library(webr))
})

test_that("renv finds nothing to scan in an exported app", {
  files <- static_skip_scan(static_skip_scan(list(entry("global.R", "library(shiny)"))))
  expect_identical(vapply(files, `[[`, "", "name"), c("global.R", ".renvignore", "renv.lock"))
  skip_if_not_installed("renv")
  app <- tempfile("scan-"); dir.create(app); on.exit(unlink(app, recursive = TRUE))
  write_entries(files, app)
  old_collate <- Sys.getlocale("LC_COLLATE"); on.exit(suppressWarnings(Sys.setlocale("LC_COLLATE", old_collate)), add = TRUE)
  expect_length(renv::dependencies(app, progress = FALSE, quiet = TRUE)$Package, 0L)
})

test_that("exported apps run the compiled code and the saved page until their files change", {
  skip_on_cran()
  skip_without_app_packages()
  app <- build_fixture_app(prepared(), "Compiled start")
  browser <- tempfile("browser-"); assets <- tempfile("assets-"); on.exit(unlink(c(browser, assets), recursive = TRUE), add = TRUE)
  files <- static_compile_code(static_skip_scan(app_entries(app)))
  expect_false(any(c("global.R", "models.R") %in% names(readRDS_entry <- {
    path <- tempfile(); writeBin(jsonlite::base64_dec(Filter(function(f) f$name == "compiled_code.rds", files)[[1]]$content), path); readRDS(path) })))
  write_entries(files, browser)
  is_compiled <- function(f) any(grepl("<bytecode", utils::capture.output(print(f)), fixed = TRUE))
  # As during the export, which must see the original files.
  old <- options(metaUI.small_stack = FALSE); on.exit(options(old), add = TRUE)
  env <- local_app(browser)
  expect_true(is_compiled(env$metaUI_fit_models) && is_compiled(env$server))
  expect_s3_class(env$ui, "shiny.tag.list")
  expect_false(exists("metaUI_compiled", env, inherits = FALSE))
  static_save_page(browser, assets)
  expect_true(all(file.exists(file.path(assets, c("metaui.js", "metaui.css", "fonts/source-sans-3.woff2")))))
  page <- readRDS(file.path(browser, "page.rds"))
  expect_match(page$html, 'src="../metaui-page/metaui.js?v=', fixed = TRUE)
  # Every script and style that the page refers to was copied.
  urls <- regmatches(page$html, gregexpr('(?<="[.][.]/metaui-page/)[^"?]+', page$html, perl = TRUE))[[1]]
  expect_gt(length(urls), 10L)
  expect_true(all(file.exists(file.path(assets, urls))))
  loaded <- local_app(browser)$ui
  expect_type(loaded, "closure")
  expect_identical(loaded(list())$content, page$html)
  # An edited file counts at once: its source replaces the compiled copy, and the page is built again.
  cat("\nmetaUI_edited <- TRUE\n", file = file.path(browser, "labels_and_options.R"), append = TRUE)
  env <- local_app(browser)
  expect_true(env$metaUI_edited)
  expect_s3_class(env$ui, "shiny.tag.list")
  # In the browser, shiny's second reading of server.R and ui.R gets the objects that global.R made.
  options(metaUI.small_stack = TRUE)
  env <- local_app(browser)
  expect_identical(readLines(file.path(browser, "server.R")), "server")
  expect_identical(eval(parse(file.path(browser, "server.R")), new.env(parent = env)), env$server)
})

test_that("without Node.js the export still works and says what is missing", {
  files <- list(entry("global.R", ""))
  expect_message(result <- static_prepare_start(files, tempdir(), tempfile(), node = ""), "Node.js 18 or later was not found")
  expect_identical(result, files)
  old <- options(metaUI.node = file.path(tempdir(), "no-such-node")); on.exit(options(old))
  expect_identical(static_node(), "")
})

test_that("the start page waits for shinylive's reload and downloads what exists", {
  site <- tempfile("site-"); on.exit(unlink(site, recursive = TRUE))
  dir.create(file.path(site, "shinylive", "webr"), recursive = TRUE)
  writeLines("", file.path(site, "shinylive", "webr", "library.data.gz"))
  template <- c("<html>", "<head>", '<script type="module">', 'import { runExportedApp } from "./shinylive/shinylive.js";', "runExportedApp({", 'id: "root",', "});", "</script>", "</head>", "</html>")
  writeLines(template, file.path(site, "index.html"))
  expect_true(static_start_downloads(site, "metaui-page/metaui.js?v=1"))
  html <- paste(readLines(file.path(site, "index.html")), collapse = "\n")
  expect_match(html, '["./shinylive/webr/library.data.gz","./metaui-page/metaui.js?v=1"]', fixed = TRUE)
  expect_match(html, 'metauiStart(function () { runExportedApp({\nid: "root",\n}); });', fixed = TRUE)
  writeLines("<html></html>", file.path(site, "index.html"))
  expect_false(static_start_downloads(site))
  # shinylive's listing of installed packages goes; other code stays.
  script <- file.path(site, "shinylive", "shinylive.js")
  line <- "lapply(rownames(installed.packages()), function(p) { .webr_pkg_cache[[p]] <<- TRUE })"
  writeLines(c("before", line, "after"), script)
  expect_true(static_skip_listing(dirname(script)))
  expect_identical(readLines(script)[c(1, 3)], c("before", "after"))
  expect_false(any(grepl("installed.packages()", readLines(script), fixed = TRUE)))
  expect_false(static_skip_listing(dirname(script)))
})
