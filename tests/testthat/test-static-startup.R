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
test_that("exported apps run the compiled code and the saved page until their files change", {
  skip_on_cran()
  skip_without_app_packages()
  app <- build_fixture_app(prepared(), "Compiled start")
  browser <- tempfile("browser-"); assets <- tempfile("assets-"); on.exit(unlink(c(browser, assets), recursive = TRUE), add = TRUE)
  files <- static_compile_code(app_entries(app))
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
  # Also in a visitor's browser, where nothing has built the page before.
  fresh <- tempfile("fresh-"); on.exit(unlink(fresh, recursive = TRUE), add = TRUE)
  write_entries(files, fresh)
  file.copy(file.path(browser, "page.rds"), fresh)
  expect_false(file.exists(file.path(fresh, "www", "metaui-theme.css")))
  expect_type(local_app(fresh)$ui, "closure")
  # The key covers every file that the page can refer to.
  key <- metaUI_page_key(browser)
  writeLines("body { color: red }", file.path(browser, "www", "app-design.css"))
  expect_false(identical(metaUI_page_key(browser), key))
  unlink(file.path(browser, "www", "app-design.css"))
  expect_identical(metaUI_page_key(browser), key)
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
  writeLines("", file.path(site, "shinylive", "webr", "metaui-library.gz"))
  template <- c("<html>", "<head>", '<script type="module">', 'import { runExportedApp } from "./shinylive/shinylive.js";', "runExportedApp({", 'id: "root",', "});", "</script>", "</head>", "</html>")
  writeLines(template, file.path(site, "index.html"))
  expect_true(static_start_downloads(site, "metaui-page/metaui.js?v=1"))
  html <- paste(readLines(file.path(site, "index.html")), collapse = "\n")
  expect_match(html, '["./metaui-page/metaui.js?v=1"]', fixed = TRUE)
  expect_match(html, '["./shinylive/webr/metaui-library.gz"]', fixed = TRUE)
  expect_match(html, 'metauiStart(function () { runExportedApp({\nid: "root",\n}); });', fixed = TRUE)
  writeLines("<html></html>", file.path(site, "index.html"))
  expect_false(static_start_downloads(site))
})
