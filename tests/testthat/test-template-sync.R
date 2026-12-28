# inst/template_code copies run in generated apps; R/ copies run in the package. They must not drift.
shared <- c("analysis.R", "helpers.R", "bayesian.R", "computations.R", "selection_links.R", "code_export.R", "dmetar_contributions.R")

test_that("generated-app modules match the package's own definitions", {
  # Runs from the installed package too, as under R CMD check.
  for (file in shared) {
    env <- new.env(parent = asNamespace("metaUI"))
    sys.source(system.file("template_code", file, package = "metaUI"), envir = env)
    differs <- Filter(function(name) {
      template <- get(name, envir = env)
      package <- get0(name, envir = asNamespace("metaUI"), inherits = FALSE)
      if (is.function(template)) !is.function(package) || !identical(deparse(body(template)), deparse(body(package))) ||
        !identical(deparse(formals(template)), deparse(formals(package))) else !identical(template, package)
    }, ls(env, all.names = TRUE))
    expect_identical(differs, character(), info = file)
  }
})

test_that("in the source tree, every shared template file is a byte-identical copy of its R/ file", {
  root <- test_path("..", "..")
  skip_if_not(dir.exists(file.path(root, "R")), "Source tree only")
  expect_setequal(list.files(file.path(root, "inst", "template_code"), "\\.R$"), c(shared, "server.R"))
  for (file in shared) {
    source <- file.path(root, "R", file); target <- file.path(root, "inst", "template_code", file)
    expect_identical(readBin(source, "raw", file.info(source)$size), readBin(target, "raw", file.info(target)$size), info = file)
  }
})

test_that("the standalone server is a single Shiny function copied into every app", {
  expect_setequal(metaUI:::metaUI_app_modules, c(shared, "server.R"))
  server <- parse(system.file("template_code", "server.R", package = "metaUI", mustWork = TRUE))
  expect_length(server, 1L)
  expect_identical(names(formals(eval(server))), c("input", "output", "session"))
})

test_that("the JSON schema lists the data mappings that build_app accepts", {
  path <- system.file("examples", "config.schema.json", package = "metaUI", mustWork = TRUE)
  schema <- jsonlite::read_json(path)
  expect_setequal(names(schema$properties$mapping$properties), setdiff(names(formals(prepare_data)), "data"))
})

test_that("shared results are listed after the ones they read for browsers with a small stack", {
  code <- parse(system.file("template_code", "server.R", package = "metaUI", mustWork = TRUE), keep.source = FALSE)[[1]][[3]]
  reactives <- list(); outputs <- list(); ready_first <- NULL
  visit <- function(x) {
    if (!is.call(x)) return()
    if (identical(x[[1]], as.name("<-")) && is.name(x[[2]]) && is.call(x[[3]])) {
      name <- as.character(x[[2]])
      if (name == "ready_first") ready_first <<- eval(x[[3]], baseenv())
      if (as.character(x[[3]][[1]])[1] %in% c("reactive", "eventReactive")) reactives[[name]] <<- all.names(x[[3]][-1])
    }
    # Downloads run on request, outside the outputs.
    if (identical(x[[1]], as.name("<-")) && is.call(x[[2]]) && "output" %in% all.names(x[[2]]) &&
        is.call(x[[3]]) && !identical(x[[3]][[1]], as.name("downloadHandler")))
      outputs[[deparse(x[[2]])[1]]] <<- all.names(x[[3]])
    for (i in seq_along(x)[-1]) { y <- x[[i]]; if (!missing(y) && is.call(y)) visit(y) }
  }
  visit(code)
  expect_gt(length(ready_first), 1L)
  expect_true(all(unlist(ready_first) %in% names(reactives)))
  nested <- names(Filter(function(reads) any(reads %in% names(reactives)), reactives))
  expect_gt(length(outputs), 20L)
  expect_identical(setdiff(intersect(unlist(outputs), nested), unlist(ready_first)), character())
  for (tab in setdiff(names(ready_first), "all")) {
    listed <- c(ready_first$all, ready_first[[tab]])
    for (i in seq_along(listed))
      expect_setequal(setdiff(intersect(reactives[[listed[i]]], names(reactives)), listed[i]), intersect(reactives[[listed[i]]], listed[seq_len(i - 1L)]))
  }
})
