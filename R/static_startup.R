# The viewer only runs the app we just exported. shinylive already walked
# its source to resolve and bundle the packages. Doing so again in webR
# loads renv, reads every DESCRIPTION and traverses a large syntax tree.
# Keep the stock loader for the editor and for unknown shinylive layouts.
static_viewer <- function(dest, target) {
  directory <- file.path(dest, "shinylive")
  path <- file.path(target, "index.html")
  html <- readLines(path, warn = FALSE)
  loader <- readLines(file.path(directory, "shinylive.js"), warn = FALSE)
  entry <- grep('import \\{ runExportedApp \\} from "[./]+shinylive/shinylive.js";', html)
  scan <- which(trimws(loader) == "unique_pkgs <- unique(renv::dependencies(appDir, quiet = TRUE)$Package)")
  warm <- which(trimws(loader) == "lapply(rownames(installed.packages()), function(p) { .webr_pkg_cache[[p]] <<- TRUE })")
  if (length(entry) != 1L || length(scan) != 1L || length(warm) != 1L) return(FALSE)
  loader[scan] <- "  unique_pkgs <- character()"
  loader[warm] <- "  invisible(NULL)"
  # The webR shim replaces requireNamespace() with a package installer.
  # Keep optional dependency checks local, including in older generated apps.
  loader[trimws(loader) == "webr::shim_install()"] <- "invisible(NULL)"
  # shinylive 0.11 fetches the entire wasm file to inspect the first
  # four bytes. Let webR's own download and validation handle that.
  guard <- which(trimws(loader) == 'const unreachable = await checkEngineAssetReachable("r", baseUrl);')
  if (length(guard) == 1L) loader[guard] <- "  const unreachable = null;"
  loader <- static_pack_viewer(loader)
  original <- strsplit(html[entry], '"', fixed = TRUE)[[1]][2]
  viewer <- sub("shinylive.js", "metaui-viewer.js", original, fixed = TRUE)
  html[entry] <- paste0('      const { runExportedApp } = await import(\n',
    '        new URLSearchParams(location.search).has("_shinylive-mode") ? "',
    original, '" : "', viewer, '");')
  writeLines(c("// Adapted by metaUI for the bundled app viewer.", loader),
    file.path(directory, "metaui-viewer.js"))
  writeLines(html, path)
  TRUE
}

# webR indexes the uncompressed file contents by byte offset. Reuse the
# index, including the trailing index in each webR package tarball, so
# package contents are byte-for-byte the ones shinylive bundled.
# With `start`, the packages that the first page needs, metaui-library.gz has only
# their code, and metaui-library-later.gz has what the browser loads in the background.
static_library_image <- function(webr, start = NULL) {
  packages <- readRDS(file.path(webr, "packages", "metadata.rds"))
  paths <- file.path(webr, c("metaui-library.gz", "metaui-library-later.gz"))
  unlink(paths)
  outputs <- lapply(paths[if (is.null(start)) 1L else 1:2], gzfile, "wb", compression = 6)
  on.exit(for (output in outputs) close(output))
  pack <- function(package) {
    base <- is.null(package)
    if (!base) stopifnot(isTRUE(package$cached), package$type == "package")
    name <- if (base) "" else as.character(package$name)
    source <- if (base) "library.data.gz" else as.character(package$path)
    archive <- file.path(webr, source)
    bytes <- memDecompress(readBin(archive, "raw", file.size(archive)), "gzip")
    if (base) {
      files <- jsonlite::read_json(file.path(webr, "library.js.metadata"), simplifyVector = TRUE)$files
    } else {
      footer <- readBin(utils::tail(bytes, 16L), "integer", 4L, endian = "big")
      stopifnot(footer[1] == 2003133010, footer[3] > 0, footer[4] > 0,
        footer[3] * 512 + footer[4] <= length(bytes))
      index <- rawToChar(bytes[footer[3] * 512 + seq_len(footer[4])])
      files <- jsonlite::parse_json(index, simplifyVector = TRUE)$files
    }
    stopifnot(all(startsWith(files$filename, "/")), !any(grepl("/[.][.]/", files$filename)),
      all(files$start >= 0 & files$end >= files$start & files$end <= length(bytes)))
    relative <- if (base) sub("^/[^/]+/", "/", files$filename) else files$filename
    eager <- !grepl("^/(doc|help|html|examples|tests|img|repos|rmd|extdata|external|data|bib|scripts)/|[.]map$|^/NEWS", relative)
    eager <- eager | relative %in% c("/data/Rdata.rds", "/data/Rdata.rdx") # read whenever the package loads
    if (base) eager <- eager & !grepl("^/(bslib|colorspace|Rcpp)/(?!(R|Meta|libs)/|[^/]+$)", files$filename, perl = TRUE)
    # 1: in the first image, 2: in the later one, 0: read from the package's archive on demand.
    part <- as.integer(eager)
    if (!is.null(start)) {
      code <- (if (base) sub("^/([^/]+)/.*$", "\\1", files$filename) else name) %in% start &
        grepl("^/((R|libs|Meta|data)/|[^/]+$)", relative)
      part[eager & !code & !relative %in% c("/DESCRIPTION", "/Meta/package.rds")] <- 2L
    }
    sizes <- files$end - files$start
    for (i in which(part > 0L)) writeBin(bytes[files$start[i] + seq_len(sizes[i])], outputs[[part[i]]])
    list(name = name, source = source,
      files = Map(list, unname(files$filename), sizes, part, USE.NAMES = FALSE))
  }
  index <- lapply(c(list(NULL), unname(packages)), pack)
  json <- charToRaw(jsonlite::toJSON(index, auto_unbox = TRUE))
  writeBin(json, outputs[[1]])
  writeBin(length(json), outputs[[1]], endian = "big")
}

# Writes the package images for the viewer. Apps that share the folder share them, so the first image keeps what
# earlier apps need, and holds everything once one app was exported without knowing its packages (`start` is NULL).
static_pack_library <- function(webr, start = NULL) {
  record <- file.path(webr, "metaui-library.rds")
  if (file.exists(record)) {
    earlier <- readRDS(record)
    start <- if (!is.null(start) && !is.null(earlier)) union(earlier, start)
  }
  saveRDS(start, record)
  tryCatch(static_library_image(webr, start), error = function(e) {
    unlink(file.path(webr, c("metaui-library.gz", "metaui-library-later.gz")))
    warning("Using individual webR package archives: ", conditionMessage(e), call. = FALSE)
  })
  invisible(NULL)
}

# Lets the viewer load the images of static_pack_library().
static_pack_viewer <- function(loader) {
  start <- which(trimws(loader) == 'const baseUrl = currentScriptDir() + "/webr/";')
  base <- which(trimws(loader) == '`webr::mount("/shinylive/library", "${baseUrl}library.data.gz")`')
  apps <- which(trimws(loader) == ".mount_vfs_images()")
  if (length(start) != 1L || length(base) != 1L || length(apps) != 1L ||
      trimws(loader[base - 1L]) != "await webRProxy.runRAsync(") return(loader)
  code <- readLines(system.file("static", "metaui-library.js", package = "metaUI", mustWork = TRUE))
  loader[start] <- paste(loader[start], "  const image = metaUIFetchLibrary(baseUrl);", sep = "\n")
  loader[base - 1L] <- paste("    const bytes = await image;",
    "    if (bytes) await metaUIMount(webRProxy.webR, bytes, baseUrl);",
    paste0("    else ", trimws(loader[base - 1L])), sep = "\n")
  loader[apps] <- '      if (!isTRUE(getOption("metaui.library.ready"))) .mount_vfs_images()'
  c(code, loader)
}

# Node.js, which can run the exported webR; "" if there is none or it is older than version 18.
static_node <- function() {
  node <- getOption("metaUI.node", unname(Sys.which("node")))
  if (!is.character(node) || length(node) != 1L || !nzchar(node)) return("")
  version <- tryCatch(suppressWarnings(system2(node, "--version", stdout = TRUE, stderr = FALSE)), error = function(e) "")
  major <- suppressWarnings(as.integer(sub("^v([0-9]+)[.].*$", "\\1", version[1])))
  if (is.na(major) || major < 18L) "" else node
}

# Work that the exported webR does once here, so that visitors' browsers need not repeat it at every visit:
# - the default analysis, so that visitors see it as soon as the page loads. The author's R can have other package
#   versions than webR, so its saved results (opening_results.rds) are not used.
# - the app's page, whose scripts and styles become ordinary files in page_dir that R no longer has to serve.
# Both are stamped with the files and package versions behind them, and the app ignores them once these change.
# Returns the app's files with the results added, as far as they could be computed.
static_prepare_start <- function(files, webr_dir, page_dir, opening = TRUE, node = static_node(), timeout = 900) {
  unlink(page_dir, recursive = TRUE)
  if (!nzchar(node)) {
    message("Node.js 18 or later was not found, so visitors' browsers build the page and fit the default analysis when the app opens. ",
      "Install Node.js (https://nodejs.org) and export again for a faster start.")
    return(files)
  }
  work <- tempfile("metaui-start-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  jsonlite::write_json(files, file.path(work, "app.json"), auto_unbox = TRUE)
  packages <- readRDS(file.path(webr_dir, "packages", "metadata.rds"))
  jsonlite::write_json(lapply(unname(packages), function(p) list(name = as.character(p$name), path = as.character(p$path))),
    file.path(work, "packages.json"), auto_unbox = TRUE)
  # The functions that do this, for an R without metaUI.
  functions <- c("metaUI_blas_restorer", "metaUI_search_restorer", "static_unescape", "static_default_inputs", "opening_precompute", "static_start_packages", "static_save_page")
  dump(functions, file.path(work, "prepare.R"), envir = asNamespace("metaUI"), control = c("keepNA", "keepInteger", "digits17"))
  log <- suppressWarnings(system2(node, shQuote(c(system.file("static", "prepare-start.mjs", package = "metaUI"),
    normalizePath(webr_dir), work, if (opening) "opening" else "page")), stdout = TRUE, stderr = TRUE, timeout = timeout))
  results <- file.path(work, c(if (opening) "opening_results.rds", "page.rds"))
  if (!all(file.exists(results)))
    warning("Part of the app's start could not be prepared; visitors' browsers do it when the app opens. ",
      paste(utils::tail(log, 5), collapse = "\n"), call. = FALSE)
  for (path in results[file.exists(results)]) files <- static_add_binary(files, basename(path), path)
  if (file.exists(file.path(work, "page.rds"))) {
    attr(files, "start_packages") <- readLines(file.path(work, "start_packages.txt"))
    dir.create(page_dir)
    file.copy(list.files(file.path(work, "metaui-page"), full.names = TRUE), page_dir, recursive = TRUE)
    html <- readRDS(file.path(work, "page.rds"))$html
    attr(files, "page_files") <- unique(regmatches(html, gregexpr("metaui-page/[^\"]+", html))[[1]])
  }
  files
}

# Runs in the exported webR, before anything else: the packages that are loaded when the first page is on screen.
# Fits need more, but the page starts from saved ones. DT shows the tables.
static_start_packages <- function(app_dir) {
  old <- setwd(app_dir)
  on.exit(setwd(old))
  env <- new.env(parent = globalenv())
  sys.source("global.R", env)
  utils::getFromNamespace("renderPage", "shiny")(env$ui)
  if (nzchar(system.file(package = "DT"))) loadNamespace("DT")
  c(loadedNamespaces(), "codetools", "withr") # loaded before the app starts
}

# Runs in the exported webR: saves the app's page to page.rds and copies the files it refers to into `assets`, which
# is published as metaui-page/ beside the folder that shinylive serves the app from.
static_save_page <- function(app_dir, assets) {
  old <- setwd(app_dir)
  on.exit(setwd(old))
  env <- new.env(parent = globalenv())
  sys.source("global.R", env)
  html <- utils::getFromNamespace("renderPage", "shiny")(env$ui)
  resources <- shiny::resourcePaths()
  locate <- function(url) {
    path <- utils::URLdecode(sub("[?#].*$", "", url))
    prefix <- sub("/.*$", "", path)
    if (prefix %in% names(resources)) file.path(resources[[prefix]], substring(path, nchar(prefix) + 2L)) else file.path("www", path)
  }
  local_url <- function(url) nzchar(url) & !grepl("^([a-z][a-z0-9+.-]*:|/|#|[.][.])", url, ignore.case = TRUE)
  tags <- regmatches(html, gregexpr("<(script|link)\\b[^>]*\\b(src|href)=\"[^\"]*\"[^>]*>", html, perl = TRUE))[[1]]
  urls <- unique(sub(".*\\b(src|href)=\"([^\"]*)\".*", "\\2", tags, perl = TRUE))
  urls <- urls[local_url(urls)]
  urls <- urls[file.exists(vapply(urls, locate, character(1)))]
  for (url in urls) html <- gsub(paste0("=\"", url, "\""), paste0("=\"../metaui-page/", url, "\""), html, fixed = TRUE)
  # Stylesheets refer to fonts and images relative to themselves.
  pending <- unique(sub("[?#].*$", "", urls))
  done <- character()
  while (length(pending)) {
    url <- pending[1]
    pending <- pending[-1]
    done <- c(done, url)
    from <- locate(url)
    if (!file.exists(from)) next
    to <- file.path(assets, url)
    dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
    file.copy(from, to, overwrite = TRUE)
    if (!grepl("[.]css$", url)) next
    css <- paste(readLines(from, warn = FALSE), collapse = "\n")
    inner <- regmatches(css, gregexpr("url\\([^)]*\\)", css))[[1]]
    inner <- unique(sub("[?#].*$", "", gsub("^url\\([\"' ]*|[\"' ]*\\)$", "", inner)))
    inner <- inner[nzchar(inner) & !grepl("^([a-z][a-z0-9+.-]*:|/)", inner, ignore.case = TRUE)]
    for (ref in inner) {
      parts <- character()
      for (part in strsplit(paste0(dirname(url), "/", ref), "/", fixed = TRUE)[[1]])
        parts <- if (part == "..") utils::head(parts, -1L) else if (part %in% c("", ".")) parts else c(parts, part)
      pending <- union(pending, setdiff(paste(parts, collapse = "/"), done))
    }
  }
  saveRDS(list(key = env$metaUI_page_key("."), html = html, resources = resources), "page.rds")
  invisible(done)
}

# A compiled copy of the app's code for global.R. webR runs with R's just-in-time compiler off, so code read from
# source stays uncompiled, which is slower and nests deeper. models.R keeps its source for code export.
static_compile_code <- function(files) {
  files <- Filter(function(f) !identical(f$name, "compiled_code.rds"), files)
  code <- Filter(function(f) grepl("^[^/]+[.]R$", f$name) && !f$name %in% c("global.R", "models.R"), files)
  path <- tempfile(fileext = ".R")
  on.exit(unlink(path), add = TRUE)
  compiled <- lapply(code, function(f) {
    writeLines(f$content, path, useBytes = TRUE) # as shinylive writes it
    exprs <- parse(path, keep.source = FALSE, encoding = "UTF-8")
    list(md5 = unname(tools::md5sum(path)),
      code = lapply(exprs, function(e) compiler::compile(e, env = globalenv(), options = list(suppressAll = TRUE))))
  })
  names(compiled) <- vapply(code, `[[`, "", "name")
  static_add_rds(files, "compiled_code.rds", compiled)
}

static_add_rds <- function(files, name, object) {
  path <- tempfile()
  on.exit(unlink(path))
  saveRDS(object, path)
  static_add_binary(files, name, path)
}

static_add_binary <- function(files, name, path) {
  content <- gsub("\n", "", jsonlite::base64_enc(readBin(path, "raw", file.size(path))), fixed = TRUE)
  c(files, list(list(name = name, content = content, type = "binary")))
}

# Adds start-page.js to the app's web page, with the files that every start needs: the package image and the scripts
# and styles of the app's page.
static_start_downloads <- function(target, page_files = NULL) {
  path <- file.path(target, "index.html")
  html <- paste(readLines(path, warn = FALSE), collapse = "\n")
  module <- regmatches(html, regexpr("[^\"]*shinylive/shinylive[.]js", html))
  call <- regmatches(html, regexpr("(?s)runExportedApp\\(\\{.*?\\}\\);", html, perl = TRUE))
  if (length(module) != 1L || length(call) != 1L) return(invisible(FALSE)) # an unknown page template
  webr <- paste0(dirname(module), "/webr/")
  library <- paste0(webr, "metaui-library.gz")
  files <- if (length(page_files)) paste0("./", page_files) else character()
  script <- paste(readLines(system.file("static", "start-page.js", package = "metaUI")), collapse = "\n")
  script <- sub("METAUI_FILES", jsonlite::toJSON(files), script, fixed = TRUE)
  script <- sub("METAUI_LIBRARY", jsonlite::toJSON(library[file.exists(file.path(target, library))]), script, fixed = TRUE)
  html <- sub(call, paste0("metauiStart(function () { ", sub(";$", "", call), "; });"), html, fixed = TRUE)
  writeLines(sub("<head>", paste0("<head>\n<script>\n", script, "\n</script>"), html, fixed = TRUE), path)
  invisible(TRUE)
}
