# Static-export runtime optimizations for shinylive/webR sites.
# Strips non-runtime documentation from bundled packages, packs startup packages into a
# single VFS image, mounts remaining packages lazily on first loadNamespace()/library()/system.file(),
# slims library.data.gz, and patches shinylive's startup scripts to avoid redundant downloads,
# service-worker reloads, pre-parsing, installed.packages() lazy VFS fetches, and runtime renv scans.

# Directories and top-level files inside installed R packages that are never needed at runtime in webR.
static_strip_dirs <- c("doc", "help", "html", "demo", "examples", "tests", "tinytest",
  "po", "include", "scripts", "external", "skeleton", "unitTests", "diagrams", "announce", "bib")
static_strip_files <- c("NEWS.md", "NEWS", "NEWS.Rd", "README.md", "README", "ChangeLog", "INDEX", "SHA256", ".vfs-index.json")

# Base webR library packages not needed by library(shiny) or metaUI's opening Summary view.
# Moved to lazy on-demand mounts while retaining their DESCRIPTION files in library.data.gz.
static_lazy_base_pkgs <- c("bslib", "sass", "renv", "fontawesome", "jquerylib",
  "colorspace", "commonmark", "munsell", "fs", "crayon",
  "sourcetools", "memoise", "rappdirs", "base64enc")

# Prepare staging directory before shinylive::export(): remove server-only plot TTFs and
# pre-extract theme CSS and picker assets so startup does not load shinythemes/shinyWidgets/bslib/sass.
static_prepare_staging <- function(staging) {
  # Server deployments use ragg/systemfonts with these TTFs; webR draws without them.
  unlink(file.path(staging, "www", "fonts", c("plot-regular.ttf", "plot-bold.ttf", "plot-italic.ttf")))

  ui_path <- file.path(staging, "ui.R")
  if (!file.exists(ui_path)) return(invisible(NULL))
  ui_text <- paste(readLines(ui_path, warn = FALSE), collapse = "\n")

  # Pre-extract the chosen shinythemes CSS without its Google Fonts @import.
  m <- regexec("metaUI_theme\\(\\s*[\"']([^\"']+)[\"']\\s*\\)", ui_text, perl = TRUE)
  hit <- regmatches(ui_text, m)[[1]]
  if (length(hit) >= 2L && nzchar(hit[2]) && requireNamespace("shinythemes", quietly = TRUE)) {
    theme_name <- hit[2]
    theme_rel <- tryCatch(shinythemes::shinytheme(theme_name), error = function(e) NULL)
    theme_src <- if (!is.null(theme_rel)) system.file(theme_rel, package = "shinythemes") else ""
    if (nzchar(theme_src) && file.exists(theme_src)) {
      css <- paste(readLines(theme_src, warn = FALSE), collapse = "\n")
      css <- gsub("@import[^;]*fonts[.]googleapis[.]com[^;]*;", "", css)
      css <- gsub("../fonts/", "shinythemes/fonts/", css, fixed = TRUE)
      writeLines(css, file.path(staging, "www", paste0("metaui-theme-", theme_name, ".css")))
      glyph <- system.file("shinythemes/fonts/glyphicons-halflings-regular.woff2", package = "shinythemes")
      if (nzchar(glyph) && file.exists(glyph)) {
        fonts_dst <- file.path(staging, "www", "shinythemes", "fonts")
        dir.create(fonts_dst, recursive = TRUE, showWarnings = FALSE)
        file.copy(glyph, file.path(fonts_dst, basename(glyph)), overwrite = TRUE)
      }
    }
  }

  # Pre-extract bootstrap-select and shinyWidgets binding assets for metaUI_picker_input().
  if (grepl("metaUI_picker_input\\s*\\(", ui_text, perl = TRUE) && requireNamespace("shinyWidgets", quietly = TRUE)) {
    sw_assets <- system.file("assets", package = "shinyWidgets")
    needed <- c(
      "bootstrap-select/js/bootstrap-select.min.js",
      "bootstrap-select/css/bootstrap-select.min.css",
      "shinyWidgets-bindings.min.js",
      "shinyWidgets.min.css"
    )
    srcs <- file.path(sw_assets, needed)
    if (all(file.exists(srcs))) {
      dst <- file.path(staging, "www", "metaui-picker")
      dir.create(dst, recursive = TRUE, showWarnings = FALSE)
      file.copy(srcs, file.path(dst, basename(needed)), overwrite = TRUE)
    }
  }
  invisible(NULL)
}

# Write a webR/Emscripten WORKERFS image (.data.gz + .js.metadata) from a named list of raw vectors.
static_write_vfs_image <- function(files_map, prefix_path) {
  dir.create(dirname(prefix_path), recursive = TRUE, showWarnings = FALSE)
  nms <- names(files_map)
  lens <- vapply(files_map, length, integer(1))
  total <- sum(lens)
  blob <- raw(total)
  meta_files <- vector("list", length(nms))
  pos <- 0L
  for (i in seq_along(nms)) {
    n <- lens[i]
    if (n > 0L) blob[(pos + 1L):(pos + n)] <- files_map[[i]]
    meta_files[[i]] <- list(filename = nms[i], start = pos, end = pos + n)
    pos <- pos + n
  }
  jsonlite::write_json(
    list(files = meta_files, remote_package_size = total, gzip = TRUE),
    paste0(prefix_path, ".js.metadata"),
    auto_unbox = TRUE
  )
  gz_path <- paste0(prefix_path, ".data.gz")
  con <- gzfile(gz_path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(blob, con)
  close(con)
  on.exit(NULL, add = FALSE)
  invisible(list(files = length(nms), raw_bytes = total, gz_bytes = file.size(gz_path)))
}

# Read a webR/Emscripten WORKERFS image (.data.gz + .js.metadata) into a named list of raw vectors.
static_read_vfs_image <- function(prefix_path) {
  meta_path <- paste0(prefix_path, ".js.metadata")
  data_path <- paste0(prefix_path, ".data.gz")
  if (!file.exists(meta_path) || !file.exists(data_path)) return(list())
  meta <- jsonlite::read_json(meta_path)
  raw <- memDecompress(readBin(data_path, "raw", file.size(data_path)), "gzip")
  out <- vector("list", length(meta$files))
  nms <- character(length(meta$files))
  for (i in seq_along(meta$files)) {
    f <- meta$files[[i]]
    nms[i] <- f$filename
    out[[i]] <- if (f$end > f$start) raw[(f$start + 1L):f$end] else raw(0)
  }
  names(out) <- nms
  out
}

# Decide whether a file path relative to a package root should be kept in a webR runtime bundle.
static_keep_pkg_file <- function(pkg, rel_path) {
  if (endsWith(rel_path, ".map")) return(FALSE)
  segs <- strsplit(rel_path, "/", fixed = TRUE)[[1]]
  if (!length(segs)) return(FALSE)
  top <- segs[1]
  if (top %in% static_strip_dirs || top %in% static_strip_files) return(FALSE)
  if (pkg %in% c("shinyjs", "shinycssloaders") && identical(top, "img")) return(FALSE)
  if (identical(pkg, "colorspace") && identical(top, "cvdemulator")) return(FALSE)
  if (identical(pkg, "shiny")) {
    if (grepl("^www/shared/(jqueryui|legacy|datatables|datepicker)/", rel_path) ||
        grepl("/scss/", rel_path, fixed = TRUE) ||
        grepl("^www/shared/bootstrap/fonts/glyphicons-halflings-regular\\.(svg|eot|ttf|woff)$", rel_path) ||
        rel_path %in% c("www/shared/shiny.js", "www/shared/jquery.js",
                        "www/shared/selectize/js/selectize.js",
                        "www/shared/ionrangeslider/js/ion.rangeSlider.js",
                        "www/shared/bootstrap/css/bootstrap.css", "www/shared/bootstrap/js/bootstrap.js")) {
      return(FALSE)
    }
  }
  TRUE
}

# Parse direct runtime package dependencies from a package's NAMESPACE and DESCRIPTION raw bytes.
static_pkg_direct_deps <- function(desc_raw, ns_raw) {
  deps <- character()
  if (length(desc_raw)) {
    desc_txt <- strsplit(rawToChar(desc_raw), "\n", fixed = TRUE)[[1]]
    dcf <- tryCatch(read.dcf(textConnection(desc_txt), fields = c("Depends")), error = function(e) NULL)
    if (!is.null(dcf) && !is.na(dcf[1, "Depends"]) && nzchar(dcf[1, "Depends"])) {
      parts <- trimws(strsplit(gsub("\\([^)]*\\)", "", dcf[1, "Depends"]), ",")[[1]])
      deps <- c(deps, parts[nzchar(parts) & parts != "R"])
    }
  }
  if (length(ns_raw)) {
    ns_txt <- rawToChar(ns_raw)
    m <- gregexpr("\\b(?:import|importFrom|importClassesFrom|importMethodsFrom)\\s*\\(\\s*[\"']?([A-Za-z][A-Za-z0-9.]*)[\"']?", ns_txt, perl = TRUE)
    hits <- regmatches(ns_txt, m)[[1]]
    if (length(hits)) {
      pkgs <- sub("^\\s*(?:import|importFrom|importClassesFrom|importMethodsFrom)\\s*\\(\\s*[\"']?([A-Za-z][A-Za-z0-9.]*).*", "\\1", hits, perl = TRUE)
      deps <- c(deps, pkgs)
    }
  }
  unique(deps[nzchar(deps)])
}

# Compute topological dependency order for pkg within available_deps (a named list of direct deps).
static_dep_closure <- function(pkg, available_deps) {
  visited <- character()
  order <- character()
  visit <- function(p) {
    if (p %in% visited || !p %in% names(available_deps)) return()
    visited <<- c(visited, p)
    for (d in available_deps[[p]]) visit(d)
    order <<- c(order, p)
  }
  visit(pkg)
  order
}

# Detect packages referenced directly as code at startup by ui.R, models.R, or global.R (outside if (FALSE)).
static_detect_startup_pkgs <- function(staging, available_pkgs) {
  pkgs <- character()
  collect_expr <- function(expr, skip_fn = FALSE) {
    if (is.expression(expr)) {
      for (i in seq_along(expr)) collect_expr(expr[[i]], skip_fn = skip_fn)
      return(invisible(NULL))
    }
    if (!is.call(expr)) return(invisible(NULL))
    head <- expr[[1L]]
    if (identical(head, as.name("if")) && length(expr) >= 2L && identical(expr[[2L]], FALSE)) {
      return(invisible(NULL))
    }
    if (isTRUE(skip_fn) && identical(head, as.name("function"))) {
      return(invisible(NULL))
    }
    if (identical(head, as.name("::")) || identical(head, as.name(":::"))) {
      if (length(expr) >= 2L && (is.symbol(expr[[2L]]) || is.character(expr[[2L]]))) {
        pkgs <<- c(pkgs, as.character(expr[[2L]]))
      }
      return(invisible(NULL))
    }
    if (identical(head, as.name("library")) || identical(head, as.name("require"))) {
      if (length(expr) >= 2L && (is.symbol(expr[[2L]]) || is.character(expr[[2L]]))) {
        pkgs <<- c(pkgs, as.character(expr[[2L]]))
      }
    }
    for (i in seq_along(expr)) {
      if (!identical(expr[[i]], quote(expr = ))) collect_expr(expr[[i]], skip_fn = skip_fn)
    }
  }
  scan_file <- function(path, skip_fn = FALSE) {
    if (!file.exists(path)) return(invisible(NULL))
    parsed <- tryCatch(parse(path, keep.source = FALSE), error = function(e) NULL)
    if (!is.null(parsed)) collect_expr(parsed, skip_fn = skip_fn)
  }

  ui_path <- file.path(staging, "ui.R")
  if (file.exists(ui_path)) {
    scan_file(ui_path)
    ui_txt <- paste(readLines(ui_path, warn = FALSE), collapse = "\n")
    # If theme CSS was not pre-extracted, shinythemes is needed during ui.R.
    m <- regexec("metaUI_theme\\(\\s*[\"']([^\"']+)[\"']\\s*\\)", ui_txt, perl = TRUE)
    hit <- regmatches(ui_txt, m)[[1]]
    if (length(hit) >= 2L && !file.exists(file.path(staging, "www", paste0("metaui-theme-", hit[2], ".css")))) {
      pkgs <- c(pkgs, "shinythemes")
    }
    if (grepl("metaUI_picker_input\\s*\\(", ui_txt, perl = TRUE) &&
        !file.exists(file.path(staging, "www", "metaui-picker", "bootstrap-select.min.js"))) {
      pkgs <- c(pkgs, "shinyWidgets")
    }
  }

  scan_file(file.path(staging, "models.R"))
  scan_file(file.path(staging, "global.R"), skip_fn = TRUE)

  # server.R always calls shinyjs::toggleState/toggleClass/runjs during startup.
  if ("shinyjs" %in% available_pkgs) pkgs <- c(pkgs, "shinyjs")
  intersect(unique(pkgs), available_pkgs)
}

# Repack webr/packages/*/*.tgz into startup.data.gz + lazy per-package .data.gz images,
# and split non-startup base packages out of webr/library.data.gz.
static_optimize_packages <- function(webr_dir, staging) {
  pkg_root <- file.path(webr_dir, "packages")
  if (!dir.exists(pkg_root)) return(invisible(NULL))

  # 1. Collect all app packages: newly downloaded .tgz archives + any already-repacked images.
  all_pkg_files <- list()
  direct_deps <- list()
  desc_stubs <- list()

  # Load existing startup.data.gz if this is a multi-app subdir export.
  startup_prefix <- file.path(pkg_root, "startup")
  prev_startup <- static_read_vfs_image(startup_prefix)
  prev_startup_pkgs <- character()
  if (length(prev_startup)) {
    # Full packages in prev_startup have files beyond DESCRIPTION.
    by_pkg <- split(names(prev_startup), sub("^/([^/]+)/.*$", "\\1", names(prev_startup)))
    for (p in names(by_pkg)) {
      if (startsWith(p, ".")) next
      paths <- by_pkg[[p]]
      if (length(paths) > 1L) {
        prev_startup_pkgs <- c(prev_startup_pkgs, p)
        sub_map <- prev_startup[paths]
        names(sub_map) <- sub(paste0("^/", p, "/"), "/", names(sub_map))
        all_pkg_files[[p]] <- sub_map
      }
      desc_key <- paste0("/", p, "/DESCRIPTION")
      if (!is.null(prev_startup[[desc_key]])) desc_stubs[[p]] <- prev_startup[[desc_key]]
    }
  }

  # Load any already-converted lazy packages.
  existing_lazy <- list.files(pkg_root, pattern = "^pkg\\.js\\.metadata$", recursive = TRUE, full.names = TRUE)
  for (mf in existing_lazy) {
    p <- basename(dirname(mf))
    if (is.null(all_pkg_files[[p]])) {
      all_pkg_files[[p]] <- static_read_vfs_image(file.path(dirname(mf), "pkg"))
      if (!is.null(all_pkg_files[[p]][["/DESCRIPTION"]])) desc_stubs[[p]] <- all_pkg_files[[p]][["/DESCRIPTION"]]
    }
  }

  # Extract any .tgz archives downloaded by shinylive::export().
  fresh_pkgs <- character()
  archives <- list.files(pkg_root, pattern = "\\.tgz$", recursive = TRUE, full.names = TRUE)
  for (archive in archives) {
    p <- basename(dirname(archive))
    fresh_pkgs <- c(fresh_pkgs, p)
    tmp <- tempfile("metaui-pkg-")
    dir.create(tmp)
    utils::untar(archive, exdir = tmp, tar = "internal")
    pdir <- file.path(tmp, p)
    if (dir.exists(pdir)) {
      rel <- list.files(pdir, recursive = TRUE, all.files = TRUE, no.. = TRUE)
      rel <- rel[!file.info(file.path(pdir, rel))$isdir]
      kept <- rel[vapply(rel, function(r) static_keep_pkg_file(p, r), logical(1))]
      fmap <- lapply(file.path(pdir, kept), function(fp) {
        sz <- file.size(fp)
        if (sz > 0) readBin(fp, "raw", sz) else raw(0)
      })
      names(fmap) <- paste0("/", kept)
      all_pkg_files[[p]] <- fmap
      if (!is.null(fmap[["/DESCRIPTION"]])) desc_stubs[[p]] <- fmap[["/DESCRIPTION"]]
    }
    unlink(tmp, recursive = TRUE)
    unlink(archive)
  }

  # 2. Split and strip library.data.gz (idempotent: only moves lazy_base packages still present in full).
  lib_prefix <- file.path(webr_dir, "library")
  lib_files <- static_read_vfs_image(lib_prefix)
  moved_base <- character()
  if (length(lib_files)) {
    lib_keep <- list()
    lib_moved_maps <- list()
    for (fn in names(lib_files)) {
      segs <- strsplit(sub("^/", "", fn), "/", fixed = TRUE)[[1]]
      if (length(segs) < 2L) next
      pkg <- segs[1]
      rel <- paste(segs[-1], collapse = "/")
      if (pkg %in% static_lazy_base_pkgs) {
        if (identical(rel, "DESCRIPTION")) {
          lib_keep[[fn]] <- lib_files[[fn]]
          if (is.null(lib_moved_maps[[pkg]])) lib_moved_maps[[pkg]] <- list()
          lib_moved_maps[[pkg]][["/DESCRIPTION"]] <- lib_files[[fn]]
        } else if (static_keep_pkg_file(pkg, rel)) {
          if (is.null(lib_moved_maps[[pkg]])) lib_moved_maps[[pkg]] <- list()
          lib_moved_maps[[pkg]][[paste0("/", rel)]] <- lib_files[[fn]]
        }
      } else if (static_keep_pkg_file(pkg, rel)) {
        lib_keep[[fn]] <- lib_files[[fn]]
      }
    }
    # Only rewrite library.data.gz if any lazy_base package still had non-DESCRIPTION files or files were stripped.
    for (p in names(lib_moved_maps)) {
      if (length(lib_moved_maps[[p]]) > 1L) {
        moved_base <- c(moved_base, p)
        all_pkg_files[[p]] <- lib_moved_maps[[p]]
      }
    }
    if (length(moved_base) || length(lib_keep) < length(lib_files)) {
      static_write_vfs_image(lib_keep, lib_prefix)
    }
  }

  # Compute direct NAMESPACE + Depends dependencies for every managed package.
  for (p in names(all_pkg_files)) {
    fmap <- all_pkg_files[[p]]
    direct_deps[[p]] <- static_pkg_direct_deps(fmap[["/DESCRIPTION"]], fmap[["/NAMESPACE"]])
  }

  # 3. Partition into Tier 1 (startup.data.gz) and Tier 2 (lazy per-package pkg.data.gz).
  direct_startup <- union(prev_startup_pkgs, static_detect_startup_pkgs(staging, names(all_pkg_files)))
  startup_pkgs <- unique(unlist(lapply(direct_startup, static_dep_closure, available_deps = direct_deps)))
  lazy_pkgs <- setdiff(names(all_pkg_files), startup_pkgs)

  # Write Tier 2 lazy package images.
  lazy_urls <- list()
  lazy_deps <- list()
  lazy_direct <- direct_deps[lazy_pkgs]
  for (p in lazy_pkgs) {
    p_prefix <- file.path(pkg_root, p, "pkg")
    if (!file.exists(paste0(p_prefix, ".data.gz")) || p %in% moved_base || p %in% fresh_pkgs) {
      static_write_vfs_image(all_pkg_files[[p]], p_prefix)
    }
    lazy_urls[[p]] <- paste0("packages/", p, "/pkg.data.gz")
    lazy_deps[[p]] <- static_dep_closure(p, lazy_direct)
  }

  # Build startup.data.gz: full files for startup_pkgs + DESCRIPTION stubs for lazy app packages + manifest.
  startup_map <- list()
  for (p in startup_pkgs) {
    fmap <- all_pkg_files[[p]]
    for (rel in names(fmap)) {
      startup_map[[paste0("/", p, rel)]] <- fmap[[rel]]
    }
  }
  for (p in setdiff(lazy_pkgs, static_lazy_base_pkgs)) {
    d_raw <- if (!is.null(desc_stubs[[p]])) desc_stubs[[p]] else all_pkg_files[[p]][["/DESCRIPTION"]]
    if (length(d_raw)) startup_map[[paste0("/", p, "/DESCRIPTION")]] <- d_raw
  }
  manifest_tmp <- tempfile("metaui-lazy-", fileext = ".rds")
  on.exit(unlink(manifest_tmp), add = TRUE)
  saveRDS(list(urls = lazy_urls, deps = lazy_deps), manifest_tmp, compress = FALSE)
  startup_map[["/.metaui-lazy.rds"]] <- readBin(manifest_tmp, "raw", file.size(manifest_tmp))

  static_write_vfs_image(startup_map, startup_prefix)
  invisible(list(startup = startup_pkgs, lazy = lazy_pkgs))
}

# Patch shinylive/load-shinylive-sw.js so first visit waits for clients.claim() (controllerchange)
# instead of immediately reloading mid-download.
static_patch_sw_loader <- function(shinylive_dir) {
  path <- file.path(shinylive_dir, "load-shinylive-sw.js")
  if (!file.exists(path)) return(invisible(FALSE))
  txt <- paste(readLines(path, warn = FALSE), collapse = "\n")
  if (grepl("controllerchange", txt, fixed = TRUE)) return(invisible(TRUE))
  target <- paste(
    "  navigator.serviceWorker.ready.then(() => {",
    "    if (!navigator.serviceWorker.controller) {",
    "      window.location.reload();",
    "    }",
    "  });",
    sep = "\n"
  )
  replacement <- paste(
    "  navigator.serviceWorker.ready.then(() => {",
    "    if (!navigator.serviceWorker.controller) {",
    "      let claimed = false;",
    "      navigator.serviceWorker.addEventListener(\"controllerchange\", () => { claimed = true; }, { once: true });",
    "      setTimeout(() => { if (!claimed && !navigator.serviceWorker.controller) window.location.reload(); }, 2000);",
    "    }",
    "  });",
    sep = "\n"
  )
  if (!grepl(target, txt, fixed = TRUE)) return(invisible(FALSE))
  writeLines(sub(target, replacement, txt, fixed = TRUE), path)
  invisible(TRUE)
}

# Patch shinylive/shinylive.js:
# 1. Skip checkEngineAssetReachable() GET+cancel on R.wasm (avoids double 12 MB download).
# 2. Replace .mount_vfs_images() with single startup.data.gz mount + transparent lazy-mount hooks.
# 3. Skip redundant pre-parse loop, installed.packages(), and runtime renv::dependencies() in .start_app().
static_patch_shinylive_js <- function(shinylive_dir) {
  path <- file.path(shinylive_dir, "shinylive.js")
  if (!file.exists(path)) return(invisible(FALSE))
  txt <- paste(readLines(path, warn = FALSE), collapse = "\n")
  if (grepl(".metaui_mount_pkg", txt, fixed = TRUE)) return(invisible(TRUE))

  # 1. Short-circuit checkEngineAssetReachable.
  reach_target <- "async function checkEngineAssetReachable(engine, baseUrl) {"
  if (grepl(reach_target, txt, fixed = TRUE)) {
    txt <- sub(reach_target, paste0(reach_target, "\n  return null;"), txt, fixed = TRUE)
  }

  # 1b. Consume index.html's prefetched app.json and serve static www/* assets from JS memory in viewer mode.
  app_fetch_target <- paste(
    "  const response = await fetch(\"./app.json\");",
    "  if (!response.ok) {",
    "    throw new Error(\"HTTP error loading app.json: \" + response.status);",
    "  }",
    "  const appFiles = await response.json();",
    sep = "\n"
  )
  app_fetch_replace <- paste(
    "  let appFiles = window._metauiAppJson ? await window._metauiAppJson : null;",
    "  if (!appFiles) {",
    "    const response = await fetch(\"./app.json\");",
    "    if (!response.ok) {",
    "      throw new Error(\"HTTP error loading app.json: \" + response.status);",
    "    }",
    "    appFiles = await response.json();",
    "  }",
    "  try {",
    "    const _mode = new URLSearchParams(window.location.search).get('_shinylive-mode') ?? 'viewer';",
    "    if (_mode === 'viewer') {",
    "      const _mime = {css:'text/css; charset=utf-8',js:'application/javascript; charset=utf-8',woff2:'font/woff2',woff:'font/woff',ttf:'font/ttf',svg:'image/svg+xml',png:'image/png',ico:'image/x-icon',json:'application/json',html:'text/html; charset=utf-8'};",
    "      const _te = new TextEncoder();",
    "      const _www = new Map();",
    "      for (const _f of appFiles) {",
    "        if (!_f || typeof _f.name !== 'string' || !_f.name.startsWith('www/')) continue;",
    "        const _ext = _f.name.split('.').pop().toLowerCase();",
    "        const _ct = _mime[_ext];",
    "        if (!_ct) continue;",
    "        let _bytes;",
    "        if (_f.type === 'binary') {",
    "          const _bin = atob(_f.content);",
    "          _bytes = new Uint8Array(_bin.length);",
    "          for (let _i = 0; _i < _bin.length; _i++) _bytes[_i] = _bin.charCodeAt(_i);",
    "        } else {",
    "          _bytes = _te.encode(_f.content);",
    "        }",
    "        _www.set('/' + _f.name.slice(4), { body: _bytes, type: _ct });",
    "      }",
    "      globalThis._metauiWww = _www;",
    "    }",
    "  } catch (_e) {}",
    sep = "\n"
  )
  if (grepl(app_fetch_target, txt, fixed = TRUE)) {
    txt <- sub(app_fetch_target, app_fetch_replace, txt, fixed = TRUE)
  }

  # 1b2. In viewer mode, avoid uploading www/* font/CSS/JS payloads into R's VFS when _metauiWww serves them.
  appdir_target <- "const appDir = \"/home/web_user/\" + appName;"
  appdir_inject <- paste0(appdir_target, "\n",
    "        if (globalThis._metauiWww && Array.isArray(appCode)) {\n",
    "          appCode = appCode.filter((_f) => !_f.name.startsWith('www/') || /^www\\/(metaui-theme-[^/]+\\.css|metaui-picker\\/bootstrap-select\\.min\\.js)$/.test(_f.name))\n",
    "            .map((_f) => _f.name.startsWith('www/') ? { name: _f.name, content: '', type: 'text' } : _f);\n",
    "        }")
  if (grepl(appdir_target, txt, fixed = TRUE)) {
    txt <- sub(appdir_target, appdir_inject, txt, fixed = TRUE)
  }

  httpuv_target <- "async function makeHttpuvRequest(scope, appName, clientPort, webRProxy) {"
  httpuv_inject <- paste0(httpuv_target, "\n",
    "  if (scope.method === 'GET') {\n",
    "    if (globalThis._metauiWww) {\n",
    "      const _hit = globalThis._metauiWww.get(scope.path);\n",
    "      if (_hit) {\n",
    "        clientPort.postMessage({ type: 'http.response.start', status: 200, headers: { 'cross-origin-embedder-policy': 'credentialless', 'cross-origin-resource-policy': 'cross-origin', 'content-type': _hit.type } });\n",
    "        clientPort.postMessage({ type: 'http.response.body', body: _hit.body, more_body: false });\n",
    "        return;\n",
    "      }\n",
    "    }\n",
    "    if (globalThis._metauiResPaths && !scope.path.includes('..')) {\n",
    "      const _ext = scope.path.split('.').pop().toLowerCase();\n",
    "      const _rmime = {css:'text/css; charset=utf-8',js:'application/javascript; charset=utf-8',woff2:'font/woff2',woff:'font/woff',ttf:'font/ttf',svg:'image/svg+xml',png:'image/png',gif:'image/gif',ico:'image/x-icon',json:'application/json'};\n",
    "      const _ct = _rmime[_ext];\n",
    "      if (_ct) {\n",
    "        for (const [_pfx, _dir] of globalThis._metauiResPaths) {\n",
    "          if (scope.path.startsWith(_pfx)) {\n",
    "            try {\n",
    "              const _rel = decodeURIComponent(scope.path.slice(_pfx.length));\n",
    "              if (!_rel.includes('..')) {\n",
    "                const _body = await webRProxy.webR.FS.readFile(_dir + '/' + _rel);\n",
    "                clientPort.postMessage({ type: 'http.response.start', status: 200, headers: { 'cross-origin-embedder-policy': 'credentialless', 'cross-origin-resource-policy': 'cross-origin', 'content-type': _ct } });\n",
    "                clientPort.postMessage({ type: 'http.response.body', body: _body, more_body: false });\n",
    "                return;\n",
    "              }\n",
    "            } catch (_e) {}\n",
    "            break;\n",
    "          }\n",
    "        }\n",
    "      }\n",
    "    }\n",
    "  }")
  if (grepl(httpuv_target, txt, fixed = TRUE)) {
    txt <- sub(httpuv_target, httpuv_inject, txt, fixed = TRUE)
  }

  # 1c. Populate _metauiResPaths from shiny::resourcePaths() once when serving '/'.
  toclient_target <- "await toClient(await resp.toObject({ depth: 0 }));"
  toclient_inject <- paste0(
    "if (scope.path === '/' && !globalThis._metauiResPaths) {\n",
    "          try {\n",
    "            const _rp = await webRProxy.webR.evalRString('paste(names(shiny::resourcePaths()), unname(shiny::resourcePaths()), sep = \"\\\\t\", collapse = \"\\\\n\")');\n",
    "            const _entries = [];\n",
    "            for (const _ln of _rp.split('\\n')) {\n",
    "              const _i = _ln.indexOf('\\t');\n",
    "              if (_i > 0) _entries.push(['/' + _ln.slice(0, _i).replace(/^\\/+/, '') + '/', _ln.slice(_i + 1).replace(/\\/+$/, '')]);\n",
    "            }\n",
    "            _entries.sort((a, b) => b[0].length - a[0].length);\n",
    "            globalThis._metauiResPaths = _entries;\n",
    "          } catch (_e) {}\n",
    "        }\n",
    "        ", toclient_target)
  if (grepl(toclient_target, txt, fixed = TRUE)) {
    txt <- sub(toclient_target, toclient_inject, txt, fixed = TRUE)
  }

  # 1d. Guard .shiny_tick() against re-entrancy pile-up and shorten idle tick latency (100ms -> 25ms).
  tick_target <- paste(
    "shinyIntervalRef.current = window.setInterval(() => {",
    "          webRProxy.runRAsync(\".shiny_tick()\");",
    "        }, 100);",
    sep = "\n"
  )
  tick_replace <- paste(
    "let _mtick = false;",
    "        shinyIntervalRef.current = window.setInterval(() => {",
    "          if (_mtick) return;",
    "          _mtick = true;",
    "          webRProxy.runRAsync(\".shiny_tick()\").finally(() => { _mtick = false; });",
    "        }, 25);",
    sep = "\n"
  )
  if (grepl(tick_target, txt, fixed = TRUE)) {
    txt <- sub(tick_target, tick_replace, txt, fixed = TRUE)
  }

  # 2. Replace .mount_vfs_images() through just before `if (isTRUE(devMode)) {` inside .start_app().
  # Works with both shinylive 0.10.x (no tryCatch wrapper) and 0.11.x+ (with tryCatch wrapper).
  start_marker <- ".mount_vfs_images <- function() {"
  i1 <- regexpr(start_marker, txt, fixed = TRUE)[1]
  start_app_m <- regexpr(".start_app <- function(appName, appDir, devMode = FALSE) {", txt, fixed = TRUE)[1]
  dev_m <- if (start_app_m > 0L) regexpr("[ \t]*if \\(isTRUE\\(devMode\\)\\) \\{", substring(txt, start_app_m), perl = TRUE)[1] else -1L
  i2 <- if (dev_m > 0L) start_app_m + dev_m - 1L else -1L
  if (i1 > 0L && start_app_m > i1 && i2 > start_app_m) {
    has_try <- grepl("tryCatch\\s*\\(", substring(txt, start_app_m, i2), perl = TRUE)
    start_body <- if (has_try) {
      c(".start_app <- function(appName, appDir, devMode = FALSE) {", "  tryCatch(", "    {", "      .mount_vfs_images()", "")
    } else {
      c(".start_app <- function(appName, appDir, devMode = FALSE) {", "  .mount_vfs_images()", "")
    }
    replacement <- paste(c(
      ".metaui_mounted <- new.env(parent = emptyenv())",
      ".metaui_lazy <- NULL",
      ".metaui_lazy_installed <- FALSE",
      "",
      ".metaui_mount_pkg <- function(pkg) {",
      "  if (is.null(.metaui_lazy) || !is.character(pkg) || length(pkg) != 1L || !nzchar(pkg)) return(invisible(FALSE))",
      "  if (isTRUE(.metaui_mounted[[pkg]])) return(invisible(FALSE))",
      "  need <- .metaui_lazy$deps[[pkg]]",
      "  if (is.null(need)) {",
      "    if (!is.null(.metaui_lazy$urls[[pkg]])) need <- pkg else return(invisible(FALSE))",
      "  }",
      "  for (p in need) {",
      "    if (isTRUE(.metaui_mounted[[p]])) next",
      "    u <- .metaui_lazy$urls[[p]]",
      "    if (!is.null(u)) {",
      "      mp <- paste0(\"/shinylive/webr/lazy/\", p)",
      "      dir.create(mp, showWarnings = FALSE, recursive = TRUE)",
      "      webr::mount(mp, paste0(.base_url, u))",
      "      .metaui_mounted[[p]] <- TRUE",
      "    }",
      "  }",
      "  invisible(TRUE)",
      "}",
      "",
      ".mount_vfs_images <- function() {",
      "  if (isTRUE(.metaui_lazy_installed)) return(invisible(NULL))",
      "  dir.create(\"/shinylive/webr/lazy\", showWarnings = FALSE, recursive = TRUE)",
      "  webr::mount(\"/shinylive/webr/packages\", paste0(.base_url, \"packages/startup.data.gz\"))",
      "  .libPaths(unique(c(\"/shinylive/webr/lazy\", \"/shinylive/webr/packages\", \"/shinylive/library\", .libPaths())))",
      "  manifest_path <- \"/shinylive/webr/packages/.metaui-lazy.rds\"",
      "  if (file.exists(manifest_path)) {",
      "    .metaui_lazy <<- readRDS(manifest_path)",
      "    base_ns <- baseenv()",
      "    orig_ln <- get(\"loadNamespace\", envir = base_ns)",
      "    unlockBinding(\"loadNamespace\", base_ns)",
      "    assign(\"loadNamespace\", function(package, lib.loc = NULL, keep.source = getOption(\"keep.source.pkgs\"),",
      "        partial = FALSE, versionCheck = NULL, keep.parse.data = getOption(\"keep.parse.data.pkgs\")) {",
      "      pkg_name <- if (is.character(package)) package[1L] else as.character(package)[1L]",
      "      .metaui_mount_pkg(pkg_name)",
      "      if (nargs() == 1L) return(orig_ln(package))",
      "      args <- list(package = package)",
      "      if (!missing(lib.loc)) {",
      "        args$lib.loc <- if (isTRUE(.metaui_mounted[[pkg_name]]) && !is.null(lib.loc)) unique(c(\"/shinylive/webr/lazy\", lib.loc)) else lib.loc",
      "      }",
      "      if (!missing(keep.source)) args$keep.source <- keep.source",
      "      if (!missing(partial)) args$partial <- partial",
      "      if (!missing(versionCheck)) args$versionCheck <- versionCheck",
      "      if (!missing(keep.parse.data)) args$keep.parse.data <- keep.parse.data",
      "      do.call(orig_ln, args, quote = TRUE)",
      "    }, envir = base_ns)",
      "    lockBinding(\"loadNamespace\", base_ns)",
      "",
      "    if (\"bslib\" %in% names(.metaui_lazy$urls) && isNamespaceLoaded(\"shiny\")) {",
      "      try({",
      "        sh_ns <- asNamespace(\"shiny\")",
      "        is_bs <- function(x) {",
      "          if (is.null(x) || is.character(x)) return(FALSE)",
      "          inherits(x, \"bs_theme\") || (isNamespaceLoaded(\"bslib\") && bslib::is_bs_theme(x))",
      "        }",
      "        if (exists(\"is_bs_theme\", envir = sh_ns, inherits = FALSE)) {",
      "          unlockBinding(\"is_bs_theme\", sh_ns)",
      "          assign(\"is_bs_theme\", is_bs, envir = sh_ns)",
      "          lockBinding(\"is_bs_theme\", sh_ns)",
      "        }",
      "        cur_th <- get(\"getCurrentTheme\", envir = sh_ns, inherits = FALSE)",
      "        if (exists(\"getCurrentThemeVersion\", envir = sh_ns, inherits = FALSE) &&",
      "            exists(\"bootstrapVersion\", envir = sh_ns, inherits = FALSE)) {",
      "          bs_v <- strsplit(get(\"bootstrapVersion\", envir = sh_ns, inherits = FALSE), \".\", fixed = TRUE)[[1L]][[1L]]",
      "          unlockBinding(\"getCurrentThemeVersion\", sh_ns)",
      "          assign(\"getCurrentThemeVersion\", function() {",
      "            th <- cur_th()",
      "            if (is_bs(th)) bslib::theme_version(th) else bs_v",
      "          }, envir = sh_ns)",
      "          lockBinding(\"getCurrentThemeVersion\", sh_ns)",
      "        }",
      "        if (exists(\"ionRangeSliderDependency\", envir = sh_ns, inherits = FALSE) &&",
      "            exists(\"ionRangeSliderDependencyCSS\", envir = sh_ns, inherits = FALSE)) {",
      "          irs_css <- get(\"ionRangeSliderDependencyCSS\", envir = sh_ns, inherits = FALSE)",
      "          v_irs <- get(\"version_ion_range_slider\", envir = sh_ns, inherits = FALSE)",
      "          v_str <- get(\"version_strftime\", envir = sh_ns, inherits = FALSE)",
      "          unlockBinding(\"ionRangeSliderDependency\", sh_ns)",
      "          assign(\"ionRangeSliderDependency\", function() {",
      "            list(",
      "              htmltools::htmlDependency(\"ionrangeslider-javascript\", v_irs,",
      "                src = \"www/shared/ionrangeslider\", package = \"shiny\", script = \"js/ion.rangeSlider.min.js\"),",
      "              htmltools::htmlDependency(\"strftime\", v_str,",
      "                src = \"www/shared/strftime\", package = \"shiny\", script = \"strftime-min.js\"),",
      "              htmltools::tagFunction(function() {",
      "                th <- cur_th()",
      "                if (is_bs(th)) bslib::bs_dependency_defer(irs_css) else irs_css(NULL)",
      "              })",
      "            )",
      "          }, envir = sh_ns)",
      "          lockBinding(\"ionRangeSliderDependency\", sh_ns)",
      "        }",
      "        if (exists(\"selectizeDependency\", envir = sh_ns, inherits = FALSE) &&",
      "            exists(\"selectizeDependencyFunc\", envir = sh_ns, inherits = FALSE)) {",
      "          sel_fn <- get(\"selectizeDependencyFunc\", envir = sh_ns, inherits = FALSE)",
      "          orig_sel <- get(\"selectizeDependency\", envir = sh_ns, inherits = FALSE)",
      "          unlockBinding(\"selectizeDependency\", sh_ns)",
      "          assign(\"selectizeDependency\", function() {",
      "            htmltools::tagFunction(function() {",
      "              th <- cur_th()",
      "              if (is_bs(th)) orig_sel() else sel_fn(NULL)",
      "            })",
      "          }, envir = sh_ns)",
      "          lockBinding(\"selectizeDependency\", sh_ns)",
      "        }",
      "        if (exists(\"shinyDependencies\", envir = sh_ns, inherits = FALSE) &&",
      "            exists(\"shinyDependencyCSS\", envir = sh_ns, inherits = FALSE)) {",
      "          sd_css <- get(\"shinyDependencyCSS\", envir = sh_ns, inherits = FALSE)",
      "          orig_sd <- get(\"shinyDependencies\", envir = sh_ns, inherits = FALSE)",
      "          busy_dep <- if (exists(\"busyIndicatorDependency\", envir = sh_ns, inherits = FALSE))",
      "            get(\"busyIndicatorDependency\", envir = sh_ns, inherits = FALSE) else NULL",
      "          get_ver <- get(\"get_package_version\", envir = sh_ns, inherits = FALSE)",
      "          unlockBinding(\"shinyDependencies\", sh_ns)",
      "          assign(\"shinyDependencies\", function() {",
      "            th <- cur_th()",
      "            if (is_bs(th)) return(orig_sd())",
      "            deps <- list(",
      "              sd_css(NULL),",
      "              htmltools::htmlDependency(name = \"shiny-javascript\", version = get_ver(\"shiny\"),",
      "                src = \"www/shared\", package = \"shiny\", script = \"shiny.min.js\", all_files = FALSE)",
      "            )",
      "            if (is.function(busy_dep)) deps <- c(deps[1L], list(busy_dep()), deps[2L])",
      "            deps",
      "          }, envir = sh_ns)",
      "          lockBinding(\"shinyDependencies\", sh_ns)",
      "        }",
      "        if (exists(\"tabPanel\", envir = sh_ns, inherits = FALSE) &&",
      "            exists(\"tabsetPanel\", envir = sh_ns, inherits = FALSE)) {",
      "          orig_tp <- get(\"tabPanel\", envir = sh_ns, inherits = FALSE)",
      "          orig_tsp <- get(\"tabsetPanel\", envir = sh_ns, inherits = FALSE)",
      "          fast_tp <- function(title, ..., value = title, icon = NULL) {",
      "            if (!isNamespaceLoaded(\"bslib\") && is.null(icon) && !is_bs(cur_th())) {",
      "              return(structure(list(title = title, value = value, content = list(...)), class = \"metaui_tab_panel\"))",
      "            }",
      "            orig_tp(title = title, ..., value = value, icon = icon)",
      "          }",
      "          fast_tsp <- function(..., id = NULL, selected = NULL, type = c(\"tabs\", \"pills\", \"hidden\"), header = NULL, footer = NULL) {",
      "            tabs <- Filter(Negate(is.null), list(...))",
      "            if (length(tabs) > 0L && all(vapply(tabs, inherits, logical(1), \"metaui_tab_panel\")) &&",
      "                !is_bs(cur_th()) && is.null(header) && is.null(footer)) {",
      "              type <- match.arg(type)",
      "              tid <- as.character(sample.int(9000L, 1L) + 999L)",
      "              vals <- vapply(tabs, function(x) as.character(x$value)[1L], character(1))",
      "              active_idx <- if (!is.null(selected)) match(as.character(selected)[1L], vals, nomatch = 1L) else 1L",
      "              nav_class <- switch(type, tabs = \"nav nav-tabs\", pills = \"nav nav-pills\", hidden = \"nav nav-tabs nav-hidden\")",
      "              if (!is.null(id)) nav_class <- paste(nav_class, \"shiny-tab-input\")",
      "              li_tags <- lapply(seq_along(tabs), function(i) {",
      "                t <- tabs[[i]]",
      "                pane_id <- paste0(\"tab-\", tid, \"-\", i)",
      "                htmltools::tags$li(",
      "                  class = if (i == active_idx) \"active\" else NULL,",
      "                  htmltools::tags$a(href = paste0(\"#\", pane_id), \"data-toggle\" = \"tab\",",
      "                    \"data-bs-toggle\" = \"tab\", \"data-value\" = t$value, t$title)",
      "                )",
      "              })",
      "              pane_tags <- lapply(seq_along(tabs), function(i) {",
      "                t <- tabs[[i]]",
      "                pane_id <- paste0(\"tab-\", tid, \"-\", i)",
      "                do.call(htmltools::tags$div, c(",
      "                  list(class = if (i == active_idx) \"tab-pane active\" else \"tab-pane\",",
      "                       \"data-value\" = t$value, id = pane_id),",
      "                  t$content",
      "                ))",
      "              })",
      "              return(htmltools::tags$div(class = \"tabbable\",",
      "                do.call(htmltools::tags$ul, c(list(class = nav_class, id = id, \"data-tabsetid\" = tid), li_tags)),",
      "                do.call(htmltools::tags$div, c(list(class = \"tab-content\", \"data-tabsetid\" = tid), pane_tags))",
      "              ))",
      "            }",
      "            real_tabs <- lapply(tabs, function(x) if (inherits(x, \"metaui_tab_panel\")) do.call(orig_tp, c(list(title = x$title, value = x$value), x$content)) else x)",
      "            do.call(orig_tsp, c(real_tabs, list(id = id, selected = selected, type = type, header = header, footer = footer)))",
      "          }",
      "          for (env_t in c(list(sh_ns), if (\"package:shiny\" %in% search()) list(as.environment(\"package:shiny\")) else list())) {",
      "            unlockBinding(\"tabPanel\", env_t); assign(\"tabPanel\", fast_tp, envir = env_t); lockBinding(\"tabPanel\", env_t)",
      "            unlockBinding(\"tabsetPanel\", env_t); assign(\"tabsetPanel\", fast_tsp, envir = env_t); lockBinding(\"tabsetPanel\", env_t)",
      "          }",
      "        }",
      "      }, silent = TRUE)",
      "    }",
      "",
      "    setHook(packageEvent(\"shinycssloaders\", \"onLoad\"), function(pkgname, pkgpath) {",
      "      try({",
      "        ns <- asNamespace(\"shinycssloaders\")",
      "        if (exists(\"insertHead\", envir = ns, inherits = FALSE)) {",
      "          unlockBinding(\"insertHead\", ns)",
      "          assign(\"insertHead\", function(...) shiny::tags$head(...), envir = ns)",
      "          lockBinding(\"insertHead\", ns)",
      "        }",
      "      }, silent = TRUE)",
      "    })",
      "",
      "    orig_lib <- get(\"library\", envir = base_ns)",
      "    unlockBinding(\"library\", base_ns)",
      "    assign(\"library\", function(package, help, pos = 2, lib.loc = NULL, character.only = FALSE, ...) {",
      "      if (!missing(package)) {",
      "        pkg_name <- if (character.only) as.character(package)[1L] else as.character(substitute(package))[1L]",
      "        .metaui_mount_pkg(pkg_name)",
      "        if (isTRUE(.metaui_mounted[[pkg_name]]) && !is.null(lib.loc)) lib.loc <- unique(c(\"/shinylive/webr/lazy\", lib.loc))",
      "      }",
      "      mc <- match.call()",
      "      mc[[1L]] <- orig_lib",
      "      if (!missing(package) && !is.null(lib.loc)) mc$lib.loc <- lib.loc",
      "      eval(mc, parent.frame())",
      "    }, envir = base_ns)",
      "    lockBinding(\"library\", base_ns)",
      "",
      "    orig_sf <- get(\"system.file\", envir = base_ns)",
      "    unlockBinding(\"system.file\", base_ns)",
      "    assign(\"system.file\", function(..., package = \"base\", lib.loc = NULL, mustWork = FALSE) {",
      "      if (nargs() > 0L && length(list(...)) > 0L && is.character(package) && length(package) == 1L) {",
      "        .metaui_mount_pkg(package)",
      "        if (isTRUE(.metaui_mounted[[package]]) && !is.null(lib.loc)) lib.loc <- unique(c(\"/shinylive/webr/lazy\", lib.loc))",
      "      }",
      "      orig_sf(..., package = package, lib.loc = lib.loc, mustWork = mustWork)",
      "    }, envir = base_ns)",
      "    lockBinding(\"system.file\", base_ns)",
      "  }",
      "  .metaui_lazy_installed <<- TRUE",
      "}",
      "",
      start_body
    ), collapse = "\n")
    txt <- paste0(substring(txt, 1L, i1 - 1L), replacement, substring(txt, i2))
  }

  writeLines(txt, path)
  invisible(TRUE)
}

# Prefetch core VFS images asynchronously inside webr-worker.js while R.wasm compiles,
# serving completed buffers directly from memory to sync XHR calls.
static_patch_webr_worker <- function(shinylive_dir) {
  path <- file.path(shinylive_dir, "webr", "webr-worker.js")
  if (!file.exists(path)) return(invisible(FALSE))
  txt <- paste(readLines(path, warn = FALSE), collapse = "\n")
  if (grepl("_metauiPrefetch", txt, fixed = TRUE)) return(invisible(TRUE))

  init_target <- 'e.type==="init"){if(bi)throw new Error("Can\'t initialise worker multiple times.");let r=e;'
  init_inject <- paste0(init_target,
    'try{let _b=r.data&&r.data.config&&r.data.config.baseUrl;if(_b&&typeof fetch==="function"){',
    'let _m=globalThis._metauiPrefetch=new Map;',
    'setTimeout(function(){["library.js.metadata","library.data.gz","packages/startup.js.metadata","packages/startup.data.gz"].forEach(function(_f){',
    'let _u=_b+_f;fetch(_u).then(function(_r){return _r.ok?_r.arrayBuffer():null}).then(function(_buf){if(_buf)_m.set(_u,_buf)}).catch(function(){})})},50)}}catch(_e){}')

  dl_target <- 'function xi(e,r=[],t=10){if(t<=0)return{status:400,response:"Too many redirects"};'
  dl_inject <- paste0(dl_target,
    'if(globalThis._metauiPrefetch&&globalThis._metauiPrefetch.has(e)){let _b=globalThis._metauiPrefetch.get(e);globalThis._metauiPrefetch.delete(e);return{status:200,response:_b}}')

  if (!grepl(init_target, txt, fixed = TRUE) || !grepl(dl_target, txt, fixed = TRUE)) return(invisible(FALSE))
  txt <- sub(init_target, init_inject, txt, fixed = TRUE)
  txt <- sub(dl_target, dl_inject, txt, fixed = TRUE)
  writeLines(txt, path)
  invisible(TRUE)
}

# Preload shinylive.js and kick off fetch("./app.json") immediately in index.html so app.json
# downloads and parses in parallel with shinylive.js instead of serially after it.
static_patch_index_html <- function(target) {
  path <- file.path(target, "index.html")
  if (!file.exists(path)) return(invisible(FALSE))
  txt <- paste(readLines(path, warn = FALSE), collapse = "\n")
  if (grepl("_metauiAppJson", txt, fixed = TRUE)) return(invisible(TRUE))
  m <- regexec('from\\s+["\']([^"\']+shinylive\\.js)["\']', txt, perl = TRUE)
  hit <- regmatches(txt, m)[[1]]
  preload <- if (length(hit) >= 2L && nzchar(hit[2])) {
    paste0('    <link rel="modulepreload" href="', hit[2], '" />\n')
  } else ""
  snippet <- paste0(
    preload,
    '    <script>window._metauiAppJson=fetch("./app.json").then(function(r){return r.ok?r.json():null}).catch(function(){return null});</script>\n'
  )
  anchor <- '<meta name="viewport"'
  if (!grepl(anchor, txt, fixed = TRUE)) return(invisible(FALSE))
  txt <- sub('(<meta name="viewport"[^>]*>\\n?)', paste0("\\1", snippet), txt, perl = TRUE)
  writeLines(txt, path)
  invisible(TRUE)
}

# Run all post-export optimizations on dest_dir and target.
static_optimize_runtime <- function(dest_dir, target, staging, subdir = "") {
  shinylive_dir <- file.path(dest_dir, "shinylive")
  webr_dir <- file.path(shinylive_dir, "webr")
  static_optimize_packages(webr_dir, staging)
  static_patch_sw_loader(shinylive_dir)
  static_patch_shinylive_js(shinylive_dir)
  static_patch_webr_worker(shinylive_dir)
  static_patch_index_html(target)
  invisible(NULL)
}
