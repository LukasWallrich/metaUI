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
  loader <- tryCatch(static_pack_viewer(loader, file.path(directory, "webr")),
    error = function(e) {
      warning("Using individual webR package archives: ", conditionMessage(e), call. = FALSE)
      loader
    })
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
static_library_image <- function(webr, path) {
  packages <- readRDS(file.path(webr, "packages", "metadata.rds"))
  output <- gzfile(path, "wb", compression = 6)
  on.exit(close(output))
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
    if (base) eager <- eager & !grepl("^/(bslib|colorspace|Rcpp)/(?!(R|Meta|libs)/|[^/]+$)", files$filename, perl = TRUE)
    sizes <- files$end - files$start
    for (i in which(eager)) writeBin(bytes[files$start[i] + seq_len(sizes[i])], output)
    list(name = name, source = source,
      files = Map(list, unname(files$filename), sizes, eager, USE.NAMES = FALSE))
  }
  index <- lapply(c(list(NULL), unname(packages)), pack)
  json <- charToRaw(jsonlite::toJSON(index, auto_unbox = TRUE))
  writeBin(json, output)
  writeBin(length(json), output, endian = "big")
}

static_pack_viewer <- function(loader, webr) {
  start <- which(trimws(loader) == 'const baseUrl = currentScriptDir() + "/webr/";')
  base <- which(trimws(loader) == '`webr::mount("/shinylive/library", "${baseUrl}library.data.gz")`')
  apps <- which(trimws(loader) == ".mount_vfs_images()")
  if (length(start) != 1L || length(base) != 1L || length(apps) != 1L ||
      trimws(loader[base - 1L]) != "await webRProxy.runRAsync(") return(loader)
  path <- file.path(webr, "metaui-library.gz")
  static_library_image(webr, path)
  code <- readLines(system.file("template_code", "metaui-library.js", package = "metaUI", mustWork = TRUE))
  loader[start] <- paste(loader[start], "  const image = metaUIFetchLibrary(baseUrl);", sep = "\n")
  loader[base - 1L] <- paste("    const bytes = await image;",
    "    if (bytes) await metaUIMount(webRProxy.webR, bytes);",
    paste0("    else ", trimws(loader[base - 1L])), sep = "\n")
  loader[apps] <- '      if (!isTRUE(getOption("metaui.library.ready"))) .mount_vfs_images()'
  c(code, loader)
}
