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
  # shinylive 0.11 fetches the entire wasm file to inspect the first
  # four bytes. Let webR's own download and validation handle that.
  guard <- which(trimws(loader) == 'const unreachable = await checkEngineAssetReachable("r", baseUrl);')
  if (length(guard) == 1L) loader[guard] <- "  const unreachable = null;"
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
