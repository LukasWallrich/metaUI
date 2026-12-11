fixture <- function() {
  data.frame(study = rep(LETTERS[1:8], each = 2), id = rep(1:2, 8), label = rep("duplicate label", 16),
             yi = c(.1, .1, .5, .2, -.2, .3, .4, .4, .6, .2, -.1, .1, .2, .3, .1, .8), vi = seq(.01, .04, length.out = 16))
}
prepared <- function(x = fixture(), direction = "unspecified", ...) prepare_data(x, "study", "yi", variance = "vi", es_label = "label", es_id = "id", direction = direction, ...)
fit <- function(x, models = metaui_default_models()[1:2, ]) metaUI:::metaUI_fit_models(x, models)
# Mapped columns plus unmapped author columns (quality, note) and an alternative computation.
slim_fixture <- function() {
  x <- fixture()
  x$study <- paste("Study", x$study)
  x$grp <- factor(rep(c("b", "a"), 8), levels = c("b", "a"))
  x$quality <- c(NA, seq(.2, 1, length.out = 15))
  x$note <- factor(rep(c("kept", NA), 8), levels = c("kept", "other"))
  x$alt <- x$yi * .9
  prepared(x, filters = c(Group = "grp"), direction = "positive",
    alternatives = list(Corrected = list(es_field = "alt", variance = "vi", es_type = "SMD", justification = "Illustrative")))
}
if (requireNamespace("RhpcBLASctl", quietly = TRUE)) RhpcBLASctl::blas_set_num_threads(1)
skip_without_app_packages <- function() testthat::skip_if_not(metaUI:::metaUI_app_ready(), "generated-app packages are not installed")

local_app <- function(path, frame = parent.frame()) {
  wd <- setwd(path)
  do.call(on.exit, list(substitute(setwd(wd), list(wd = wd)), add = TRUE, after = FALSE), envir = frame)
  env <- new.env(parent = globalenv()); suppressMessages(sys.source("global.R", env)); env
}

build_fixture_app <- function(d, name = "Fixture", ..., frame = parent.frame()) {
  path <- tempfile("metaui-app-")
  do.call(on.exit, list(substitute(unlink(path, recursive = TRUE), list(path = path)), add = TRUE), envir = frame)
  suppressMessages(generate_shiny(d, name, save_to_folder = path, launch_app = FALSE, ...))
  path
}

default_inputs <- function(env) {
  inputs <- metaUI:::static_default_inputs(env); attr(inputs, "z_slider") <- NULL; inputs
}
