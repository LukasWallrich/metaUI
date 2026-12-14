#' Pipe operator
#'
#' See \code{magrittr::\link[magrittr:pipe]{\%>\%}} for details.
#'
#' @name %>%
#' @rdname pipe
#' @keywords internal
#' @export
#' @importFrom dplyr %>%
#' @usage lhs \%>\% rhs
#' @param lhs A value or the magrittr placeholder.
#' @param rhs A function call using the magrittr semantics.
#' @return The result of calling `rhs(lhs)`.
NULL

#' @import shiny
#' @importClassesFrom Matrix dgCMatrix
#' @importFrom rlang := .data
#' @importFrom stats sd lm confint aggregate na.omit
#' @importFrom utils read.csv
NULL

# Declare . as global variable to remove warnings
utils::globalVariables(".")
# Declare models_to_run as global variable, since it can be created as such by user
utils::globalVariables(c("models_to_run", "n", "Count"))
# metaui_model() captures model code unevaluated; these names exist only when the app fits a model.
utils::globalVariables(c("df", "mod", "metaUI__effect_size", "metaUI__variance", "aggregated"))
