#' Construct a model using the shared antitrust generics
#'
#' Use \code{vertical::model_spec()} to choose the model. Pass named inputs to
#' \code{\link[antitrust]{calibrate_model}} or \code{\link[antitrust]{specify_model}}.
#' Vertical models support calibration from linked prices and margins.
#' Structural specification is unavailable. To impose nesting scales use
#' \code{sigma} at calibration. See \code{\link{calibrate}}.
#' @name calibrate_model
#' @aliases specify_model
#' @importFrom antitrust calibrate_model specify_model
#' @export calibrate_model specify_model
NULL

#' @export
calibrate_model.vertical_model_spec <- function(spec, ...) {
    calibrate(demand = spec, ...)
}

#' @export
specify_model.vertical_model_spec <- function(spec, ...) {
    stop("specify_model() is unsupported for vertical bargaining. Use calibrate_model() with linked observations.")
}
