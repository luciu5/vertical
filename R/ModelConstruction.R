#' Construct a model using the shared antitrust generics
#'
#' Use \code{vertical::model_spec()} to choose the model. Pass named inputs to
#' \code{\link[antitrust]{calibrate_model}} or \code{\link[antitrust]{specify_model}}.
#' Vertical models support calibration from linked prices and margins.
#' Structural specification is unavailable. To impose nesting scales use
#' \code{sigma} at calibration. See \code{\link{calibrate}}.
#' @usage
#' calibrate_model(spec, ...)
#' specify_model(spec, ...)
#' @param spec A vertical model specification from [model_spec()].
#' @param ... Named observations and options passed to [calibrate()].
#' @return `calibrate_model()` returns the calibrated vertical model.
#'   `specify_model()` signals an error for vertical specifications.
#' @examples
#' shares <- c(.15, .20, .12, .18)
#' markup <- 1 / (1 - shares)
#' prices_up <- c(1, 1.2, .9, 1.1) + markup
#' prices_down <- prices_up + c(.5, .6, .4, .55) + markup
#' owners_up <- c("U1", "U2", "U3", "U4")
#' owners_down <- c("D1", "D2", "D3", "D4")
#'
#' fit <- vertical::calibrate_model(
#'   vertical::model_spec("logit"),
#'   prices = prices_down, shares = shares, margins = markup / prices_down,
#'   ownerPre = owners_down, pricesUp = prices_up,
#'   marginsUp = markup / prices_up, ownerPreUp = owners_up,
#'   insideSize = 65, labels = c("one", "two", "three", "four")
#' )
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
