# Evaluate retained prices only. Calling calcPrices() would solve again.
.vertical_checks <- function(x, pre, level, tolerance) {
  if (!is.numeric(tolerance) || length(tolerance) != 1L ||
      !is.finite(tolerance) || tolerance <= 0) stop("Invalid tolerance")
  row <- function(check, value = NA_real_, status = NULL, message = "",
                  product = NA_character_) {
    if (is.null(status))
      status <- ifelse(is.finite(value) & value <= tolerance, "pass", "fail")
    if (check == "participation") tolerance <- 0
    data.frame(stage = if (pre) "pre" else "post", check, product,
      value = as.numeric(value), tolerance, status, message, row.names = NULL)
  }
  assess <- function() {
    active <- .vertical_active_subset(x, pre)
    labels <- x@down@labels[active]
    w <- (if (pre) x@up@pricePre else x@up@pricePost)[active]
    p <- (if (pre) x@down@pricePre else x@down@pricePost)[active]
    if (any(!is.finite(c(w, p))))
      return(row("prices", Inf, message = "Nonfinite active price"))
    scale <- pmax(1, abs(w), abs(p))
    equation <- function(gap, tier)
      row("stationarity", abs(gap) / scale, product = labels, message = tier)
    if (!is.null(.vertical_policy_state(x))) {
      d <- vertical_policy_diagnostics(x, pre)
      tiers <- switch(x@chain_level, retailer = "down", wholesaler = "up", full = c("up", "down"))
      rows <- do.call(rbind, lapply(tiers, function(tier) {
        a <- d[[tier]]
        rows <- equation(a$foc_residual[active], tier)
        finite <- active & is.finite(a$capacity)
        if (any(finite)) {
          units <- pmax(1, a$capacity[finite])
          price <- scale[finite[active]]
          constraint <- function(name, gap)
            row(name, gap, product = x@down@labels[finite], message = tier)
          rows <- rbind(rows,
            constraint("capacity", pmax(0, -a$slack[finite]) / units),
            constraint("shadow", pmax(0, -a$shadow_value[finite]) / price),
            constraint("complementarity",
              abs(a$complementarity_residual[finite]) / (units * price)))
        }
        rows
      }))
      # A stationary transfer can give both parties negative gains over
      # disagreement. Check the entire portfolio, including cross-holdings.
      if (x@supplyDown == "bertrand" && x@chain_level == "full") {
        u <- (if (pre) x@up@ownerPre else x@up@ownerPost)[active]
        v <- (if (pre) x@down@ownerPre else x@down@ownerPost)[active]
        lost <- -.vertical_policy_demand(x, pre)$diversion
        m <- calcMargins(x, pre, level = TRUE)
        mu <- (m$up - d$up$shadow_value)[active]
        md <- (m$down - d$down$shadow_value)[active]
        for (j in which(u != v)) {
          gain <- function(owner)
            sum(lost[j, ] * (mu * (u == owner) + md * (v == owner)))
          g <- c(gain(u[j]), gain(v[j]))
          rows <- rbind(rows, row("participation", min(g),
            if (all(is.finite(g) & g > 0)) "pass" else "fail",
            "Minimum bilateral gain per potential buyer", labels[j]))
        }
      }
      return(rows)
    }
    if (.vertical_consolidated(x)) {
      # Evaluate the portfolio profit derivative directly, including on a
      # promoted active set after exit, independently of implied markups.
      foc <- .vertical_foc(.vertical_market(x, pre), c(w, p))
      return(equation(foc$down, "down (consolidated)"))
    }
    if (pre && any(!active))
      return(row("stationarity", status = "unavailable",
        message = "Check the preceding step after a linked exit"))
    if (x@supplyDown == "2nd") {
      gaps <- .vertical_second_score_foc(.vertical_market(x, pre), c(w, p))
      i <- seq_along(w)
      return(rbind(equation(gaps[-i], "up"), equation(gaps[i], "down")))
    }
    m <- calcMargins(x, preMerger = pre, level = TRUE)
    cu <- (if (pre) x@up@mcPre else x@up@mcPost)[active]
    cd <- (if (pre) x@down@mcPre else x@down@mcPost)[active]
    rbind(if (x@chain_level != "retailer") equation(w - cu - m$up[active], "up"),
          if (x@chain_level != "wholesaler") equation(p - w - cd - m$down[active], "down"))
  }
  rows <- tryCatch(assess(), error = function(e)
    row("evaluation", status = "error", message = conditionMessage(e)))
  if (level == "full")
    rows <- rbind(rows, row("curvature", status = "unavailable",
      message = "No joint bargaining curvature test"))
  rows
}

#' Check stored supply-chain equilibria
#'
#' Check a baseline fit or both states of a solved scenario without solving
#' again. A path checks the baseline and each successive outcome.
#' @param object A vertical fit, solved vertical model or path.
#' @param level Use "basic" for the equations or "full" to also report the
#'   absence of a joint curvature test.
#' @param tolerance Positive threshold for scaled absolute residuals.
#' @return A data frame with stage, check, product, value, tolerance, status
#'   and message. The message identifies the tier. Each price equation uses
#'   the larger of one and both absolute prices as scale. Capacity uses the
#'   larger of one and capacity. Complementarity uses both scales.
#' @details Checks compare implied and actual markups at endogenous tiers,
#'   or evaluate auction or policy equations. Consolidated retail pricing
#'   checks the joint portfolio derivative, including supplier profits from
#'   sales to other retailers. Partial-chain policy checks
#'   assess stationarity only at the endogenous tier. Raw residuals for both
#'   tiers remain available from [vertical_policy_diagnostics()].
#'   Finite quotas also require
#'   feasibility, nonnegative shadow values and complementary slackness.
#'   Full-chain Bertrand policy models also require positive portfolio gains
#'   for both sides of external contracts. Participation reports the smaller
#'   gain per potential buyer and uses a strict zero threshold. A pass does
#'   not establish global optimality. A promoted baseline after
#'   exit may require checking the preceding result instead.
#' @seealso [calcDiagnostics()], [vertical_policy_diagnostics()]
#' @name vertical-equilibrium
#' @aliases checkEquilibrium checkEquilibrium,VerticalFit-method
#' @importFrom antitrust checkEquilibrium
#' @export checkEquilibrium
#' @exportMethod checkEquilibrium
#' @rdname vertical-equilibrium
setMethod("checkEquilibrium", "VerticalFit", function(object,
  level = c("basic", "full"), tolerance = 1e-6) {
  .vertical_checks(object@model, TRUE, match.arg(level), tolerance)
})

#' @rdname vertical-equilibrium
#' @export
setMethod("checkEquilibrium", "VertBargBertLogit", function(object,
  level = c("basic", "full"), tolerance = 1e-6) {
  level <- match.arg(level)
  rbind(.vertical_checks(object, TRUE, level, tolerance),
        .vertical_checks(object, FALSE, level, tolerance))
})
