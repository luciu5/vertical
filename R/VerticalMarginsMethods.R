# Recover implied markups independently of the direct price equations.
.vertical_bargaining_margins <- function(object, pre, market, w, p) {
  active <- market$active
  demand <- .vertical_demand_terms(calcShares(object, pre)[active],
    market$alpha, market$nest)
  j <- demand$jacobian
  div <- demand$diversion
  # Solve for the unit markup and the response to upstream margins together.
  response <- .vertical_solve_linear(market$od * j,
    cbind(-demand$shares, market$v * j))
  down <- response[, 1L]
  adjustment <- response[, -1L, drop = FALSE]
  if (!is.null(market$auction)) {
    down <- .vertical_auction_terms(market, w, p)$margin
  } else if (!pre && object@chain_level == "wholesaler" && is.null(market$nest)) {
    # Historical flat wholesaler bargaining uses the pre-merger retailer
    # portfolio, even when the post-merger active set is smaller.
    retailer <- object@down
    retailer@ownerPre <- ownerToMatrix(retailer, TRUE)
    previous <- .vertical_active_subset(object, TRUE)
    if (any(!previous)) retailer <- .vertical_reduced_down(retailer, previous)
    down <- calcMargins(retailer, TRUE, level = TRUE)[active[previous]]
  }

  # The original pre-state infers costs from bargaining. A promoted
  # retailer-only state already has physical costs and fixed contracts.
  promoted <- !is.null(attr(object, "vertical_pre_subset", exact = TRUE))
  if (object@chain_level == "retailer" && (!pre || promoted)) {
    up <- w - market$cu
  } else {
    ratio <- .vertical_solve_linear(market$a * div, market$b * div)
    up <- drop(.vertical_solve_linear(diag(market$n) + ratio %*% adjustment,
      ratio %*% down))
  }
  if (is.null(market$auction)) {
    down <- if (!pre && object@chain_level == "wholesaler")
      object@down@pricePre[active] - market$cd - w else down - drop(adjustment %*% up)
  }
  list(up = up, down = down)
}

.vertical_format_margins <- function(m, active, w, p, level) {
  up <- down <- rep(NA_real_, length(active))
  up[active] <- if (level) m$up else m$up / w
  down[active] <- if (level) m$down else m$down / p
  list(up = up, down = down)
}

#' @rdname vertical-methods
#' @export
setMethod("calcMargins", "VertBargBertLogit",
  function(object, preMerger = TRUE, level = FALSE) {
    if (!is.null(.vertical_policy_state(object)))
      return(.vertical_policy_margins(object, preMerger, level))
    active <- .vertical_active_subset(object, preMerger)
    w <- (if (preMerger) object@up@pricePre else object@up@pricePost)[active]
    p <- (if (preMerger) object@down@pricePre else object@down@pricePost)[active]
    if (preMerger && any(!active)) {
      # A promoted baseline after exit already has physical costs and prices.
      m <- list(up = w - object@up@mcPre[active],
        down = p - w - object@down@mcPre[active])
    } else {
      market <- .vertical_market(object, preMerger)
      m <- .vertical_bargaining_margins(object, preMerger, market, w, p)
    }
    .vertical_format_margins(m, active, w, p, level)
  })
