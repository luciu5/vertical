# Vertical equilibrium price methods.

#' Read a tier's prices along a vertical counterfactual path
#'
#' Reads baseline and solved prices without solving the equilibrium again.
#' Use [result_at()] to inspect one step at both tiers.
#' @param path A `CounterfactualPath` from a `VerticalFit` or
#'   `VerticalTradeFit` or `SupplyChainFit`.
#' @param market Seller market IDs. Includes final and contract sales.
#' @param edge Contract IDs. Selectors override tier and only filter stored prices.
#' @param tier Select downstream purchaser prices (`"down"`, the default)
#'   or upstream prices (`"up"`).
#' @return A product-by-step numeric matrix. Column `"0"` holds baseline
#'   prices. Later columns use step labels or their numeric indices. Duplicate
#'   column names are made unique. A linked product has `NA` after exit in
#'   both tiers.
#' @seealso [antitrust::simulate()], [merger_type()]
#' @examples
#' shares <- c(.15, .20)
#' markup <- 1 / (1 - shares)
#' wholesale <- c(1, 1.2) + markup
#' retail <- wholesale + c(.5, .6) + markup
#' fit <- calibrate("logit", prices = retail, shares = shares,
#'   margins = markup / retail, ownerPre = c("D1", "D2"),
#'   pricesUp = wholesale, marginsUp = markup / wholesale,
#'   ownerPreUp = c("U1", "U2"), insideSize = 35)
#' merger <- counterfactual(ownership = list(up = c(Prod2 = "U1")),
#'                          label = "Supplier merger")
#' exit <- counterfactual(exit = "Prod2", label = "Product exit")
#' path <- simulate(fit, add_step(merger, exit))
#' vertical_path_prices(path, tier = "up")
#' @export
vertical_path_prices <- function(path, tier = c("down", "up"), market = NULL, edge = NULL) {
  tier <- match.arg(tier)
  if (!methods::is(path, "CounterfactualPath")) {
    stop("'path' must be a vertical CounterfactualPath")
  }
  steps <- seq_along(path@steps)
  step_names <- vapply(steps, function(i) {
    label <- attr(path@steps[[i]], "label", exact = TRUE)
    if (is.null(label)) as.character(i) else label
  }, character(1))
  selected <- !is.null(market) || !is.null(edge)
  if (is(path@results[[1L]], "SupplyChainResult")) {
    states <- c(list(path@results[[1L]]@pre), lapply(path@results, methods::slot, "post"))
    if (selected || any(vapply(states, function(s) is.null(s$kernel), logical(1)))) {
      prices <- .network_panel(states, market, edge, if (!selected) tier)$price
      colnames(prices) <- make.unique(c("0", step_names))
      return(prices)
    }
  } else if (selected) stop("Market and edge selection requires a network path")
  models <- lapply(c(list(path@initial), path@results), .network_model)
  if (!all(vapply(models, methods::is, logical(1), "VertBargBertLogit"))) {
    stop("'path' must be a vertical CounterfactualPath")
  }
  labels <- methods::slot(models[[1L]], tier)@labels
  prices <- matrix(NA_real_, nrow = length(labels), ncol = length(models),
                    dimnames = list(labels, make.unique(c("0", step_names))))
  for (i in seq_along(models)) {
    model <- models[[i]]
    pre <- i == 1L
    market <- methods::slot(model, tier)
    active <- .vertical_active_subset(model, preMerger = pre)
    price <- if (pre) market@pricePre else market@pricePost
    prices[match(market@labels[active], labels), i] <- price[active]
  }
  prices
}

.vertical_second_score_foc <- function(market, prices, per_unit = TRUE) {
  i <- seq_len(market$n)
  w <- prices[i]
  p <- prices[market$n + i]
  auction <- .vertical_auction_terms(market, w, p)
  s <- auction$shares
  div <- tcrossprod(1 / (1 - s), s) * s
  diag(div) <- -s
  # The ordinary auction bargains over expected payments at every trial.
  up <- (market$a * div) %*% (w - market$cu) -
    (market$b * div) %*% auction$margin
  # Probability-weighted residuals vanish as bids become uncompetitive,
  # even with a large transfer error. Verify each active agreement per win.
  if (per_unit) up <- up / s
  c(p - w - market$cd - auction$margin, as.vector(up))
}

#' @rdname vertical-methods
#' @export
setMethod(
  f = "calcPrices",
  signature = "VertBargBertLogit",
  definition = function(object, preMerger = TRUE, ...) {
    if (!is.null(.vertical_policy_state(object))) {
      return(.vertical_policy_solve(object, preMerger, ...)[c("up", "down")])
    }
    market <- .vertical_market(object, preMerger)
    active <- market$active
    down <- object@down
    n <- market$n
    i <- seq_len(n)
    if (.vertical_consolidated(object) && !market$outside && all(market$od == 1))
      stop("A single consolidated retailer without an outside option has no finite price optimum.")
    solve_index <- switch(object@chain_level, full = seq_len(2L * n),
      retailer = n + i, wholesaler = i)
    priceStart <- c(object@up@priceStart[active], down@priceStart[active])[solve_index]
    expand <- function(x) {
      prices <- c(object@up@prices[active], down@prices[active])
      prices[solve_index] <- x
      up <- down <- rep(NA_real_, length(active))
      up[active] <- prices[i]
      down[active] <- prices[n + i]
      list(up = up, down = down)
    }
    implied <- function(x) {
      prices <- expand(x)
      if (preMerger) {
        object@up@pricePre <- prices$up
        object@down@pricePre <- prices$down
      } else {
        object@up@pricePost <- prices$up
        object@down@pricePost <- prices$down
      }
      w <- prices$up[active]
      p <- prices$down[active]
      m <- .vertical_bargaining_margins(object, preMerger, market, w, p)
      c(w - market$cu - m$up, p - w - market$cd - m$down)[solve_index]
    }
    direct <- function(x) {
      foc <- .vertical_foc(market, x)
      c(foc$up, foc$down)
    }

    prices <- expand(.vertical_bertrand_solve(priceStart,
      if (object@chain_level == "full") direct else NULL, implied,
      !is.null(market$nest), down@control.equ, ...))
    if (.vertical_consolidated(object)) {
      # A generalized inverse can give finite markups even when the
      # original portfolio derivatives have no root.
      active_prices <- c(prices$up[active], prices$down[active])
      residual <- .vertical_foc(market, active_prices)$down
      tol <- .vertical_solver_controls(down@control.equ)$tolerance
      if (any(!is.finite(residual)) || max(abs(residual)) > tol)
        stop("Consolidated retail prices fail the portfolio first-order conditions.")
    }
    prices
  }
)

#' @rdname vertical-methods
#' @export
setMethod(
  f = "calcPrices",
  signature = "VertBarg2ndLogit",
  definition = function(object, preMerger = TRUE, ...) {
    .vertical_assert_model(object)
    if (!is.null(.vertical_policy_state(object))) {
      return(.vertical_policy_solve(object, preMerger, ...)[c("up", "down")])
    }
    market <- .vertical_market(object, preMerger)
    active <- market$active
    start <- c(object@up@priceStart[active], object@down@priceStart[active])
    fn <- function(x) .vertical_second_score_foc(market, x, per_unit = FALSE)
    verify <- function(x) .vertical_second_score_foc(market, x)
    prices <- .vertical_auction_solve(start, fn,
      isTRUE(.vertical_classify_model(object)$hybrid), object@down@control.equ, ..., verify = verify)
    i <- seq_len(market$n)
    up <- down <- rep(NA_real_, length(active))
    up[active] <- prices[i]
    down[active] <- prices[market$n + i]
    list(up = up, down = down)
  }
)
