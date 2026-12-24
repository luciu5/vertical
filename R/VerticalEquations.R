# A promoted auction must retain the previous step's winning probabilities.
.vertical_auction_down <- function(object, pre) {
  down <- object@down
  if (pre) {
    shift <- attr(object, "vertical_auction_shift", exact = TRUE)
    if (!is.null(shift)) down@slopes$meanval <- down@slopes$meanval + shift
    down@slopes$meanval[!.vertical_active_subset(object, TRUE)] <- -Inf
  }
  down
}

# Slice fixed inputs once per solve. Ownership matrices are indexed by
# negotiating link (row) and affected product (column).
.vertical_market <- function(object, pre) {
  .vertical_assert_model(object)
  up <- object@up
  down <- object@down
  active <- .vertical_active_subset(object, pre)
  slice <- function(x) x[active, active, drop = FALSE]
  od <- slice(ownerToMatrix(down, pre))
  a <- slice(if (pre) object@ownerUpLambdaPre else object@ownerUpLambdaPost)
  b <- slice(if (pre) object@ownerDownLambdaPre else object@ownerDownLambdaPost)
  v <- slice(if (pre) object@ownerDownPre else object@ownerDownPost)
  if (.vertical_consolidated(object)) {
    # Row i prices for retailer i. A sale j contributes (p-w-cd) if that
    # retailer owns j downstream and (w-cu) if it owns j upstream. Replacing
    # v includes internal links once and retains external supply incentives.
    retailer <- (if (pre) down@ownerPre else down@ownerPost)[active]
    supplier <- (if (pre) up@ownerPre else up@ownerPost)[active]
    v <- outer(retailer, supplier, "==")
  }
  policy <- NULL
  ru <- rd <- 1
  if (!is.null(.vertical_policy_state(object))) {
    policy <- .vertical_policy_values(object, pre)
    ru <- policy$retention$up[active]
    rd <- policy$retention$down[active]
    ou <- slice(ownerToMatrix(up, pre))
    power <- (if (pre) up@bargpowerPre else up@bargpowerPost)[active]
    # Only the buyer payoff weight acquires the seller's transfer-revenue
    # derivative. Seller-owned downstream profits retain coefficient -1.
    a <- ou + ru * (a - ou)
    b <- b + (ru - 1) * ((1 - power) / power) * od
    integrated <- (if (pre) up@ownerPre == down@ownerPre else
      up@ownerPost == down@ownerPost)[active]
    # Internal transfers carry zero operating margin net of scarcity rent.
    a[integrated, ] <- b[integrated, ] <- 0
    diag(a)[integrated] <- 1
  }
  nested <- methods::is(down, "LogitNests")
  nest <- if (nested) .vertical_nests(down@nests[active], down@slopes$sigma)
  auction <- if (object@supplyDown == "2nd") {
    down <- .vertical_auction_down(object, pre)
    if (pre) down@ownerPre <- ownerToMatrix(down, TRUE) else
      down@ownerPost <- ownerToMatrix(down, FALSE)
    down
  }
  list(active = active, n = sum(active), pre = pre, od = od, a = a, b = b, v = v,
    cu = (if (pre) up@mcPre else up@mcPost)[active],
    cd = (if (pre) down@mcPre else down@mcPost)[active],
    meanval = down@slopes$meanval[active], alpha = down@slopes$alpha,
    outside_price = down@priceOutside, nest = nest,
    outside = if (nested) down@shareInside < 1 else is.na(down@normIndex),
    policy = policy, ru = ru, rd = rd, auction = auction)
}

# Auction win probabilities depend on wholesale prices. Keep the inner
# auction's cost and outside-price adjustments for post-merger payments.
.vertical_auction_terms <- function(market, w, p) {
  down <- market$auction
  active <- market$active
  down@slopes$meanval[active] <- market$meanval + market$alpha * (w - market$outside_price)
  prices <- rep(NA_real_, length(active))
  prices[active] <- p
  if (market$pre) down@pricePre <- prices else down@pricePost <- prices
  list(shares = calcShares(down, market$pre)[active],
       margin = calcMargins(down, market$pre, level = TRUE)[active])
}

# The direct equations use realized dollar margins. Ordinary partial chains
# retain their separate implied-markup convention in calcMargins().
.vertical_foc <- function(market, prices, shadow = market$policy$shadow) {
  i <- seq_len(market$n)
  w <- prices[i]
  p <- prices[market$n + i]
  mu <- market$ru * w - market$cu
  md <- market$rd * p - w - market$cd
  if (!is.null(shadow)) {
    mu <- mu - shadow$up[market$active]
    md <- md - shadow$down[market$active]
  }
  if (is.null(market$auction)) {
    s <- .vertical_shares(market, p)
  } else {
    auction <- .vertical_auction_terms(market, w, p)
    s <- auction$shares
  }
  demand <- .vertical_demand_terms(s, market$alpha, market$nest)
  div <- demand$diversion
  up <- drop((market$a * div) %*% mu - (market$b * div) %*% md)
  if (is.null(market$auction)) {
    # Scale by actual own slopes and shares. A denominator floor can turn
    # a large pricing error into a false root as demand vanishes. A zero
    # scale yields a nonfinite residual, which the solver rejects.
    j <- demand$jacobian
    down <- (market$rd * s + drop((market$od * j) %*% md + (market$v * j) %*% mu)) /
      abs(diag(j))
  } else down <- md - market$rd * auction$margin
  list(up = up / s, down = down, shares = s)
}

.vertical_solve_linear <- function(a, rhs) {
  tryCatch(solve(a, rhs), error = function(e) MASS::ginv(a) %*% rhs)
}
