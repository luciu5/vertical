# One observation per sale. A product sold both to consumers and to other
# producers contributes separate observations, each with its own price.
.network_sales <- function(state) {
  chain <- state$chain
  p <- chain$products
  e <- chain$edges
  f <- which(!is.na(p$delta))
  product <- c(p$id[f], e$input)
  active <- c(p$id[f] %in% chain$live, e$id %in% chain$used)
  quantity <- c(state$final[p$id[f]], state$flows[e$id])
  price <- c(p$price[f], state$delivered[e$id])
  net <- c(p$price[f], e$price)
  if (!is.null(state$policy)) {
    # Linked trade states retain retail duties in contract order.
    i <- match(p$id[f], e$output)
    sold <- which(active[seq_along(f)] & quantity[seq_along(f)] > 0)
    net[sold] <- price[sold] - state$retail_duties[i[sold]] / quantity[sold]
  }
  quantity[!active] <- 0
  price[!active] <- net[!active] <- NA_real_
  data.frame(market = p$market[match(product, p$id)], id = c(p$id[f], e$id),
             product = product, edge = c(rep(NA_character_, length(f)), e$id),
             price = price, net = net, quantity = quantity, active = active,
             row.names = NULL)
}

# The delivered input bill alone omits the Logit resource adjustment.
# Evaluate the same inclusive cost index used by the pricing equations.
.network_unit_cost <- function(state) {
  chain <- state$chain
  p <- chain$products
  e <- chain$edges
  g <- chain$categories
  cost <- stats::setNames(p$cost, p$id)
  cost[!p$id %in% chain$live] <- NA_real_
  if (!is.null(state$kernel)) {
    cost[e$output] <- cost[e$output] + state$delivered[e$id]
  } else {
    used <- e$id %in% chain$used
    for (i in which(g$product %in% chain$live)) {
      choices <- e[used & .sc_graph_group(g, e, i), , drop = FALSE]
      src <- .sc_source(g[i, , drop = FALSE], choices, state$delivered[choices$id])
      j <- g$product[i]
      cost[j] <- cost[j] + g$requirement[i] * src$P
    }
  }
  cost
}

.network_report <- function(state, what, market = NULL, edge = NULL, ...,
                            level = FALSE, revenue = FALSE, net = FALSE) {
  if (length(list(...))) stop("Unsupported network report arguments")
  for (flag in list(level, revenue, net))
    if (!is.logical(flag) || length(flag) != 1L || is.na(flag))
      stop("Report flags must be TRUE or FALSE")
  if (level && what != "calcMargins") stop("level requires calcMargins")
  if (revenue && what != "calcShares") stop("revenue requires calcShares")
  if (net && !what %in% c("calcPrices", "calcRevenues", "calcShares"))
    stop("net requires a price, revenue or share report")
  m <- state$chain$markets
  totals <- isTRUE(market)
  if (totals && (!what %in% c("calcQuantities", "calcRevenues") || !is.null(edge)))
    stop("market = TRUE requires a quantity or revenue report without edge selection")
  if (is.logical(market) && length(market) == 1L && !is.na(market)) market <- NULL
  s <- .network_sales(state)
  price <- if (net) s$net else s$price
  receipts <- ifelse(s$active, price * s$quantity, 0)
  cost <- function() .network_unit_cost(state)[s$product]
  value <- switch(what,
    calcPrices = price,
    calcQuantities = s$quantity,
    calcRevenues = receipts,
    calcMC = cost(),
    calcMargins = {
      margin <- s$net - cost()
      if (level) margin else margin / ifelse(price == 0, NA_real_, price)
    },
    calcProducerSurplus = ifelse(s$active, (s$net - cost()) * s$quantity, 0),
    calcShares = {
      amount <- if (revenue) receipts else s$quantity
      # Compute denominators before filtering contracts. A consumer market's
      # size includes the outside option and does not cover intermediate uses.
      total <- tapply(amount, s$market, sum)
      denominator <- as.numeric(total[s$market])
      if (!revenue) {
        final <- !s$market %in% s$market[!is.na(s$edge)]
        denominator[final] <- m$size[match(s$market[final], m$id)]
      }
      ifelse(!s$active, 0, amount / ifelse(denominator == 0, NA_real_, denominator))
    },
    stop("Unknown network report ", what))
  # Finish the full calculation before selecting any markets or contracts.
  markets <- if (is.null(market)) m$id else m$id[.sc_ids(market, m$id, "market")]
  if (!is.null(edge)) {
    rows <- which(!is.na(s$edge) & s$market %in% markets)
    i <- rows[.sc_ids(edge, s$edge[rows], "edge in selected markets")]
    return(stats::setNames(value[i], s$id[i]))
  }
  result <- lapply(stats::setNames(m$id, m$id), function(key) {
    i <- which(s$market == key)
    id <- s$id[i]
    if (anyDuplicated(id))
      id <- paste0(ifelse(is.na(s$edge[i]), "product:", "edge:"), id)
    stats::setNames(value[i], id)
  })
  result <- result[markets]
  if (totals) return(vapply(result, sum, numeric(1)))
  if (!is.null(market) && length(result) == 1L) result[[1L]] else result
}
