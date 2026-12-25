# Treat every selected contract as a price experiment, including administered
# transfers. This activates the sourcing and auction derivatives in account()
# without imposing new pricing equations or renegotiating any other contract.
.network_quote_game <- function(chain, k) {
  fixed <- k[chain$edges$conduct[k] != "posted"]
  if (length(fixed)) {
    e <- chain$edges
    ids <- make.unique(c(e$control, e$id[fixed]))
    e$control[fixed] <- ids[nrow(e) + seq_along(fixed)]
    e$conduct[fixed] <- "posted"
    chain$edges <- e
  }
  .sc_game(chain, agreements = FALSE)
}

.network_consumer <- function(m, p, price, owner = p$owner) {
  if (m$supply == "auction2nd")
    return(.market_auction(price, p$delta, m$alpha, m$size, owner, m$outside))
  nested <- m$demand == "logit_nests"
  .market_bertrand(price, p$delta, m$alpha, m$size, m$outside,
                    if (nested) p$nest, if (nested) p$sigma)
}

# On a DAG no contract can lead back to its supplier market. Thus
# own final demand responds only to retail prices (auction bids), while
# outbound shipments respond only to contract prices. Preserve each invoice
# until after valuing volume changes at its own prevailing price.
.network_response <- function(state, m, sales, ids, value) {
  chain <- state$chain
  p <- chain$products
  out <- matrix(0, length(ids), length(ids), dimnames = list(ids, ids))
  retail <- is.na(sales$edge)
  if (any(retail)) {
    b <- sales$product[retail]
    products <- p[match(b, p$id), ]
    price <- if (m$supply == "auction2nd") .network_unit_cost(state)[b] else products$price
    demand <- .network_consumer(m, products, price)
    out[b, b] <- demand$dq * outer(value[retail], price)
  }
  if (any(!retail)) {
    links <- sales[!retail, ]
    k <- match(links$edge, chain$edges$id)
    game <- .network_quote_game(chain, k)
    index <- game$index[k]
    controls <- unique(index)
    # All invoices sharing a control belong to the same input product.
    # Different controls for that product move in the same proportion.
    by_product <- outer(links$product, ids, "==")
    move <- by_product[match(controls, index), , drop = FALSE] * game$start[controls]
    feedback <- isTRUE(chain$circular) && any(retail)
    account <- game$account(responses = feedback)
    response <- account$dx[k, controls, drop = FALSE] %*% move
    if (feedback) {
      # An input quote can affect awards in the same market. A shift in
      # final demand can also feed back into the market's input sales.
      out[b, ] <- out[b, , drop = FALSE] +
        (account$dy[b, controls, drop = FALSE] %*% move) * value[retail]
      dy <- matrix(0, nrow(p), length(ids), dimnames = list(p$id, ids))
      dy[b, b] <- sweep(demand$dq, 2L, price, "*")
      dh <- matrix(0, nrow(chain$edges), length(ids))
      shifted <- .sc_clear(.sc_blocks(chain), account$requirements, state$final, dh, dy)
      response <- response + shifted$dx[k, , drop = FALSE]
    }
    out <- out + crossprod(by_product, response * value[!retail])
  }
  out
}

.network_candidate <- function(ids, prodIndex) {
  if (is.null(prodIndex)) return(ids)
  if (is.character(prodIndex))
    return(ids[.sc_ids(prodIndex, ids, "prodIndex")])
  if (!is.numeric(prodIndex) || !length(prodIndex) || anyDuplicated(prodIndex) ||
      any(!is.finite(prodIndex) | prodIndex != trunc(prodIndex) |
          prodIndex < 1 | prodIndex > length(ids)))
    stop("Supply distinct active product IDs or market positions for prodIndex")
  ids[prodIndex]
}

.network_hmt <- function(state, m, sales, ids, prodIndex, ssnip, hmg, parties) {
  if (!is.numeric(ssnip) || length(ssnip) != 1L || !is.finite(ssnip) || abs(ssnip) > 1)
    stop("Supply a finite ssnip between -1 and 1")
  candidates <- .network_candidate(ids, prodIndex)
  if (hmg == "2010" && !any(candidates %in% parties))
    stop("The 2010 candidate must include a merging-party product")
  chain <- state$chain
  p <- chain$products
  unit <- .network_unit_cost(state)
  retail <- is.na(sales$edge)
  if (any(retail) && !all(retail))
    stop("Select a market with final sales only or contracts only for HypoMonTest")

  if (all(retail)) {
    products <- p[match(sales$product, p$id), ]
    i <- match(candidates, products$id)
    if (!m$outside && length(i) == nrow(products))
      stop("No finite full-coalition optimum without an outside option")
    base <- products$price[i]
    if (any(base <= 0)) stop("HypoMonTest requires positive initial prices")
    if (m$supply == "auction2nd") {
      owner <- match(products$owner, unique(products$owner))
      owner[i] <- 0L
      price <- .network_consumer(m, products, unit[products$id], owner)$price[i]
    } else {
      profit <- function(x) {
        price <- products$price
        price[i] <- x
        q <- .network_consumer(m, products, price)$q
        sum((x - unit[candidates]) * q[i])
      }
    }
  } else {
    e <- chain$edges
    k <- match(sales$edge[sales$product %in% candidates], e$id)
    if (any(e$conduct[k] != "posted"))
      stop("Upstream HypoMonTest requires posted candidate quotes")
    game <- .sc_game(chain, agreements = FALSE)
    controls <- unique(game$index[k])
    if (any(!seq_len(nrow(e)) %in% k & game$index %in% controls))
      stop("Include every live contract sharing a candidate quote")
    for (group in game$groups) {
      if (all(group$k %in% k) && .sc_captive_volume(chain, game$layout, group$j, group$k))
        stop("No finite upstream optimum with captive demand for ", p$id[group$j])
    }
    base <- game$start[controls]
    candidates <- e$input[match(controls, game$index)]
    profit <- function(x) {
      z <- game$start
      z[controls] <- x
      trial <- game$account(z, full = FALSE)
      if (isTRUE(chain$circular)) unit <- .network_unit_cost(list(chain = chain, delivered = trial$delivered))
      sum((z[game$index[k]] - unit[e$input[k]]) * trial$flows[k])
    }
  }
  if (!all(retail) || m$supply != "auction2nd") {
    optimum <- stats::optim(base, profit, method = "L-BFGS-B", lower = .Machine$double.eps,
                            control = list(fnscale = -1, factr = 1e5))
    if (optimum$convergence != 0L)
      stop("HypoMonTest price optimization failed: ", optimum$message)
    price <- optimum$par
  }
  eligible <- hmg == "2023" | candidates %in% parties
  any((price / base - 1)[eligible] >= ssnip)
}

.network_analysis <- function(state, what, market = NULL, edge = NULL,
                              revenue = what == "diversion", net = FALSE,
                              insideonly = TRUE, aggregate = FALSE,
                              prodIndex = NULL, ssnip = .05,
                              hmg = c("2023", "2010"), parties = NULL) {
  hmg <- match.arg(hmg)
  for (x in list(revenue, net, insideonly, aggregate))
    if (!is.logical(x) || length(x) != 1L || is.na(x))
      stop("Supply scalar logical analysis options")
  chain <- state$chain
  p <- chain$products
  m <- chain$markets
  sales <- .network_sales(state)
  sales <- sales[sales$active, ]
  if (!is.null(edge)) {
    .sc_ids(edge, chain$used, "edge")
    sales <- sales[sales$edge %in% edge, ]
  }
  markets <- m$id[m$id %in% sales$market]
  if (!is.null(market)) markets <- markets[.sc_ids(market, markets, "market")]
  if (what == "HypoMonTest" && length(markets) != 1L)
    stop("Select one market for HypoMonTest")
  analyse <- function(id) {
    s <- sales[sales$market == id, ]
    b <- m[m$id == id, ]
    ids <- p$id[p$id %in% s$product]
    if (what == "HypoMonTest")
      return(.network_hmt(state, b, s, ids, prodIndex, ssnip, hmg, parties))
    value <- if (!revenue) rep(1, nrow(s)) else if (net) s$net else s$price
    volume <- s$quantity * value
    if (what == "hhi") {
      if (any(volume < 0)) stop("HHI requires nonnegative sales")
      owner <- p$owner[match(s$product, p$id)]
      total <- if (!insideonly && !revenue && all(is.na(s$edge))) b$size else sum(volume)
      if (!total) return(NA_real_)
      return(sum((100 * tapply(volume, owner, sum) / total)^2))
    }
    dx <- .network_response(state, b, s, ids, value)
    if (what == "diversion") {
      loss <- -diag(dx)
      loss[loss == 0] <- NA_real_
      return(t(dx) / loss)
    }
    if (aggregate) return(if (sum(volume)) sum(dx) / sum(volume) else NA_real_)
    q <- as.vector(crossprod(outer(s$product, ids, "=="), volume))
    q[q == 0] <- NA_real_
    dx / q
  }
  if (length(markets) == 1L && (!is.null(market) || !is.null(edge)))
    return(analyse(markets))
  stats::setNames(lapply(markets, analyse), markets)
}
