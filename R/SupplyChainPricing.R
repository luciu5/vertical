# Cache only indices. Re-read prices, costs, sourcing terms and tax wedges
# at every solve. Only the path code for pure cost/tariff steps reuses this.
.sc_layout <- function(chain, conditional = FALSE) {
  p <- chain$products
  e <- chain$edges
  m <- chain$markets
  live <- p$id %in% chain$live
  used <- which(e$id %in% chain$used)
  if (any(e$conduct[used] == "cournot"))
    stop("Joint Cournot clearing is unsupported. Use a conditional quantity game.")
  final <- which(live & !is.na(p$delta))
  auction <- final[p$market[final] %in% m$id[m$supply %in% "auction2nd"]]
  retail <- setdiff(final, auction)
  posted <- used[e$conduct[used] == "posted"]
  negotiated <- used[e$conduct[used] == "bargain"]
  variable <- c(posted, negotiated)
  quotes <- unique(e$control[posted])
  first <- posted[match(quotes, e$control[posted])]
  # Namespaces distinguish product prices from quote IDs.
  ids <- c(if (length(retail)) paste0("retail:", p$id[retail]),
           if (length(quotes)) paste0("posted:", quotes),
           if (length(negotiated)) paste0("bargain:", e$id[negotiated]))
  input <- match(e$input, p$id)
  output <- match(e$output, p$id)
  owner <- c(p$owner[retail], p$owner[input[c(first, negotiated)]])
  index <- rep(NA_integer_, nrow(e))
  index[posted] <- length(retail) + match(e$control[posted], quotes)
  bilateral <- length(retail) + length(quotes) + seq_along(negotiated)
  index[negotiated] <- bilateral
  by_market <- split(final, p$market[final])
  buyers <- match(chain$categories$product, p$id)
  group <- .sc_group_index(chain$categories, e, p$id)
  rows <- split(used, group[used])
  locations <- match(group, which(live[buyers]))
  affected <- split(locations[variable], index[variable])
  upstream <- used[order(match(p$market[output[used]], chain$order), decreasing = TRUE)]
  # Conditional flow accounting never varies a strategic control.
  # Stop before allocating product/edge-by-control maps.
  if (conditional) return(list(live = live, used = used, final = final,
    auction = auction, retail = retail, negotiated = negotiated, variable = variable,
    quotes = quotes, first = first, ids = ids, input = input, output = output,
    owner = owner, index = index, bilateral = bilateral, by_market = by_market,
    buyers = buyers, upstream = upstream, rows = rows))
  # Store derivatives by row, restricted to controls which can affect that
  # row. A shared quote occupies one column even if several edges use it.
  empty <- function(n) rep(list(integer()), n)
  ycols <- empty(nrow(p))
  auction_edges <- split(posted, p$market[output[posted]])
  for (market in names(by_market)) {
    i <- by_market[[market]]
    cols <- if (i[1L] %in% auction) unique(index[auction_edges[[market]]]) else match(i, retail)
    ycols[i] <- list(cols)
  }
  hcols <- empty(nrow(e))
  for (k in rows) hcols[k] <- list(unique(index[k[!is.na(index[k])]]))
  qcols <- ycols
  xcols <- if (!isTRUE(chain$circular)) empty(nrow(e))
  if (isTRUE(chain$circular)) {
    # Cyclic paths can carry any control back to its origin. The block
    # solve propagates derivatives rather than a single reverse pass.
    qcols[which(live)] <- list(seq_along(ids))
    # Edge derivatives are represented by local sourcing slopes and dq.
  } else for (k in upstream) {
    i <- input[k]
    xcols[[k]] <- unique(c(qcols[[output[k]]], hcols[[k]]))
    qcols[[i]] <- unique(c(qcols[[i]], xcols[[k]]))
  }
  # Unit costs also depend directly on consumed inputs, including any
  # contracts that leave a buyer's output quantity unchanged.
  profit_cols <- qcols
  if (!isTRUE(chain$circular)) for (k in variable) {
    j <- output[k]
    profit_cols[[j]] <- unique(c(profit_cols[[j]], index[k]))
  }
  beneficiary <- rep(NA_character_, length(ids))
  beneficiary[bilateral] <- p$owner[output[negotiated]]
  product_map <- lapply(seq_len(nrow(p)), function(i) {
    cols <- profit_cols[[i]]
    list(yq = match(ycols[[i]], qcols[[i]]), qp = match(qcols[[i]], cols),
         seller = which(owner[cols] == p$owner[i]),
         buyer = which(beneficiary[cols] == p$owner[i]))
  })
  edge_map <- if (!isTRUE(chain$circular)) lapply(seq_len(nrow(e)), function(k) {
    i <- input[k]
    j <- output[k]
    cols <- xcols[[k]]
    list(qx = match(qcols[[j]], cols), hx = match(hcols[[k]], cols),
         xq = match(cols, qcols[[i]]), xp = match(cols, profit_cols[[i]]),
         cost = match(index[k], profit_cols[[j]]))
  })
  list(live = live, used = used, final = final, affected = affected,
       locations = locations, hcols = hcols,
       auction = auction, retail = retail,
       negotiated = negotiated, variable = variable, quotes = quotes,
       first = first, ids = ids, input = input,
       output = output, owner = owner, index = index,
       bilateral = bilateral, by_market = by_market, buyers = buyers,
       upstream = upstream, rows = rows, auction_edges = auction_edges,
       ycols = ycols, qcols = qcols, xcols = xcols, profit_cols = profit_cols,
       product_map = product_map, edge_map = edge_map)
}

# Assemble the active game once. The graph order is for physical accounting,
# never for sequencing strategic decisions.
# Along a ray increasing all controls of a captive group, its buyer must
# retain positive volume. Trace a path with fixed requirements to a final
# sale whose demand cannot vanish. An affected auction is not such a sale.
.sc_captive_volume <- function(chain, layout, j, k) {
  if (j %in% layout$retail) return(TRUE)
  e <- chain$edges
  p <- chain$products
  moving <- layout$used[e$control[layout$used] %in% e$control[k]]
  affected <- layout$output[moving]
  auctions <- layout$auction
  fixed <- c(layout$retail, auctions[!p$market[auctions] %in% p$market[affected]])
  # A constant quote can lose share in a group touched by a moving quote.
  # Excluding all such groups gives a conservative lower bound.
  rows <- layout$used[!layout$locations[layout$used] %in% layout$locations[moving]]
  repeat {
    if (j %in% fixed) return(TRUE)
    next_set <- union(fixed, layout$input[rows[layout$output[rows] %in% fixed]])
    if (length(next_set) == length(fixed)) return(FALSE)
    fixed <- next_set
  }
}

.sc_game <- function(chain, screen = FALSE, agreements = TRUE, certify = screen,
                     conditional = FALSE) {
  p <- chain$products
  e <- chain$edges
  m <- chain$markets
  a <- chain$categories
  blocks <- if (isTRUE(chain$circular)) .sc_blocks(chain, certify = certify)
  layout <- attr(chain, "pricing_layout", exact = TRUE)
  if (is.null(layout)) layout <- .sc_layout(chain, conditional)
  live <- layout$live
  used <- layout$used
  final <- layout$final
  auction <- layout$auction
  retail <- layout$retail
  negotiated <- layout$negotiated
  variable <- layout$variable
  quotes <- layout$quotes
  first <- layout$first
  ids <- layout$ids
  input <- layout$input
  output <- layout$output
  owner <- layout$owner
  index <- layout$index
  bilateral <- layout$bilateral
  by_market <- layout$by_market
  buyers <- layout$buyers
  upstream <- layout$upstream
  z0 <- stats::setNames(c(p$price[retail], e$price[c(first, negotiated)]), ids)
  gross <- 1 / (1 - e$tariff)
  # A monopolist can raise every price equally without losing any volume.
  # Disagreement holds surviving prices fixed, so this screen applies only
  # when solving or inverting the pricing equations.
  if (screen) {
    for (market in m$id[!is.na(m$size) & !m$outside]) {
      if (length(unique(p$owner[by_market[[market]]])) == 1L)
        stop("No finite retail equilibrium: single owner in market ", market,
             " without an outside good")
    }
  }
  categories <- which(live[buyers])
  rows <- unname(layout$rows[match(as.character(categories), names(layout$rows))])
  # Amortize the template map only on sizeable circular systems.
  compact <- !is.null(blocks) && length(categories) >= 128L
  if (compact) {
    source_plan <- .sc_recipe_index(a[categories, , drop = FALSE], e, rows, input, index)
    first_group <- which(!duplicated(source_plan))
    # Price primitives are shared. The actual contract IDs and buyers
    # remain indexed separately by k and j for each group.
    templates <- lapply(first_group, function(i)
      e[rows[[i]], c("input", "price", "tariff", "duty", "weight", "meanval"),
        drop = FALSE])
  }
  groups <- lapply(seq_along(categories), function(i) {
    g <- categories[i]
    j <- buyers[g]
    k <- rows[[i]]
    # A cost-based auction bid can lose volume when its input cost rises.
    # A simultaneous Bertrand price stays fixed in the same deviation.
    if (screen && !j %in% auction && all(e$conduct[k] == "posted")) {
      suppliers <- input[k]
      firms <- p$owner[suppliers]
      if (length(unique(firms)) == 1L && .sc_captive_volume(chain, layout, j, k))
        stop("Unbounded posted profit with captive demand at market ",
             p$market[j], ", product ", p$id[j], ", category ", a$category[g])
      # Sharp only in the independent, single-use, positive-cost benchmark.
      n <- length(k)
      if (n > 1L && a$model[g] == "ces" && a$elasticity[g] <= n / (n - 1) &&
          all(p$cost[suppliers] > 0 | e$duty[k] > 0) && !anyDuplicated(firms) &&
          sum(live & p$owner %in% firms) == n &&
          !any(suppliers %in% c(final, buyers, input[setdiff(used, k)])))
        stop("No finite CES equilibrium at market ", p$market[j],
             ", product ", p$id[j], ": elasticity <= n/(n-1)")
    }
    if (compact) {
      recipe <- list(model = a$model[g], elasticity = a$elasticity[g], K = a$K[g],
                     signed = a$signed[g], requirement = a$requirement[g])
      return(list(cat = recipe, edges = templates[[source_plan[i]]], k = k, j = j))
    }
    list(cat = a[g, , drop = FALSE], edges = e[k, , drop = FALSE], k = k, j = j)
  })
  if (!compact) source_plan <- .sc_source_plan(groups, index)
  pool <- anyDuplicated(source_plan) > 0L
  auction_edges <- layout$auction_edges
  ycols <- layout$ycols
  qcols <- layout$qcols
  xcols <- layout$xcols
  profit_cols <- layout$profit_cols
  product_map <- layout$product_map
  edge_map <- layout$edge_map
  derivative_groups <- if (compact) first_group else seq_along(groups)
  if (!conditional) for (g in derivative_groups) {
    k <- groups[[g]]$k
    r <- which(!is.na(index[k]))
    cols <- unique(index[k[r]])
    dd <- matrix(0, length(k), length(cols))
    dd[cbind(r, match(index[k[r]], cols))] <- gross[k[r]]
    groups[[g]]$dd <- dd
  }
  if (compact) {
    amount <- as.double(a$requirement[categories])
    sources_for <- .sc_recipe_map(groups, source_plan, layout, amount, conditional)
    destination <- buyers[categories]
  }
  expand_rows <- function(values, cols, labels) {
    out <- matrix(0, length(labels), length(ids), dimnames = list(labels, ids))
    for (i in which(lengths(cols) > 0)) out[i, cols[[i]]] <- values[[i]]
    out
  }

  account <- function(z = z0, payments = NULL, awards = NULL, full = TRUE,
                      profits_only = FALSE, responses = FALSE) {
    if (conditional) profits_only <- TRUE
    names(z) <- ids
    w <- e$price
    w[variable] <- z[index[variable]]
    d <- w * gross + e$duty
    price <- y <- stats::setNames(numeric(nrow(p)), p$id)
    price[retail] <- z[seq_along(retail)]
    surplus <- stats::setNames(numeric(sum(!is.na(m$alpha))), m$id[!is.na(m$alpha)])
    dy <- dp <- lapply(lengths(ycols), numeric)
    h <- x <- stats::setNames(numeric(nrow(e)), e$id)
    unit <- p$cost
    if (compact) {
      batch <- sources_for(d, !profits_only)
      h[used] <- batch$h
      dh <- batch$dh
      # Include the Logit resource adjustment and preserve summation order.
      unit <- .Call(C_receipts, as.double(unit), seq_along(destination),
                    destination, batch$price, amount)
    } else {
      dh <- vector("list", nrow(e))
      if (pool) sources <- .sc_source_batch(groups, source_plan, d)
      for (g in seq_along(groups)) {
        group <- groups[[g]]
        k <- group$k
        j <- group$j
        src <- if (pool) sources[[g]] else .sc_source(group$cat, group$edges, d[k])
        h[k] <- src$h
        if (!profits_only) {
          local <- src$jacobian %*% group$dd
          for (r in seq_along(k)) dh[[k[r]]] <- local[r, ]
        }
        # Inclusive expenditure includes the real Logit adjustment exactly once.
        unit[j] <- unit[j] + group$cat$requirement * src$P
      }
    }
    for (market in names(by_market)) {
      i <- by_market[[market]]
      b <- match(market, m$id)
      if (m$supply[b] == "auction2nd") {
        if (is.null(payments)) {
          result <- .market_auction(unit[i], p$delta[i], m$alpha[b], m$size[b],
                                    p$owner[i], m$outside[b])
          price[i] <- result$price
          # A bilateral negotiation takes bids and payments as given,
          # as in the linked auction equations. Posted offers instead
          # enter the cost-based auction allocation and payment rule.
          if (!profits_only) {
            cols <- ycols[[i[1L]]]
            du <- matrix(0, length(i), length(cols))
            for (k in auction_edges[[market]]) {
              r <- match(output[k], i)
              cidx <- match(index[k], cols)
              du[r, cidx] <- du[r, cidx] + h[k] * gross[k]
            }
            wins <- result$dq %*% du
            paid <- result$dp %*% du
            for (r in seq_along(i)) {
              dy[[i[r]]] <- wins[r, ]
              dp[[i[r]]] <- paid[r, ]
            }
          }
        } else {
          # Under disagreement the available set changes. Keep surviving
          # payments fixed and redistribute wins. Within an agreement
          # deviation, both wins and payments stay at their current levels.
          price[i] <- payments[p$id[i]]
          result <- if (is.null(awards))
            .market_bertrand(unit[i], p$delta[i], m$alpha[b], m$size[b], m$outside[b])
          else list(q = awards[p$id[i]], surplus = NA_real_)
        }
      } else {
        nested <- m$demand[b] == "logit_nests"
        result <- .market_bertrand(price[i], p$delta[i], m$alpha[b], m$size[b],
                                    m$outside[b], if (nested) p$nest[i],
                                    if (nested) p$sigma[i])
        if (!profits_only) for (r in seq_along(i)) dy[[i[r]]] <- result$dq[r, ]
      }
      y[i] <- result$q
      surplus[market] <- result$surplus
    }
    offset <- chain$surplus_offset
    if (length(offset)) {
      common <- intersect(names(surplus), names(offset))
      surplus[common] <- surplus[common] + offset[common]
    }
    if (!is.null(blocks)) {
      cleared <- .sc_clear(blocks, h, y, keep_systems = !profits_only)
      q <- cleared$q
      x <- cleared$x
    } else {
      q <- y
      if (!profits_only) {
        dq <- lapply(lengths(qcols), numeric)
        dx <- vector("list", nrow(e))
        for (i in final) dq[[i]][product_map[[i]]$yq] <- dy[[i]]
      }
      for (k in upstream) {
        i <- input[k]
        j <- output[k]
        x[k] <- h[k] * q[j]
        if (!profits_only) {
          map <- edge_map[[k]]
          flow <- numeric(length(xcols[[k]]))
          flow[map$qx] <- h[k] * dq[[j]]
          flow[map$hx] <- flow[map$hx] + dh[[k]] * q[j]
          dx[[k]] <- flow
          dq[[i]][map$xq] <- dq[[i]][map$xq] + flow
        }
        q[i] <- q[i] + x[k]
      }
    }

    # Direct price receipts equal volume. The sourcing envelope gives
    # q_j * d(unit_j) = sum_e x_e * d(delivered_e) for buyer j.
    profit <- price * y - unit * q
    if (length(used))
      profit <- .Call(C_receipts, profit, used, input, as.double(w), as.double(x))
    profits <- tapply(profit, p$owner, sum)
    profits <- stats::setNames(as.numeric(profits), names(profits))
    if (conditional) {
      state <- list(quantities = q, flows = x, final = y, product_profits = profit,
                    profits = profits, delivered = stats::setNames(d[used], e$id[used]),
                    duties = (d - w) * x, surplus = surplus)
      if (length(auction)) state$payments <- price[auction]
      if (!is.null(blocks)) state$productivity <- cleared$diagnostics
      return(state)
    }
    if (profits_only) return(profits)

    if (!is.null(blocks)) {
      slopes <- .sc_circular_slopes(blocks, cleared, layout, h, dh,
                                    expand_rows(dy, ycols, p$id),
                                    expand_rows(dp, ycols, p$id),
                                    price, unit, w, gross, y, full)
      seller <- slopes$seller
      buyer <- slopes$buyer
      volume <- slopes$volume
    } else {
      derivative <- lapply(lengths(profit_cols), numeric)
      for (i in which(lengths(qcols) > 0)) {
        map <- product_map[[i]]
        v <- -unit[i] * dq[[i]]
        r <- map$yq
        v[r] <- price[i] * dy[[i]] + v[r] + y[i] * dp[[i]]
        derivative[[i]][map$qp] <- v
      }
      volume <- numeric(length(ids))
      volume[seq_along(retail)] <- y[retail]
      for (k in used) {
        i <- input[k]
        j <- output[k]
        map <- edge_map[[k]]
        r <- map$xp
        derivative[[i]][r] <- derivative[[i]][r] + w[k] * dx[[k]]
        s <- index[k]
        if (!is.na(s)) {
          volume[s] <- volume[s] + x[k]
          r <- map$cost
          derivative[[j]][r] <- derivative[[j]][r] - x[k] * gross[k]
        }
      }
      seller <- buyer <- numeric(length(ids))
      for (i in which(lengths(profit_cols) > 0)) {
        map <- product_map[[i]]
        r <- profit_cols[[i]][map$seller]
        seller[r] <- seller[r] + derivative[[i]][map$seller]
        if (length(map$buyer)) {
          r <- profit_cols[[i]][map$buyer]
          buyer[r] <- buyer[r] + derivative[[i]][map$buyer]
        }
      }
    }
    gradient <- stats::setNames(volume + seller, ids)
    state <- list(quantities = q, flows = x, final = y, product_profits = profit,
         profits = profits,
         surplus = surplus, delivered = stats::setNames(d[used], e$id[used]),
         duties = (d - w) * x, prices = z, gradient = gradient,
         residual = gradient / volume)
    if (!is.null(blocks)) {
      state$productivity <- cleared$diagnostics
      if (responses) {
        state$dy <- expand_rows(dy, ycols, p$id)
        state$requirements <- h
      }
      if (full) {
        state$dq <- slopes$dq
        state$dx <- slopes$dx
      }
    } else if (full) {
      state$dq <- expand_rows(dq, qcols, p$id)
      state$dx <- expand_rows(dx, xcols, e$id)
    }
    if (length(auction)) state$payments <- price[auction]
    if (length(negotiated) && agreements) {
      state$buyer_derivative <- stats::setNames(buyer[bilateral], ids[bilateral])
    }
    state
  }

  evaluate <- account
  if (length(negotiated) && agreements) {
    # One contract per bargaining edge. Removing it cannot introduce any
    # controls. Compile each disagreement graph once, without nested bargaining.
    fallback <- lapply(e$id[negotiated], function(id) {
      tryCatch({
        failed <- .sc_edit(chain, disconnect = id)
        .sc_game(failed, agreements = FALSE, certify = certify)
      }, error = function(err)
        stop("Disagreement on ", id, ": ", conditionMessage(err), call. = FALSE))
    })
    evaluate <- function(z = z0, full = TRUE) {
      state <- account(z, full = full)
      parties <- data.frame(id = e$id[negotiated], power = e$power[negotiated],
                            supplier = owner[bilateral], buyer = p$owner[output[negotiated]],
                            supplier_fallback = 0, buyer_fallback = 0)
      for (i in seq_along(fallback)) {
        other <- fallback[[i]]
        # All surviving prices stay fixed, including other negotiated prices.
        pi0 <- tryCatch(
          other$account(state$prices[names(other$start)], state$payments, profits_only = TRUE),
          error = function(err) stop("Disagreement on ", parties$id[i], ": ",
                                    conditionMessage(err), call. = FALSE))
        parties$supplier_fallback[i] <- pi0[[parties$supplier[i]]]
        parties$buyer_fallback[i] <- pi0[[parties$buyer[i]]]
      }
      state$bargaining <- .sc_gains(parties, state, bilateral)
      state$residual[bilateral] <- state$bargaining$residual
      state
    }
  }
  # A one-product owner selling its entire output at a single price has
  # fixed unit cost under a unilateral deviation. With simultaneous posted
  # prices, buyers' output stays fixed too, except for cost-based auctions.
  # Recompute only their affected input choices. All other portfolios use
  # the full game, including dual-use products and negotiated sales.
  delivered_row <- match(seq_len(nrow(e)), used)
  local_trials <- function(fit) {
    if (!is.null(blocks)) return(function(i) NULL)
    unit <- p$cost
    for (group in groups) {
      j <- group$j
      s <- .sc_source(group$cat, group$edges, fit$delivered[delivered_row[group$k]])
      unit[j] <- unit[j] + group$cat$requirement * s$P
    }
    unique_owner <- !(duplicated(p$owner) | duplicated(p$owner, fromLast = TRUE))
    sales <- split(used, input[used])
    locations <- layout$locations
    sellers <- c(retail, input[first])
    function(i) {
      if (length(i) != 1L || i > length(sellers)) return(NULL)
      j <- sellers[i]
      if (!unique_owner[j]) return(NULL)
      k <- sales[[as.character(j)]]
      if (i <= length(retail)) {
        if (length(k)) return(NULL)
        market <- p$market[j]
        a <- by_market[[market]]
        b <- match(market, m$id)
        r <- match(j, a)
        price <- fit$prices[match(a, retail)]
        nested <- m$demand[b] == "logit_nests"
        return(function(w) {
          price[r] <- w
          y <- .market_bertrand(price, p$delta[a], m$alpha[b], m$size[b],
                                 m$outside[b], if (nested) p$nest[a], if (nested) p$sigma[a])
          c((w - unit[j]) * y$q[r], y$q[r] + (w - unit[j]) * y$dq[r, r])
        })
      }
      if (j %in% final || any(output[k] %in% auction) ||
          anyNA(index[k]) || any(index[k] != i)) return(NULL)
      function(w) {
        quantity <- slope <- 0
        for (edge in k) {
          group <- groups[[locations[edge]]]
          r <- match(edge, group$k)
          d <- fit$delivered[delivered_row[group$k]]
          d[r] <- w * gross[edge] + e$duty[edge]
          s <- .sc_source(group$cat, group$edges, d)
          q <- fit$quantities[group$j]
          quantity <- quantity + s$h[r] * q
          slope <- slope + s$jacobian[r, r] * gross[edge] * q
        }
        c((w - unit[j]) * quantity, quantity + (w - unit[j]) * slope)
      }
    }
  }
  # Only use the reduction on uniformly certified games. Auction outcomes
  # can change with quotes, so retain their full accounting path.
  reduced <- if (!is.null(blocks) && certify && !length(auction))
    function(fit) .sc_reduced_trials(chain, layout, groups, fit, source_plan)
  list(layout = layout, evaluate = evaluate, account = account, local_trials = local_trials,
       reduced_trials = reduced, source_plan = source_plan, delivered_row = delivered_row,
       start = z0, owner = owner, groups = groups,
       index = index, retail = retail, auction = auction, quotes = quotes, negotiated = negotiated,
       bilateral = bilateral)
}

.sc_gains <- function(b, state, bilateral) {
  # The failed contract has no price in its own disagreement state, so
  # derivatives of gains equal the two owner derivatives under agreement.
  b$supplier_gain <- state$profits[b$supplier] - b$supplier_fallback
  b$buyer_gain <- state$profits[b$buyer] - b$buyer_fallback
  b$supplier_derivative <- state$gradient[bilateral]
  b$buyer_derivative <- state$buyer_derivative[names(state$prices)[bilateral]]
  b$log_nash <- -Inf
  ok <- b$supplier_gain > 0 & b$buyer_gain > 0
  b$log_nash[ok] <- (1 - b$power[ok]) * log(b$supplier_gain[ok]) +
    b$power[ok] * log(b$buyer_gain[ok])
  # Cross multiplication permits trial values outside the participation
  # region. Only strictly positive gains can pass the final checks.
  b$residual <- ((1 - b$power) * b$buyer_gain * b$supplier_derivative +
                 b$power * b$supplier_gain * b$buyer_derivative) /
    (state$flows[b$id] * (abs(b$supplier_gain) + abs(b$buyer_gain)))
  b
}

# Conditional accounting deliberately excludes the strategic search and
# its disagreement problems. Supplied quotes may fail those stronger tests.
chain_flows <- function(spec) {
  if (!inherits(spec, "SupplyChainDAG") || isTRUE(spec$estimate))
    stop("Supply a network with specified costs and demand")
  game <- .sc_game(.sc_rebuild(spec), agreements = FALSE, conditional = TRUE)
  game$account()
}

.sc_evaluate <- function(chain) .sc_game(chain)$evaluate()

# Probe both sides of each buyer's indifference point. A locally concave
# uniform quote can miss a profitable jump to a different set of buyers.
.sc_trials <- function(game, fit, i) {
  w <- fit$prices[i]
  trials <- w * c(1e-5, .25, .5, .9, 1.1, 2, 4, 20)
  # Equivalent groups share the entire price grid. Their quantities still
  # enter every deviation, with each buyer's requirement and tax wedges.
  affected <- game$layout$affected[[as.character(i)]]
  affected <- affected[!duplicated(game$source_plan[affected])]
  for (g in affected) {
    group <- game$groups[[g]]
    r <- which(game$index[group$k] == i)
    if (!length(r)) next
    e <- group$edges
    d <- fit$delivered[game$delivered_row[group$k]]
    slope <- group$cat$elasticity
    if (group$cat$model == "logit") {
      pivot <- d[-r] + (e$meanval[r] - e$meanval[-r]) / slope
      grid <- c(d[r] - 6 / slope, d[r] + 6 / slope, pivot,
                pivot - 2 / slope, pivot + 2 / slope)
    } else {
      pivot <- d[-r] * (e$weight[r] / e$weight[-r])^(1 / (slope - 1))
      grid <- c(pivot, .9 * pivot, 1.1 * pivot)
    }
    trials <- c(trials, (grid - e$duty[r]) * (1 - e$tariff[r]))
  }
  unique(trials[is.finite(trials) & trials > 0])
}

.sc_checks <- function(game, fit, gain_tol) {
  z <- fit$prices
  unilateral <- setdiff(seq_along(z), game$bilateral)
  portfolios <- split(unilateral, game$owner[unilateral])
  probes <- game$local_trials(fit)
  if (!is.null(game$reduced_trials) && length(portfolios) &&
      all(fit$productivity$rcond > 1e-8) && all(fit$productivity$margin > 1e-8))
    probes <- game$reduced_trials(fit)
  deviations <- lapply(names(portfolios), function(firm) {
    idx <- portfolios[[firm]]
    probe <- probes(idx)
    base <- fit$profits[[firm]]
    best <- list(gain = 0, controls = z[idx], tolerance = gain_tol * max(1, abs(base)))
    trial <- function(values) {
      point <- if (!is.null(probe)) probe(values)
      if (is.null(point)) {
        new <- z
        new[idx] <- values
        state <- game$account(new, full = FALSE)
        gain <- state$profits[[firm]] - base
        gradient <- state$gradient[idx]
      } else {
        gain <- point[[1L]] - base
        gradient <- point[[2L]]
      }
      if (gain > best$gain) {
        best$gain <<- gain
        best$controls <<- stats::setNames(values, names(z)[idx])
      }
      gradient
    }
    hessian <- matrix(0, length(idx), length(idx))
    for (j in seq_along(idx)) {
      values <- z[idx]
      step <- values[j] * 1e-5
      values[j] <- values[j] + step
      high <- trial(values)
      values[j] <- values[j] - 2 * step
      hessian[, j] <- (high - trial(values)) / (2 * step)
      # A second peak may beat the incumbent even when all grid points
      # lose money. Refine each bracketed local maximum of owner profit.
      gradient_at <- function(w) {
        values[j] <- w
        trial(values)[j]
      }
      grid <- sort(unique(c(z[idx[j]], .sc_trials(game, fit, idx[j]))))
      slope <- vapply(grid, gradient_at, numeric(1))
      left <- seq_len(length(grid) - 1L)
      peaks <- left[slope[left] > 0 & slope[left + 1L] < 0]
      for (k in peaks) {
        if (z[idx[j]] %in% grid[k + 0:1]) next
        peak <- stats::uniroot(gradient_at, grid[k + 0:1], f.lower = slope[k],
                              f.upper = slope[k + 1L], tol = 1e-9)
        gradient_at(peak$root)
      }
    }
    if (length(idx) > 1L) {
      for (scale in c(.1, .5, 1.5, 4)) trial(z[idx] * scale)
      for (j in seq_along(idx)) {
        mixed <- rep(.5, length(idx))
        mixed[j] <- 2
        trial(z[idx] * mixed)
        trial(z[idx] / mixed)
      }
    }
    best$curvature <- max(eigen((hessian + t(hessian)) / 2, symmetric = TRUE,
                                only.values = TRUE)$values)
    best
  })
  names(deviations) <- names(portfolios)
  deviations
}

.sc_solve <- function(chain, tol = 1e-7, gain_tol = 1e-7, maxit = 100L,
                      solver = "newton", warm_start = TRUE, .starts = NULL) {
  if (!is.logical(warm_start) || length(warm_start) != 1L || is.na(warm_start))
    stop("warm_start must be TRUE or FALSE")
  if (!is.character(solver) || length(solver) != 1L ||
      !solver %in% c("newton", "broyden", "BB", "fixed_point"))
    stop("Choose solver from newton, broyden, BB or fixed_point")
  positive <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x > 0
  if (!positive(tol) || !positive(gain_tol) || !positive(maxit) || maxit != floor(maxit))
    stop("Supply positive finite tol, gain_tol and a positive integer maxit")
  game <- .sc_game(chain, screen = TRUE)
  evaluate <- game$evaluate
  # The graph carries solved prices forward, including dormant quotes.
  # Keep the original anchors separately for a genuinely cold retry.
  initial <- game$start
  supplier <- c(chain$products$id[game$retail],
                chain$edges$input[c(game$layout$first, game$negotiated)])
  idx <- match(names(initial), names(.starts$initial))
  reused <- !is.na(idx) & .starts$supplier[idx] == supplier &
    .starts$solved[idx] == initial
  if (any(reused)) initial[reused] <- .starts$initial[idx[reused]]
  warm <- warm_start && any(reused)
  evaluations <- 0L
  residual <- function(log_prices) {
    evaluations <<- evaluations + 1L
    evaluate(exp(log_prices), full = FALSE)$residual
  }
  errors <- character()
  # Apply the full economic acceptance tests to each candidate. A rejected
  # warm solution never becomes the initial state of the next step.
  checked <- function(z) {
    fit <- evaluate(z)
    if (any(!is.finite(fit$residual)) || any(abs(fit$residual) > tol))
      stop("Rejected root: final simultaneous residual exceeded tolerance")
    bargaining <- .sc_check_agreements(game, fit, gain_tol, tol)
    deviations <- .sc_checks(game, fit, gain_tol)
    curvature <- vapply(deviations, function(d) d$curvature, numeric(1))
    for (firm in names(deviations)) {
      dev <- deviations[[firm]]
      if (dev$gain > dev$tolerance)
        stop("Rejected root: profitable deviation for ", firm, ", gain ", signif(dev$gain, 7),
             " at ", paste(names(dev$controls), signif(dev$controls, 7), collapse = ", "),
             ", tolerance ", signif(dev$tolerance, 4))
      if (dev$curvature > tol)
        stop("Rejected root: positive own-profit curvature for ", firm)
    }
    list(fit = fit, bargaining = bargaining, deviations = deviations,
         curvature = curvature, prices = z)
  }
  solve_at <- function(start, scales) {
    if (!length(start)) return(checked(start))
    for (scale in scales) {
      root <- tryCatch(.sc_root(log(start * scale), residual, solver, tol, maxit),
                       error = identity)
      if (inherits(root, "error")) {
        errors <<- c(errors, conditionMessage(root))
      } else if (all(is.finite(root$fvec)) && max(abs(root$fvec)) <= tol) {
        return(checked(exp(root$x)))
      } else {
        errors <<- c(errors, root$message)
      }
    }
    stop("Simultaneous pricing solver failed: ", paste(unique(errors), collapse = " / "))
  }
  source <- if (warm) "previous" else "specified"
  scales <- c(1, 1.5, .6)
  if (warm && !identical(game$start, initial)) {
    candidate <- tryCatch(solve_at(game$start, 1), error = identity)
    if (inherits(candidate, "error")) {
      if (!length(errors)) errors <- conditionMessage(candidate)
      source <- "cold_retry"
      candidate <- solve_at(initial, scales)
    }
  } else candidate <- solve_at(initial, scales)
  z <- candidate$prices
  fit <- candidate$fit
  bargaining <- candidate$bargaining
  deviations <- candidate$deviations
  curvature <- candidate$curvature
  # Retain initial anchors during temporary disconnection or integration.
  # Internal valuations and auction payments are never strategic controls.
  idle <- which(!names(.starts$initial) %in% names(initial))
  fit$starts <- list(initial = c(initial, .starts$initial[idle]),
                     solved = c(z, .starts$solved[idle]),
                     supplier = c(supplier, .starts$supplier[idle]))
  chain$products$price[game$retail] <- z[seq_along(game$retail)]
  quote <- match(chain$edges$control, game$quotes)
  update <- !is.na(quote) & chain$edges$conduct == "posted"
  chain$edges$price[update] <- z[length(game$retail) + quote[update]]
  chain$edges$price[game$negotiated] <- z[game$bilateral]
  if (length(game$auction)) {
    chain$products$price[game$auction] <- fit$payments
    fit$prices <- c(z, stats::setNames(fit$payments, paste0("retail:", names(fit$payments))))
  }
  attr(chain, "pricing_layout") <- NULL
  fit$layout <- game$layout
  fit$chain <- chain
  fit$diagnostics <- list(status = "candidate", max_residual = max(0, abs(fit$residual)),
                          curvature = curvature, deviations = deviations, bargaining = bargaining,
                          tol = tol, gain_tol = gain_tol, retries = errors,
                          solver = solver, evaluations = evaluations,
                          start = source, warm_controls = if (warm) sum(reused) else 0L)
  fit$diagnostics$productivity <- fit$productivity
  fit
}

.sc_check_agreements <- function(game, fit, gain_tol, tol) {
  b <- fit$bargaining
  if (!length(game$bilateral)) return(list())
  if (any(!is.finite(b$log_nash)))
    stop("Rejected root: bargaining requires positive gains for both parties on ",
         paste(b$id[!is.finite(b$log_nash)], collapse = ", "))
  checks <- lapply(seq_along(game$bilateral), function(j) {
    i <- game$bilateral[j]
    z <- fit$prices
    w <- z[i]
    # The fallback for j is unchanged throughout this one-contract search.
    probe <- function(value) {
      z[i] <- value
      row <- .sc_gains(b[j, , drop = FALSE], game$account(z, fit$payments, fit$final,
                                                             full = FALSE), i)
      slope <- (1 - row$power) * row$supplier_derivative / row$supplier_gain +
        row$power * row$buyer_derivative / row$buyer_gain
      c(row$log_nash, slope)
    }
    # Differentiate the analytic log slope within the participation interval.
    step <- 1e-5 * w
    repeat {
      left <- probe(w - step)
      right <- probe(w + step)
      if (all(is.finite(c(left, right)))) break
      step <- step / 2
      if (step < w * 1e-12)
        stop("Unable to check interior bargaining curvature for ", b$id[j])
    }
    curvature <- (right[2] - left[2]) / (2 * step)
    grid <- .sc_trials(game, fit, i)
    trial <- c(w, w - step, w + step, grid)
    values <- c(b$log_nash[j], left[1], right[1],
                vapply(grid, function(value) probe(value)[1], numeric(1)))
    best <- which.max(values)
    gain <- values[best] - b$log_nash[j]
    if (gain > gain_tol)
      stop("Rejected root: higher Nash objective for ", b$id[j], " at ", trial[best])
    if (curvature > tol)
      stop("Rejected root: positive Nash curvature for ", b$id[j])
    list(gain = gain, price = trial[best], tolerance = gain_tol, curvature = curvature)
  })
  stats::setNames(checks, b$id)
}
