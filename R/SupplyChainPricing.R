# Assemble the active game once. The graph order is for physical accounting,
# never for sequencing strategic decisions.
.sc_game <- function(chain, screen = FALSE, agreements = TRUE) {
  p <- chain$products
  e <- chain$edges
  m <- chain$markets
  a <- chain$categories
  live <- p$id %in% chain$live
  used <- which(e$id %in% chain$used)
  if (any(e$conduct[used] == "cournot"))
    stop("Joint Cournot clearing is unsupported. Use a conditional quantity game.")
  retail <- which(live & !is.na(p$delta))
  posted <- used[e$conduct[used] == "posted"]
  negotiated <- used[e$conduct[used] == "bargain"]
  variable <- c(posted, negotiated)
  quotes <- unique(e$control[posted])
  first <- posted[match(quotes, e$control[posted])]
  # Namespaces distinguish product prices from quote IDs.
  ids <- c(if (length(retail)) paste0("retail:", p$id[retail]),
           if (length(quotes)) paste0("posted:", quotes),
           if (length(negotiated)) paste0("bargain:", e$id[negotiated]))
  z0 <- stats::setNames(c(p$price[retail], e$price[c(first, negotiated)]), ids)
  input <- match(e$input, p$id)
  output <- match(e$output, p$id)
  owner <- c(p$owner[retail], p$owner[input[c(first, negotiated)]])
  index <- rep(NA_integer_, nrow(e))
  index[posted] <- length(retail) + match(e$control[posted], quotes)
  bilateral <- length(retail) + length(quotes) + seq_along(negotiated)
  index[negotiated] <- bilateral
  gross <- 1 / (1 - e$tariff)
  by_market <- split(retail, p$market[retail])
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
  buyers <- match(a$product, p$id)
  groups <- lapply(which(live[buyers]), function(g) {
    j <- buyers[g]
    k <- used[output[used] == j & e$category[used] == a$category[g]]
    if (screen && all(e$conduct[k] == "posted")) {
      suppliers <- input[k]
      firms <- p$owner[suppliers]
      if (length(unique(firms)) == 1L)
        stop("Unbounded posted profit with captive demand at market ",
             p$market[j], ", product ", p$id[j], ", category ", a$category[g])
      # Sharp only in the independent, single-use, positive-cost benchmark.
      n <- length(k)
      if (a$model[g] == "ces" && a$elasticity[g] <= n / (n - 1) &&
          all(p$cost[suppliers] > 0 | e$duty[k] > 0) && !anyDuplicated(firms) &&
          sum(live & p$owner %in% firms) == n &&
          !any(suppliers %in% c(retail, buyers, input[setdiff(used, k)])))
        stop("No finite CES equilibrium at market ", p$market[j],
             ", product ", p$id[j], ": elasticity <= n/(n-1)")
    }
    list(cat = a[g, , drop = FALSE], edges = e[k, , drop = FALSE], k = k, j = j)
  })
  # Downstream requirements reach a product before we propagate its own inputs.
  upstream <- used[order(match(p$market[output[used]], chain$order), decreasing = TRUE)]
  zeros <- function(rows) matrix(0, length(rows), length(ids), dimnames = list(rows, ids))
  dw <- zeros(e$id)
  dw[cbind(variable, index[variable])] <- 1
  dd <- gross * dw
  own <- outer(p$owner, owner, "==")

  account <- function(z = z0) {
    names(z) <- ids
    w <- e$price
    w[variable] <- z[index[variable]]
    d <- w * gross + e$duty
    price <- y <- stats::setNames(numeric(nrow(p)), p$id)
    price[retail] <- z[seq_along(retail)]
    surplus <- stats::setNames(numeric(sum(!is.na(m$alpha))), m$id[!is.na(m$alpha)])
    dy <- zeros(p$id)
    for (market in names(by_market)) {
      i <- by_market[[market]]
      b <- match(market, m$id)
      u <- p$delta[i] - m$alpha[b] * price[i]
      if (m$outside[b]) u <- c(0, u)
      s <- exp(u - max(u))
      inclusive <- max(u) + log1p(sum(s[-which.max(u)]))
      surplus[market] <- m$size[b] * inclusive / m$alpha[b]
      s <- s / sum(s)
      if (m$outside[b]) s <- s[-1L]
      y[i] <- m$size[b] * s
      dy[i, match(i, retail)] <- m$alpha[b] * y[i] *
        (matrix(s, length(i), length(i), byrow = TRUE) - diag(length(i)))
    }
    h <- x <- stats::setNames(numeric(nrow(e)), e$id)
    dh <- dx <- zeros(e$id)
    unit <- p$cost
    for (group in groups) {
      k <- group$k
      j <- group$j
      src <- .sc_source(group$cat, group$edges, d[k])
      h[k] <- src$h
      dh[k, ] <- src$jacobian %*% dd[k, , drop = FALSE]
      # Inclusive expenditure includes the real Logit adjustment exactly once.
      unit[j] <- unit[j] + group$cat$requirement * src$P
    }
    q <- y
    dq <- dy
    for (k in upstream) {
      i <- input[k]
      j <- output[k]
      x[k] <- h[k] * q[j]
      dx[k, ] <- h[k] * dq[j, ] + dh[k, ] * q[j]
      q[i] <- q[i] + x[k]
      dq[i, ] <- dq[i, ] + dx[k, ]
    }

    # Direct price receipts equal volume. The sourcing envelope gives
    # q_j * d(unit_j) = sum_e x_e * d(delivered_e) for buyer j.
    profit <- price * y - unit * q
    derivative <- price * dy - unit * dq
    for (k in used) {
      i <- input[k]
      j <- output[k]
      profit[i] <- profit[i] + w[k] * x[k]
      derivative[i, ] <- derivative[i, ] + w[k] * dx[k, ]
      derivative[j, ] <- derivative[j, ] - x[k] * dd[k, ]
    }
    volume <- as.vector(crossprod(dw, x))
    volume[seq_along(retail)] <- y[retail]
    gradient <- stats::setNames(volume + colSums(own * derivative), ids)
    profits <- tapply(profit, p$owner, sum)
    state <- list(quantities = q, flows = x, final = y, product_profits = profit,
         profits = stats::setNames(as.numeric(profits), names(profits)),
         surplus = surplus, delivered = stats::setNames(d[used], e$id[used]),
         duties = (d - w) * x, prices = z, gradient = gradient,
         residual = gradient / volume, dq = dq, dx = dx)
    if (length(negotiated) && agreements) {
      buyers <- p$owner[output[negotiated]]
      state$buyer_derivative <- colSums(outer(p$owner, buyers, "==") *
                                         derivative[, bilateral, drop = FALSE])
    }
    state
  }

  evaluate <- account
  if (length(negotiated) && agreements) {
    # One contract per bargaining edge. Removing it cannot introduce any
    # controls. Compile each disagreement graph once, without nested bargaining.
    fallback <- lapply(e$id[negotiated], function(id) {
      failed <- tryCatch(.sc_edit(chain, disconnect = id), error = function(err)
        stop("Disagreement on ", id, ": ", conditionMessage(err), call. = FALSE))
      .sc_game(failed, agreements = FALSE)
    })
    evaluate <- function(z = z0) {
      state <- account(z)
      parties <- data.frame(id = e$id[negotiated], power = e$power[negotiated],
                            supplier = owner[bilateral], buyer = p$owner[output[negotiated]],
                            supplier_fallback = 0, buyer_fallback = 0)
      for (i in seq_along(fallback)) {
        other <- fallback[[i]]
        # All surviving prices stay fixed, including other negotiated prices.
        pi0 <- other$account(state$prices[names(other$start)])$profits
        parties$supplier_fallback[i] <- pi0[[parties$supplier[i]]]
        parties$buyer_fallback[i] <- pi0[[parties$buyer[i]]]
      }
      state$bargaining <- .sc_gains(parties, state, bilateral)
      state$residual[bilateral] <- state$bargaining$residual
      state
    }
  }
  list(evaluate = evaluate, account = account, start = z0, owner = owner, groups = groups,
       index = index, retail = retail, quotes = quotes, negotiated = negotiated,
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

.sc_evaluate <- function(chain) .sc_game(chain)$evaluate()

# Probe both sides of each buyer's indifference point. A locally concave
# uniform quote can miss a profitable jump to a different set of buyers.
.sc_trials <- function(game, fit, i) {
  w <- fit$prices[i]
  trials <- w * c(1e-5, .25, .5, .9, 1.1, 2, 4, 20)
  for (group in game$groups) {
    r <- which(game$index[group$k] == i)
    if (!length(r)) next
    e <- group$edges
    d <- fit$delivered[e$id]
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
  deviations <- lapply(names(portfolios), function(firm) {
    idx <- portfolios[[firm]]
    base <- fit$profits[[firm]]
    best <- list(gain = 0, controls = z[idx], tolerance = gain_tol * max(1, abs(base)))
    trial <- function(values) {
      new <- z
      new[idx] <- values
      state <- game$account(new)
      gain <- state$profits[[firm]] - base
      if (gain > best$gain) {
        best$gain <<- gain
        best$controls <<- new[idx]
      }
      state$gradient[idx]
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

.sc_solve <- function(chain, tol = 1e-7, gain_tol = 1e-7, maxit = 100L) {
  positive <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x > 0
  if (!positive(tol) || !positive(gain_tol) || !positive(maxit) || maxit != floor(maxit))
    stop("Supply positive finite tol, gain_tol and a positive integer maxit")
  game <- .sc_game(chain, screen = TRUE)
  evaluate <- game$evaluate
  z <- game$start
  residual <- function(log_prices) evaluate(exp(log_prices))$residual
  errors <- character()
  if (length(z)) {
    scales <- c(1, 1.5, .6)
    for (scale in scales) {
      root <- tryCatch(nleqslv::nleqslv(log(z * scale), residual, method = "Newton",
                        control = list(ftol = tol / 10, maxit = maxit, stepmax = 2)),
                       error = identity)
      if (inherits(root, "error")) {
        errors <- c(errors, conditionMessage(root))
      } else if (all(is.finite(root$fvec)) && max(abs(root$fvec)) <= tol) {
        z <- exp(root$x)
        break
      } else {
        errors <- c(errors, root$message)
      }
    }
    if (length(errors) == length(scales))
      stop("Simultaneous pricing solver failed: ", paste(unique(errors), collapse = " / "))
  }
  fit <- evaluate(z)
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
  chain$products$price[game$retail] <- z[seq_along(game$retail)]
  quote <- match(chain$edges$control, game$quotes)
  update <- !is.na(quote) & chain$edges$conduct == "posted"
  chain$edges$price[update] <- z[length(game$retail) + quote[update]]
  chain$edges$price[game$negotiated] <- z[game$bilateral]
  fit$chain <- chain
  fit$diagnostics <- list(status = "candidate", max_residual = max(0, abs(fit$residual)),
                          curvature = curvature, deviations = deviations, bargaining = bargaining,
                          tol = tol, gain_tol = gain_tol, retries = errors)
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
      row <- .sc_gains(b[j, , drop = FALSE], game$account(z), i)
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
