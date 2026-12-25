# A rewiring step can cross the boundary between the linked and general
# equations. Retain the actual preceding state, including its pricing rule.
.network_stages <- function(object) {
  if (is(object, "SupplyChainFit")) list(pre = object@model)
  else list(pre = object@pre, post = object@post)
}

.network_summary <- function(object, market = NULL, edge = NULL, ...) {
  if (...length()) stop("Unsupported network summary argument")
  selected <- .network_selection(object, market, edge)
  states <- .network_stages(object)
  tables <- lapply(names(states), function(stage) {
    s <- states[[stage]]
    chain <- s$chain
    p <- chain$products
    e <- chain$edges
    m <- chain$markets
    p <- p[p$id %in% selected$products, ]
    e <- e[e$id %in% selected$edges, ]
    m <- m[m$id %in% selected$markets, ]
    products <- data.frame(stage = rep(stage, nrow(p)), market = p$market,
      product = p$id, owner = p$owner, active = p$id %in% chain$live,
      cost = p$cost, price = ifelse(p$id %in% chain$live, p$price, NA_real_),
      quantity = s$quantities[p$id], final = s$final[p$id],
      profit = s$product_profits[p$id], row.names = NULL)
    edges <- data.frame(stage = rep(stage, nrow(e)), edge = e$id, input = e$input,
      output = e$output, category = e$category, conduct = e$conduct,
      active = e$id %in% chain$used, price = ifelse(e$id %in% chain$used, e$price, NA_real_),
      delivered = s$delivered[e$id], flow = s$flows[e$id], duty = s$duties[e$id],
      row.names = NULL)
    markets <- data.frame(stage = rep(stage, nrow(m)), market = m$id, demand = m$demand,
      supply = m$supply, active_products = vapply(m$id, function(id)
        sum(products$market == id & products$active), integer(1)),
      profit = vapply(m$id, function(id) sum(products$profit[products$market == id]), numeric(1)),
      surplus = s$surplus[m$id], row.names = NULL)
    list(markets = markets, products = products, edges = edges)
  })
  combine <- function(key) do.call(rbind, lapply(tables, `[[`, key))
  fit <- if (is(object, "SupplyChainFit")) object else object@fit
  list(markets = combine("markets"), products = combine("products"),
       edges = combine("edges"), spec = fit@spec,
       diagnostics = if (is(object, "SupplyChainFit")) fit@diagnostics else object@post$diagnostics)
}

.network_check_state <- function(s, stage, level, tolerance, selected) {
  chain <- s$chain
  e <- chain$edges
  p <- chain$products
  if (!is.null(s$kernel)) {
    checks <- .vertical_checks(s$kernel, !isTRUE(s$advanced), level, tolerance)
    checks$stage <- stage
    ids <- e$id[e$id %in% selected$edges | e$output %in% selected$products]
    return(checks[is.na(checks$product) | checks$product %in% ids, ])
  }
  row <- function(check, product, value, message, threshold = tolerance) {
    ok <- is.finite(value) & if (check == "participation") value > 0 else value <= threshold
    data.frame(stage, check, product, value = as.numeric(value), tolerance = threshold,
               status = ifelse(ok, "pass", "fail"), message, row.names = NULL)
  }
  assess <- function() {
    game <- .sc_game(chain, certify = TRUE)
    fit <- game$evaluate()
    # General prices have two representations. Check shared quotes and
    # auction outcomes against the reported prices as well as the equations.
    retail <- p$id %in% selected$products & p$id %in% chain$live & !is.na(p$delta)
    contracts <- e$id %in% selected$edges & !is.na(game$index)
    chosen <- unique(c(which(retail[game$retail]), game$index[contracts]))
    rows <- list()
    compare <- function(check, id, x, y, message) {
      if (length(id)) row(check, id, abs(x - y) / pmax(1, abs(y)), message)
    }
    if (length(chosen)) {
      ids <- names(fit$prices)[chosen]
      rows$stationarity <- row("stationarity", ids, abs(fit$residual[chosen]),
                               "Simultaneous pricing residual")
      rows$prices <- compare("prices", ids, s$prices[ids], fit$prices[chosen], "Stored control")
    }
    rows$contracts <- compare("prices", e$id[contracts], e$price[contracts],
      fit$prices[game$index[contracts]], "Contract quote")
    auction <- intersect(names(fit$payments), selected$products)
    if (length(auction)) {
      rows$auction <- compare("auction", auction, p$price[match(auction, p$id)],
                              fit$payments[auction], "Expected payment")
      rows$payment <- compare("prices", auction, s$prices[paste0("retail:", auction)],
                              fit$payments[auction], "Stored payment")
    }
    rows$quantity <- compare("quantities", p$id[retail], s$final[p$id[retail]],
                             fit$final[p$id[retail]], "Final demand")
    used <- intersect(selected$edges, chain$used)
    rows$flows <- compare("flows", used, s$flows[used], fit$flows[used], "Input requirement")
    b <- fit$bargaining
    if (!is.null(b) && any(b$id %in% selected$edges)) {
      b <- b[b$id %in% selected$edges, ]
      rows$participation <- row("participation", b$id, pmin(b$supplier_gain, b$buyer_gain),
                                "Minimum bilateral gain", 0)
    }
    if (level == "full") {
      deviations <- .sc_checks(game, fit, tolerance)
      agreements <- .sc_check_agreements(game, fit, tolerance, tolerance)
      report <- function(items, ids, message) {
        for (id in intersect(names(items), ids)) {
          d <- items[[id]]
          rows[[length(rows) + 1L]] <<- rbind(
            row("curvature", id, d$curvature, message),
            row("deviation", id, d$gain, message, d$tolerance))
        }
      }
      report(deviations, game$owner[chosen], "Owner portfolio")
      report(agreements, selected$edges, "Bilateral log Nash objective")
    }
    result <- do.call(rbind, unname(rows))
    if (is.null(result)) return(row("activity", NA_character_, 0, "No active decisions"))
    result
  }
  tryCatch(assess(), error = function(err) {
    failure <- row("evaluation", NA_character_, NA_real_, conditionMessage(err))
    failure$status <- "error"
    failure
  })
}

.network_checks <- function(object, level = c("basic", "full"), tolerance = 1e-6,
                            market = NULL, edge = NULL, ...) {
  if (...length()) stop("Unsupported network equilibrium argument")
  level <- match.arg(level)
  if (!is.numeric(tolerance) || length(tolerance) != 1L || !is.finite(tolerance) ||
      tolerance <= 0) stop("Invalid tolerance")
  selected <- .network_selection(object, market, edge)
  states <- .network_stages(object)
  do.call(rbind, lapply(names(states), function(stage)
    .network_check_state(states[[stage]], stage, level, tolerance, selected)))
}

.network_diagnostics <- function(object, market = NULL, edge = NULL, ...) {
  if (...length()) stop("Unsupported network diagnostics argument")
  selected <- .network_selection(object, market, edge)
  ownership <- .network_preview(object)
  states <- .network_stages(object)
  bargaining <- lapply(names(states), function(stage) {
    b <- states[[stage]]$bargaining
    if (!is.null(b)) {
      b$stage <- stage
      b[b$id %in% selected$edges, ]
    }
  })
  list(checks = .network_checks(object, market = market, edge = edge),
       ownership = ownership[ownership$edge %in% selected$edges, ],
       products = .network_summary(object, market, edge)$products,
       bargaining = do.call(rbind, bargaining))
}
