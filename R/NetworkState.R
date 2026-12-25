# The two-tier special case has one contract per physical unit. Compile in
# edge order, then scatter each equilibrium back to the original product IDs.
.network_fit <- function(chain, obs, constrain, options) {
  controls <- intersect(names(options), c("tol", "gain_tol", "maxit"))
  control <- options[controls]
  options <- options[setdiff(names(options), controls)]
  allowed <- c("variant", "chain_level", "retailer_objective", "sigma",
    "nest_constraint", "supplier_missing", "control.equ", "control.slopes",
    "normIndex", "priceOutside", "priceStartUp", "priceStartDown", "isMax",
    "trade", "tariffPre", "quotaPre")
  bad <- setdiff(names(options), allowed)
  if (length(bad)) stop("Unknown two-tier options: ", paste(bad, collapse = ", "))
  trade <- options$trade
  if (is.null(trade)) trade <- FALSE
  if (!is.logical(trade) || length(trade) != 1L || is.na(trade))
    stop("trade must be TRUE or FALSE")
  if (!trade && any(c("tariffPre", "quotaPre") %in% names(options)))
    stop("Baseline policies require trade = TRUE")
  args <- options[setdiff(names(options), c("trade", "tariffPre", "quotaPre"))]
  model <- .network_estimate(chain, obs, constrain, args)
  if (trade) model <- .network_policy_init(model, options$tariffPre, options$quotaPre)
  state <- .network_state(chain, model)
  new("SupplyChainFit", spec = list(id = "supply_chain"), model = state,
      parameters = list(options = options, control = control),
      observed = list(graph = chain, observations = obs, constrain = constrain),
      diagnostics = c(state$diagnostics, list(
        calibration = attr(model, "vertical_bargaining"),
        sparse = attr(model, "vertical_sparse"),
        nesting = attr(model@down, "vertical_nesting")$mode,
        nesting_identification = attr(model@down, "vertical_identification"))))
}

.network_state <- function(chain, model, previous = NULL, cumulative = NULL) {
  pre <- is.null(previous)
  e <- chain$edges
  p <- chain$products
  u <- match(e$input, p$id)
  d <- match(e$output, p$id)
  market <- which(!is.na(chain$markets$size))
  active <- .vertical_active_subset(model, pre)
  prices <- if (pre) list(up = model@up@pricePre, down = model@down@pricePre) else
    list(up = model@up@pricePost, down = model@down@pricePost)
  costs <- calcMC(model, pre)
  ps <- calcProducerSurplus(model, pre)
  flows <- stats::setNames(as.numeric(calcQuantities(model, pre)), e$id)
  q <- y <- profit <- stats::setNames(numeric(nrow(p)), p$id)
  q[u] <- q[d] <- y[d] <- flows
  profit[u] <- ps$up
  profit[d] <- ps$down
  p$cost[u] <- costs$up
  p$cost[d] <- costs$down
  p$price[d] <- prices$down
  p$owner[u] <- if (pre) model@up@ownerPre else model@up@ownerPost
  p$owner[d] <- if (pre) model@down@ownerPre else model@down@ownerPost
  p$active[u] <- p$active[d] <- e$active <- active
  e$conduct <- ifelse(p$owner[u] == p$owner[d], "internal", "bargain")
  e$power <- attr(model, "vertical_bargaining")$weight
  policy <- .vertical_policy_state(model)
  taxes <- list(up = rep(0, nrow(e)), down = rep(0, nrow(e)))
  if (!is.null(policy)) taxes <- if (pre) policy$tariffPre else policy$tariffPost
  e$tariff <- taxes$up
  e$price <- prices$up * (1 - taxes$up)
  down <- model@down
  alpha <- -down@slopes$alpha
  auction <- model@supplyDown == "2nd"
  nested <- methods::is(down, "LogitNests")
  chain$markets$alpha[market] <- alpha
  chain$markets$demand[market] <- if (nested) "logit_nests" else "logit"
  chain$markets$supply[market] <- if (auction) "auction2nd" else "bertrand"
  if (nested) {
    p$nest[d] <- as.character(down@nests)
    # Supplied singleton scales are immaterial until a new product enters.
    if (all(is.na(p$sigma[d]))) p$sigma[d] <- down@slopes$sigma[p$nest[d]]
  }

  # Network utilities use a zero outside utility. Linked auctions evaluate
  # bids at wholesale price plus the cumulative change in processing cost.
  # Absorb the fitted cost level and the linked numeraire into quality.
  p$delta[d] <- down@slopes$meanval + alpha * down@priceOutside
  if (auction) {
    adjustment <- 0
    if (!pre) {
      reference <- if (is.na(down@normIndex)) down@priceOutside else down@mcDelta[down@normIndex]
      adjustment <- down@mcDelta - reference
    }
    p$delta[d] <- p$delta[d] + alpha * (costs$down - adjustment)
  }
  chain$products <- p
  chain$edges <- e
  chain$estimate <- NULL
  chain$signed_cost_ids <- p$id[p$cost < 0]
  fixed <- model@chain_level != "full" || !is.null(policy)
  chain$linked_only <- fixed || !all(active)
  chain$live <- p$id[p$active]
  chain$used <- e$id[active]

  # Retain linked CV across promotions. On switching to general sourcing,
  # carry the difference between that baseline and current market surplus.
  surplus <- if (pre) 0 else sum(previous$surplus) - CV(model)
  if (pre || !fixed) {
    live <- d[active]
    size <- chain$markets$size[market]
    outside <- chain$markets$outside[market]
    current <- if (auction) {
      .market_auction((prices$up + costs$down)[active], p$delta[live], alpha, size,
                      p$owner[live], outside)
    } else {
      .market_bertrand(prices$down[active], p$delta[live], alpha, size, outside,
                       if (nested) p$nest[live], if (nested) p$sigma[live])
    }
    if (pre) surplus <- current$surplus
    chain$surplus_offset <- stats::setNames(surplus - current$surplus, chain$markets$id[market])
  }
  amounts <- function(tier) stats::setNames(ifelse(active,
    taxes[[tier]] * prices[[tier]] * flows, 0), e$id)
  negotiated <- active & e$conduct == "bargain"
  z <- stats::setNames(prices$down[active], paste0("retail:", e$output[active]))
  if (any(negotiated)) z <- c(z, stats::setNames(e$price[negotiated],
    paste0("bargain:", e$id[negotiated])))
  profits <- tapply(profit, p$owner, sum)
  list(chain = chain, kernel = model, policy = policy, cumulative = cumulative,
       quantities = q, flows = flows, final = y, product_profits = profit,
       profits = stats::setNames(as.numeric(profits), names(profits)),
       delivered = stats::setNames(as.numeric(prices$up), e$id),
       prices = z, surplus = stats::setNames(surplus, chain$markets$id[market]),
       duties = amounts("up"), retail_duties = amounts("down"),
       diagnostics = list(status = "solved", chain_level = model@chain_level,
                          variant = model@supplyDown))
}

.network_changes <- function(chain, changes, policy) {
  e <- chain$edges
  ids <- c(e$input, e$output)
  n <- nrow(e)
  for (key in intersect(names(changes), c("ownership", "costs", "tariff", "quota"))) {
    x <- changes[[key]]
    if (is.list(x)) next
    if (key %in% c("tariff", "quota")) {
      # A contract ID denotes the upstream tier, a final product its retailer.
      idx <- .sc_ids(names(x), c(e$id, e$output), key)
      if (!is.numeric(x) || anyDuplicated(c(e$id, e$output)))
        stop("Use tier lists for ambiguous policy IDs or supply numeric changes")
      if (is.null(policy)) stop("Enable policy with trade = TRUE")
      current <- policy[[paste0(key, "Post")]]
      v <- c(current$up, current$down)
      v[idx] <- x
      changes[[key]] <- list(up = v[seq_len(n)], down = v[n + seq_len(n)])
    } else if (key == "ownership") {
      p <- .network_owner_change(chain$products, x)
      changes$ownership <- list(up = p$owner[match(e$input, p$id)],
                                down = p$owner[match(e$output, p$id)])
    } else {
      idx <- .sc_ids(names(x), ids, key)
      if (any(!e$active[(idx - 1L) %% n + 1L])) stop("Inactive product in ", key)
      if (!is.numeric(x) || any(!is.finite(x))) stop("Invalid cost change")
      v <- numeric(2L * n)
      v[idx] <- x
      changes[[key]] <- list(up = v[seq_len(n)], down = v[n + seq_len(n)])
    }
  }
  if (is.character(changes$exit)) {
    idx <- match(changes$exit, c(e$id, ids))
    if (anyNA(idx)) stop("Unknown linked exit")
    changes$exit <- unique((idx - 1L) %% n + 1L)
  }
  changes
}

# Both the vector interface and graph execution advance the same equations.
.network_advance <- function(model, changes, cumulative, dots) {
  cumulative <- .vertical_step_costs(model, cumulative, changes$costs)
  active <- .vertical_exit_subset(model, changes$exit)
  model <- .network_policy_step(model, changes, active, cumulative)
  model <- .network_tier_step(model, changes$ownership, cumulative, active, dots)
  list(model = .vertical_attach_merger_metadata(model), cumulative = cumulative)
}

.network_general_step <- function(model, chain, policy, changes) {
  if (is.null(model)) return(TRUE)
  edits <- setdiff(names(changes), c("ownership", "costs", "exit", "tariff", "quota"))
  if (!length(edits) && (!is.null(policy) || is.null(changes$tariff))) return(FALSE)
  if (model@chain_level != "full" || !is.null(policy))
    stop("This model requires fixed sourcing links")
  if (is.list(changes$tariff) && !is.null(changes$tariff))
    stop("Enable policy with trade = TRUE for tier lists")
  TRUE
}

# Linked reports show missing prices for exited pairs. The general graph
# retains starting quotes even on dormant rows. Restore only those quotes,
# keeping both endpoints inactive so they cannot enter any equilibrium.
.network_rewire_chain <- function(chain, model) {
  exited <- !chain$edges$active
  if (any(exited)) {
    d <- match(chain$edges$output[exited], chain$products$id)
    chain$edges$price[exited] <- model@up@prices[exited]
    chain$products$price[d] <- model@down@prices[exited]
  }
  chain
}

.network_step <- function(state, changes, dots, control) {
  model <- state$kernel
  if (.network_general_step(model, state$chain, state$policy, changes)) {
    if (length(dots)) stop("Set network solver controls when calibrating")
    chain <- .sc_apply(.network_rewire_chain(state$chain, model), changes)
    return(do.call(.sc_solve, c(list(chain), control)))
  }
  if (isTRUE(state$advanced)) model <- .vertical_promote(model)
  changes <- .network_changes(state$chain, changes, state$policy)
  if (model@supplyDown == "bertrand" && model@chain_level != "wholesaler" &&
      model@down@shareInside == 1) {
    active <- .vertical_exit_subset(model, changes$exit)
    owners <- .vertical_resolve_owner(model, changes$ownership)
    if (length(unique(owners$down[active])) == 1L)
      stop("No finite retail equilibrium with a single owner and no outside good")
  }
  solved <- .network_advance(model, changes, state$cumulative, dots)
  post <- .network_state(state$chain, solved$model, state, solved$cumulative)
  post$advanced <- TRUE
  post
}
