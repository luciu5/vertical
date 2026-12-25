# Match by contract ID, since entry and removal can change the row order.
# An absent contract has missing owners. A dormant contract retains its
# endpoints, but is not part of the active production network.
.network_contracts <- function(chain, ids) {
  e <- chain$edges[match(ids, chain$edges$id), ]
  p <- chain$products
  up <- p$owner[match(e$input, p$id)]
  down <- p$owner[match(e$output, p$id)]
  active <- ids %in% chain$used
  integrated <- up == down
  valuation <- active & integrated & e$conduct != "internal"
  external <- active & !integrated & (e$conduct == "internal" |
    ids %in% chain$missing_external)
  conduct <- e$conduct
  conduct[valuation | external] <- NA_character_
  list(input = e$input, output = e$output, up = up, down = down,
       active = active, integrated = integrated, conduct = conduct,
       valuation = valuation, external = external)
}

.network_preview_rows <- function(before, after, step) {
  ids <- union(before$edges$id, after$edges$id)
  pre <- .network_contracts(before, ids)
  post <- .network_contracts(after, ids)
  entry <- !ids %in% before$edges$id
  changed <- !entry & ids %in% after$edges$id & pre$integrated != post$integrated
  data.frame(step = rep.int(step, length(ids)), edge = ids,
             input = replace(pre$input, entry, post$input[entry]),
             output = replace(pre$output, entry, post$output[entry]),
             upstream_pre = pre$up, downstream_pre = pre$down,
             upstream_post = post$up, downstream_post = post$down,
             active_pre = pre$active, active_post = post$active,
             integrated_pre = pre$integrated, integrated_post = post$integrated,
             newly_internal = changed & post$integrated,
             newly_external = changed & !post$integrated,
             conduct_pre = pre$conduct, conduct_post = post$conduct,
             missing_valuation = post$valuation, missing_external_terms = post$external,
             row.names = NULL)
}

.network_preview_chains <- function(object, scenario = NULL) {
  spec <- inherits(object, "SupplyChainDAG")
  if (is.null(scenario) && !spec && !is(object, "SupplyChainFit")) {
    results <- if (is(object, "CounterfactualPath")) object@results else list(object)
    if (!length(results) || !all(vapply(results, is, logical(1), "SupplyChainResult")))
      stop("Expected a supply-chain result or path")
    return(c(list(results[[1L]]@pre$chain), lapply(results, function(x) x@post$chain)))
  }

  # Simulate and preview both resume at the last solved state. A proposal
  # reports only its own steps, even when the history has several steps.
  if (spec) {
    if (isTRUE(object$estimate)) stop("Calibrate the supply chain before previewing ownership")
    chain <- .sc_rebuild(object)
    chain$external <- object$external
    model <- policy <- NULL
  } else {
    state <- chain_state(object)
    chain <- state$chain
    model <- state$kernel
    policy <- state$policy
    if (!is.null(model) && isTRUE(state$advanced)) model <- .vertical_promote(model)
  }
  if (is.null(scenario)) return(list(chain))
  .sc_validate_changes(scenario, policy)
  chains <- vector("list", length(scenario@steps) + 1L)
  chains[[1L]] <- chain
  for (i in seq_along(scenario@steps)) {
    changes <- scenario@steps[[i]]@changes
    if (.network_general_step(model, chain, policy, changes)) {
      if (!is.null(model)) chain <- .network_rewire_chain(chain, model)
      chain <- .sc_apply(chain, changes, preview = TRUE)
      model <- NULL
    } else {
      # Linked bargaining sets internal transfers under the specified
      # tier objective. Separation can require an unidentified pool.
      changes <- .network_changes(chain, changes, policy)
      post <- .vertical_resolve_owner(model, changes$ownership)
      active <- .vertical_exit_subset(model, changes$exit)
      internal <- post$up == post$down
      e <- chain$edges
      j <- match(chain$products$id, c(e$input, e$output))
      chain$products$owner <- as.character(c(post$up, post$down)[j])
      chain$products$active <- c(active, active)[j]
      chain$edges$active <- active
      chain$edges$conduct <- ifelse(internal, "internal", "bargain")
      chain$live <- chain$products$id[chain$products$active]
      chain$used <- e$id[active]
      if (model@chain_level != "retailer") {
        separating <- model@up@ownerPre == model@down@ownerPre & !internal
        missing <- !internal & !is.finite(e$power) &
          (separating | e$id %in% chain$missing_external)
        chain$missing_external <- e$id[missing]
      }
      model@up@ownerPre <- post$up
      model@down@ownerPre <- post$down
      model@down@subset <- active
    }
    chains[[i + 1L]] <- chain
  }
  chains
}

.network_preview <- function(object, scenario = NULL) {
  chains <- .network_preview_chains(object, scenario)
  if (length(chains) == 1L) {
    out <- .network_preview_rows(chains[[1L]], chains[[1L]], 0L)
  } else {
    rows <- lapply(seq_len(length(chains) - 1L), function(i) {
      .network_preview_rows(chains[[i]], chains[[i + 1L]], i)
    })
    out <- do.call(rbind, rows)
  }
  # Retain the linked reporting columns and inactive-product convention.
  if (!inherits(object, "SupplyChainDAG") && !is.null(chain_state(object, pre = is.null(scenario))$kernel)) {
    out$product <- out$edge
    for (stage in c("pre", "post")) {
      fields <- paste0(c("upstream_", "downstream_", "integrated_"), stage)
      out[!out[[paste0("active_", stage)]], fields] <- NA
    }
  }
  out
}
