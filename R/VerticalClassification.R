# Internal ownership classification for vertical bargaining models.

## Ownership vectors identify co-control through pairwise equality.  Keeping
## this operation in one place is important: comparing owner vectors directly
## confounds owner labels with the control relationships they encode.
.vertical_control_relation <- function(owner) {
  owner <- as.vector(owner)
  if (!length(owner)) return(matrix(logical(), nrow = 0L, ncol = 0L))
  outer(owner, owner, FUN = function(x, y) {
    !is.na(x) & !is.na(y) & x == y
  })
}

.vertical_cross_relation <- function(up, down) {
  up <- as.vector(up)
  down <- as.vector(down)
  if (!length(up) || !length(down)) {
    return(matrix(logical(), nrow = length(up), ncol = length(down)))
  }
  outer(up, down, FUN = function(x, y) {
    !is.na(x) & !is.na(y) & x == y
  })
}

.vertical_relation_delta <- function(pre, post, exclude_diagonal = FALSE) {
  ## Owner vectors are required to retain their market lengths by the existing
  ## simulation validator.  The dimension guard keeps this helper informative
  ## for direct/internal use without adding a new public ownership restriction.
  if (!identical(dim(pre), dim(post))) {
    stop("pre- and post-counterfactual ownership must describe the same products")
  }
  pre <- !is.na(pre) & pre
  post <- !is.na(post) & post
  new <- !pre & post
  lost <- pre & !post
  if (exclude_diagonal) {
    diag(new) <- FALSE
    diag(lost) <- FALSE
  }
  list(
    new = new,
    lost = lost,
    changed = any(new | lost, na.rm = TRUE)
  )
}

.vertical_pair_endpoints <- function(pairs) {
  if (!length(pairs)) return(logical())
  if (!nrow(pairs)) return(logical(nrow(pairs)))
  rowSums(pairs, na.rm = TRUE) > 0 | colSums(pairs, na.rm = TRUE) > 0
}

.vertical_classify_ownership <- function(owner_pre_up, owner_post_up,
                                         owner_pre_down, owner_post_down) {
  owners <- list(owner_pre_up, owner_post_up, owner_pre_down, owner_post_down)
  if (any(vapply(owners, is.matrix, logical(1)))) {
    stop("hybrid merger classification requires ownership vectors, not matrices")
  }
  up_pre <- .vertical_control_relation(owner_pre_up)
  up_post <- .vertical_control_relation(owner_post_up)
  down_pre <- .vertical_control_relation(owner_pre_down)
  down_post <- .vertical_control_relation(owner_post_down)
  cross_pre <- .vertical_cross_relation(owner_pre_up, owner_pre_down)
  cross_post <- .vertical_cross_relation(owner_post_up, owner_post_down)

  ## A same-tier merger is a new co-control pair.  Diagonal entries represent
  ## a product controlling itself, and therefore are never merger pairs.
  up_delta <- .vertical_relation_delta(up_pre, up_post,
    exclude_diagonal = TRUE)
  down_delta <- .vertical_relation_delta(down_pre, down_post,
    exclude_diagonal = TRUE)
  cross_delta <- .vertical_relation_delta(cross_pre, cross_post)
  upstream_horizontal <- any(up_delta$new, na.rm = TRUE)
  downstream_horizontal <- any(down_delta$new, na.rm = TRUE)
  horizontal <- upstream_horizontal || downstream_horizontal
  vertical <- any(cross_delta$new, na.rm = TRUE)
  hybrid <- horizontal && vertical

  ## A lost relationship is an ownership restructuring unless another
  ## relationship identifies the change as a horizontal or vertical merger.
  ownership_changed <- isTRUE(up_delta$changed) ||
    isTRUE(down_delta$changed) || isTRUE(cross_delta$changed)
  type <- if (!ownership_changed) {
    "none"
  } else if (hybrid) {
    "hybrid"
  } else if (horizontal) {
    "horizontal"
  } else if (vertical) {
    "vertical"
  } else {
    "restructuring"
  }

  ## Endpoints identify products participating in newly formed control pairs;
  ## they remain logical vectors so callers can use them for display/filtering.
  up_new <- up_delta$new
  down_new <- down_delta$new
  cross_new <- cross_delta$new
  party_up <- .vertical_pair_endpoints(up_new)
  party_down <- .vertical_pair_endpoints(down_new)
  if (length(party_up) && nrow(cross_new)) {
    party_up <- party_up |
      rowSums(cross_new, na.rm = TRUE) > 0
  }
  if (length(party_down) && ncol(cross_new)) {
    party_down <- party_down |
      colSums(cross_new, na.rm = TRUE) > 0
  }

  list(
    upstream_horizontal = isTRUE(upstream_horizontal),
    downstream_horizontal = isTRUE(downstream_horizontal),
    horizontal = isTRUE(horizontal),
    vertical = isTRUE(vertical),
    hybrid = isTRUE(hybrid),
    ownership_changed = isTRUE(ownership_changed),
    type = type,
    party_up = as.logical(party_up),
    party_down = as.logical(party_down)
  )
}

.vertical_classify_model <- function(object) {
  .vertical_classify_ownership(
    owner_pre_up = object@up@ownerPre,
    owner_post_up = object@up@ownerPost,
    owner_pre_down = object@down@ownerPre,
    owner_post_down = object@down@ownerPost
  )
}

.vertical_merger_components <- function(classification) {
  if (methods::is(classification, "VertBargBertLogit")) {
    classification <- .vertical_classify_model(classification)
  }
  classification[c(
    "upstream_horizontal", "downstream_horizontal", "horizontal",
    "vertical", "hybrid", "ownership_changed", "type", "party_up",
    "party_down"
  )]
}

.vertical_attach_merger_metadata <- function(result) {
  classification <- .vertical_classify_model(result)
  metadata <- attr(result, "counterfactual")
  if (!is.list(metadata)) metadata <- list()
  metadata$merger_type <- classification$type
  metadata$merger_components <- .vertical_merger_components(classification)
  metadata$merger_parties <- list(
    upstream = classification$party_up,
    downstream = classification$party_down
  )
  attr(result, "counterfactual") <- metadata
  result
}

#' Classify the ownership change represented by a vertical model
#'
#' For networks, new common control within a market is horizontal. Across
#' markets a directed supply path in either state makes it vertical, even
#' across intermediate markets. Changing links alone is not a merger.
#' @param object A network fit or result, a `VerticalFit`, a `VertBargBertLogit` subclass, or a
#'   `CounterfactualPath`.
#' @return One of `"none"`, `"horizontal"`, `"vertical"`, `"hybrid"`, or
#'   `"restructuring"`. The type follows changes in common control within or
#'   across tiers. A path returns a named character vector with one
#'   classification per step, each relative to its starting ownership.
#' @examples
#' shares <- c(.15, .20)
#' markup <- 1 / (1 - shares)
#' wholesale <- c(1, 1.2) + markup
#' retail <- wholesale + c(.5, .6) + markup
#' fit <- calibrate("logit", prices = retail, shares = shares,
#'   margins = markup / retail, ownerPre = c("D1", "D2"),
#'   pricesUp = wholesale, marginsUp = markup / wholesale,
#'   ownerPreUp = c("U1", "U2"), insideSize = 35)
#' result <- simulate(fit, counterfactual(
#'   ownership = list(up = c(Prod2 = "U1"), down = c(Prod2 = "U1"))
#' ))
#' merger_type(result)
#' @export
merger_type <- function(object) {
  if (is(object, "SupplyChainResult") && is.null(object@post$kernel))
    return(.network_merger(object)$type)
  if (is(object, "SupplyChainFit") && is.null(object@model$kernel)) return("none")
  object <- .network_model(object)
  if (methods::is(object, "CounterfactualPath")) {
    n <- length(object@results)
    if (!n) return(stats::setNames(character(), character()))
    types <- vapply(object@results, function(result) {
      if (is(result, "SupplyChainResult")) return(merger_type(result))
      if (!methods::is(result, "VertBargBertLogit")) {
        stop("'object' is a CounterfactualPath with a non-vertical result")
      }
      .vertical_classify_model(result)$type
    }, character(1L))
    result_names <- names(object@results)
    if (is.null(result_names) || length(result_names) != n ||
        any(!nzchar(result_names)) || anyDuplicated(result_names)) {
      result_names <- paste0("step", seq_len(n))
    }
    return(stats::setNames(types, result_names))
  }

  if (methods::is(object, "VerticalFit")) object <- object@model
  if (methods::is(object, "VertBargBertLogit")) {
    return(.vertical_classify_model(object)$type)
  }
  stop("'object' must be a VerticalFit, a VertBargBertLogit subclass, or a CounterfactualPath")
}

.vertical_ownership_rows <- function(model, step, post, before, after) {
  active_ids <- function(ids, active) {
    ids <- as.character(ids)
    ids[!active] <- NA_character_
    ids
  }
  up0 <- active_ids(model@up@ownerPre, before)
  down0 <- active_ids(model@down@ownerPre, before)
  up1 <- active_ids(post$up, after)
  down1 <- active_ids(post$down, after)
  data.frame(step = step, product = as.character(model@down@labels),
             upstream_pre = up0, downstream_pre = down0,
             upstream_post = up1, downstream_post = down1,
             integrated_pre = up0 == down0, integrated_post = up1 == down1,
             row.names = NULL)
}

#' Inspect supplier and retailer ownership before and after a deal
#'
#' Preview a proposal without solving prices, or inspect a solved result.
#' The same ID in both tiers means common control. Distinct IDs mean
#' independent owners, even if the firms sell the same product.
#'
#' @param object A fit, a solved result, a path or a supply-chain specification with supplied primitives.
#' @param scenario An optional [counterfactual()] proposal for a fit or
#'   a supply-chain specification with supplied primitives. For a supply-chain
#'   result or path, a proposal starts at the last solved state. The table
#'   reports just the proposed steps, starting at one. Omit the proposal
#'   to inspect the solved history.
#' @return A data frame in fitted product order with step number, product,
#'   upstream and downstream owner IDs and logical integration flags before
#'   and after each step. Inactive products have missing IDs and flags.
#'   A fit alone shows baseline ownership in both columns at step zero.
#'   Each step in a path starts from the preceding step's ownership.
#'
#'   For general networks the table has one row per contract and step.
#'   `edge`, `input` and `output` identify the contract and its endpoints.
#'   `newly_internal` and `newly_external` flag changes in common ownership.
#'   `active_pre` and `active_post` distinguish live contracts from dormant links.
#'   Check `missing_valuation` and `missing_external_terms` for terms needed
#'   before simulation. Use [ownership_graph()] for products without a contract.
#' @seealso [merger_type()], [checkEquilibrium()]
#' @examples
#' s <- c(.15, .20)
#' m <- 1 / (1 - s)
#' w <- c(1, 1.2) + m
#' p <- w + c(.5, .6) + m
#' fit <- calibrate("logit", prices = p, shares = s, margins = m/p,
#'   ownerPre = c("D1", "D2"), pricesUp = w, marginsUp = m/w,
#'   ownerPreUp = c("U1", "U2"), insideSize = 35)
#' deal <- counterfactual(ownership = list(down = c(Prod1 = "U1")))
#' ownership_table(fit, deal)
#' @export
ownership_table <- function(object, scenario = NULL) {
  if (inherits(object, "SupplyChainDAG") || is(object, "SupplyChainFit") ||
      is(object, "SupplyChainResult") ||
      (is(object, "CounterfactualPath") && is(object@diagnostics$fit, "SupplyChainFit")))
    return(.network_preview(object, scenario))
  if (methods::is(object, "VerticalFit")) {
    state <- object@model
    if (is.null(scenario)) {
      active <- state@down@subset
      return(.vertical_ownership_rows(state, 0L, .vertical_resolve_owner(state, NULL),
                                      active, active))
    }
    validate_counterfactual(object, scenario)
    rows <- vector("list", length(scenario@steps))
    for (i in seq_along(scenario@steps)) {
      changes <- scenario@steps[[i]]@changes
      post <- .vertical_resolve_owner(state, changes$ownership)
      after <- .vertical_exit_subset(state, changes$exit)
      rows[[i]] <- .vertical_ownership_rows(state, i, post, state@down@subset, after)
      state@up@ownerPre <- post$up
      state@down@ownerPre <- post$down
      state@down@subset <- after
    }
  } else {
    if (!is.null(scenario)) stop("Supply a scenario only with a vertical fit.")
    models <- if (methods::is(object, "CounterfactualPath")) object@results else list(object)
    rows <- lapply(seq_along(models), function(i) {
      model <- .network_model(models[[i]])
      .vertical_assert_model(model)
      post <- list(up = model@up@ownerPost, down = model@down@ownerPost)
      .vertical_ownership_rows(model, i, post, .vertical_active_subset(model),
                               .vertical_active_subset(model, FALSE))
    })
  }
  if (!length(rows)) stop("At least one vertical step is required.")
  do.call(rbind, rows)
}
