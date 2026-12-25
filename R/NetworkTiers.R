# Solve one linked market in fitted product order. The caller promotes any
# previous outcome, compounds cost shocks from the original fit and updates
# policy terms before this step. calcPrices selects the endogenous equations
# and holds quotes at the other tier fixed for a partial equilibrium.
.network_tier_step <- function(model, ownership = NULL, costs = NULL,
                               exit = NULL, dots = list()) {
  .vertical_assert_model(model)
  if ("retailer_objective" %in% names(dots))
    stop("Select retailer_objective in calibrate() or update() before simulation.")
  ownerPost <- .vertical_resolve_owner(model, ownership)
  mcDelta <- .vertical_validate_costs(model, costs)
  if (any(mcDelta$up > 0, na.rm = TRUE) ||
      any(mcDelta$down > 0, na.rm = TRUE)) {
    warning("positive values of 'mcDelta' imply an INCREASE in marginal costs")
  }
  subset <- .vertical_exit_subset(model, exit)

  model@up@ownerPost <- ownerPost$up
  model@down@ownerPost <- ownerPost$down
  model@up@mcDelta <- mcDelta$up
  model@down@mcDelta <- mcDelta$down
  model@down@subset <- subset
  model@up@bargpowerPost <- .vertical_post_weights(
    model, ownerPost$up, ownerPost$down, subset)
  model <- .vertical_refresh_flags(model)
  model <- ownerToMatrix(model, preMerger = FALSE)

  physical <- calcMC(model, preMerger = FALSE)
  model@up@mcPost <- physical$up
  model@down@mcPost <- physical$down
  if (is.null(.vertical_policy_state(model))) {
    # Keep overrides local to the solve, including when a path is resumed.
    trial <- model
    if ("priceStart" %in% names(dots)) {
      start <- .vertical_price_start(model, dots[["priceStart"]])
      trial@up@priceStart <- start$up
      trial@down@priceStart <- start$down
      dots$priceStart <- NULL
    }
    prices <- do.call(calcPrices, c(list(trial, preMerger = FALSE), dots))
  } else {
    prices <- do.call(.vertical_policy_solve,
      c(list(model, preMerger = FALSE), dots))
    policy <- .vertical_policy_state(model)
    policy$shadowPost <- prices$shadow
    policy$solver <- prices$solver
    attr(model, "vertical_trade_policy") <- policy
  }
  model@up@pricePost <- prices$up
  model@down@pricePost <- prices$down
  .vertical_report_transfers(model)
}
