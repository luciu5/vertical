#' Counterfactual Analysis of Supply Chain Mergers, Divestitures, and Trade Policy
#'
#' Compare wholesale and retail prices after horizontal, vertical or hybrid
#' mergers. Use `ownership_table()` to check who owns each product at each
#' tier before simulating a divestiture. The guide
#' `vignette("divestitures", package = "vertical")` compares remedies at
#' one or both tiers.
#'
#' For a production network, use `supply_chain()` to specify markets and
#' product-specific contracts or `fake_network()` to generate a network.
#' Start with `vignette("getting-started", package = "vertical")`.
#'
#' For a linked pair of markets, see `vignette("linked-supply-chain-merger", package = "vertical")`,
#' then `vignette("vertical-tariffs-quotas", package = "vertical")` for policy.
#' These are available in bundles built with vignettes; the repository README
#' also links readable source guides when rendered articles are not installed.
#'
#' `calibrate()` recovers the linked state from observations; `simulate()` uses
#' that fitted state; `update()` recalibrates revised observations. `specify()`
#' and `respecify()` are unsupported for the registered vertical models.
#' Policy promotion preserves the fit and uses vertical's solver; optional trade
#' interoperability is not required for vertical tariff/quota calculations.
#'
#' @seealso [calibrate()], [supportedModels()], [as_vertical_trade_fit()]
#' @keywords internal
#' @import methods
#' @rawNamespace useDynLib(vertical, .registration = TRUE, .fixes = "C_")
"_PACKAGE"
