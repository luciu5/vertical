.sc_calibrate_bargaining <- function(chain, observations, constrain, ...) {
  m <- chain$markets
  p <- chain$products
  e <- chain$edges
  g <- chain$categories
  n <- nrow(e)
  u <- match(e$input, p$id)
  d <- match(e$output, p$id)
  final <- which(!is.na(m$size))
  if (!n || length(final) != 1L || nrow(m) != 2L ||
      nrow(p) != 2L * n || anyDuplicated(c(u, d)) || length(chain$used) != n ||
      any(!is.na(p$price[u])) || anyNA(p$price[d]) ||
      nrow(g) != n || any(g$model != "ces" | g$requirement != 1) ||
      any(!e$conduct %in% c("bargain", "internal")) ||
      any(e$tariff != 0 | e$duty != 0 | e$weight != 1))
    stop("Bargaining estimation requires two tiers and one untaxed unit CES input per retail product")
  required <- c("edge", "shares", "margins", "marginsUp")
  if ("nests" %in% names(observations)) required <- c(required, "nests")
  if (!is.data.frame(observations) || nrow(observations) != n ||
      !identical(sort(names(observations)), sort(required)) ||
      anyDuplicated(observations$edge) || !setequal(observations$edge, e$id))
    stop("Supply edge, shares, margins and marginsUp once per edge ID")
  obs <- observations[match(e$id, observations$edge), ]
  shares <- obs$shares
  margins <- obs$margins
  marginsUp <- obs$marginsUp
  ownerPre <- p$owner[d]
  ownerPreUp <- p$owner[u]
  if (!is.numeric(shares) || any(!is.finite(shares) | shares <= 0 | shares >= 1) ||
      sum(shares) > 1 || (sum(shares) < 1) != m$outside[final])
    stop("Positive shares must agree with the market outside option")
  options <- list(...)
  if (length(options) && (is.null(names(options)) || anyDuplicated(names(options)) ||
                          any(!nzchar(names(options)))))
    stop("Supply uniquely named network options")
  internal <- ownerPreUp == ownerPre
  if (all(is.na(marginsUp)) && is.logical(marginsUp)) marginsUp <- as.numeric(marginsUp)
  if (!is.numeric(margins) || !any(is.finite(margins)) ||
      !is.numeric(marginsUp) || (any(!is.finite(marginsUp[!internal])) &&
      !identical(options$supplier_missing, "identify")) ||
      any(is.nan(c(marginsUp, margins)) | is.infinite(c(marginsUp, margins))))
    stop("Supply finite margins for negotiated inputs and at least one retail product")
  if (any(!is.na(marginsUp[internal]) & marginsUp[internal] != 0))
    stop("Internal supplier margins must be zero or missing")
  if (!is.character(constrain) || length(constrain) != 1L ||
      !constrain %in% c("global", "wholesaler", "retailer", "pair"))
    stop("Unknown bargaining constraint")
  if (!m$outside[final] && length(unique(ownerPre)) == 1L &&
      !identical(options$variant, "auction2nd") && !m$supply[final] %in% "auction2nd")
    stop("No finite retail equilibrium with a single owner and no outside good")
  obs$marginsUp <- marginsUp
  .network_fit(chain, obs, constrain, options)
}
