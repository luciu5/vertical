# Flat Logit second-score procurement. The price coefficient is -alpha.
# Each owner offers its best score, competing against other owners and
# (when present) an independent outside alternative with utility zero.
.market_auction <- function(cost, delta, alpha, size, owner, outside) {
  n <- length(cost)
  if (!outside && length(unique(owner)) < 2L)
    stop("A second-score auction needs another owner or an outside option")

  u <- delta - alpha * cost
  if (outside) u <- c(u, 0)
  weight <- exp(u - max(u))
  inclusive <- max(u) + log1p(sum(weight[-which.max(u)]))
  s <- weight[seq_len(n)] / sum(weight)
  dq <- alpha * size * tcrossprod(s)
  complement <- 1 - s
  dominant <- which(s > 0.5)
  if (length(dominant)) complement[dominant] <- sum(weight[-dominant]) / sum(weight)
  diag(dq) <- -alpha * size * s * complement

  # For owner share S, the expected rent per auction is L/alpha,
  # L = -log(1-S). Conditional on any of its products winning, the
  # markup is L/(alpha*S). Buyer surplus subtracts each rent once.
  price <- cost
  dp <- diag(n)
  surplus <- inclusive
  rents <- 0
  for (i in split(seq_len(n), owner, drop = TRUE)) {
    S <- sum(s[i])
    if (S > 0.5) {
      # The winning probability can round to one. Compute the score
      # without this owner directly, including the outside alternative.
      rest <- u[-i]
      v <- exp(rest - max(rest))
      next_score <- max(rest) + log1p(sum(v[-which.max(v)]))
      surplus <- next_score
      loss <- inclusive - next_score
      other <- exp(-loss)
      rival <- numeric(length(u))
      rival[-i] <- v / sum(v)
      rival <- rival[seq_len(n)]
    } else {
      other <- 1 - S
      loss <- -log1p(-S)
      rents <- rents + loss
      rival <- s / other
    }
    if (S == 0) {
      # Limiting conditional payment for bids below floating-point range.
      price[i] <- cost[i] + 1 / alpha
      next
    }
    markup <- loss / S
    price[i] <- cost[i] + markup / alpha

    # Differentiate L/S with respect to log odds of winning. A cost
    # change shifts these odds by its within-owner or rival weight.
    slope <- if (S < 1e-7) S / 2 + S^2 / 6 else 1 - other * markup
    rival[i] <- -s[i] / S
    dp[i, ] <- dp[i, , drop = FALSE] + outer(rep(slope, length(i)), rival)
  }
  list(q = size * s, price = price, dq = dq, dp = dp,
       surplus = size * (surplus - rents) / alpha)
}
