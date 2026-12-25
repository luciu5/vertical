# Build the observed topology only. Neither fit supplies inputs to the other.
observed_network <- function(shares, prices, margins, ownerPre, pricesUp, marginsUp,
                             ownerPreUp, constrain = "global", insideSize = NULL,
                             labels = as.character(seq_along(shares))) {
  u <- paste0("u", labels)
  d <- paste0("d", labels)
  size <- if (is.null(insideSize)) 1 else insideSize / sum(shares)
  markets <- data.frame(id = c("u", "d"), size = c(NA, size),
                        outside = c(TRUE, sum(shares) < 1))
  products <- data.frame(id = c(u, d), market = rep(c("u", "d"), each = length(d)),
                         owner = c(ownerPreUp, ownerPre),
                         price = c(rep(NA_real_, length(u)), prices))
  groups <- data.frame(product = d, category = "unit", model = "ces", elasticity = 3)
  edges <- data.frame(id = paste0("e", labels), input = u, output = d,
                      category = "unit", weight = 1, price = pricesUp,
                      conduct = ifelse(ownerPreUp == ownerPre, "internal", "bargain"))
  observations <- data.frame(edge = edges$id, shares, margins, marginsUp)
  list(spec = vertical::supply_chain(markets, products, groups, edges, estimate = TRUE),
       observations = observations, constrain = constrain)
}
