# Run from the package root with Rscript ci/check-circular-derivatives.R.
# Directional checks on mixed, dual-use cycles with shared tariffs and quotes.
pkgload::load_all(quiet = TRUE)
set.seed(87)
errors <- matrix(0, 24, 4, dimnames = list(NULL, c("flows", "output", "profit", "ordering")))
for (i in seq_len(nrow(errors))) {
  m <- data.frame(id = c("a", "b"), size = 10, alpha = 1)
  p <- data.frame(id = LETTERS[1:4], market = rep(m$id, each = 2),
                  cost = runif(4, .3, 1), delta = runif(4, 2, 3),
                  price = runif(4, 1, 3), owner = c("X", "X", "Y", "Z"))
  g <- data.frame(product = p$id, category = "g", requirement = runif(4, .1, .35),
                  model = c("ces", "logit", "logit", "ces"), K = 1, elasticity = 3)
  e <- data.frame(input = rep(c("C", "D", "A", "B"), each = 2),
                  output = c("A", "B", "A", "B", "C", "D", "C", "D"),
                  id = letters[1:8], category = "g",
                  price = rep(runif(4, 1, 3), each = 2), tariff = runif(8, 0, .2))
  e$control <- e$input
  e$weight <- ifelse(e$output %in% c("A", "D"), .5, NA_real_)
  e$meanval <- ifelse(is.na(e$weight), 0, NA_real_)
  chain <- supply_chain(m, p, g, e, circular = TRUE)
  game <- .sc_game(chain)
  z <- game$start
  s <- game$evaluate()
  v <- rnorm(length(z))
  h <- 1e-5
  high <- game$evaluate(z + h * v)
  low <- game$evaluate(z - h * v)
  errors[i, 1] <- max(abs((high$flows - low$flows) / (2*h) - s$dx %*% v))
  errors[i, 2] <- max(abs((high$quantities - low$quantities) / (2*h) - s$dq %*% v))
  # Move all of one firm's strategic controls together.
  owner <- sample(unique(game$owner), 1)
  v[game$owner != owner] <- 0
  gain <- game$evaluate(z + h * v)$profits[owner] - game$evaluate(z - h * v)$profits[owner]
  errors[i, 3] <- abs(gain / (2*h) - sum(v * s$gradient))
  perm <- supply_chain(m[2:1, ], p[4:1, ], g[4:1, ], e[8:1, ], circular = TRUE)
  errors[i, 4] <- max(abs(s$flows - chain_flows(perm)$flows[names(s$flows)]))
}
print(apply(errors, 2, max))
stopifnot(max(errors) < 1e-6)
