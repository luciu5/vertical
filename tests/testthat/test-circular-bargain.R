# A and C supply the same input to auction bidder B. B also supplies A.
# After a lost agreement the bidder still has a source and stays active.
circular_bidder <- function(a = .5, b = .5, deal = "AB") {
  m <- data.frame(id = c("supply", "award"), size = c(NA, 1), alpha = c(NA, 1),
                  supply = c(NA, "auction2nd"))
  p <- data.frame(id = LETTERS[1:3], owner = LETTERS[1:3],
                  market = c("supply", "award", "supply"),
                  cost = c(.1, .5, .2), delta = c(NA, 2, NA))
  g <- data.frame(product = c("B", "A"), category = "raw", model = "logit",
                  requirement = c(a, b), K = c(log(2), 0), elasticity = 1)
  e <- data.frame(id = c("AB", "CB", "BA"), input = c("A","C","B"),
                  output = c("B","B","A"), category = "raw", meanval = 0,
                  price = c(1, 1, .5))
  e$conduct <- ifelse(e$id == deal, "bargain", "outside")
  e$power <- ifelse(e$id == deal, .5, NA_real_)
  supply_chain(m, p, g, e, circular = TRUE)
}

test_that("bilateral probes freeze payments while the equilibrium map updates them", {
  game <- .sc_game(circular_bidder(), screen = TRUE)
  z <- game$start
  current <- game$evaluate(z)
  h <- 1e-5
  # Each supplier gets half of B's .5 requirement. With the second
  # category requiring .5 units of B, gross output is 8/7 times awards.
  expect_equal(unname(current$quantities["B"]), 8/7 * unname(current$final["B"]))
  frozen <- function(w) game$account(w, current$payments, current$final)$profits
  gradient <- (frozen(z+h) - frozen(z-h)) / (2*h)
  expect_equal(current$bargaining$buyer_derivative, unname(gradient["B"]), tolerance = 1e-8)
  expect_equal(current$bargaining$supplier_derivative, unname(gradient["A"]), tolerance = 1e-8)

  # After AB disappears B buys only from C. The sourcing normalization
  # remains fixed, gross output equals awards, and payments are inherited.
  cost0 <- .5 + .5 * (log(2) + 1)
  awards0 <- plogis(2 - cost0)
  outside <- function(w) game$evaluate(w)$bargaining$buyer_fallback
  expect_equal(outside(z), awards0 * (unname(current$payments) - cost0))
  # Conditional auction payment is u - log(1-s)/s, s = logistic(2-u).
  share <- plogis(2 - 1)
  dp_du <- -log1p(-share) * (1 - share) / share
  expect_equal((outside(z+h) - outside(z-h))/(2*h), awards0 * dp_du * .25,
               tolerance = 1e-8)
})

test_that("a productive agreement can have no finite disagreement allocation", {
  x <- circular_bidder(a = 1.2, b = 1, deal = "CB")
  # Equal sourcing implies .6 feedback. Without CB it rises to 1.2.
  s <- .sc_game(x, agreements = FALSE)$account()
  expect_equal(unname(s$quantities["B"]), 2.5 * unname(s$final["B"]))
  expect_error(.sc_game(x)$evaluate(), "CB")
})
