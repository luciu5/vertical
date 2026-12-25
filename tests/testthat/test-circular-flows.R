# Physical primitives for testing the block equations apart from pricing.
flow_fixture <- function(from, to, a) {
  ids <- unique(c(from, to))
  edges <- data.frame(id = paste0("e", seq_along(from)), input = from, output = to,
                      category = "g", price = 1, tariff = 0, duty = 0, meanval = 0)
  list(products = data.frame(id = ids), live = ids, used = edges$id, edges = edges,
       categories = data.frame(product = unique(to), category = "g", model = "logit",
                               requirement = a, K = 2, signed = FALSE, elasticity = 1))
}

test_that("circular block clearing and derivatives match the closed form", {
  x <- flow_fixture(c("A", "B"), c("B", "A"), c(.5, .25))
  blocks <- .sc_blocks(x)
  z <- .sc_clear(blocks, c(.5, .25), c(0, 7),
                 matrix(c(1, 0), 2, dimnames = list(NULL, "a")),
                 matrix(0, 2, dimnames = list(NULL, "a")))
  expect_true(blocks$cyclic)
  expect_equal(z$q, c(A = 4, B = 8))
  expect_equal(z$x, c(e1 = 4, e2 = 1))
  expect_equal(z$dq[, "a"], c(A = 64/7, B = 16/7))
  expect_equal(z$dx[, "a"], c(e1 = 64/7, e2 = 16/7))
  expect_identical(z$diagnostics$certificate, "uniform")
  expect_gt(z$diagnostics$margin, 0)
  expect_lte(z$diagnostics$clearing_error, 1e-14)
})

test_that("mixed paths accumulate direct sales and external purchases once", {
  f <- flow_fixture(c("A","B","C","B","D","C"), c("B","A","A","D","B","D"),
                    c(.5,.4,.2))
  b <- .sc_blocks(f)
  h <- c(.3, .1, .3, .15, .2, .05)
  y <- c(1, 0, 2, 7)
  dh <- cbind(seq_along(h) / 10, rep(.25, length(h)))
  dy <- cbind(1:4, 4:1)
  z <- .sc_clear(b, h, y, dh, dy)
  for (j in 1:2) {
    up <- .sc_clear(b, h + 1e-5 * dh[,j], y + 1e-5 * dy[,j])
    down <- .sc_clear(b, h - 1e-5 * dh[,j], y - 1e-5 * dy[,j])
    expect_equal(z$dq[,j], (up$q - down$q) / 2e-5, tolerance = 1e-8)
    expect_equal(z$dx[,j], (up$x - down$x) / 2e-5, tolerance = 1e-8)
  }
  expect_equal(z$q["C"][[1]], 2 + z$x[[3]] + z$x[[6]])
  zero <- .sc_clear(b, h, y, matrix(0, 6, 0), matrix(0, 4, 0))
  expect_equal(dim(zero$dx), c(6L, 0L))
  expect_equal(dim(zero$dq), c(4L, 0L))
})

test_that("productivity after a deletion differs from an inconclusive uniform bound", {
  x <- flow_fixture(c("A","B","C"), c("B","A","B"), c(1.2, 1))
  expect_error(.sc_blocks(x), "certificate inconclusive")
  b <- .sc_blocks(x, certify = FALSE)
  z <- .sc_clear(b, c(.6,1,.6), c(0,1,0))
  expect_equal(z$q, c(A = 1.5, B = 2.5, C = 1.5))
  expect_identical(z$diagnostics$certificate, "pointwise")
  for (a in c(1, 1.1))
    expect_error(.sc_clear(b, c(a,1,1.2-a), c(0,1,0)), "Nonproductive")
  x$used <- x$used[1:2]
  x$live <- x$live[1:2]
  expect_error(.sc_blocks(x), "Nonproductive")
})

test_that("certification uses asymmetric weights and substitutes", {
  # Two choices per category would violate a sum of all component bounds.
  x <- flow_fixture(c("A","B","A","B"), c("B","A","A","B"), .8)
  expect_gt(.sc_blocks(x)$parts[[1]]$uniform, 0)
  x <- flow_fixture(c("A","B"), c("B","A"), c(.6,.5))
  x$categories$model <- "ces"
  x$categories$elasticity <- 2
  x$edges$weight <- c(.5, 1)
  expect_gt(.sc_blocks(x)$parts[[1]]$uniform, 0)
})

test_that("a near-critical self-loop amplifies demand despite perfect conditioning", {
  h <- 1 - 1e-12
  b <- .sc_blocks(flow_fixture("P", "P", h))
  z <- .sc_clear(b, h, 1)
  expect_equal(z$diagnostics$rcond, 1)
  expect_equal(z$diagnostics$amplification, 1 / (1-h))
  expect_lt(z$diagnostics$margin, 1e-10)
  expect_gt(z$q[[1]], 1e11)
})
