test_that("native sales accumulation matches selected rows of the dense derivative", {
  # Two parallel contracts have different prices. Edge 4 is inactive.
  seller <- c(1L, 2L, 1L, 3L, 2L)
  buyer <- c(2L, 1L, 2L, 1L, 3L)
  used <- c(1L, 2L, 3L, 5L)
  w <- c(1, .8, 1.5, 6, 2)
  h <- c(.1, .4, .08, .7, .2)
  q <- c(4, 1, 2)
  x <- h * q[buyer]
  dq <- matrix(sin(1:12), 3L)
  W <- matrix(c(0, .22, 0, .32, 0, .4, 0, 0, 0), 3L, byrow = TRUE)
  profit <- c(a = 1, b = 2, c = 3)
  expect_equal(.Call(C_receipts, profit, used, seller, w, x),
               profit + drop(W %*% q))
  expect_identical(profit, c(a = 1, b = 2, c = 3))

  controls <- list(c(1L, 3L), c(2L, 4L), integer())
  base <- matrix(.1, 3L, 4L)
  expected <- base
  dense <- W %*% dq
  for (i in seq_along(controls))
    expected[i, controls[[i]]] <- .1 + dense[i, controls[[i]]]
  expect_equal(.Call(C_add_sales, base, used, seller, buyer, w*h, dq, controls),
               expected, tolerance = 1e-14)
  expect_identical(base, matrix(.1, 3L, 4L))
  controls[[2L]] <- NA_integer_
  expect_error(.Call(C_add_sales, base, used, seller, buyer, w*h, dq, controls),
               "index out of range")
})

test_that("triplets add repeated control contributions without changing the base", {
  y <- matrix(c(.2, .1, .7, .4), 2)
  i <- c(1L, 2L, 1L)
  j <- c(2L, 1L, 2L)
  value <- c(-.4, .05, .2)
  expect_equal(.Call(C_add_entries, y, i, j, value),
               y + as.matrix(Matrix::sparseMatrix(i = i, j = j, x = value)))
  expect_identical(y, matrix(c(.2, .1, .7, .4), 2))
  expect_error(.Call(C_add_entries, y, i, j, value[-1]), "Invalid")
  expect_error(.Call(C_add_entries, y, i, j + 1L, value), "index out of range")
})
