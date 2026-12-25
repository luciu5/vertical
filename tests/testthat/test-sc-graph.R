.sc_cans_fixture <- function() {
  markets <- data.frame(id = c("drink", "can", "ore", "isolated"),
                        size = c(100, NA, NA, NA), alpha = c(1, NA, NA, NA))
  products <- data.frame(id = c("A", "B", "X", "Y", "U", "C", "D"),
                         market = c("can", "can", "drink", "drink", "ore", "can", "can"),
                         owner = letters[1:7], cost = 1,
                         price = c(NA, NA, 5, 6, NA, NA, NA),
                         delta = c(NA, NA, 3, 4, NA, NA, NA))
  categories <- data.frame(product = c("X", "Y", "B"),
                           category = c("can", "can", "metal"),
                           model = "ces", elasticity = 3)
  edges <- data.frame(id = c("AX", "BX", "BY", "UB"),
                      input = c("A", "B", "B", "U"), output = c("X", "X", "Y", "B"),
                      category = c("can", "can", "can", "metal"),
                      control = c("A", "B", "B", "U"), price = 2, weight = 1)
  supply_chain(markets, products, categories, edges)
}

test_that("sparse links survive shutdown, orphan pruning and restoration", {
  x <- .sc_cans_fixture()
  expect_setequal(x$order, x$markets$id)
  expect_equal(intersect(x$order, c("drink", "can", "ore")), c("ore", "can", "drink"))
  one <- .sc_edit(x, disconnect = "BY")
  expect_setequal(one$used, c("AX", "BX", "UB"))
  expect_setequal(one$live, c("A", "B", "U", "X"))
  expect_identical(one$edges$id, x$edges$id)
  orphan <- .sc_edit(one, disconnect = "BX")
  expect_identical(orphan$used, "AX")
  expect_setequal(orphan$live, c("A", "X"))
  lost_input <- .sc_edit(x, disconnect = "UB")
  expect_identical(lost_input$used, "AX")
  expect_identical(.sc_edit(orphan, restore = c("BX", "BY")), x)
})

test_that("market projection rejects cycles even across distinct products", {
  x <- .sc_cans_fixture()
  x$categories$product[3] <- "C"
  x$edges$output[4] <- "C"
  x$edges$input[4] <- "Y"
  expect_error(.sc_edit(x), "cycle")
  x$edges$input[4] <- "A"
  expect_error(.sc_edit(x), "self-loop")
  x$edges$input[4] <- "missing"
  expect_error(.sc_edit(x), "endpoint")
})

test_that("ambiguous alternatives, controls and ownership are rejected", {
  x <- .sc_cans_fixture()
  duplicate <- x$edges[1, ]
  expect_error(.sc_edit(x, duplicate), "Duplicate edge")
  duplicate$id <- "another"
  expect_error(.sc_edit(x, duplicate), "Duplicate sourcing")
  expect_error(.sc_edit(x, disconnect = "AX", restore = "AX"), "conflicting")
  x$edges$price[3] <- 3
  expect_error(.sc_edit(x), "Shared control")
  x$edges$price[3] <- 2
  x$products$owner[3] <- x$products$owner[1]
  expect_error(.sc_edit(x), "internal")
  x$edges$conduct[1] <- "internal"
  expect_true("AX" %in% .sc_edit(x)$used)
})

test_that("reference shares use the same revised denominator in either order", {
  x <- .sc_cans_fixture()
  entry <- data.frame(id = c("CX", "DX"), input = c("C", "D"), output = "X",
                      category = "can", price = 1, reference_price = c(2, 4),
                      share = c(.1, .2))
  y <- .sc_edit(x, entry)
  z <- .sc_edit(x, entry[2:1, ])
  expect_equal(y$edges$weight, z$edges$weight[match(y$edges$id, z$edges$id)])
  expect_equal(y$edges$weight[5:6], c(2 * .1, 8 * .2) / .7)
  entry$preserve_cost <- TRUE
  normalized <- .sc_edit(x, entry)
  expect_equal(normalized$edges$weight, y$edges$weight * c(.7, .7, 1, 1, .7, .7))
  expect_identical(x$edges$weight, rep(1, 4))
})

test_that("a sole-source replacement needs a known primitive", {
  x <- .sc_cans_fixture()
  swap <- data.frame(id = "CY", input = "C", output = "Y", category = "can",
                     price = 3, share = .5)
  expect_error(.sc_edit(x, swap, disconnect = "BY"), "known primitive")
  swap$share <- NULL
  swap$weight <- 1
  y <- .sc_edit(x, swap, disconnect = "BY")
  expect_setequal(y$used, c("AX", "BX", "CY", "UB"))
  expect_true("Y" %in% y$live)
})

test_that("joint expansion requires an input for a new physical requirement", {
  x <- .sc_cans_fixture()
  market <- data.frame(id = "lids")
  product <- data.frame(id = "L", market = "lids", cost = .4, owner = "l")
  category <- data.frame(product = "Y", category = "lid", model = "logit",
                         elasticity = 2, requirement = 1, K = 1)
  edge <- data.frame(id = "LY", input = "L", output = "Y", category = "lid",
                     price = .8, meanval = 0)
  expect_error(.sc_edit(x, add_categories = category), "available input")
  y <- .sc_edit(x, add_markets = market, add_products = product,
                add_categories = category, connect = edge)
  expect_true(all(c("LY", "BY") %in% y$used))
  expect_lt(match("lids", y$order), match("drink", y$order))
  off <- .sc_edit(y, disconnect = "LY")
  expect_false("Y" %in% off$live)
  z <- .sc_edit(off, drop_categories = category[c("product", "category")])
  expect_identical(z$used, x$used)
  expect_false("LY" %in% z$edges$id)
  expect_error(.sc_edit(z, restore = "LY"), "Unknown")
})

test_that("a Cournot category loses its anchor if outside supply disappears", {
  x <- .sc_cans_fixture()
  x$edges$control <- x$edges$id
  x$edges$conduct[1:2] <- c("cournot", "outside")
  x <- .sc_edit(x)
  expect_error(.sc_edit(x, disconnect = "BX"), "outside source")
  expect_error(.sc_edit(x, disconnect = "UB"), "outside source")
  off <- .sc_edit(x, disconnect = c("AX", "BX"))
  expect_false("X" %in% off$live)
  expect_identical(.sc_edit(off, restore = c("AX", "BX")), x)
})

test_that("dual-use products survive losing their last intermediate sale", {
  x <- .sc_cans_fixture()
  x$markets$size[2] <- 10
  x$markets$alpha[2] <- 1
  x$products$price[2] <- 3
  x$products$delta[2] <- 2
  y <- .sc_edit(x, disconnect = c("BX", "BY"))
  expect_setequal(y$live, c("A", "B", "U", "X"))
  expect_setequal(y$used, c("AX", "UB"))
})
