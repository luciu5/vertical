.preview_chain <- function(integrated = FALSE) {
  markets <- data.frame(id = c("factory", "store"), size = c(NA, 100), alpha = c(NA, 1))
  products <- data.frame(id = c("A", "B", "C", "X"), market = c(rep("factory", 3), "store"),
                         owner = c(if (integrated) "X" else "A", "B", "C", "X"),
                         price = c(NA, NA, NA, 4), cost = 1, delta = c(NA, NA, NA, 4))
  categories <- data.frame(product = "X", category = "can", model = "ces", elasticity = 4)
  edges <- data.frame(id = letters[1:3], input = LETTERS[1:3], output = "X",
                      category = "can", price = 1.6, weight = 1/3,
                      conduct = c(if (integrated) "internal" else "posted", "posted", "posted"))
  supply_chain(markets, products, categories, edges)
}

test_that("incomplete ownership proposals expose each missing contract term before solving", {
  spec <- .preview_chain()
  fit <- specify_model(spec)
  deal <- combine_counterfactuals(
    counterfactual(ownership = c("X", "X", "C", "X"), tariff = c(a = .1)),
    chain_change(valuation = c(b = 1)))
  preview <- ownership_table(spec, deal)
  expect_identical(preview, ownership_table(fit, deal))
  expect_identical(preview$edge[preview$newly_internal], c("a", "b"))
  expect_identical(preview$edge[preview$missing_valuation], "a")
  expect_identical(preview$conduct_post, c(NA, "internal", "posted"))
  expect_false(any(preview$missing_external_terms))
  expect_error(simulate(fit, deal), "internal valuation")
  expect_false(any(ownership_table(fit)$integrated_post))
  expect_error(ownership_table(spec, counterfactual(ownership = c(Z = "A"))), "known IDs")
  expect_error(ownership_table(spec, counterfactual(quota = 1)), "Unsupported")

  original <- .preview_chain(TRUE)
  separate <- counterfactual(ownership = c(A = "A"))
  report <- ownership_table(original, separate)
  expect_identical(report$edge[report$newly_external], "a")
  expect_identical(report$edge[report$missing_external_terms], "a")
  expect_error(.sc_apply(original, separate@steps[[1]]@changes), "external terms for a")
})

test_that("complete proposals restore prior external terms and match solved paths", {
  fit <- specify_model(.preview_chain())
  deal <- combine_counterfactuals(counterfactual(ownership = c(A = "X")),
                                 chain_change(valuation = c(a = 1)))
  steps <- add_step(deal, ownership = c(A = "A"))
  preview <- ownership_table(fit, steps)
  solved <- simulate(fit, steps)
  expect_identical(preview, ownership_table(solved))
  expect_identical(ownership_table(fit, deal), ownership_table(solved@results[[1L]]))
  expect_identical(preview$conduct_post[preview$newly_external], "posted")
  expect_false(any(preview$missing_valuation | preview$missing_external_terms))
  expect_identical(ownership_table(solved, steps), preview)
  first <- antitrust::result_at(solved, 1)
  sale <- counterfactual(ownership = c(A = "A"))
  expect_identical(ownership_table(first, sale), ownership_table(antitrust::result_at(solved, 2)))
  expect_identical(igraph::as_edgelist(ownership_graph(first, sale)),
                   igraph::as_edgelist(ownership_graph(solved)))
})

test_that("dormant links need terms on restoration and retired links retain their IDs", {
  edit <- combine_counterfactuals(counterfactual(ownership = c(A = "X")),
                                 chain_change(disconnect = "a"))
  steps <- add_step(edit, chain_change(restore = "a"))
  report <- ownership_table(.preview_chain(), steps)
  a <- report[report$edge == "a", ]
  expect_identical(a$active_post, c(FALSE, TRUE))
  expect_identical(a$missing_valuation, c(FALSE, TRUE))

  remove <- chain_change(drop_categories = data.frame(product = "X", category = "can"))
  retired <- ownership_table(.preview_chain(), remove)
  expect_identical(retired$edge, letters[1:3])
  expect_false(any(retired$active_post))
  expect_true(all(is.na(retired$integrated_post)))
})

test_that("contract previews reject unsupported integrations", {
  spec <- .preview_chain()
  spec$edges$conduct <- c("outside", "cournot", "cournot")
  expect_error(ownership_table(spec, counterfactual(ownership = c(A = "X"))),
               "posted or negotiated")
})

test_that("resumed previews keep rewired links and number only proposed steps", {
  fit <- specify_model(.preview_chain())
  path <- simulate(fit, add_step(counterfactual(tariff = c(a = .1)),
                                chain_change(disconnect = "c")))
  buy <- counterfactual(ownership = c(C = "X"))
  proposal <- add_step(buy, chain_change(restore = "c"))
  tab <- ownership_table(path, proposal)
  c_rows <- tab[tab$edge == "c", ]
  expect_identical(c_rows$step, 1:2)
  expect_identical(c_rows$active_post, c(FALSE, TRUE))
  expect_identical(c_rows$missing_valuation, c(FALSE, TRUE))
  expect_equal(igraph::degree(ownership_graph(path, proposal), "firm:X",
                              mode = "out")[[1]], 2)
  expect_false(any(ownership_table(path)$integrated_post))
})
