# A control always moves the same way across its contracts. Use exact
# hexadecimal doubles and length-prefixed product IDs to avoid accidentally
# pooling very similar primitives or ambiguous product names.
.sc_source_plan <- function(groups, index) {
  keys <- vapply(groups, function(g) {
    e <- g$edges
    a <- g$cat
    ids <- paste0(nchar(e$input, type = "bytes"), ":", e$input, collapse = "")
    primitives <- if (a$model == "ces") e$weight else c(a$K, e$meanval)
    paste(ids, a$model, isTRUE(a$signed), paste(index[g$k], collapse = ","),
          paste(sprintf("%a", c(a$elasticity, primitives, e$price,
                                e$tariff, e$duty)), collapse = ","), sep = "|")
  }, "")
  match(keys, unique(keys))
}

# Scope cached costs and shares to one evaluation. All unit requirements
# and their derivatives scale linearly with a category's physical coefficient.
.sc_source_batch <- function(groups, plan, d) {
  first <- which(!duplicated(plan))
  templates <- lapply(first, function(i) {
    g <- groups[[i]]
    a <- g$cat
    a$requirement <- 1
    .sc_source(a, g$edges, d[g$k])
  })
  lapply(seq_along(groups), function(i) {
    g <- groups[[i]]
    a <- g$cat$requirement
    j <- plan[i]
    s <- templates[[j]]
    s$h <- a * s$h
    s$jacobian <- a * s$jacobian
    s$B <- a * s$B
    if (any(!is.finite(s$h)) || !is.finite(s$B))
      stop("Non-finite sourcing cost or quantity.")
    s
  })
}
