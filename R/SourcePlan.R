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

# Form the same equivalence classes as .sc_source_plan before slicing
# category and contract tables. An ordered tuple of integer ranks captures
# the suppliers, controls and exact floating-point primitives. Neither
# buyer IDs nor physical amounts affect the unit recipe.
.sc_recipe_index <- function(a, e, rows, input, index) {
  edge <- paste(input, index, sprintf("%a", e$price), sprintf("%a", e$tariff),
                sprintf("%a", e$duty), sprintf("%a", e$weight),
                sprintf("%a", e$meanval))
  rank <- match(edge, unique(edge))
  suppliers <- vapply(rows, function(k) paste(rank[k], collapse = ","), "")
  key <- paste(a$model, a$signed, sprintf("%a", a$elasticity),
               sprintf("%a", a$K), suppliers)
  match(key, unique(key))
}

# Map every contract and every local price derivative to the corresponding
# entry in the stacked list of unit recipes. The map handles interleaved
# contracts and holes left by inactive inputs. One template may have a
# different number of suppliers or variable controls than the next.
.sc_recipe_map <- function(groups, plan, layout, amount, conditional) {
  first <- which(!duplicated(plan))
  templates <- groups[first]
  k <- lapply(groups, function(g) g$k)
  edges <- unlist(k, use.names = FALSE)
  width <- lengths(k)[first]
  offset <- cumsum(width) - width
  slot <- integer(length(layout$input))
  slot[edges] <- sequence(width[plan], from = offset[plan] + 1L)
  scale <- numeric(length(slot))
  scale[edges] <- rep.int(amount, width[plan])
  if (!conditional) {
    count <- lengths(layout$hcols)
    stride <- count[unlist(k[first], use.names = FALSE)]
    local <- rep.int(seq_along(count), count)
    derivative <- (cumsum(stride) - stride)[slot[local]] + sequence(count)
    slope_scale <- scale[local]
  }
  function(d, slopes) {
    recipes <- lapply(templates, function(g) {
      a <- g$cat
      a$requirement <- 1
      s <- .sc_source(a, g$edges, d[g$k])
      if (slopes) s$local <- as.vector(t(s$jacobian %*% g$dd))
      s
    })
    P <- vapply(recipes, function(s) s$P, 0.0)
    B <- vapply(recipes, function(s) s$B, 0.0)
    h <- unlist(lapply(recipes, function(s) s$h), use.names = FALSE)
    used <- layout$used
    h <- h[slot[used]] * scale[used]
    if (any(!is.finite(h)) || any(!is.finite(B[plan] * amount)))
      stop("Non-finite sourcing cost or quantity.")
    dh <- if (slopes) {
      local <- unlist(lapply(recipes, function(s) s$local), use.names = FALSE)
      local[derivative] * slope_scale
    }
    list(h = h, dh = dh, price = P[plan])
  }
}
