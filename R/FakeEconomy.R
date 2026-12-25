# Direct requirements have supplying industries in rows, users in columns.
# Keep the selected coefficients in dollars per dollar of output. Neither
# industry selection nor truncation reallocates missing purchases to rivals.
fake_economy <- function(requirements, industries = NULL,
                         n_firms = 3L, n_products = 1L, max_inputs = Inf,
                         own_industry = TRUE, ownerPre = NULL, seed = NULL) {
  if (!is.logical(own_industry) || length(own_industry) != 1L || is.na(own_industry))
    stop("Expected logical own_industry")
  if (!is.numeric(max_inputs) || length(max_inputs) != 1L || is.na(max_inputs) ||
      max_inputs < 1 || max_inputs != floor(max_inputs))
    stop("max_inputs must be a positive integer or Inf")
  links <- .sc_requirements(requirements)
  m <- data.frame(id = unname(rownames(requirements)))
  if (!is.null(industries))
    m <- m[.sc_ids(industries, m$id, "industries"), , drop = FALSE]
  rownames(m) <- NULL
  # Report coverage relative to all eligible purchases, before any
  # subsetting, own-industry exclusions or input-count truncation.
  m$full_bill <- numeric(nrow(m))
  if (nrow(links)) {
    full <- rowsum(links$coefficient, links$output)
    m$full_bill <- as.numeric(full[match(m$id, rownames(full)), 1L])
    m$full_bill[is.na(m$full_bill)] <- 0
  }
  keep <- links$input %in% m$id & links$output %in% m$id & links$coefficient > 0
  if (!own_industry) keep <- keep & links$input != links$output
  links <- links[keep, , drop = FALSE]
  links <- links[order(links$output, -links$coefficient, links$input, method = "radix"), ,
                 drop = FALSE]
  if (nrow(links) && is.finite(max_inputs))
    links <- links[sequence(rle(links$output)$lengths) <= max_inputs, , drop = FALSE]
  rownames(links) <- NULL

  firms <- .fake_counts(.fake_by_market(n_firms, m$id, "n_firms"), "n_firms")
  if (nrow(m) == 1L && is.null(names(n_products)) && !is.list(n_products))
    n_products <- list(n_products)
  counts <- .fake_by_market(n_products, m$id, "n_products")
  if (is.null(seed)) seed <- sample.int(2147483646L, 1L)
  seed <- .fake_counts(seed, "seed")
  if (length(seed) != 1L || seed > 2147483646L)
    stop("seed must be a single integer between 1 and 2147483646")
  p <- .fake_products(m$id, firms, counts, ownerPre, seed)

  # Keep a positive physical cost after paying the input bill. When even
  # unit revenue cannot cover it, retain the observed coefficient and
  # allow a negative starting margin. Productivity is a separate test.
  buyer <- match(links$output, m$id)
  seller <- match(links$input, m$id)
  m$bill <- numeric(nrow(m))
  if (nrow(links)) {
    totals <- rowsum(links$coefficient, buyer)
    m$bill[as.integer(rownames(totals))] <- totals[, 1L]
  }
  m$unit_cost <- ifelse(m$bill >= 1, m$bill + .1, pmax(.8, (1 + m$bill) / 2))
  market <- match(p$market, m$id)
  p$cost <- (m$unit_cost - m$bill)[market]
  local_owner <- paste(market, p$owner)
  firm <- stats::ave(p$share, local_owner, FUN = sum)
  outside <- 1 - stats::ave(p$share, market, FUN = sum)
  markets <- data.frame(id = m$id, size = 1000, alpha = 5)
  p$price <- m$unit_cost[market] + 1 / (markets$alpha[market] * (1 - firm))
  p$delta <- log(p$share / outside) + markets$alpha[market] * p$price
  p$share <- NULL

  categories <- edges <- data.frame()
  if (nrow(links)) {
    # At equal quotes give each supplier firm an equal expenditure share.
    # Split it among its products. With K = 0 this makes the index $1.
    # Slopes target a single-market markup before feedback or integration.
    slope <- rep(5, nrow(m))
    ok <- firms > 1 & m$unit_cost < 1
    slope[ok] <- 1 / ((1 - m$unit_cost[ok]) * (1 - 1 / firms[ok]))
    n <- tabulate(market, nbins = nrow(m))
    first <- cumsum(n) - n
    link <- rep(seq_len(nrow(links)), n[buyer])
    output <- first[buyer[link]] + sequence(n[buyer])
    supplier <- seller[link]
    categories <- data.frame(product = p$id[output], category = m$id[supplier],
      model = "logit", requirement = links$coefficient[link], elasticity = slope[supplier])

    group <- rep(seq_along(link), n[supplier])
    i <- first[supplier[group]] + sequence(n[supplier])
    j <- output[group]
    products <- stats::ave(rep(1, nrow(p)), local_owner, FUN = sum)
    conduct <- ifelse(p$owner[i] == p$owner[j], "internal",
                      ifelse(firms[market[i]] == 1L, "outside", "posted"))
    id <- paste0("E", seq_along(i))
    edges <- data.frame(id = id, input = p$id[i], output = p$id[j],
      category = p$market[i], price = 1,
      meanval = -log(firms[market[i]] * products[i]), conduct = conduct,
      control = ifelse(conduct == "posted", p$id[i], id))
  }
  x <- supply_chain(markets, p, categories, edges, circular = TRUE)
  x$seed <- seed
  x$economy <- list(markets = m, links = links,
                    max_inputs = max_inputs, own_industry = own_industry)
  x
}


.sc_requirements <- function(A) {
  if (!(is.matrix(A) && is.numeric(A)) && !is(A, "dMatrix"))
    stop("requirements must be a numeric matrix")
  if (!nrow(A) || nrow(A) != ncol(A))
    stop("requirements must be nonempty and square")
  .sc_ids(rownames(A), colnames(A), "requirements rows")
  .sc_ids(colnames(A), rownames(A), "requirements columns")
  if (is(A, "sparseMatrix")) {
    # Expand symmetric storage and sum duplicate triplets without allocating
    # a dense industry-by-industry array.
    entries <- Matrix::summary(as(as(A, "CsparseMatrix"), "generalMatrix"))
    i <- entries$i
    j <- entries$j
    x <- entries$x
  } else {
    A <- as.matrix(A)
    idx <- which(A != 0 | is.na(A), arr.ind = TRUE)
    i <- idx[, 1L]
    j <- idx[, 2L]
    x <- A[idx]
  }
  if (any(!is.finite(x) | x < 0))
    stop("requirements must be finite and nonnegative")
  keep <- x > 0
  data.frame(input = unname(rownames(A)[i[keep]]),
             output = unname(colnames(A)[j[keep]]),
             coefficient = as.numeric(x[keep]))
}
