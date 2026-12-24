# Vertical bargaining and parameter methods.

# Express the exact calibration equations per lost unit. Use the markups in
# the objective, before the fitted weights are used to recover physical costs.
.vertical_pool_info <- function(labels, id, b, internal, div, shares,
                                od, ou, buyer, seller, mu, md, obs_up, obs_down) {
  gain <- function(u, d)
    -drop((u * div) %*% mu + (d * div) %*% md) / shares
  supplier <- gain(ou, seller)
  retailer <- gain(buyer, od)
  supplier[internal] <- retailer[internal] <- NA_real_
  # A zero coefficient on the bargaining odds leaves the objective flat.
  # Compare cancellation to the magnitudes within each row, in any currency.
  scale <- drop(abs(buyer * div) %*% abs(mu) + abs(od * div) %*% abs(md)) / shares
  informative <- !internal & is.finite(retailer) &
    abs(retailer) > sqrt(.Machine$double.eps) * scale
  supported <- id %in% id[informative]
  b[!supported] <- NA_real_
  data.frame(product = labels, pool = id, negotiated = !internal,
    informative = informative, supported = supported, weight = b,
    binding = ifelse(is.na(b), NA_character_, ifelse(b <= .01 + 1e-7, "lower",
      ifelse(b >= .99 - 1e-7, "upper", "none"))),
    observed_up = obs_up, observed_down = obs_down, supplier_gain = supplier,
    retailer_gain = retailer, residual = supplier - (1 - b) / b * retailer,
    row.names = NULL)
}

.vertical_post_weights <- function(model, up, down, active) {
  info <- attr(model, "vertical_bargaining", exact = TRUE)
  internal <- up == down
  separating <- model@up@ownerPre == model@down@ownerPre & !internal
  b <- model@up@bargpowerPre
  # Older serialized fits lack the original estimates. Continuing contracts
  # remain usable, but separation requires recalibrating the original data.
  if (!is.null(info)) b[separating] <- info$weight[separating]
  unsupported <- active & separating & (is.null(info) | !is.finite(b))
  if (model@chain_level != "retailer" && any(unsupported))
    stop("No estimated bargaining weight for newly negotiated contract(s): ",
         paste(model@down@labels[unsupported], collapse = ", "),
         ". Recalibrate from the original data with an informative pool.", call. = FALSE)
  # Exited and fixed-price links have no bargaining equation to solve.
  b[internal | !is.finite(b)] <- 1
  b
}

#' @rdname vertical-methods
#' @export
setMethod(
  f = "calcSlopes",
  signature = "VertBargBertLogit",
  definition = function(object) {
    constrain <- object@constrain
    is2nd <- any(grepl("2nd", class(object)))
    up <- object@up
    down <- object@down
    sigma <- 0.1 # unused by flat models
    nests <- NULL
    if (methods::is(down, "LogitNests")) {
      nests <- down@nests
      spec <- attr(down, "vertical_nesting")
      if (is.null(spec)) spec <- .vertical_nesting(nests, down@slopes$sigma, TRUE)
      sigma <- spec$scales
    }

    owner.up.pre <- up@ownerPre
    owner.down.pre <- down@ownerPre
    owner.up.post <- up@ownerPost
    owner.down.post <- down@ownerPost
    pricesUp <- up@prices
    marginsUp <- up@margins
    marginsDown <- down@margins
    idx <- down@normIndex
    sharesDown <- down@shares
    pricesDown <- down@prices
    down@pricePre <- pricesDown

    if (is.na(idx)) {
      idxShare <- 1 - down@shareInside
      idxPrice <- down@priceOutside
    } else {
      idxShare <- sharesDown[idx]
      idxPrice <- pricesDown[idx]
    }

    id <- data.frame(up.firm = owner.up.pre, down.firm = owner.down.pre)
    nprods <- nrow(id)
    if (constrain == "pair") {
      # Delimiters in firm names must not pool unrelated contracts.
      id <- with(id, interaction(as.integer(factor(up.firm)),
                                 as.integer(factor(down.firm)), drop = TRUE))
    } else if (constrain == "wholesaler") {
      id <- with(id, up.firm)
    } else if (constrain == "retailer") {
      id <- with(id, down.firm)
    } else {
      id <- rep(1, nprods)
    }
    id <- factor(id)

    integrated <- owner.up.pre == owner.down.pre
    external_missing <- !integrated & is.na(marginsUp)
    sparse <- any(external_missing)
    if (sparse && (is2nd || !identical(attr(object, "vertical_supplier_missing"), "identify"))) {
      stop("Missing supplier margins on negotiated links: ",
           paste0(down@labels[external_missing], " (", owner.up.pre[external_missing],
                  ")", collapse = ", "), call. = FALSE)
    }
    if (any(is.nan(marginsUp) | is.infinite(marginsUp)) ||
        any(is.nan(marginsDown) | is.infinite(marginsDown)))
      stop("Margins must be finite where observed.")
    observed <- !is.na(marginsDown)
    if (!any(observed)) stop("At least one downstream margin must be observed.")
    marginsUp <- marginsUp * pricesUp
    if (!is2nd) marginsDown <- marginsDown * pricesDown

    # alpha is initialized from a single-product unintegrated firm and each
    # bargaining-power parameter starts at one half.
    bStart <- rep(0.5, nlevels(id))
    firstAvail <- which(!is.na(marginsDown))[1]
    alphaStart <- -1 / (marginsDown[firstAvail] * (1 - sharesDown[firstAvail]))
    parmStart <- c(alphaStart, bStart)

    od <- ownerToMatrix(down, TRUE)
    ou <- ownerToMatrix(up, TRUE)
    # An unobserved internal transfer has zero negotiated operating margin.
    marginsUp[integrated & is.na(marginsUp)] <- 0
    # Row j is the negotiated link. A seller may own other retailers,
    # and a buyer may own other suppliers. Exclude internal transfers.
    seller <- outer(owner.up.pre, owner.down.pre, "==") & !integrated
    buyer <- outer(owner.down.pre, owner.up.pre, "==") & !integrated
    ou[integrated, ] <- ou[, integrated] <- 0
    diag(ou)[integrated] <- 1
    buyer[, integrated] <- FALSE
    id <- as.integer(id)
    fitted_nests <- !is.null(nests) && spec$mode != "supplied"
    if (sparse) {
      fit <- .vertical_sparse(if (!is.null(nests)) spec, nests, sharesDown,
        marginsDown, marginsUp, od, ou, buyer, seller, integrated, id,
        down@labels, down@control.slopes)
      fit$diagnostics$moments$observed_up[is.na(up@margins)] <- NA_real_
      attr(object, "vertical_sparse") <- fit$diagnostics
      if (fitted_nests) attr(down, "vertical_identification") <- fit$identification
      if (!is.null(nests)) sigma <- fit$sigma
      alphaOpt <- fit$alpha
      bOpt <- fit$b
      mu <- fit$up
      md <- fit$down
    } else if (fitted_nests) {
      fit <- .vertical_fit_nesting(spec, nests, sharesDown, marginsDown, marginsUp,
        od, ou, buyer, seller, integrated, id, down@control.slopes)
      attr(down, "vertical_identification") <- fit$identification
      sigma <- fit$sigma
      alphaOpt <- fit$alpha
      bOpt <- fit$b
      mu <- marginsUp
      md <- fit$all_md
    }

    # Invert the within-nest probabilities before normalizing utility.
    # With no outside option normalize relative to the chosen product.
    utility <- log(sharesDown) - log(idxShare)
    if (!is.null(nests)) {
      within <- sharesDown / stats::ave(sharesDown, nests, FUN = sum)
      correction <- (1 - unname(sigma[as.character(nests)])) * log(within)
      utility <- utility - correction
      if (!is.na(idx)) utility <- utility - utility[idx]
    }
    price_gap <- (if (is2nd) pricesUp else pricesDown) - idxPrice
    if (!sparse && !fitted_nests) {
      terms <- .vertical_demand_terms(sharesDown, 1, .vertical_nests(nests, sigma))
      div <- terms$diversion
      fixed_up <- drop((ou * div) %*% marginsUp)
      buyer_up <- drop((buyer * div) %*% marginsUp)
      buyer_down <- od * div
      seller_down <- seller * div

      # At observed shares J = alpha * J0. The integration correction
      # cancels alpha, leaving only the scale of the unit markup to fit.
      analytic <- !is2nd
      if (analytic && is.null(nests)) {
        down@slopes <- list(alpha = alphaStart, meanval = utility - alphaStart * price_gap,
                            sigma = sigma)
        analytic <- isTRUE(all.equal(as.numeric(calcShares(down, TRUE)),
          as.numeric(sharesDown), tolerance = 1e-12))
      }
      if (!is2nd) {
        j <- od * terms$jacobian
        adjustment <- (t(seller) * terms$jacobian) %*% marginsUp
        response <- .vertical_solve_linear(j, cbind(sharesDown, adjustment))
        unit <- response[, 1L]
        correction <- response[, 2L]
      }
      if (!is.null(nests)) parmStart[1] <- 1

      minD <- function(theta, markups = FALSE) {
        b <- theta[-1][id]
        b[integrated] <- 1
        weight <- (1 - b) / b
        if (analytic) {
          scale <- if (is.null(nests)) -1 / theta[1] else -theta[1] / alphaStart
          md <- scale * unit - correction
          share_error <- NULL
        } else {
          # Auctions and exceptional flat normalizations need predicted shares.
          down@ownerPre <- od
          down@slopes <- list(alpha = theta[1], meanval = utility - theta[1] * price_gap,
                              sigma = sigma)
          md <- calcMargins(down, TRUE, level = TRUE)
          if (!is2nd) md <- md - correction
          share_error <- sharesDown - calcShares(down, TRUE)
        }
        if (markups) return(md)
        if (is2nd) {
          # Preserve auction objective evaluation order. Its fitted weights
          # are sensitive to rounding in the numerical gradient.
          a <- ou - buyer * weight
          d <- od * (1 - b) / b - seller
          bargaining <- drop((a * div) %*% marginsUp - (d * div) %*% md)
        } else {
          bargaining <- fixed_up - weight * buyer_up -
            weight * drop(buyer_down %*% md) + drop(seller_down %*% md)
        }
        residual <- c(bargaining, (marginsDown - md)[observed], share_error)
        if (any(!is.finite(c(residual, md))))
          stop("Nonfinite calibration residual. Check margins, prices and demand.")
        sum(residual^2)
      }

      lowerB <- rep(0.01, length(parmStart))
      lowerB[1] <- -1e9
      upperB <- rep(0.99, length(parmStart))
      upperB[1] <- -1e-9
      if (!is.null(nests)) {
        lowerB[1] <- 1e-9
        upperB[1] <- 1e9
      }
      thetaOpt <- BB::BBoptim(
        parmStart, minD, lower = lowerB, upper = upperB,
        control = object@control.slopes, quiet = TRUE
      )
      if (thetaOpt$convergence != 0) {
        warning("Calibration routine may not have converged. Optimizer Reports:\n\t",
          thetaOpt$message)
      }

      alphaOpt <- if (is.null(nests)) thetaOpt$par[1] else alphaStart / thetaOpt$par[1]
      bOpt <- thetaOpt$par[-1]
      mu <- marginsUp
      md <- minD(thetaOpt$par, markups = TRUE)
      # For fixed demand the same objective is quadratic in each pool's
      # odds. A small link can otherwise leave the optimizer at its start.
      # Keep the share weights in the original objective.
      y <- fixed_up + drop(seller_down %*% md)
      z <- buyer_up + drop(buyer_down %*% md)
      z[integrated] <- 0
      cross <- rowsum(cbind(y * z, z * z), id)
      use <- cross[, 2] > 0
      odds <- pmin(99, pmax(1 / 99, cross[use, 1] / cross[use, 2]))
      # Keep historical solutions within optimizer precision. Compare in
      # dimensionless weights since absolute markup errors depend on currency.
      candidate <- 1 / (1 + odds)
      factr <- object@control.slopes$factr
      if (is.null(factr)) factr <- 1e7
      refine <- abs(candidate - bOpt[use]) > sqrt(factr * .Machine$double.eps)
      bOpt[which(use)[refine]] <- candidate[refine]
    }
    mvalOpt <- utility - alphaOpt * price_gap
    # Keep the original pool separate from the effective weight of an
    # internal transfer. Ownership changes never re-estimate these parameters.
    div <- .vertical_demand_terms(sharesDown, 1, .vertical_nests(nests, sigma))$diversion
    attr(object, "vertical_bargaining") <- .vertical_pool_info(
      down@labels, id, bOpt[id], integrated, div, sharesDown,
      od, ou, buyer, seller, mu, md, up@margins * pricesUp, marginsDown)
    bargparmPre <- bOpt[id]
    bargparmPre[integrated] <- 1
    names(bargparmPre) <- down@labels

    down@slopes <- list(alpha = alphaOpt, meanval = mvalOpt, sigma = sigma)
    down@mktSize <- down@insideSize / down@shareInside
    object@down <- down
    up@bargpowerPre <- bargparmPre
    object@up <- up
    object@up@bargpowerPost <- .vertical_post_weights(
      object, owner.up.post, owner.down.post, down@subset)
    object <- ownerToMatrix(object, preMerger = TRUE)
    object <- ownerToMatrix(object, preMerger = FALSE)
    object
  }
)

#' @rdname vertical-methods
#' @export
setMethod(
  f = "getParms",
  signature = "VertBargBertLogit",
  definition = function(object, digits = 10) {
    up <- object@up
    down <- object@down
    if (is.list(down@slopes)) {
      result <- lapply(down@slopes, round, digits = digits)
    } else {
      result <- list(
        slopes = round(down@slopes, digits),
        intercepts = round(down@intercepts, digits)
      )
    }
    mcPre <- calcMC(object, preMerger = TRUE)
    result$mcUpPre <- round(mcPre$up, digits)
    result$mcDownPre <- round(mcPre$down, digits)
    result$bargpower <- round(up@bargpowerPre, digits)
    result
  }
)

#' @rdname vertical-methods
#' @export
setMethod(
  f = "getNestsParms",
  signature = "VertBargBertLogitNests",
  definition = function(object) getNestsParms(object@down)
)

#' @rdname vertical-methods
#' @export
setMethod(
  f = "getNestsParms",
  signature = "VertBarg2ndLogitNests",
  definition = function(object) getNestsParms(object@down)
)
