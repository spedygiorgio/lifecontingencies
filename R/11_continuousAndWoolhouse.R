#############################################################################
###
###   Continuous insurances and annuities (k = Inf, uniform distribution of
###   deaths) and Woolhouse's approximation for m-thly / continuous
###   annuities. Called by axn(), Axn() and AExn().
###

# Force of mortality at age y estimated from the life table,
# mu_y ~ -(log p_{y-1} + log p_y) / 2 (Dickson, Hardy and Waters, 2013, 5.11).
.lcMuEstimate <- function(tb, y)
{
  ages <- tb@x
  vapply(y, function(a) {
    lp <- c(if (a - 1 >= min(ages)) log(pxt(tb, a - 1, 1)) else NA,
            log(pxt(tb, a, 1)))
    lp <- lp[is.finite(lp)]
    if (length(lp) == 0L) NA_real_ else -mean(lp)
  }, numeric(1))
}

.lcCheckApprox <- function(type, i, woolhouse = FALSE)
{
  if (type != "EV")
    stop("continuous and Woolhouse values are available for type = \"EV\" only")
  if (is.function(i)) {
    if (woolhouse)
      stop("Woolhouse values need a single interest rate i, not a rate curve")
  } else if (length(i) != 1L)
    stop("continuous and Woolhouse values need a single interest rate i")
}

# Continuous annuity or insurance discounted with a rate curve, under the
# uniform distribution of deaths: the survival function is linear within
# each year of age, so the annuity integrand is (linear) x (discount factor)
# and the density of the time of death is constant within each year of age.
# Each year of age (split also at the curve maturities) is integrated with
# 8-point Gauss-Legendre quadrature.
.lcGL8 <- local({
  z <- c(-0.9602898564975363, -0.7966664774136267, -0.5255324099163290,
         -0.1834346424956498, 0.1834346424956498, 0.5255324099163290,
         0.7966664774136267, 0.9602898564975363)
  w <- c(0.1012285362903763, 0.2223810344533745, 0.3137066458778873,
         0.3626837833783620, 0.3626837833783620, 0.3137066458778873,
         0.2223810344533745, 0.1012285362903763)
  list(z = z, w = w)
})

.lcContinuousCurve <- function(tb, x, n, i, m, power, what)
{
  if (is.null(n)) n <- pmax(getOmega(tb) + 1 - x - m, 0)
  ntot <- max(length(x), length(n), length(m))
  x <- rep_len(x, ntot); n <- rep_len(n, ntot); m <- rep_len(m, ntot)
  if (any(x < 0, n < 0, m < 0))
    stop("Check x, n or m")
  mats <- attr(i, "maturities")
  vapply(seq_len(ntot), function(j) {
    a <- m[j]; b <- m[j] + n[j]
    if (b <= a) return(0)
    # breakpoints: integer ages of the life and maturities of the curve
    br <- c(a, b, (ceiling(x[j]) - x[j]) + seq(0, ceiling(b) + 1), mats)
    br <- sort(unique(br[br >= a & br <= b]))
    lo <- br[-length(br)]; hi <- br[-1L]
    S <- function(tt) {
      out <- pxt(tb, rep(x[j], length(tt)), tt)
      out[is.na(out)] <- 0
      out
    }
    nodes <- outer((hi - lo) / 2, .lcGL8$z) + (hi + lo) / 2
    wts <- outer((hi - lo) / 2, .lcGL8$w)
    disc <- matrix(.lcDisc(i, as.vector(nodes))^power, nrow = length(lo))
    if (what == "annuity") {
      sum(wts * disc * matrix(S(as.vector(nodes)), nrow = length(lo)))
    } else {
      dens <- (S(lo) - S(hi)) / (hi - lo)    # constant within a year of age
      sum(dens * rowSums(wts * disc))
    }
  }, numeric(1))
}

# Continuous (or Woolhouse m-thly) annuity, deferred m, temporary n.
.lcAnnuityApprox <- function(tb, x, n, i, m, k, power, payment, woolhouse)
{
  if (is.function(i))   # continuous annuity on a rate curve (not Woolhouse)
    return(.lcContinuousCurve(tb, x, n, i, m, power, "annuity"))
  ip <- (1 + i)^power - 1               # discounting at power * delta
  delta <- log(1 + ip)
  if (is.null(n)) n <- pmax(getOmega(tb) + 1 - x - m, 0)
  ntot <- max(length(x), length(n), length(m))
  x <- rep_len(x, ntot); n <- rep_len(n, ntot); m <- rep_len(m, ntot)
  if (any(x < 0, n < 0, m < 0))
    stop("Check x, n or m")
  a1 <- axn(tb, x = x, n = n, m = m, i = ip, k = 1, payment = "advance")
  Em <- Exn(tb, x = x, n = m, i = ip)
  Emn <- Exn(tb, x = x, n = m + n, i = ip)
  if (!woolhouse) {
    # UDD: a-bar = alpha(inf) a-due - beta(inf) (mEx - m+nEx)
    d <- ip / (1 + ip)
    out <- ip * d / delta^2 * a1 - (ip - delta) / delta^2 * (Em - Emn)
  } else {
    c1 <- if (is.infinite(k)) 1 / 2 else (k - 1) / (2 * k)
    c2 <- if (is.infinite(k)) 1 / 12 else (k^2 - 1) / (12 * k^2)
    term <- function(E, age) ifelse(E > 0, E * (delta + .lcMuEstimate(tb, age)), 0)
    out <- a1 - c1 * (Em - Emn) -
      c2 * (term(Em, x + m) - term(Emn, x + m + n))
    if (payment == "immediate" && is.finite(k))
      out <- out - (Em - Emn) / k
  }
  out[n <= 0] <- 0
  out
}

# Continuous term insurance under UDD: A-bar = (i / delta) A.
.lcContinuousInsurance <- function(tb, x, n, i, m, power)
{
  if (is.function(i))
    return(.lcContinuousCurve(tb, x, n, i, m, power, "insurance"))
  args <- list(actuarialtable = tb, x = x, i = i, m = m, k = 1, power = power)
  if (!is.null(n)) args$n <- n
  A <- do.call(Axn, args)
  ip <- (1 + i)^power - 1
  ip / log(1 + ip) * A
}
