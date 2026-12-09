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

.lcCheckApprox <- function(type, i)
{
  if (type != "EV")
    stop("continuous and Woolhouse values are available for type = \"EV\" only")
  if (is.function(i) || length(i) != 1L)
    stop("continuous and Woolhouse values need a single interest rate i")
}

# Continuous (or Woolhouse m-thly) annuity, deferred m, temporary n.
.lcAnnuityApprox <- function(tb, x, n, i, m, k, power, payment, woolhouse)
{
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
  args <- list(actuarialtable = tb, x = x, i = i, m = m, k = 1, power = power)
  if (!is.null(n)) args$n <- n
  A <- do.call(Axn, args)
  ip <- (1 + i)^power - 1
  ip / log(1 + ip) * A
}
