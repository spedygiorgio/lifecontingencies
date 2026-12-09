#############################################################################
###
###   Term structures of interest rates. A curve is a function of the time
###   to maturity returning annually compounded spot rates; it can be passed
###   as the interest argument i of the actuarial functions (Exn, Axn, AExn,
###   axn, presentValue, premium, reserve).
###

.lcNewCurve <- function(fun, maturities, rates, method, extra = list())
{
  structure(fun, class = c("rateCurve", "function"),
            maturities = maturities, rates = rates, method = method,
            details = extra)
}

.lcCheckCurveInput <- function(maturities, rates)
{
  if (length(maturities) != length(rates) || length(rates) < 1L)
    stop("maturities and rates must have the same (positive) length")
  if (any(!is.finite(maturities)) || any(!is.finite(rates)))
    stop("maturities and rates must be finite")
  if (any(maturities <= 0) || any(diff(maturities) <= 0))
    stop("maturities must be positive and increasing")
  if (any(rates <= -1))
    stop("rates must be greater than -1")
}

#' Term structure of interest rates
#'
#' Builds a curve of annually compounded spot rates from rates observed at a
#' set of maturities. The curve is a function of the time to maturity and can
#' be used as the interest rate \code{i} of the actuarial functions.
#'
#' @param maturities Increasing positive maturities (years).
#' @param rates Annually compounded spot rates at \code{maturities}.
#' @param method \code{"flatForward"} (default: log discount factors are
#'   interpolated linearly, i.e. forward rates are constant between
#'   maturities and the last forward rate is extrapolated) or \code{"linear"}
#'   (spot rates interpolated linearly, constant beyond the end points).
#'
#' @return A function of class \code{"rateCurve"} returning the spot rate for
#'   each time to maturity \eqn{t}; discount factors are \eqn{(1+r(t))^{-t}}.
#' @seealso \code{\link{smithWilson}}
#' @examples
#' curve <- rateCurve(c(1, 5, 10, 20), c(0.020, 0.025, 0.030, 0.032))
#' curve(c(0.5, 1, 7, 30))
#' data(soa08Act)
#' # actuarial values discounted with the curve instead of a flat rate
#' axn(soa08Act, x = 65, n = 20, i = curve)
#' premium(soa08Act, "endowment", x = 40, n = 20, i = curve, benefit = 1000)
#' @export
rateCurve <- function(maturities, rates, method = c("flatForward", "linear"))
{
  method <- match.arg(method)
  .lcCheckCurveInput(maturities, rates)
  u <- maturities; r <- rates
  if (method == "linear") {
    fun <- function(t) stats::approx(u, r, xout = as.numeric(t), rule = 2,
                                     ties = "ordered")$y
  } else {
    L <- c(0, u * log1p(r))          # -log discount factor at 0 and maturities
    tt <- c(0, u)
    fLast <- if (length(u) > 1L) diff(utils::tail(L, 2)) / diff(utils::tail(tt, 2))
             else L[2] / u[1]
    fun <- function(t) {
      t <- as.numeric(t)
      Lt <- ifelse(t <= max(u),
                   stats::approx(tt, L, xout = pmin(t, max(u)), ties = "ordered")$y,
                   max(L) + fLast * (t - max(u)))
      out <- expm1(Lt / t)
      out[t <= 0] <- r[1]
      out
    }
  }
  .lcNewCurve(fun, u, r, method)
}

#' Smith-Wilson yield curve
#'
#' Fits and extrapolates a yield curve with the Smith-Wilson method used by
#' EIOPA for the Solvency II risk-free rates, from zero-coupon spot rates.
#'
#' @param maturities Increasing positive maturities of the liquid rates.
#' @param rates Annually compounded zero-coupon spot rates at
#'   \code{maturities}.
#' @param ufr Ultimate forward rate (annually compounded).
#' @param alpha Convergence speed parameter (\eqn{\alpha > 0}).
#'
#' @details With \eqn{\omega = \log(1 + UFR)} and the Wilson function
#' \deqn{W(t,u) = e^{-\omega(t+u)}\left(\alpha\min(t,u) - \tfrac12 e^{-\alpha\max(t,u)}
#'   \left(e^{\alpha\min(t,u)} - e^{-\alpha\min(t,u)}\right)\right),}
#' the discount factors are \eqn{P(t) = e^{-\omega t} + \sum_j \zeta_j W(t, u_j)},
#' where \eqn{\zeta} solves \eqn{W\zeta = m - \mu} with market prices
#' \eqn{m_j = (1 + r_j)^{-u_j}} and \eqn{\mu_j = e^{-\omega u_j}}. The curve
#' fits the input rates exactly and its forward rates converge to the UFR.
#' This is the zero-coupon form of the method; EIOPA's production curve also
#' adjusts swap rates for credit risk and calibrates \eqn{\alpha} so that the
#' forward rate is within one basis point of the UFR at the convergence point.
#'
#' @return A \code{"rateCurve"} function, see \code{\link{rateCurve}}.
#' @references EIOPA (2023), \emph{Technical documentation of the methodology to
#'   derive EIOPA's risk-free interest rate term structures}, section 7.
#'   Smith, A., Wilson, T. (2001), \emph{Fitting yield curves with long term
#'   constraints}, Bacon & Woodrow.
#' @examples
#' sw <- smithWilson(c(1, 2, 5, 10, 20), c(0.030, 0.031, 0.029, 0.028, 0.027),
#'                   ufr = 0.033, alpha = 0.12)
#' sw(c(1, 20, 60, 120))
#' data(soa08Act)
#' Axn(soa08Act, x = 40, i = sw)
#' @export
smithWilson <- function(maturities, rates, ufr, alpha = 0.1)
{
  .lcCheckCurveInput(maturities, rates)
  if (length(ufr) != 1L || !is.finite(ufr) || ufr <= -1)
    stop("ufr must be a single rate greater than -1")
  if (length(alpha) != 1L || !is.finite(alpha) || alpha <= 0)
    stop("alpha must be a single positive number")
  u <- maturities
  omega <- log1p(ufr)
  W <- function(t, v) {
    mn <- pmin(t, v); mx <- pmax(t, v)
    exp(-omega * (t + v)) *
      (alpha * mn - 0.5 * exp(-alpha * mx) * (exp(alpha * mn) - exp(-alpha * mn)))
  }
  zeta <- solve(outer(u, u, W), (1 + rates)^(-u) - exp(-omega * u))
  P <- function(t) exp(-omega * t) + as.vector(outer(t, u, W) %*% zeta)
  fun <- function(t) {
    t <- as.numeric(t)
    out <- numeric(length(t))
    pos <- t > 0
    out[pos] <- P(t[pos])^(-1 / t[pos]) - 1
    out[!pos] <- P(1e-6)^(-1e6) - 1
    out
  }
  .lcNewCurve(fun, u, rates, "Smith-Wilson",
              list(ufr = ufr, alpha = alpha, zeta = zeta))
}

#' @method print rateCurve
#' @export
print.rateCurve <- function(x, ...)
{
  cat("Term structure of interest rates (", attr(x, "method"), ")\n", sep = "")
  det <- attr(x, "details")
  if (!is.null(det$ufr))
    cat("UFR:", det$ufr, " alpha:", det$alpha, "\n")
  t <- sort(unique(c(attr(x, "maturities"), c(1, 5, 10, 20, 30, 50, 100))))
  print(data.frame(maturity = t, spot = round(x(t), 6)), row.names = FALSE)
  invisible(x)
}

# Rate function seen from time s: flows at time s + u discounted with the
# forward discount factors P(s + u) / P(s).
.lcShiftRate <- function(i, s)
{
  if (!is.function(i) || s == 0) return(i)
  df <- function(t) (1 + i(t))^(-t)
  dfs <- df(s)
  function(u) {
    u <- as.numeric(u)
    out <- numeric(length(u))
    pos <- u > 0
    out[pos] <- (dfs / df(s + u[pos]))^(1 / u[pos]) - 1
    out[!pos] <- dfs / df(s + 1) - 1
    out
  }
}

.lcNoCurve <- function(i, what)
{
  if (is.function(i))
    stop(what, " is not available with an interest rate curve")
}
