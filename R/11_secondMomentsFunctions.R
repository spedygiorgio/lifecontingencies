#############################################################################
###
###   Second moments of present values and variance of the loss.
###
###   A2xn() and AE2xn() are the second moments of the present value of term
###   (or whole life) and endowment insurances; a2xn() is the second moment of
###   the present value of a life annuity; lossVariance() applies Hattendorf's
###   theorem to the products of premium() and reserve().
###

#' Second moments of present values
#'
#' \code{A2xn} returns \eqn{{}^2A}, the second moment of the present value of
#' a term (or whole life) insurance, \code{AE2xn} the second moment of the
#' present value of an endowment insurance, and \code{a2xn} the second moment
#' \eqn{E[Y^2]} of the present value \eqn{Y} of a life annuity of 1 per year,
#' possibly deferred and temporary. With \code{\link{Axn}},
#' \code{\link{AExn}} and \code{\link{axn}} they give the variance of the
#' present value, e.g. \code{A2xn(...) - Axn(...)^2}.
#'
#' @param actuarialtable A \code{lifetable} or \code{actuarialtable} object.
#' @param x Age of the insured.
#' @param n Coverage term (payment period after the deferment for
#'   \code{a2xn}). If missing, the insurance (or annuity) is lifelong;
#'   required by \code{AE2xn}.
#' @param i Interest rate: a single number or a rate curve
#'   (\code{\link{rateCurve}}), in which case each payment is discounted
#'   with the square of its discount factor \eqn{P(0,t)^2}.
#' @param m Deferment period (\code{A2xn} and \code{a2xn}).
#' @param k Number of fractions of the year: insurances pay at the end of the
#'   \eqn{1/k}-th of year of death, annuities pay \eqn{1/k} each
#'   \eqn{1/k}-th of year.
#' @param payment Annuity timing for \code{a2xn}: \code{"advance"} (default)
#'   or \code{"arrears"}.
#'
#' @details For insurances the second moment equals the actuarial present
#'   value at the doubled force of interest \eqn{2\delta}, i.e. at the rate
#'   \eqn{(1+i)^2-1}: \code{A2xn} and \code{AE2xn} call \code{Axn} and
#'   \code{AExn} with \code{power = 2}, and are vectorised in the same way.
#'
#'   \code{a2xn} enumerates the \eqn{1/k}-th of year of death: if the last
#'   payment received is the \eqn{l}-th, \eqn{Y} is the discounted sum of the
#'   first \eqn{l} payments. This holds for deferred annuities too, where the
#'   textbook identity \eqn{\mathrm{Var}(Y) = ({}^2A - A^2)/d^2} does not
#'   apply. Note that \eqn{E[Y^2]} is \emph{not} the annuity at the doubled
#'   force of interest (\eqn{{}^2\ddot a}) and differs from
#'   \code{axn(..., power = 2)}, which squares each discounted payment.
#'   \code{a2xn} is vectorised over \code{x}, \code{n} and \code{m}.
#'
#' @return A numeric vector of second moments.
#' @seealso \code{\link{Axn}}, \code{\link{AExn}}, \code{\link{axn}},
#'   \code{\link{lossVariance}}
#' @references Dickson, D.C.M., Hardy, M.R., Waters, H.R. (2013),
#'   \emph{Actuarial Mathematics for Life Contingent Risks}, 2nd ed., Cambridge
#'   University Press, chapters 4--5.
#' @examples
#' data(soa08Act)
#' # variance of the present value of a whole life insurance at 50
#' A2xn(soa08Act, x = 50) - Axn(soa08Act, x = 50)^2
#' # standard deviation of a 20-year endowment, monthly death benefits
#' sqrt(AE2xn(soa08Act, x = 40, n = 20, k = 12) -
#'      AExn(soa08Act, x = 40, n = 20, k = 12)^2)
#' # standard deviation of a whole life annuity-due at 65 ...
#' sqrt(a2xn(soa08Act, x = 65) - axn(soa08Act, x = 65)^2)
#' # ... agrees with sqrt(2A - A^2) / d
#' d <- 0.06 / 1.06
#' sqrt(A2xn(soa08Act, x = 65) - Axn(soa08Act, x = 65)^2) / d
#' @name secondMoments
#' @rdname secondMoments
#' @export
A2xn <- function(actuarialtable, x, n, i = actuarialtable@interest, m = 0,
                 k = 1)
{
  if (missing(n))
    Axn(actuarialtable, x = x, i = i, m = m, k = k, power = 2)
  else
    Axn(actuarialtable, x = x, n = n, i = i, m = m, k = k, power = 2)
}

#' @rdname secondMoments
#' @export
AE2xn <- function(actuarialtable, x, n, i = actuarialtable@interest, k = 1)
{
  if (missing(n))
    stop("the term n is required for an endowment")
  AExn(actuarialtable, x = x, n = n, i = i, k = k, power = 2)
}

#' @rdname secondMoments
#' @export
a2xn <- function(actuarialtable, x, n, i = actuarialtable@interest, m = 0,
                 k = 1, payment = "advance")
{
  if (!inherits(actuarialtable, c("lifetable", "actuarialtable")))
    stop("Error! Only lifetable, actuarialtable classes are accepted")
  if (missing(x) || length(x) == 0L)
    stop("Error! Need age!")
  if (!is.function(i) && length(i) != 1L)
    stop("the interest rate i must be a single number or a rate curve")
  payment <- match.arg(payment, c("advance", "arrears"))
  if (missing(n))
    n <- pmax(ceiling((getOmega(actuarialtable) + 1 - x - m) * k) / k, 0)
  ntot <- max(length(x), length(n), length(m))
  x <- rep_len(x, ntot); n <- rep_len(n, ntot); m <- rep_len(m, ntot)
  if (any(x < 0, n < 0, m < 0))
    stop("Check x, n or m")
  vapply(seq_len(ntot), function(j) {
    if (n[j] <= 0) return(0)
    times <- .lcGrid(m[j], m[j] + n[j], k)
    if (payment == "arrears") times <- times + 1 / k
    S <- pxt(actuarialtable, rep(x[j], length(times)), times)
    S[is.na(S)] <- 0
    # Y = cumulated PV of the payments received while alive
    cumPV <- cumsum(.lcDisc(i, times) / k)
    # P(last payment received is the l-th) = S(tau_l) - S(tau_{l+1})
    probLast <- S - c(S[-1L], 0)
    sum(cumPV^2 * probLast)
  }, numeric(1))
}

#' Variance of the future loss (Hattendorf's theorem)
#'
#' Computes the variance of the prospective loss at time \code{t},
#' conditional on survival to \code{t}, for the products of
#' \code{\link{premium}} and \code{\link{reserve}}. Its expectation is the
#' prospective reserve.
#'
#' @inheritParams reserve
#' @param i Interest rate: a single number or a rate curve.
#' @param basis \code{"net"}, \code{"gross"} or \code{"zillmer"}, as in
#'   \code{\link{reserve}}.
#'
#' @details Over the grid of payment dates used by \code{\link{reserve}}
#'   (step \eqn{h} from \eqn{s} to \eqn{s+h}), Hattendorf's theorem gives
#'   \deqn{\mathrm{Var}(L_t) = \sum_{s \ge t} v^{2(s+h-t)}\,
#'     {}_{s-t}p_{x+t}\; p\,q\,\left(b - {}_{s+h}V - E_{s+h}\right)^2,}
#'   where \eqn{b} is the death benefit valued at \eqn{s+h}, \eqn{{}_{s+h}V}
#'   the prospective reserve, \eqn{E_{s+h}} the payments in arrears and
#'   \eqn{p = 1-q} the survival probability over the step. It holds for any
#'   premium, not only the equivalence premium. With a rate curve the
#'   discount factors \eqn{v^{h}} become the forward discount factors
#'   \eqn{P(0,s+h)/P(0,s)}. On an \code{mdt} the one-step term
#'   \eqn{p\,q\,(b - V - E)^2} becomes the variance of the value at the end
#'   of the step over all the outcomes (each decrement with its benefit,
#'   survival with \eqn{V + E}); several lives use the survival of the
#'   status. With the default
#'   \code{basis = "net"} and \code{t = 0} it is the variance of the loss at
#'   issue of the net premium.
#'
#' @return A numeric vector of variances, one per value of \code{t}.
#' @seealso \code{\link{reserve}}, \code{\link{secondMoments}}
#' @references Dickson, D.C.M., Hardy, M.R., Waters, H.R. (2013),
#'   \emph{Actuarial Mathematics for Life Contingent Risks}, 2nd ed., Cambridge
#'   University Press, chapters 6--7.
#' @examples
#' data(soa08Act)
#' # standard deviation of the loss at issue of a whole life policy
#' sqrt(lossVariance(soa08Act, "wholeLife", x = 40, t = 0, benefit = 1000))
#' # it agrees with (1 + P/d)^2 (2A - A^2)
#' P <- premium(soa08Act, "wholeLife", x = 40)
#' d <- 0.06 / 1.06
#' 1000 * (1 + P / d) * sqrt(A2xn(soa08Act, 40) - Axn(soa08Act, 40)^2)
#' # term insurance: the variance falls as the contract runs off
#' lossVariance(soa08Act, "term", x = 40, n = 20, t = c(0, 5, 10, 15),
#'              benefit = 1000, k = 12, premiumFrequency = 12)
#' @export
lossVariance <- function(actuarialtable, product = c("endowment", "term",
                         "pureEndowment", "wholeLife", "annuity"), x,
                         n = NULL, t = 0, i = NULL,
                         benefit = 1,
                         m = 0, k = 1, premiumTerm = NULL,
                         premiumFrequency = 1, expenses = NULL,
                         basis = c("net", "gross", "zillmer"), premium = NULL,
                         payment = "advance", status = "joint",
                         decrementBenefits = NULL)
{
  basis <- match.arg(basis)
  .lcCheckTimes(t)
  if (is.null(i)) i <- .lcDefaultRate(actuarialtable)
  sch <- .lcReserveSchedule(actuarialtable, match.arg(product), x, n, t, i,
                            benefit, m, k, premiumTerm, premiumFrequency,
                            expenses, basis, premium, payment, status,
                            decrementBenefits)
  rec <- .lcRecursive(sch, t, i)
  g <- rec$grid
  nG <- length(g)
  if (nG < 2L) return(numeric(length(t)))
  # prospective reserves at the grid points (stable in the tail)
  Vp <- .lcProspective(sch, g, i)
  j <- seq_len(nG - 1L)
  # one-step variance of the value at the end of the step: an exit by cause
  # c pays Bc, an exit by a cause without benefit pays 0, survival leads to
  # the reserve plus the payments in arrears R
  R <- Vp[j + 1L] + rec$E[j + 1L]
  Qc <- rec$Qc[j, , drop = FALSE]; Bc <- rec$Bc[j, , drop = FALSE]
  q0 <- pmax(rec$q[j] - rowSums(Qc), 0)     # exits without benefit
  dev <- Bc - R
  m1 <- rowSums(Qc * dev) - q0 * R
  m2 <- rowSums(Qc * dev^2) + q0 * R^2
  D <- rec$D
  contrib <- (D[j + 1L] / D[j])^2 * pmax(m2 - m1^2, 0)
  S <- rec$S
  vapply(.lcTimeKey(t), function(s) {
    js <- which(.lcTimeKey(g[j]) >= s)
    if (!length(js)) return(0)
    k0 <- match(s, .lcTimeKey(g))
    S0 <- S[k0]
    if (S0 <= 0) return(0)
    sum((D[js] / D[k0])^2 * S[js] / S0 * contrib[js])
  }, numeric(1))
}
