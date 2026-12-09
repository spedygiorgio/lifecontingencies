#############################################################################
###
###   Premiums and reserves for standard single-life products.
###
###   A product-based interface: the contract is described by a product name
###   and its parameters, and premium() / reserve() compose the elementary
###   actuarial functions (Axn, Exn, AExn, axn). Using the same description in
###   both functions guarantees that premium and reserve share the same basis.
###
###   Expense loadings follow the continental (alpha, beta, gamma) convention,
###   with Zillmer amortisation of the acquisition costs.
###

.lcProducts <- c("endowment", "term", "pureEndowment", "wholeLife", "annuity")

#' Expense loadings for premiums and reserves
#'
#' Builds the expense loadings used by \code{\link{premium}} and
#' \code{\link{reserve}}, following the continental
#' \eqn{(\alpha, \beta, \gamma)} convention.
#'
#' @param alpha Acquisition costs, as a fraction of the sum insured, incurred
#'   once at inception.
#' @param beta Collection costs, as a fraction of each gross premium.
#' @param gamma Administration costs, as a fraction of the sum insured per
#'   year, payable in advance for the whole contract term while the insured
#'   is alive.
#' @param zillmer Zillmer rate, as a fraction of the sum insured, used by the
#'   Zillmer reserve. Defaults to \code{alpha} (full zillmerisation); set a
#'   lower value when regulation caps the rate.
#'
#' @details
#' With sum insured \eqn{S}, benefit value \eqn{A} per unit of sum insured,
#' premium annuity \eqn{\ddot a^{P}} (over the premium term) and
#' administration annuity \eqn{\ddot a^{n}} (over the contract term), the
#' gross premium \eqn{P'} solves
#' \deqn{P'\,\ddot a^{P} = S A + \alpha S + \beta P' \ddot a^{P} + \gamma S \ddot a^{n},}
#' that is
#' \deqn{P' = S\,\frac{A + \alpha + \gamma\,\ddot a^{n}}{(1-\beta)\,\ddot a^{P}}.}
#'
#' @return An object of class \code{"expenseLoading"} (a named list).
#' @seealso \code{\link{premium}}, \code{\link{reserve}}
#' @examples
#' expenseLoading(alpha = 0.04, beta = 0.05, gamma = 0.002)
#' @export
expenseLoading <- function(alpha = 0, beta = 0, gamma = 0, zillmer = alpha)
{
  vals <- c(alpha = alpha, beta = beta, gamma = gamma, zillmer = zillmer)
  if (any(lengths(list(alpha, beta, gamma, zillmer)) != 1L))
    stop("alpha, beta, gamma and zillmer must be single numbers")
  if (any(!is.finite(vals)) || any(vals < 0))
    stop("expense loadings must be finite and non-negative")
  if (beta >= 1)
    stop("beta must be lower than 1")
  if (zillmer > alpha)
    warning("the Zillmer rate exceeds the acquisition loading alpha")
  structure(as.list(vals), class = "expenseLoading")
}

#' @method print expenseLoading
#' @export
print.expenseLoading <- function(x, ...)
{
  cat("Expense loadings (fractions of the sum insured unless stated)\n")
  cat(sprintf("  alpha   (acquisition, at inception) : %g\n", x$alpha))
  cat(sprintf("  beta    (collection, of each premium): %g\n", x$beta))
  cat(sprintf("  gamma   (administration, per year)   : %g\n", x$gamma))
  cat(sprintf("  zillmer (Zillmer rate)               : %g\n", x$zillmer))
  invisible(x)
}

# Normalises a contract description. Missing terms are filled with the
# product defaults; returns a list with x, n, m, premiumTerm (all recycled).
.lcContract <- function(actuarialtable, product, x, n, m, premiumTerm)
{
  omega <- getOmega(actuarialtable)
  if (missing(x) || length(x) == 0L)
    stop("Error! Need age!")
  if (product %in% c("endowment", "term", "pureEndowment") && is.null(n))
    stop("the contract term n is required for product '", product, "'")
  if (is.null(n))   # wholeLife and lifelong annuities
    n <- pmax(omega + 1 - x - m, 0)
  if (is.null(premiumTerm))
    premiumTerm <- if (product == "annuity") m else n
  ntot <- max(length(x), length(n), length(m), length(premiumTerm))
  out <- list(x = rep_len(x, ntot), n = rep_len(n, ntot),
              m = rep_len(m, ntot), premiumTerm = rep_len(premiumTerm, ntot))
  if (any(unlist(out) < 0))
    stop("Error! Negative parameters")
  if (product != "annuity" && any(out$premiumTerm > out$n))
    stop("the premium term cannot exceed the contract term")
  out
}

# Present value of the benefit per unit of sum insured (per unit of annual
# annuity amount for "annuity") at age x, remaining term n, deferment m.
.lcBenefitPV <- function(tb, product, x, n, m, i, k, payment)
{
  vapply(seq_along(x), function(j) {
    if (product == "annuity") {
      if (n[j] <= 0) return(0)
      return(axn(tb, x = x[j], n = n[j], m = m[j], i = i, k = k,
                 payment = payment))
    }
    if (n[j] <= 0) # at maturity: only the survival benefit is left
      return(if (product %in% c("endowment", "pureEndowment")) 1 else 0)
    switch(product,
      endowment     = AExn(tb, x = x[j], n = n[j], i = i, k = k),
      term          = Axn(tb, x = x[j], n = n[j], i = i, m = 0, k = k),
      wholeLife     = Axn(tb, x = x[j], n = n[j], i = i, m = 0, k = k),
      pureEndowment = Exn(tb, x = x[j], n = n[j], i = i))
  }, numeric(1))
}

# Annuity-due of 1 per year over h years, paid freq times a year. A zero term
# at inception means a single premium (value 1); otherwise 0.
.lcAnnuityDue <- function(tb, x, h, i, freq, single = FALSE)
{
  vapply(seq_along(x), function(j) {
    if (h[j] <= 0) return(if (single) 1 else 0)
    axn(tb, x = x[j], n = h[j], i = i, k = freq, payment = "advance")
  }, numeric(1))
}

.lcCheckCommon <- function(actuarialtable, product, i, expenses)
{
  if (!inherits(actuarialtable, c("lifetable", "actuarialtable")))
    stop("Error! Only lifetable, actuarialtable classes are accepted")
  if (!is.function(i) && length(i) != 1L)
    stop("the interest rate i must be a single number or a rate curve")
  if (is.null(expenses))
    expenses <- expenseLoading()
  if (!inherits(expenses, "expenseLoading"))
    stop("expenses must be created with expenseLoading()")
  expenses
}

#' Premium of a life insurance product
#'
#' Computes the net (pure) or gross (expense-loaded) premium of a standard
#' single-life product from the equivalence principle, composing
#' \code{\link{Axn}}, \code{\link{Exn}}, \code{\link{AExn}} and
#' \code{\link{axn}}.
#'
#' @param actuarialtable A \code{lifetable} or \code{actuarialtable} object.
#' @param product One of \code{"endowment"} (mista), \code{"term"}
#'   (temporanea caso morte), \code{"pureEndowment"} (capitale differito),
#'   \code{"wholeLife"} (vita intera) or \code{"annuity"} (rendita vitalizia,
#'   possibly deferred and temporary).
#' @param x Age at inception.
#' @param n Contract term. Required for \code{"endowment"}, \code{"term"} and
#'   \code{"pureEndowment"}; for \code{"wholeLife"} it defaults to the whole
#'   remaining lifetime; for \code{"annuity"} it is the payment period of the
#'   annuity after the deferment (lifelong if \code{NULL}).
#' @param i Interest rate: a single number or a curve of spot rates built with
#'   \code{\link{rateCurve}} or \code{\link{smithWilson}}. With a curve,
#'   reserves are valued prospectively with the forward rates implied at
#'   time \code{t}.
#' @param benefit Sum insured, or the annual amount for an annuity.
#' @param m Deferment period, used by \code{"annuity"} only.
#' @param k Number of benefit payments (or fractions of the year at which
#'   death benefits are paid) per year.
#' @param premiumTerm Number of years over which premiums are paid. Defaults to
#'   \code{n} (to the deferment \code{m} for annuities). \code{0} means a
#'   single premium.
#' @param premiumFrequency Number of premium instalments per year.
#' @param expenses \code{NULL} for the net premium, or an object built with
#'   \code{\link{expenseLoading}} for the gross premium.
#' @param payment Annuity payment timing for \code{"annuity"}:
#'   \code{"advance"} (default) or \code{"arrears"}.
#'
#' @details
#' Let \eqn{A} be the value at inception of the benefit per unit of
#' \code{benefit} and \eqn{\ddot a^{P}} the annuity-due over the premium term
#' paid \code{premiumFrequency} times a year (equal to 1 for a single premium).
#' The net premium is \eqn{P = S A / \ddot a^{P}}; the gross premium is
#' described in \code{\link{expenseLoading}}.
#'
#' The returned value is the \emph{annual} premium: with
#' \code{premiumFrequency = f} each instalment is \eqn{P/f}. For a single
#' premium (\code{premiumTerm = 0}) it is the single premium.
#'
#' The function is vectorised over \code{x}, \code{n}, \code{m} and
#' \code{premiumTerm}.
#'
#' @return A numeric vector of premiums.
#' @seealso \code{\link{reserve}}, \code{\link{expenseLoading}}
#' @references Dickson, D.C.M., Hardy, M.R., Waters, H.R. (2013),
#'   \emph{Actuarial Mathematics for Life Contingent Risks}, 2nd ed., Cambridge
#'   University Press, chapters 6--7.
#' @examples
#' data(soa08Act)
#' # net annual premium of a 20-year endowment, sum insured 100000
#' premium(soa08Act, "endowment", x = 40, n = 20, benefit = 100000)
#' # gross premium with acquisition, collection and administration loadings
#' load <- expenseLoading(alpha = 0.04, beta = 0.05, gamma = 0.002)
#' premium(soa08Act, "endowment", x = 40, n = 20, benefit = 100000,
#'         expenses = load)
#' # monthly instalments, premiums for 10 years only
#' premium(soa08Act, "wholeLife", x = 40, benefit = 100000,
#'         premiumTerm = 10, premiumFrequency = 12) / 12
#' # single premium of an annuity of 12000 a year deferred 25 years
#' premium(soa08Act, "annuity", x = 40, m = 25, benefit = 12000,
#'         premiumTerm = 0)
#' @export
premium <- function(actuarialtable, product = c("endowment", "term",
                    "pureEndowment", "wholeLife", "annuity"), x, n = NULL,
                    i = actuarialtable@interest, benefit = 1, m = 0, k = 1,
                    premiumTerm = NULL, premiumFrequency = 1, expenses = NULL,
                    payment = "advance")
{
  product <- match.arg(product)
  expenses <- .lcCheckCommon(actuarialtable, product, i, expenses)
  ct <- .lcContract(actuarialtable, product, x, n, m, premiumTerm)
  A <- .lcBenefitPV(actuarialtable, product, ct$x, ct$n, ct$m, i, k, payment)
  aP <- .lcAnnuityDue(actuarialtable, ct$x, ct$premiumTerm, i,
                      premiumFrequency, single = TRUE)
  # administration costs run over the whole contract (deferment included)
  aN <- .lcAnnuityDue(actuarialtable, ct$x, ct$n + ct$m, i, 1)
  num <- A + expenses$alpha + expenses$gamma * aN
  benefit * num / ((1 - expenses$beta) * aP)
}

#' Reserve of a life insurance product
#'
#' Computes the policy value (mathematical reserve) at time \code{t} of a
#' standard single-life product, on a net, gross (inventory) or Zillmer basis,
#' with the prospective, retrospective or recursive method.
#'
#' @inheritParams premium
#' @param t Time since inception (in years) at which the reserve is computed,
#'   \eqn{0 \le t \le n + m}. Can be a vector.
#' @param basis \code{"net"} (riserva pura), \code{"gross"} (riserva di
#'   inventario: future gross premiums against future benefits and expenses),
#'   \code{"zillmer"} (net reserve less the unamortised Zillmer amount) or
#'   \code{"fpt"} (full preliminary term).
#' @param method \code{"prospective"}, \code{"retrospective"} or
#'   \code{"recursive"}. The three agree when the premium satisfies the
#'   equivalence principle on the same basis.
#' @param premium Annual premium actually charged. If \code{NULL} (default) it
#'   is computed with \code{\link{premium}} on the chosen basis.
#'
#' @details
#' With remaining values at age \eqn{x+t}:
#' \itemize{
#'   \item net: \eqn{{}_tV = S A_{x+t} - P \ddot a^{P}_{x+t}};
#'   \item gross: \eqn{{}_tV = S (A_{x+t} + \gamma \ddot a^{n}_{x+t}) -
#'     (1-\beta) P' \ddot a^{P}_{x+t}}, which equals \eqn{-\alpha S} at
#'     inception;
#'   \item zillmer: \eqn{{}_tV^{Z} = {}_tV^{net} - Z S\,
#'     \ddot a^{P}_{x+t}/\ddot a^{P}_{x}}, where \eqn{Z} is the Zillmer rate.
#'     It equals \eqn{-Z S} at inception and the net reserve once premiums
#'     have stopped. Regulation may require flooring it at zero;
#'   \item fpt (full preliminary term): the first-year premium only buys
#'     one-year term cover, \eqn{S A^1_{x:\overline{1}|}}, and the renewal
#'     premium is the net premium of the same contract issued at \eqn{x+1} for
#'     \eqn{n-1} years with one year less of premiums. Hence
#'     \eqn{{}_0V^{FPT} = {}_1V^{FPT} = 0} and
#'     \eqn{{}_tV^{FPT}_x = {}_{t-1}V_{x+1}} for \eqn{t \ge 1}. It applies to
#'     insurance products with at least two years of premiums; expenses are
#'     ignored and reserves inside the first policy year are not provided.
#' }
#' The retrospective reserve accumulates past premiums less past benefits and
#' expenses with interest and survivorship. The recursive method applies
#' Fackler's recursion
#' \eqn{({}_tV + P_t - E_t)(1+i) = q_{x+t} b_{t+1} + p_{x+t}\,{}_{t+1}V}
#' year by year from inception; it requires \code{k = 1},
#' \code{premiumFrequency = 1} and integer \code{t}.
#'
#' The value at the maturity date is the reserve just before the survival
#' benefit is paid (the sum insured for endowments, 0 for term insurance).
#'
#' @return A numeric vector of reserves, one per value of \code{t}.
#' @seealso \code{\link{premium}}, \code{\link{expenseLoading}}
#' @references Dickson, D.C.M., Hardy, M.R., Waters, H.R. (2013),
#'   \emph{Actuarial Mathematics for Life Contingent Risks}, 2nd ed., Cambridge
#'   University Press, chapter 7.
#' @examples
#' data(soa08Act)
#' load <- expenseLoading(alpha = 0.04, beta = 0.05, gamma = 0.002)
#' # net and Zillmer reserves of a 20-year endowment, yearly
#' reserve(soa08Act, "endowment", x = 40, n = 20, t = 0:20, benefit = 100000)
#' reserve(soa08Act, "endowment", x = 40, n = 20, t = 0:20, benefit = 100000,
#'         expenses = load, basis = "zillmer")
#' # the three methods agree
#' sapply(c("prospective", "retrospective", "recursive"), function(mt)
#'   reserve(soa08Act, "term", x = 40, n = 20, t = 7, benefit = 100000,
#'           method = mt))
#' @export
reserve <- function(actuarialtable, product = c("endowment", "term",
                    "pureEndowment", "wholeLife", "annuity"), x, n = NULL, t,
                    i = actuarialtable@interest, benefit = 1, m = 0, k = 1,
                    premiumTerm = NULL, premiumFrequency = 1, expenses = NULL,
                    basis = c("net", "gross", "zillmer", "fpt"),
                    method = c("prospective", "retrospective", "recursive"),
                    premium = NULL, payment = "advance")
{
  product <- match.arg(product)
  basis <- match.arg(basis)
  method <- match.arg(method)
  expenses <- .lcCheckCommon(actuarialtable, product, i, expenses)
  if (missing(t))
    stop("the valuation time t is required")
  if (length(x) != 1L || length(m) != 1L || length(n) > 1L ||
      length(premiumTerm) > 1L)
    stop("reserve() values one contract at a time: x, n, m and premiumTerm ",
         "must be single values (t can be a vector)")
  ct <- .lcContract(actuarialtable, product, x, n, m, premiumTerm)
  term <- ct$n + ct$m           # total duration of the contract
  if (any(t < 0 | t > term))
    stop("t must lie between 0 and the contract duration ", term)
  if (method != "prospective")
    .lcNoCurve(i, paste("the", method, "method"))
  if (basis == "fpt")
    return(.lcFPT(actuarialtable, product, x, ct, t, i, benefit, k,
                  premiumFrequency, method, premium, payment))

  # loadings relevant to the basis
  ld <- switch(basis,
    net     = list(alpha = 0, beta = 0, gamma = 0),
    zillmer = list(alpha = expenses$zillmer, beta = 0, gamma = 0),
    gross   = expenses[c("alpha", "beta", "gamma")])
  if (is.null(premium)) {
    premium <- if (basis == "gross")
      premium(actuarialtable, product, x = x, n = ct$n, i = i,
              benefit = benefit, m = ct$m, k = k, premiumTerm = ct$premiumTerm,
              premiumFrequency = premiumFrequency, expenses = expenses,
              payment = payment)
    else  # net premium; the Zillmer amount is handled in the reserve formula
      premium(actuarialtable, product, x = x, n = ct$n, i = i,
              benefit = benefit, m = ct$m, k = k, premiumTerm = ct$premiumTerm,
              premiumFrequency = premiumFrequency, payment = payment)
  }
  zill <- if (basis == "zillmer") ld$alpha else 0
  aP0 <- .lcAnnuityDue(actuarialtable, x, ct$premiumTerm, i, premiumFrequency,
                       single = TRUE)

  # prospective value at a single time s (exact, any s)
  iCurve <- i
  prosp <- function(s) {
    i <- .lcShiftRate(iCurve, s)  # forward rates seen from time s
    xs <- x + s
    nRem <- if (product == "annuity") pmax(ct$n - pmax(s - ct$m, 0), 0)
            else ct$n - s
    mRem <- pmax(ct$m - s, 0)
    # a single premium is already paid after inception
    pRem <- if (ct$premiumTerm == 0) 0 else pmax(ct$premiumTerm - s, 0)
    A <- .lcBenefitPV(actuarialtable, product, xs, nRem, mRem, i, k, payment)
    aP <- if (ct$premiumTerm == 0 && s == 0) 1 else
      .lcAnnuityDue(actuarialtable, xs, pRem, i, premiumFrequency)
    aN <- .lcAnnuityDue(actuarialtable, xs, term - s, i, 1)
    # gross basis: at s = 0 this is -alpha * benefit, the acquisition cost
    v <- benefit * (A + ld$gamma * aN) - (1 - ld$beta) * premium * aP
    if (zill > 0) v <- v - zill * benefit * aP / aP0
    v
  }

  if (method == "prospective")
    return(vapply(t, prosp, numeric(1)))

  if (method == "retrospective") {
    retro <- function(s) {
      if (s == 0) return(prosp(0))
      E <- Exn(actuarialtable, x = x, n = s, i = i)
      if (E <= 0) stop("survival to time ", s, " has zero probability")
      # past premiums and past benefits/expenses, valued at inception
      aPast <- if (ct$premiumTerm == 0) 1 else
        .lcAnnuityDue(actuarialtable, x, min(s, ct$premiumTerm), i,
                      premiumFrequency)
      bPast <- .lcPastBenefitPV(actuarialtable, product, x, ct$n, ct$m, s, i,
                                k, payment)
      gPast <- .lcAnnuityDue(actuarialtable, x, s, i, 1)
      pastPrem <- (1 - ld$beta) * premium * aPast
      pastOut <- benefit * (bPast + ld$gamma * gPast) +
        if (basis == "gross") benefit * ld$alpha else 0
      v <- (pastPrem - pastOut) / E
      if (zill > 0) {
        aPs <- if (ct$premiumTerm == 0) 0 else
          .lcAnnuityDue(actuarialtable, x + s, max(ct$premiumTerm - s, 0), i,
                        premiumFrequency)
        v <- v - zill * benefit * aPs / aP0
      }
      v
    }
    return(vapply(t, retro, numeric(1)))
  }

  # recursive (Fackler), yearly steps from inception
  if (k != 1 || premiumFrequency != 1)
    stop("the recursive method requires k = 1 and premiumFrequency = 1")
  if (any(t != round(t)))
    stop("the recursive method requires integer t")
  .lcFackler(actuarialtable, product, x, ct, t, i, benefit, premium, ld, zill,
             aP0, payment, prosp(0))
}

# PV at inception of the benefits paid in [0, s): deaths for insurances,
# annuity payments for annuities, nothing for pure endowments (paid at n).
.lcPastBenefitPV <- function(tb, product, x, n, m, s, i, k, payment)
{
  switch(product,
    pureEndowment = 0,
    endowment     = ,
    term          = ,
    wholeLife     = Axn(tb, x = x, n = min(s, n), i = i, m = 0, k = k),
    annuity       = {
      h <- min(max(s - m, 0), n)
      if (h <= 0) 0 else
        axn(tb, x = x, n = h, m = m, i = i, k = k, payment = payment)
    })
}

.lcFackler <- function(tb, product, x, ct, t, i, benefit, premium, ld, zill,
                       aP0, payment, V0)
{
  term <- ct$n + ct$m
  tmax <- max(t)
  V <- numeric(tmax + 1L)
  V[1] <- V0
  # Zillmer: net premium plus the amortisation of the Zillmer amount
  P <- premium + zill * benefit / aP0
  if (product == "annuity" && payment != "advance")
    stop("the recursive method supports annuities payable in advance only")
  for (s in seq_len(tmax) - 1L) {
    q <- 1 - pxt(tb, x + s, 1)
    p <- 1 - q
    if (p <= 0) { V[s + 2L] <- 0; next }
    paying <- s < ct$premiumTerm || (ct$premiumTerm == 0 && s == 0)
    prem <- if (paying) (1 - ld$beta) * P else 0
    expn <- benefit * ld$gamma
    death <- if (product %in% c("endowment", "term", "wholeLife") && s < ct$n)
      benefit else 0
    annPay <- if (product == "annuity" && s >= ct$m && s < ct$m + ct$n)
      benefit else 0
    start <- V[s + 1L] + prem - expn - annPay
    V[s + 2L] <- (start * (1 + i) - q * death) / p
  }
  V[t + 1L]
}

# Full preliminary term: renewal contract issued at x + 1 for n - 1 years.
.lcFPT <- function(tb, product, x, ct, t, i, benefit, k, freq, method,
                   premium, payment)
{
  if (product == "annuity")
    stop("the full preliminary term basis applies to insurance products only")
  if (!is.null(premium))
    stop("a premium cannot be supplied with basis = \"fpt\"")
  if (ct$premiumTerm < 2)
    stop("the full preliminary term basis needs at least two years of premiums")
  if (any(t > 0 & t < 1))
    stop("full preliminary term reserves inside the first policy year are not provided")
  vapply(t, function(s) {
    if (s == 0) return(0)
    reserve(tb, product, x = x + 1, n = ct$n - 1, t = s - 1,
            i = .lcShiftRate(i, 1),
            benefit = benefit, k = k, premiumTerm = ct$premiumTerm - 1,
            premiumFrequency = freq, basis = "net", method = method,
            payment = payment)
  }, numeric(1))
}

#' Variance of the future loss (Hattendorf)
#'
#' Variance of the prospective loss random variable \eqn{{}_tL} of a standard
#' single-life product, conditional on survival to time \code{t}, computed with
#' Hattendorf's theorem.
#'
#' @inheritParams reserve
#' @param t Integer time(s) since inception, \eqn{0 \le t \le n + m}.
#' @param basis \code{"net"} (net premium, no expenses) or \code{"gross"}
#'   (gross premium, expenses as cash flows). Deterministic expenses do not add
#'   variance, but the premium level does.
#' @param premium Annual premium actually charged; if \code{NULL} the
#'   equivalence premium on the chosen basis.
#'
#' @details
#' Writing \eqn{{}_tL - {}_tV = \sum_{h \ge 0} v^{h} \Lambda_{t+h}} with
#' \eqn{\Lambda_h = v (b_{h+1} - {}_{h+1}V)(\mathbf{1}_{\{\textrm{death in year } h+1\}} - q_{x+h})},
#' the one-year losses are uncorrelated and
#' \deqn{\mathrm{Var}({}_tL) = \sum_{h \ge t} v^{2(h-t+1)}\, {}_{h-t}p_{x+t}\,
#'   p_{x+h}\, q_{x+h}\, (b_{h+1} - {}_{h+1}V)^2 ,}
#' where \eqn{b_{h+1}} is the death benefit paid at the end of year
#' \eqn{h+1} and \eqn{{}_{h+1}V} the reserve on the same premium. For a whole
#' life or endowment policy on the net basis this reduces to
#' \eqn{(S + P/d)^2\,({}^2A - A^2)}.
#'
#' Annual premiums, yearly death benefits (\code{k = 1}) and annuities payable
#' in advance are assumed.
#'
#' @return A numeric vector of variances, one per value of \code{t}.
#' @seealso \code{\link{reserve}}, \code{\link{premium}}
#' @references Dickson, D.C.M., Hardy, M.R., Waters, H.R. (2013),
#'   \emph{Actuarial Mathematics for Life Contingent Risks}, 2nd ed., Cambridge
#'   University Press, section 7.7.
#' @examples
#' data(soa08Act)
#' # standard deviation of the loss at issue of a 20-year endowment
#' sqrt(lossVariance(soa08Act, "endowment", x = 40, n = 20, benefit = 100000))
#' # it shrinks with duration
#' sqrt(lossVariance(soa08Act, "term", x = 40, n = 20, t = c(0, 10, 19),
#'                   benefit = 100000))
#' @export
lossVariance <- function(actuarialtable, product = c("endowment", "term",
                         "pureEndowment", "wholeLife", "annuity"), x,
                         n = NULL, t = 0, i = actuarialtable@interest,
                         benefit = 1, m = 0, premiumTerm = NULL,
                         expenses = NULL, basis = c("net", "gross"),
                         premium = NULL)
{
  product <- match.arg(product)
  basis <- match.arg(basis)
  expenses <- .lcCheckCommon(actuarialtable, product, i, expenses)
  .lcNoCurve(i, "lossVariance()")
  if (length(x) != 1L || length(m) != 1L || length(n) > 1L ||
      length(premiumTerm) > 1L)
    stop("lossVariance() values one contract at a time: x, n, m and ",
         "premiumTerm must be single values (t can be a vector)")
  ct <- .lcContract(actuarialtable, product, x, n, m, premiumTerm)
  term <- ct$n + ct$m
  if (any(t < 0 | t > term | t != round(t)))
    stop("t must be an integer between 0 and the contract duration ", term)
  if (is.null(premium))
    premium <- premium(actuarialtable, product, x = x, n = ct$n, i = i,
                       benefit = benefit, m = ct$m,
                       premiumTerm = ct$premiumTerm,
                       expenses = if (basis == "gross") expenses else NULL)
  if (term == 0) return(rep(0, length(t)))
  h <- 0:(term - 1)
  V <- reserve(actuarialtable, product, x = x, n = ct$n, t = h + 1, i = i,
               benefit = benefit, m = ct$m, premiumTerm = ct$premiumTerm,
               expenses = expenses, basis = basis, premium = premium)
  q <- 1 - pxt(actuarialtable, x + h, 1)
  b <- if (product %in% c("endowment", "term", "wholeLife"))
    ifelse(h < ct$n, benefit, 0) else rep(0, term)
  v <- 1 / (1 + i)
  oneYear <- v^2 * (1 - q) * q * (b - V)^2  # Var(Lambda_h | alive at h)
  vapply(t, function(s) {
    if (s >= term) return(0)
    idx <- (s:(term - 1)) + 1L
    surv <- c(1, cumprod(1 - q[idx]))[seq_along(idx)]
    sum(v^(2 * (idx - 1L - s)) * surv * oneYear[idx])
  }, numeric(1))
}
