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
#' @param beta Collection costs (or renewal commissions), as a fraction of
#'   each gross premium.
#' @param beta1 Costs proportional to the gross premiums paid in the first
#'   policy year (typically first-year commissions plus premium taxes), as a
#'   fraction of each such premium. Defaults to \code{beta}, i.e. the same
#'   rate in every year. It replaces \code{beta} on the premium instalments
#'   due in \eqn{[0, 1)}; for a single premium it is the rate on that premium.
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
#' When the first-year rate \eqn{\beta_1} differs from \eqn{\beta}, the
#' extra cost \eqn{(\beta_1 - \beta) P'} on the premiums of the first year is
#' added to the outgo. The gross premium still enters linearly, so the
#' equivalence equation is solved in closed form:
#' \deqn{P' = S\,\frac{A + \alpha + \gamma\,\ddot a^{n}}{(1-\beta)\,\ddot a^{P}
#'   - (\beta_1 - \beta)\,\ddot a^{P,1}},}
#' where \eqn{\ddot a^{P,1}} is the value of the premium instalments due in
#' the first year (\eqn{\ddot a^{(f)}_{x:\overline{1}|}} with \eqn{f}
#' instalments a year, 1 for a single premium). The denominator is always
#' positive because \eqn{\beta, \beta_1 < 1}.
#'
#' Typical exam-style expense bases map as follows, with sum insured \eqn{S}:
#' first-year and renewal percentages of premium go to \code{beta1} and
#' \code{beta}; renewal per-policy and per-mille expenses \eqn{e_r} (paid
#' every year of the contract) give \code{gamma} \eqn{= e_r/S}; the excess
#' \eqn{e_1 - e_r} of the first-year ones gives \code{alpha}
#' \eqn{= (e_1 - e_r)/S}.
#'
#' @return An object of class \code{"expenseLoading"} (a named list).
#' @seealso \code{\link{premium}}, \code{\link{reserve}}
#' @examples
#' expenseLoading(alpha = 0.04, beta = 0.05, gamma = 0.002)
#' # 40% of the first-year premiums (commission), 10% of renewal premiums,
#' # 75 per policy in year 1 and 25 a year afterwards, sum insured 100000
#' expenseLoading(alpha = 50 / 1e5, beta = 0.10, beta1 = 0.40,
#'                gamma = 25 / 1e5)
#' @export
expenseLoading <- function(alpha = 0, beta = 0, gamma = 0, zillmer = alpha,
                           beta1 = beta)
{
  if (any(lengths(list(alpha, beta, gamma, zillmer, beta1)) != 1L))
    stop("alpha, beta, beta1, gamma and zillmer must be single numbers")
  vals <- c(alpha = alpha, beta = beta, gamma = gamma, zillmer = zillmer,
            beta1 = beta1)
  if (any(!is.finite(vals)) || any(vals < 0))
    stop("expense loadings must be finite and non-negative")
  if (beta >= 1 || beta1 >= 1)
    stop("beta and beta1 must be lower than 1")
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
  b1 <- .lcBeta1(x)
  if (b1 != x$beta)
    cat(sprintf("  beta1   (of first-year premiums)     : %g\n", b1))
  cat(sprintf("  gamma   (administration, per year)   : %g\n", x$gamma))
  cat(sprintf("  zillmer (Zillmer rate)               : %g\n", x$zillmer))
  invisible(x)
}

# First-year premium rate; objects created before beta1 existed lack it.
.lcBeta1 <- function(ld) if (is.null(ld$beta1)) ld$beta else ld$beta1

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

###
###   Survival models. The cash-flow engine sees a contract through a
###   "model": the survival function of the insured status since inception
###   and one or more exit causes, each with the cumulative probability of
###   leaving by that cause and the benefit paid (as a multiple of the sum
###   insured). A single life table has one cause (death); a list of tables
###   gives a joint-life or last-survivor status; an mdt has one cause per
###   decrement.
###

.lcIsSingle <- function(object)
  inherits(object, c("lifetable", "actuarialtable"))

.lcIsTableList <- function(object)
  is.list(object) && !is.object(object)

# Interest rate used when i is not given: the rate of the (first) table.
.lcDefaultRate <- function(object)
{
  if (!.lcIsSingle(object) && !.lcIsTableList(object) &&
      !methods::is(object, "mdt"))
    stop("Error! Only lifetable, actuarialtable, mdt objects or lists of ",
         "tables are accepted")
  tb <- if (.lcIsTableList(object) && length(object)) object[[1L]] else object
  if (methods::is(tb, "actuarialtable")) return(tb@interest)
  stop("the interest rate i is required: the table has no interest rate")
}

.lcSurvFun <- function(fun)
  function(tt) {
    out <- numeric(length(tt))
    pos <- tt > 0
    out[!pos] <- 1
    if (any(pos)) out[pos] <- fun(tt[pos])
    out[is.na(out)] <- 0
    out
  }

.lcModel <- function(object, x, status = "joint", decrementBenefits = NULL)
{
  if (missing(x) || length(x) == 0L)
    stop("Error! Need age!")
  if (!is.numeric(x) || any(!is.finite(x)) || any(x < 0))
    stop("ages x must be finite and non-negative")
  if (.lcIsSingle(object)) {
    if (length(x) != 1L) stop("x must be a single age")
    if (!is.null(decrementBenefits))
      stop("decrementBenefits applies to multiple decrement tables (mdt) only")
    surv <- .lcSurvFun(function(tt) pxt(object, rep(x, length(tt)), tt))
    return(list(kind = "single", x = x,
                horizon = max(getOmega(object) + 1 - x, 0), surv = surv,
                causes = list(list(name = "death", weight = 1,
                                   cum = function(tt) 1 - surv(tt)))))
  }
  if (methods::is(object, "mdt")) {
    if (length(x) != 1L) stop("x must be a single age")
    if (x %% 1 != 0)
      stop("an mdt needs an integer age x tabulated in the table")
    decs <- getDecrements(object)
    w <- stats::setNames(rep(1, length(decs)), decs)
    if (!is.null(decrementBenefits)) {
      nm <- names(decrementBenefits)
      if (!is.numeric(decrementBenefits) || is.null(nm) ||
          any(!nm %in% decs) || anyDuplicated(nm))
        stop("decrementBenefits must be a numeric vector named with the ",
             "decrements of the table: ", paste(decs, collapse = ", "))
      if (any(!is.finite(decrementBenefits)))
        stop("decrementBenefits must be finite")
      w[] <- 0
      w[nm] <- decrementBenefits
    }
    surv <- .lcSurvFun(function(tt) pxt(object, x, tt))
    causes <- lapply(names(w)[w != 0], function(d) {
      force(d)
      list(name = d, weight = unname(w[d]),
           cum = function(tt) 1 - .lcSurvFun(function(u)
             pxt(object, x, u, decrement = d))(tt))
    })
    return(list(kind = "mdt", x = x,
                horizon = max(getOmega(object) + 1 - x, 0), surv = surv,
                causes = causes))
  }
  if (.lcIsTableList(object)) {
    if (!length(object) || !all(vapply(object, .lcIsSingle, logical(1))))
      stop("a list of tables must contain lifetable or actuarialtable objects")
    if (!is.null(decrementBenefits))
      stop("decrementBenefits applies to multiple decrement tables (mdt) only")
    if (length(x) != length(object))
      stop("x must give one age for each table of the list")
    status <- teststatusarg(status)
    hor <- vapply(seq_along(object), function(j)
      max(getOmega(object[[j]]) + 1 - x[j], 0), numeric(1))
    surv <- .lcSurvFun(function(tt) {
      P <- vapply(seq_along(object), function(j)
        pxt(object[[j]], rep(x[j], length(tt)), tt), numeric(length(tt)))
      P <- matrix(P, nrow = length(tt))
      P[is.na(P)] <- 0
      if (status == "joint") apply(P, 1, prod) else 1 - apply(1 - P, 1, prod)
    })
    return(list(kind = status, x = x,
                horizon = if (status == "joint") min(hor) else max(hor),
                surv = surv,
                causes = list(list(name = "death", weight = 1,
                                   cum = function(tt) 1 - surv(tt)))))
  }
  stop("Error! Only lifetable, actuarialtable, mdt objects or lists of ",
       "tables are accepted")
}

# Contract description for a model (one contract at a time).
.lcContractModel <- function(model, product, n, m, premiumTerm)
{
  if (product %in% c("endowment", "term", "pureEndowment") && is.null(n))
    stop("the contract term n is required for product '", product, "'")
  if (length(n) > 1L || length(m) != 1L || length(premiumTerm) > 1L)
    stop("n, m and premiumTerm must be single values")
  if (is.null(n)) n <- max(model$horizon - m, 0)
  if (is.null(premiumTerm)) premiumTerm <- if (product == "annuity") m else n
  out <- list(x = model$x, n = n, m = m, premiumTerm = premiumTerm)
  if (any(unlist(out[c("n", "m", "premiumTerm")]) < 0))
    stop("Error! Negative parameters")
  if (product != "annuity" && premiumTerm > n)
    stop("the premium term cannot exceed the contract term")
  out
}

# Argument checks shared by premium(), reserve() and lossVariance().
.lcCheckBenefitArgs <- function(benefit, k, premiumFrequency, payment,
                                allowContinuous = FALSE)
{
  if (!is.numeric(benefit) || !length(benefit) || any(!is.finite(benefit)))
    stop("benefit must be a finite number")
  if (length(k) != 1L || !is.numeric(k) || is.na(k) || k < 1 ||
      (!allowContinuous && !is.finite(k)))
    stop("k must be a single ", if (allowContinuous) "" else "finite ",
         "number not lower than 1",
         if (!allowContinuous) " (continuous benefits, k = Inf, are available in premium() for a single life table)")
  if (length(premiumFrequency) != 1L || !is.numeric(premiumFrequency) ||
      !is.finite(premiumFrequency) || premiumFrequency < 1)
    stop("premiumFrequency must be a single finite number not lower than 1")
  if (length(payment) != 1L || !payment %in% c("advance", "arrears"))
    stop("payment must be \"advance\" or \"arrears\"")
  invisible(TRUE)
}

.lcCheckTimes <- function(t)
{
  if (!is.numeric(t) || !length(t) || any(!is.finite(t)))
    stop("the valuation times t must be finite numbers")
  invisible(TRUE)
}

# Value at inception of all the flows of a schedule.
.lcPVall <- function(sch, i) .lcPV0(sch, -1, i, future = TRUE)

# Premium from the cash-flow engine: the flows are linear in the premium.
.lcPremiumModel <- function(object, product, x, n, i, benefit, m, k,
                            premiumTerm, premiumFrequency, expenses, payment,
                            status, decrementBenefits)
{
  model <- .lcModel(object, x, status, decrementBenefits)
  ct <- .lcContractModel(model, product, n, m, premiumTerm)
  ld <- list(alpha = expenses$alpha, beta = expenses$beta,
             beta1 = .lcBeta1(expenses), gamma = expenses$gamma)
  f <- function(P) .lcPVall(.lcSchedule(model, product, ct, i, benefit, P,
                                        ld, 0, 1, k, premiumFrequency,
                                        payment), i)
  f0 <- f(0)
  slope <- f(1) - f0
  if (slope == 0)
    stop("the premiums have zero value: check the premium term")
  -f0 / slope
}

# Annuity-due of 1 per year over h years on a model (1 if h = 0).
.lcAnnuityDueModel <- function(model, h, i, freq)
{
  if (h <= 0) return(1)
  tt <- .lcGrid(0, h, freq)
  sum(.lcDisc(i, tt) * model$surv(tt)) / freq
}

.lcCheckCommon <- function(actuarialtable, product, i, expenses)
{
  if (!.lcIsSingle(actuarialtable) && !.lcIsTableList(actuarialtable) &&
      !methods::is(actuarialtable, "mdt"))
    stop("Error! Only lifetable, actuarialtable, mdt objects or lists of ",
         "tables are accepted")
  if (!is.function(i) && (length(i) != 1L || !is.numeric(i) ||
                          !is.finite(i) || i <= -1))
    stop("the interest rate i must be a single number greater than -1 ",
         "or a rate curve")
  if (is.null(expenses))
    expenses <- expenseLoading()
  if (!inherits(expenses, "expenseLoading"))
    stop("expenses must be created with expenseLoading()")
  expenses
}

#' Premium of a life insurance product
#'
#' Computes the net (pure) or gross (expense-loaded) premium of a standard
#' life product from the equivalence principle, composing
#' \code{\link{Axn}}, \code{\link{Exn}}, \code{\link{AExn}} and
#' \code{\link{axn}}. The insured status can be a single life, a group of
#' lives (joint-life or last-survivor status) or a life subject to several
#' decrements (multiple decrement table).
#'
#' @param actuarialtable A \code{lifetable} or \code{actuarialtable} object;
#'   a list of such tables for a contract on several lives (with one age per
#'   table in \code{x} and the \code{status}); or an \code{mdt} object for a
#'   contract exposed to several decrements (see
#'   \code{decrementBenefits}).
#' @param product One of \code{"endowment"} (mista), \code{"term"}
#'   (temporanea caso morte), \code{"pureEndowment"} (capitale differito),
#'   \code{"wholeLife"} (vita intera) or \code{"annuity"} (rendita vitalizia,
#'   possibly deferred and temporary).
#' @param x Age at inception; for a list of tables, a vector with one age per
#'   life.
#' @param n Contract term. Required for \code{"endowment"}, \code{"term"} and
#'   \code{"pureEndowment"}; for \code{"wholeLife"} it defaults to the whole
#'   remaining lifetime; for \code{"annuity"} it is the payment period of the
#'   annuity after the deferment (lifelong if \code{NULL}).
#' @param i Interest rate: a single number or a curve of spot rates built with
#'   \code{\link{rateCurve}} or \code{\link{smithWilson}}. With a curve,
#'   every flow is discounted to inception with the spot rate of its date, so
#'   reserves at time \code{t} use the forward rates implied at \code{t}.
#'   If \code{NULL} (default), the interest rate of the table (of the first
#'   table of a list); required for an \code{mdt}.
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
#' @param status For a list of tables: \code{"joint"} (default, the status
#'   fails at the first death) or \code{"last"} (last survivor, it fails at
#'   the last death). Ignored otherwise.
#' @param decrementBenefits For an \code{mdt}: a numeric vector named with
#'   decrements of the table, giving the benefit paid on each decrement as a
#'   multiple of \code{benefit}. Decrements not listed pay nothing and simply
#'   end the contract (e.g. lapses without surrender value). If \code{NULL}
#'   (default), every decrement pays \code{benefit}.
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
#' \code{premiumTerm} for a single life table.
#'
#' \strong{Several lives and multiple decrements.} With a list of tables or
#' an \code{mdt} the premium is obtained from the same cash flows used by
#' \code{\link{reserve}}, valued at inception (one contract at a time). The
#' survival probabilities are those of the status: the product of the
#' survival probabilities for \code{"joint"}, one minus the product of the
#' death probabilities for \code{"last"}, the total survival of the
#' \code{mdt}. The death benefit is paid when the status fails (at the first
#' or last death) or, on an \code{mdt}, on each decrement according to
#' \code{decrementBenefits}; survival benefits and annuities are paid while
#' the status is intact. On an \code{mdt} ages must be integers tabulated in
#' the table and fractional durations use linear interpolation of each
#' decrement within the year (UDD). With a single table in a list the
#' results are those of the single table.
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
#' # joint-life and last-survivor whole life insurance on (60) and (65)
#' premium(list(soa08Act, soa08Act), "wholeLife", x = c(60, 65),
#'         benefit = 100000, status = "joint")
#' premium(list(soa08Act, soa08Act), "wholeLife", x = c(60, 65),
#'         benefit = 100000, status = "last")
#' # double decrement table: 2000 on decrement 1, 1000 on decrement 2
#' dd <- new("mdt", name = "double decrement", table = data.frame(
#'   x = 41:43, lx = c(800, 776, 752), d1 = 8, d2 = 16))
#' premium(dd, "term", x = 41, n = 3, i = 0.05, benefit = 2000,
#'         decrementBenefits = c(d1 = 1, d2 = 0.5))
#' @export
premium <- function(actuarialtable, product = c("endowment", "term",
                    "pureEndowment", "wholeLife", "annuity"), x, n = NULL,
                    i = NULL, benefit = 1, m = 0, k = 1,
                    premiumTerm = NULL, premiumFrequency = 1, expenses = NULL,
                    payment = "advance", status = "joint",
                    decrementBenefits = NULL)
{
  product <- match.arg(product)
  if (is.null(i)) i <- .lcDefaultRate(actuarialtable)
  expenses <- .lcCheckCommon(actuarialtable, product, i, expenses)
  .lcCheckBenefitArgs(benefit, k, premiumFrequency, payment,
                      allowContinuous = .lcIsSingle(actuarialtable))
  if (!.lcIsSingle(actuarialtable))
    return(.lcPremiumModel(actuarialtable, product, x, n, i, benefit, m, k,
                           premiumTerm, premiumFrequency, expenses, payment,
                           status, decrementBenefits))
  if (!is.null(decrementBenefits))
    stop("decrementBenefits applies to multiple decrement tables (mdt) only")
  ct <- .lcContract(actuarialtable, product, x, n, m, premiumTerm)
  A <- .lcBenefitPV(actuarialtable, product, ct$x, ct$n, ct$m, i, k, payment)
  aP <- .lcAnnuityDue(actuarialtable, ct$x, ct$premiumTerm, i,
                      premiumFrequency, single = TRUE)
  # administration costs run over the whole contract (deferment included)
  aN <- .lcAnnuityDue(actuarialtable, ct$x, ct$n + ct$m, i, 1)
  num <- A + expenses$alpha + expenses$gamma * aN
  den <- (1 - expenses$beta) * aP
  extra1 <- .lcBeta1(expenses) - expenses$beta
  if (extra1 != 0) {
    # value of the premium instalments due in the first policy year
    aP1 <- .lcAnnuityDue(actuarialtable, ct$x, pmin(ct$premiumTerm, 1), i,
                         premiumFrequency, single = TRUE)
    den <- den - extra1 * aP1
  }
  benefit * num / den
}

#' Reserve of a life insurance product
#'
#' Computes the policy value (mathematical reserve) at time \code{t} of a
#' standard life product, on a net, gross (inventory) or Zillmer basis,
#' with the prospective, retrospective or recursive method. As in
#' \code{\link{premium}}, the insured status can be a single life, several
#' lives or a multiple decrement table.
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
#'     inception (with a first-year rate \eqn{\beta_1 \neq \beta}, see
#'     \code{\link{expenseLoading}}, the premiums due in the first year are
#'     taken net of \eqn{\beta_1} instead of \eqn{\beta});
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
#' All three methods evaluate the same cash flows, anchored at inception:
#' premium instalments at multiples of \code{1/premiumFrequency},
#' administration costs at integer durations, annuity payments at multiples of
#' \code{1/k} after the deferment, and death benefits paid at the end of the
#' \code{1/k}-th of year of death. The prospective reserve values the future
#' flows given survival to \code{t}; the retrospective reserve accumulates the
#' past flows with interest and survivorship. The recursive method applies
#' Fackler's recursion
#' \deqn{({}_sV - C_s)(1+i)^{h} = q\, b + p\,({}_{s+h}V + E_{s+h})}
#' over the grid of all payment dates (and the requested \code{t}), where
#' \eqn{C_s} are the flows paid at \eqn{s} (premiums with a minus sign),
#' \eqn{E_{s+h}} the annuity payments in arrears, \eqn{b} the death benefit
#' valued at \eqn{s+h}, and \eqn{p = 1 - q} the survival probability over the
#' step. It starts from the reserve just after inception (\eqn{-\alpha S} on
#' the gross basis, \eqn{-Z S} on the Zillmer basis, 0 otherwise), so it
#' equals the retrospective reserve for any premium. It works with any
#' \code{k}, \code{premiumFrequency} and non-integer \code{t}.
#'
#' At a payment date the reserve is computed just before the payments due in
#' advance and just after those due in arrears. Between payment dates the
#' reserve accrues with interest and survivorship.
#'
#' When survival to \code{t} is negligible (in the far tail of the table) the
#' retrospective and recursive reserves lose accuracy, because rounding errors
#' are divided by the survival probability; the prospective method is stable.
#'
#' The value at the maturity date is the reserve just before the survival
#' benefit is paid (the sum insured for endowments, 0 for term insurance).
#'
#' With an interest rate curve all flows are discounted to inception with
#' \eqn{P(0,s) = (1 + r(s))^{-s}}: the retrospective reserve accumulates with
#' \eqn{1/P(0,t)} and each recursive step uses the forward discount factor
#' \eqn{P(0,s+h)/P(0,s)}, so the three methods still agree.
#'
#' On several lives or an \code{mdt} the reserve is conditional on the
#' status being intact at \code{t} (for an \code{mdt}, on no decrement
#' having occurred). For a last-survivor contract this is the reserve given
#' that at least one life is alive, averaged over the cases "both alive" and
#' "one alive"; reserves by state belong to a multi-state model.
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
                    i = NULL, benefit = 1, m = 0, k = 1,
                    premiumTerm = NULL, premiumFrequency = 1, expenses = NULL,
                    basis = c("net", "gross", "zillmer", "fpt"),
                    method = c("prospective", "retrospective", "recursive"),
                    premium = NULL, payment = "advance", status = "joint",
                    decrementBenefits = NULL)
{
  basis <- match.arg(basis)
  method <- match.arg(method)
  if (missing(t))
    stop("the valuation time t is required")
  .lcCheckTimes(t)
  product <- match.arg(product)
  if (is.null(i)) i <- .lcDefaultRate(actuarialtable)
  if (basis == "fpt") {
    .lcCheckCommon(actuarialtable, product, i, expenses)
    .lcCheckBenefitArgs(benefit, k, premiumFrequency, payment)
    ct <- if (.lcIsSingle(actuarialtable))
      .lcContract(actuarialtable, product, x, n, m, premiumTerm)
    else .lcContractModel(.lcModel(actuarialtable, x, status,
                                   decrementBenefits),
                          product, n, m, premiumTerm)
    if (any(t < 0 | t > ct$n + ct$m))
      stop("t must lie between 0 and the contract duration ", ct$n + ct$m)
    return(.lcFPT(actuarialtable, product, x, ct, t, i, benefit, k,
                  premiumFrequency, method, premium, payment, status,
                  decrementBenefits))
  }
  sch <- .lcReserveSchedule(actuarialtable, product, x, n, t, i,
                            benefit, m, k, premiumTerm, premiumFrequency,
                            expenses, basis, premium, payment, status,
                            decrementBenefits)
  switch(method,
    prospective   = .lcProspective(sch, t, i),
    retrospective = .lcRetrospective(sch, t, i),
    recursive     = .lcRecursive(sch, t, i)$V)
}


# Shared set-up of reserve() and lossVariance(): validates the contract,
# computes the premium on the chosen basis when not given, and returns the
# cash-flow schedule.
.lcReserveSchedule <- function(actuarialtable, product, x, n, t, i, benefit,
                               m, k, premiumTerm, premiumFrequency, expenses,
                               basis, premium, payment, status = "joint",
                               decrementBenefits = NULL)
{
  expenses <- .lcCheckCommon(actuarialtable, product, i, expenses)
  .lcCheckBenefitArgs(benefit, k, premiumFrequency, payment)
  single <- .lcIsSingle(actuarialtable)
  if ((single && length(x) != 1L) || length(m) != 1L || length(n) > 1L ||
      length(premiumTerm) > 1L)
    stop("reserve() values one contract at a time: x, n, m and premiumTerm ",
         "must be single values (t can be a vector)")
  if (!is.null(premium) && (length(premium) != 1L || !is.numeric(premium) ||
                            !is.finite(premium)))
    stop("premium must be a single finite number")
  model <- .lcModel(actuarialtable, x, status, decrementBenefits)
  ct <- if (single) .lcContract(actuarialtable, product, x, n, m, premiumTerm)
        else .lcContractModel(model, product, n, m, premiumTerm)
  term <- ct$n + ct$m           # total duration of the contract
  if (any(t < 0 | t > term))
    stop("t must lie between 0 and the contract duration ", term)

  # loadings relevant to the basis
  ld <- switch(basis,
    net     = list(alpha = 0, beta = 0, beta1 = 0, gamma = 0),
    zillmer = list(alpha = expenses$zillmer, beta = 0, beta1 = 0, gamma = 0),
    gross   = list(alpha = expenses$alpha, beta = expenses$beta,
                   beta1 = .lcBeta1(expenses), gamma = expenses$gamma))
  if (is.null(premium)) {
    premium <- if (basis == "gross")
      premium(actuarialtable, product, x = x, n = ct$n, i = i,
              benefit = benefit, m = ct$m, k = k, premiumTerm = ct$premiumTerm,
              premiumFrequency = premiumFrequency, expenses = expenses,
              payment = payment, status = status,
              decrementBenefits = decrementBenefits)
    else  # net premium; the Zillmer amount is handled in the reserve formula
      premium(actuarialtable, product, x = x, n = ct$n, i = i,
              benefit = benefit, m = ct$m, k = k, premiumTerm = ct$premiumTerm,
              premiumFrequency = premiumFrequency, payment = payment,
              status = status, decrementBenefits = decrementBenefits)
  }
  zill <- if (basis == "zillmer") ld$alpha else 0
  aP0 <- if (single)
    .lcAnnuityDue(actuarialtable, x, ct$premiumTerm, i, premiumFrequency,
                  single = TRUE)
  else .lcAnnuityDueModel(model, ct$premiumTerm, i, premiumFrequency)

  # all cash flows of the contract, anchored at inception
  .lcSchedule(model, product, ct, i, benefit, premium, ld,
              zill, aP0, k, premiumFrequency, payment)
}

###
###   Cash-flow engine shared by reserve() and lossVariance().
###
###   A contract is described by three kinds of flows, all on the time axis
###   since inception and all signed as outflows of the insurer (premiums are
###   negative):
###   - "start" flows, paid at time tau if the insured is alive at tau
###     (premiums, annuities in advance, administration costs, survival
###     benefits). The reserve at t includes the start flows at t.
###   - "end" flows, paid at tau if alive at tau but booked just before tau
###     (annuities in arrears, acquisition or Zillmer amount at time 0). The
###     reserve at t excludes the end flows at t.
###   - death benefits: amount paid at b for a death in the interval (a, b].
###   The prospective, retrospective and recursive reserves are three
###   evaluations of the same flows, hence agree exactly at any t.

.lcTimeKey <- function(tt) round(tt, 10)

.lcSchedule <- function(model, product, ct, i, benefit, premium, ld, zill,
                        aP0, k, freq, payment)
{
  n <- ct$n; m <- ct$m; pt <- ct$premiumTerm
  term <- n + m
  # premiums, net of collection costs (rate beta1 in the first policy year);
  # Zillmer amortisation on that basis
  P <- premium + zill * benefit / aP0
  premT <- if (pt == 0) 0 else .lcGrid(0, pt, freq)
  bet <- ifelse(.lcTimeKey(premT) < 1, ld$beta1, ld$beta)
  premA <- if (pt == 0) -(1 - bet) * P else -(1 - bet) * P / freq
  startT <- premT; startA <- premA
  if (ld$gamma > 0) {
    gT <- .lcGrid(0, term, 1)
    startT <- c(startT, gT); startA <- c(startA, rep(benefit * ld$gamma, length(gT)))
  }
  endT <- numeric(0); endA <- numeric(0)
  acq <- ld$alpha   # acquisition (gross) or Zillmer amount (zillmer basis)
  if (acq > 0) { endT <- 0; endA <- benefit * acq }
  death <- list(a = numeric(0), b = numeric(0), amt = numeric(0),
                cause = integer(0))
  if (product == "annuity") {
    if (n > 0) {
      aT <- .lcGrid(m, m + n, k)
      if (payment == "advance") {
        startT <- c(startT, aT); startA <- c(startA, rep(benefit / k, length(aT)))
      } else {
        endT <- c(endT, aT + 1 / k); endA <- c(endA, rep(benefit / k, length(aT)))
      }
    }
  } else {
    if (product %in% c("endowment", "pureEndowment")) {
      startT <- c(startT, n); startA <- c(startA, benefit)
    }
    if (product %in% c("endowment", "term", "wholeLife") && n > 0) {
      a <- .lcGrid(0, n, k)
      b <- pmin(a + 1 / k, n)
      # one block of exit flows per cause that pays a benefit
      for (c in seq_along(model$causes)) {
        death$a <- c(death$a, a); death$b <- c(death$b, b)
        death$amt <- c(death$amt, rep(benefit * model$causes[[c]]$weight,
                                      length(a)))
        death$cause <- c(death$cause, rep(c, length(a)))
      }
    }
  }
  all <- c(startT, endT, death$a, death$b)
  list(start = data.frame(t = startT, a = startA),
       end = data.frame(t = endT, a = endA),
       death = as.data.frame(death), term = term, surv = model$surv,
       cum = lapply(model$causes, `[[`, "cum"),
       times = sort(unique(.lcTimeKey(c(0, all[all <= term])))))
}

# payment times from `from` (included) to `to` (excluded), `freq` a year
.lcGrid <- function(from, to, freq)
{
  nb <- ceiling(.lcTimeKey((to - from) * freq))
  if (nb <= 0) return(numeric(0))
  from + (seq_len(nb) - 1) / freq
}

# Value at inception of the flows; `future` selects, for each kind of flow,
# the part that is still to come at time t (the complement is the past).
# Discount factor from time tt back to inception: a single rate or a curve of
# spot rates (see rateCurve()).
.lcDisc <- function(i, tt)
{
  if (!is.function(i)) return((1 + i)^(-tt))
  out <- rep(1, length(tt))
  pos <- tt > 0
  if (any(pos)) out[pos] <- (1 + i(tt[pos]))^(-tt[pos])
  out
}

.lcPV0 <- function(sch, t, i, future)
{
  S <- sch$surv
  st <- .lcTimeKey(sch$start$t); en <- .lcTimeKey(sch$end$t)
  tk <- .lcTimeKey(t)
  selS <- if (future) st >= tk else st < tk
  selE <- if (future) en > tk else en <= tk
  out <- sum(sch$start$a[selS] * .lcDisc(i, sch$start$t[selS]) * S(sch$start$t[selS])) +
    sum(sch$end$a[selE] * .lcDisc(i, sch$end$t[selE]) * S(sch$end$t[selE]))
  d <- sch$death
  if (nrow(d)) {
    lo <- if (future) pmax(d$a, t) else d$a
    hi <- if (future) d$b else pmin(d$b, t)
    ok <- .lcTimeKey(hi) > .lcTimeKey(lo)
    for (c in unique(d$cause[ok])) {
      w <- ok & d$cause == c
      F <- sch$cum[[c]]
      out <- out + sum(d$amt[w] * .lcDisc(i, d$b[w]) * (F(hi[w]) - F(lo[w])))
    }
  }
  out
}

.lcProspective <- function(sch, t, i)
  vapply(t, function(s) {
    Ss <- sch$surv(s)
    if (Ss <= 0) return(0)
    .lcPV0(sch, s, i, future = TRUE) / (.lcDisc(i, s) * Ss)
  }, numeric(1))

.lcRetrospective <- function(sch, t, i)
  vapply(t, function(s) {
    Ss <- sch$surv(s)
    if (Ss <= 0) stop("survival to time ", s, " has zero probability")
    -.lcPV0(sch, s, i, future = FALSE) / (.lcDisc(i, s) * Ss)
  }, numeric(1))

# Fackler's recursion over the grid of all payment dates (and the requested
# t), starting from the reserve just after inception: minus the flows booked
# at time 0 (acquisition or Zillmer amount), zero otherwise. Returns the
# reserves at t and the step quantities used by lossVariance().
.lcRecursive <- function(sch, t, i)
{
  grid <- sort(unique(c(sch$times, .lcTimeKey(t))))
  S <- sch$surv(grid)
  key <- function(z) .lcTimeKey(z)
  sumAt <- function(df, tt) vapply(tt, function(z) sum(df$a[key(df$t) == z]),
                                   numeric(1))
  C <- sumAt(sch$start, grid)   # start flows at each grid time
  E <- sumAt(sch$end, grid)     # end flows at each grid time
  D <- .lcDisc(i, grid)         # discount factors to inception
  nG <- length(grid)
  nC <- length(sch$cum)
  Fg <- vapply(sch$cum, function(F) F(grid), numeric(nG))  # cumulative exits
  Fg <- matrix(Fg, nrow = nG)
  V <- numeric(nG); DB <- numeric(nG); q <- numeric(nG)
  Qc <- matrix(0, nG, max(nC, 1L)); Bc <- matrix(0, nG, max(nC, 1L))
  V[1] <- -E[1]
  d <- sch$death
  for (j in seq_len(nG - 1L)) {
    s <- grid[j]; s1 <- grid[j + 1L]
    if (S[j] <= 0 || S[j + 1L] <= 0) { V[j + 1L] <- 0; q[j] <- 1; next }
    p <- S[j + 1L] / S[j]; q[j] <- 1 - p
    # benefits for exits in (s, s1] by each cause, valued at s1
    w <- which(key(d$a) <= key(s) & key(d$b) >= key(s1))
    for (c in unique(d$cause[w])) {
      wc <- w[d$cause[w] == c]
      Qc[j, c] <- (Fg[j + 1L, c] - Fg[j, c]) / S[j]
      Bc[j, c] <- sum(d$amt[wc] * .lcDisc(i, d$b[wc])) / D[j + 1L]
    }
    EB <- sum(Qc[j, ] * Bc[j, ])
    DB[j] <- if (q[j] > 0) EB / q[j] else 0
    V[j + 1L] <- ((V[j] - C[j]) * D[j] / D[j + 1L] - EB) / p - E[j + 1L]
  }
  list(V = V[match(.lcTimeKey(t), grid)], grid = grid, Vgrid = V, C = C,
       E = E, DB = DB, q = q, S = S, D = D, Qc = Qc, Bc = Bc)
}

# Full preliminary term: renewal contract issued at x + 1 for n - 1 years.
.lcFPT <- function(tb, product, x, ct, t, i, benefit, k, freq, method,
                   premium, payment, status = "joint",
                   decrementBenefits = NULL)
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
    if (s <= 1) return(0)  # 0V = 1V = 0 by construction
    reserve(tb, product, x = x + 1, n = ct$n - 1, t = s - 1,
            i = .lcShiftRate(i, 1),
            benefit = benefit, k = k, premiumTerm = ct$premiumTerm - 1,
            premiumFrequency = freq, basis = "net", method = method,
            payment = payment, status = status,
            decrementBenefits = decrementBenefits)
  }, numeric(1))
}
