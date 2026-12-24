#############################################################################
#   Copyright (c) 2018 Giorgio A. Spedicato, Christophe Dutang
#
#   This program is free software; you can redistribute it and/or modify
#   it under the terms of the GNU General Public License as published by
#   the Free Software Foundation; either version 2 of the License, or
#   (at your option) any later version.
#
#   This program is distributed in the hope that it will be useful,
#   but WITHOUT ANY WARRANTY; without even the implied warranty of
#   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
#   GNU General Public License for more details.
#
#   You should have received a copy of the GNU General Public License
#   along with this program; if not, write to the
#   Free Software Foundation, Inc.,
#   59 Temple Place, Suite 330, Boston, MA 02111-1307, USA
#
#############################################################################
###
###         actuarial functions
###




#' Endowment, insurance, pure endowment and survival-annuity APVs
#'
#' Four classical single-life life-contingency actuarial present values,
#' sharing a single documentation page because they take the same core
#' arguments and are typically used together:
#' \itemize{
#'   \item \strong{Exn} — pure endowment: pays 1 at time \code{n} if alive.
#'   \item \strong{Axn} — term / whole-life insurance: pays 1 at the end of
#'         the subperiod of death within \code{n} years (or up to the
#'         limiting age if \code{n} is missing), with fractional claim timing.
#'   \item \strong{AExn} — \code{n}-year endowment insurance: \code{Axn + Exn}.
#'   \item \strong{axn} — survival annuity (immediate or due), deferred by
#'         \code{m} years, with \code{k} payments per year.
#' }
#'
#' @param actuarialtable A \code{lifetable} or \code{actuarialtable} object.
#' @param x Attained age at inception.
#' @param n Contract length in years. If missing, \code{Exn} and \code{Axn}
#'   use \code{pmax(ceiling((getOmega(actuarialtable)+1 - x - m)*k)/k, 0)}
#'   (coverage up to the limiting age), while \code{AExn} uses
#'   \code{getOmega(actuarialtable) - x - 1}.
#' @param i Annual effective interest rate. Defaults to
#'   \code{actuarialtable@interest}. It can also be a curve of spot rates
#'   (see \code{\link{rateCurve}} and \code{\link{smithWilson}}), in which
#'   case each payment is discounted with the spot rate of its maturity
#'   (expected values only).
#' @param type Output type: \code{"EV"} (expected value, default) or
#'   \code{"ST"} (one stochastic realization drawn with
#'   \code{\link{rLifeContingencies}}).
#' @param power Power applied to the discounted payoff before expectation
#'   (default 1). Used to compute higher moments of the present value.
#'
#' @return A numeric value for scalar inputs, or a numeric vector for
#'   vectorized inputs: the APV when \code{type = "EV"}, or one simulated
#'   realization when \code{type = "ST"}.
#'
#' @details
#' With \eqn{v = (1 + i)^{-1}}:
#'
#' \strong{Exn}: pure endowment, \eqn{E_x^n = v^n \, {}_n p_x}.
#'
#' \strong{Axn}: fractional-claim term/whole-life insurance,
#' \deqn{A_{\overline{n}|}^{(k)} = \sum_{j=1}^{nk} v^{t_j + 1/k}\; {}_{t_j}p_x\; q_{x+t_j}^{(1/k)},}
#' where \eqn{t_j = m + (j-1)/k}, computed via \code{pxt(\dots)} and
#' \code{qxt(\dots, t = 1/k)}.
#'
#' \strong{AExn}: equals \code{Axn(...) + Exn(...)} with aligned arguments.
#'
#' \strong{Vectorization}: \code{Exn} and \code{AExn} accept vectors for
#' \code{x}, \code{n} and \code{i}; the arguments are recycled to a common
#' length and one value per element is returned.
#'
#' @references Bowers, N. L., Gerber, H. U., Hickman, J. C., Jones, D. A.,
#'   Nesbitt, C. J. (1997). \emph{Actuarial Mathematics}, 2nd ed., SOA.
#'
#' @seealso \code{\link{Axn}}, \code{\link{AExn}}, \code{\link{axn}},
#'   \code{\link{Exn}}, \code{\link{rLifeContingencies}}
#'
#' @examples
#' ## Common setup used in legacy docs
#' data(soaLt)
#' soa08Act <- with(soaLt,
#'   new("actuarialtable", interest = 0.06, x = x, lx = Ix, name = "SOA2008"))
#'
#' ## Exn (pure endowment)
#' Exn(soa08Act, x = 30, n = 35)
#'
#' ## Axn (term / whole life insurance)
#' # 10-year term, semiannual claims:
#' Axn(soa08Act, x = 50, n = 10, k = 2)
#' # Whole life (n inferred), monthly:
#' Axn(soa08Act, x = 30, k = 12)
#'
#' # Several ages and terms at once:
#' Exn(soa08Act, x = c(30, 40, 50), n = c(35, 25, 15))
#'
#' ## AExn = Axn + Exn (legacy book-check)
#' AExn(soa08Act, x = 35, n = 30, i = 0.06)
#' Exn(soa08Act, x = 35, n = 30, i = 0.06) +
#'   Axn(soa08Act, x = 35, n = 30, i = 0.06)
#' AExn(soa08Act, x = c(35, 45), n = c(30, 20))
#'
#' ## axn (survival annuity, legacy example)
#' # Life-long annuity for age 65:
#' axn(soa08Act, x = 65)
#'
#' @family life-contingency APVs
#' @name endowment_trio
#' @aliases Exn Axn AExn axn
#' @rdname endowment_trio
#' @export
Exn <- function(actuarialtable, x, n, i = actuarialtable@interest, type = "EV", power = 1)
  {
    if (missing(actuarialtable))
      stop("Error! Need an actuarial actuarialtable") #request an actuarial actuarialtable
    if (missing(x))
      stop("Error! Need age!")
    if (missing(n))
      stop("Error! Need the term n!")
    .checkTable(actuarialtable, "Exn")
    if (length(x)) .checkNum(x, "x", "Exn")
    if (length(n)) .checkNum(n, "n", "Exn")
    .checkRate(i, "Exn")
    type <- testtyperesarg(type)
    if (is.function(i)) { # interest rate curve: spot rate at maturity n
      if (type != "EV") stop("an interest rate curve needs type = \"EV\"")
      ntot <- max(length(x), length(n))
      x <- rep_len(x, ntot)
      n <- rep_len(n, ntot)
      return(pxt(actuarialtable, x, n) * (1 + i(n))^(-n * power))
    }
    # x, n and i are recycled to a common length: one value per contract
    ntot <- max(length(x), length(n), length(i))
    if (min(length(x), length(n), length(i)) == 0L)
      return(numeric(0))
    x <- rep_len(x, ntot)
    n <- rep_len(n, ntot)
    interest <- rep_len(i, ntot)
    if (type == "EV") {
      # same formula as presentValue(cashFlows = 1, timeIds = n, ...):
      # nEx = v^(n * power) * npx
      prob <- pxt(actuarialtable, x, n)
      out <- prob * (1 + interest) ^ (-n * power)
    } else if (type == "ST") {
      out <- vapply(seq_len(ntot), function(j)
        rLifeContingencies(
          n = 1, lifecontingency = "Exn",
          object = actuarialtable, x = x[j], t = n[j], i = interest[j], m = 1, k = 1
        ), numeric(1))
    }
    return(out)
}


#' @rdname endowment_trio
#'
#' @param payment Payment timing for annuities: \code{"advance"} (alias
#'   \code{"due"}, the default for \code{axn}) or \code{"arrears"} (alias
#'   \code{"immediate"}).
#' @param woolhouse If \code{TRUE}, the \code{k}-thly annuity is obtained
#'   from the annual one with Woolhouse's three-term formula instead of the
#'   uniform distribution of deaths (see Details). Default \code{FALSE}.
#'
#' @details
#' \strong{axn} — Survival annuity (immediate/due) with deferment \code{m}
#' and \code{k} fractional payments. For \code{type = "EV"} the annuity is
#' \deqn{a_{\overline{n}|}^{(k)} = \sum_{j=1}^{nk} \frac{1}{k}\, v^{t_j}\, {}_{t_j}p_x,}
#' with payment times \eqn{t_j} determined by \code{payment} and \code{m}.
#'
#' With \code{k = Inf} \code{axn} returns the continuous annuity
#' \eqn{\bar a}. Under the uniform distribution of deaths (default)
#' \eqn{{}_{m|}\bar a_{x:\overline{n}|} = \alpha(\infty)\, {}_{m|}\ddot a_{x:\overline{n}|}
#' - \beta(\infty)\,({}_mE_x - {}_{m+n}E_x)} with
#' \eqn{\alpha(\infty) = i d/\delta^2} and \eqn{\beta(\infty) = (i-\delta)/\delta^2}.
#' With \code{woolhouse = TRUE} (any \code{k}, including \code{Inf})
#' \deqn{{}_{m|}\ddot a^{(k)}_{x:\overline{n}|} \approx {}_{m|}\ddot a_{x:\overline{n}|}
#' - \frac{k-1}{2k}({}_mE_x - {}_{m+n}E_x) - \frac{k^2-1}{12k^2}
#' \left({}_mE_x(\delta+\mu_{x+m}) - {}_{m+n}E_x(\delta+\mu_{x+m+n})\right),}
#' where the force of mortality is estimated as
#' \eqn{\mu_y \approx -(\log p_{y-1} + \log p_y)/2}. Both need
#' \code{type = "EV"}; Woolhouse needs a single interest rate. With a rate
#' curve the continuous annuity is computed by numerical integration of
#' \eqn{\int P(0,t)\, {}_tp_x\, dt} under UDD (Gauss-Legendre quadrature on
#' each year of age).
#'
#' @examples
#' ## axn specific legacy examples
#' # Immediate (arrears) vs due (advance), quarterly, 15-year term deferred 5 years:
#' axn(soa08Act, x = 60, n = 15, m = 5, k = 4, payment = "immediate")
#' axn(soa08Act, x = 60, n = 15, m = 5, k = 4, payment = "due")
#' # Vectorization over x and n:
#' axn(soa08Act, x = c(60, 65), n = c(10, 20), k = 12, payment = "due")
#' # Monthly annuity: UDD vs Woolhouse; continuous annuity
#' axn(soa08Act, x = 65, k = 12)
#' axn(soa08Act, x = 65, k = 12, woolhouse = TRUE)
#' axn(soa08Act, x = 65, k = Inf)
#'
#' @export
axn <- function(actuarialtable, x, n, i = actuarialtable@interest, m,
                    k = 1, type = "EV",power = 1, payment = "advance",
                    woolhouse = FALSE, ...)
{
  #checks
  if (!inherits(actuarialtable, c("lifetable","actuarialtable")))
    stop("Error! Only lifetable, actuarialtable classes are accepted")
  
  type <- testtyperesarg(type)
  if (is.function(i) && type != "EV")
    stop("an interest rate curve needs type = \"EV\"")
  payment <- testpaymentarg(payment) # "advance"->"due"; "arrears"->"immediate"
  
  #class(object) %in% c("lifetable","actuarialtable") 
  if (missing(x))
    stop("Missing x")
  if(length(k) > 1)
  {
    k <- k[1]
    warning("k should be of length 1, taking the first value")
  }
  if (missing(m))
    m <- 0
  .checkNum(x, "x", "axn", finite = TRUE); .checkNum(m, "m", "axn", finite = TRUE)
  if (!missing(n)) .checkNum(n, "n", "axn")
  .checkNum(k, "k", "axn", min = 1); .checkRate(i, "axn")
  if (is.infinite(k) || isTRUE(woolhouse)) # continuous (UDD) or Woolhouse
  {
    .lcCheckApprox(type, i, isTRUE(woolhouse))
    return(.lcAnnuityApprox(actuarialtable, x = x,
                            n = if (missing(n)) NULL else n, i = i, m = m,
                            k = k, power = power, payment = payment,
                            woolhouse = isTRUE(woolhouse)))
  }
  if (missing(n))
  {
    #put zero if x+m > omega+1
    n <- pmax(ceiling((getOmega(actuarialtable) + 1 - x - m) * k) / k, 0)
  }
  if (any(x < 0, n < 0, m < 0))
    stop("Check x, n or m")

  if(length(x) <= 0)
    stop("x is of length zero")
  # Historical copy of a pxt() check that referenced the time vector `t`;
  # here the time dimension is carried by n, which is the quantity to guard.
  if(length(n) <= 0)
    stop("n is of length zero")

  ntot <- max(length(n), length(x), length(m))
  if(length(n) != length(x) || length(n) != length(m))
  {
    if(length(m) != ntot && length(m) > 1)
      warning("m argument has been recycled to match the maximum length of x, m and n")
    if(length(n) != ntot && length(n) > 1)
      warning("n argument has been recycled to match the maximum length of x, m and n")
    if(length(x) != ntot && length(x) > 1)
      warning("x argument has been recycled to match the maximum length of x, m and n")
    m <- rep(m, length.out=ntot)
    n <- rep(n, length.out=ntot)
    x <- rep(x, length.out=ntot)
    if(any(is.infinite(x), is.infinite(n), is.infinite(m)))
      stop("infinite values provided in x, n or m")
    if(any(x < 0, n < 0, m < 0))
      stop("(strictly) negative values provided in x, n or m")
  }


  if (type == "EV")
  {
    single_axn_immediate <- function(j)
    {  
      if(n[j] <= 0)
        return(0)
      #computation of quantities, assuming fractional payments
      payments <- rep(1 / k, n[j] * k)
      times <- m[j] + seq(from = 1/k, to = n[j], by = 1/k)
      probs <- pxt(actuarialtable, x[j], times, ...)
      #pxtvect(object, x, t, fractional = "linear", decrement)
      presentValue(payments, times, i, probs, power)
    }
    single_axn_due <- function(j)
    {  
      if(n[j] <= 0)
        return(0)
      #computation of quantities, assuming fractional payments
      payments <- rep(1 / k, n[j] * k)
      times <- m[j] + seq(from = 0, to = n[j]-1/k, by = 1/k)
      probs <- pxt(actuarialtable, x[j], times, ...)
      presentValue(payments, times, i, probs, power)
    }
    if(payment == "immediate")
      out <- sapply(1:ntot, single_axn_immediate)
    else if(payment == "due")
      out <- sapply(1:ntot, single_axn_due)
    else
      stop("wrong payment type")
  } else if (type == "ST") {
    
    rng_axn <- function(j)
      rLifeContingencies(
        n = 1, lifecontingency = "axn", object = actuarialtable, 
        x = x[j], t = n[j], i = i, m = m[j], k = k, payment=payment)
    out <- sapply(1:ntot, rng_axn)
  } else
    stop("wrong result type")
  out  
}




#shall write the Rd file
axyn <- function(tablex, tabley, x,y, n,i, m,k = 1, status = "joint", type = "EV", payment =
             "advance")
  {
    .Deprecated("axyzn")
    out <- numeric(1)
    if (missing(tablex))
      stop("Error! Need table for X life")
    if (missing(tabley))
      stop("Error! Need table for Y life")
    if (missing(x))
      stop("Error! Need age for X!")
    if (missing(y))
      stop("Error! Need age for Y!")
    type <- testtyperesarg(type)
    payment <- testpaymentarg(payment) # "advance"->"due"; "arrears"->"immediate"
    status <- teststatusarg(status)
    
    if (missing(m))
      m = 0
    if (missing(n))
      n = max(getOmega(tablex) - x,getOmega(tabley) - y) - m #maximum sequence of payments
    if (tablex@interest != tabley@interest) {
      warning("Interest rates differ between tablex and tabley; using their average")
    }
    if (!missing(i))
      interest = i
    else
      interest = 0.5 * (tablex@interest + tabley@interest) #i an interest rate is provided the provided interest rate overrides the actuarialtable interest rate
    if (any(x < 0,y < 0,m < 0,n < 0))
      stop("Error! Negative parameters")
    #computation of quantities, assuming fractional payments
    payments = rep(1 / k,n * k)
    probs = numeric(n * k)
    times = m + seq(from = 0, to = (n - 1 / k),by = 1 / k)
    if (payment == "immediate")
      times = times + 1 / k
    
    xVec = c(x,y)
    tablesList = list(tablex, tabley)
    
    for (i in 1:length(times))
      probs[i] = pxyzt(
        tablesList = tablesList,x = xVec,
        t = times[i],status = status
      )
    #discounts=(1+actuarialtable@interest)^-times
    #out<-sum(payments*discounts*probs)
    if (type == "EV") {
      out <-
        presentValue(
          cashFlows = payments, timeIds = times, interestRates = interest, probabilities =
            probs
        )
    } else	if (type == "ST") {
      out = 0
      for (i in 1:length(times))
        out = out + 1 / k * rbinom(n = 1, size = 1, prob = probs[i]) * (1 + interest) ^
          -times[i]
    }
    return(out)
  }


axyznvect <- function(tablesList, x, n, i, m, k = 1, status = "joint", type = "EV",
                      power =1, payment = "advance", ...)
{
  #initial checkings
  numTables = length(tablesList)
  if (missing(x))
    stop("Missing x")
  if(!is.numeric(x))
    stop("Error! x should be a numeric vector or a numeric matrix")
  else if(is.vector(x))
  {  
    if(length(x) == 1)
      x <- rep(x, length.out=numTables)
    if (length(x) != numTables)
      stop("Error! Initial ages vector length does not match with number of lives")
  }else if(is.matrix(x))
  {
    if(NCOL(x) != numTables)
      stop("Error! Age matrix colum number does not match with number of lives")
  }else
    stop("Error! x should be a numeric vector or a numeric matrix")
  
  if(is.vector(x))
    x <- t(as.matrix(x))
  #from here, x is a matrix where NCOL(x) == numTables
  nbcomput <- NROW(x)
  
  classlist <- vapply(tablesList, function(x) inherits(x, c("lifetable", "actuarialtable")), logical(1))
  if(any(!classlist))
    stop("Error! A list of lifetable objects is required")
  
  type <- testtyperesarg(type)
  payment <- testpaymentarg(payment) # "advance"->"due"; "arrears"->"immediate"
  status <- teststatusarg(status)
  
  #class(object) %in% c("lifetable","actuarialtable") 
  if(length(k) > 1)
  {
    k <- k[1]
    warning("k should be of length 1, taking the first value")
  }
  if (missing(m))
    m <- 0
  if (any(x < 0, m < 0))
    stop("Check x, n or m")

  if(length(x) <= 0)
    stop("x is of length zero")

  missingn <- missing(n)
  if(!missingn)
  {
    if(length(n) <= 0)
      stop("n is of length zero")
    if(!is.numeric(n))
      stop("Error! n should be a numeric vector")
  }else
  {
    computn <- function(idrow)
    {
      getn <- function(j)
        ceiling((getOmega(tablesList[[j]]) + 1 - x[idrow, j] - m) * k) / k
      myn <- max(sapply(1:numTables, getn))
    }
    n <- sapply(1:nbcomput, computn)
  }

  #recycle some parameters
  if(length(m) != nbcomput)
  {
    m <- rep(m, length.out = nbcomput)
    warning("m argument has been recycled to match the row number of x")
  }
  if(length(k) != nbcomput)
  {
    k <- rep(k, length.out = nbcomput)
    warning("k argument has been recycled to match the row number of x")
  }
  if(length(n) != nbcomput)
  {
    n <- rep(n, length.out = nbcomput)
    warning("n argument has been recycled to match the row number of x")
  }


  if (!missing(i))
  {
    if(!is.numeric(i))
      stop("Error! i should be a numeric vector")
    interest = i
  }else
  {
    interest <- sapply(1:numTables, function(j) tablesList[[j]]@interest)
  }
  if(length(interest) > 1)
  {
    interest <- mean(interest)
    warning("i argument is the average value of interest values")
  }
  
  
  #computation of quantities, assuming fractional payments
  allpayments <- matrix(1 / k, nrow=nbcomput, ncol=n * k)
  
  computtime <- function(idrow)
  {
    if(payment == "immediate")
    {  
      times <- m[idrow] + seq(from = 1/k, to = n[idrow], by = 1/k)
    }else if(payment == "due")
    {  
      times <- m[idrow] + seq(from = 0, to = n[idrow]-1/k, by = 1/k)
    }
    else
      stop("wrong payment type")
    times
  }
  alltime <- t(sapply(1:nbcomput, computtime))
  
  computprob <- function(idrow)
  {
    #replicate time over lifetables
    valt <- replicate(numTables, alltime[idrow,])
    valx <- x[idrow,]
    pxyzt(tablesList, valx, valt, status=status, ...)
  }
  allprob <- t(sapply(1:nbcomput, computprob))
  if(NROW(allprob) != nbcomput)
    stop("wrong probabilities computed")
  
  res <- sapply(1:nbcomput, function(idrow)
    presentValue(allpayments[idrow,], alltime[idrow,], interest, allprob[idrow,], power))
  
  res
}

axyzn <- function(tablesList, x, n,i, m,k = 1, status = "joint", type = "EV",power =
             1, payment = "advance")
  {
    out <- numeric(1)
    #initial checkings
    .checkTablesList(tablesList, "axyzn", needInterest = missing(i))
    numTables = length(tablesList)
    .checkAges(x, tablesList, "axyzn")
    if (!missing(m)) .checkNum(m, "m", "axyzn", finite = TRUE, scalar = TRUE)
    if (!missing(n)) .checkNum(n, "n", "axyzn", finite = TRUE, scalar = TRUE)
    if (!missing(i)) .checkRate(i, "axyzn", curve = FALSE)
    .checkNum(k, "k", "axyzn", finite = TRUE, scalar = TRUE)
    .checkNum(power, "power", "axyzn", finite = TRUE, scalar = TRUE)
    type <- testtyperesarg(type)
    payment <- testpaymentarg(payment) # "advance"->"due"; "arrears"->"immediate"
    status <- teststatusarg(status)
    
    if (k < 1)
      stop("Error! Periods in a year shall be no less than 1")
    if (missing(m))
      m = 0
    
    if (missing(n)) {
      n = 0
      for (j in 1:numTables)
        n = (max(n,(getOmega(tablesList[[j]]) - x[j])))
      n = ceiling((n+1 - m)*k)/k
      #n=n-m-1 patch by Reinhold
    }
    
    if (!missing(i))
      interest = i
    else {
      temp = 0
      for (j in 1:numTables)
        temp = temp + tablesList[[j]]@interest
      interest = temp / numTables
    }
    
    if (any(x < 0,m < 0,n < 0))
      stop("Error! Negative parameters")
    if (n == 0)
      return(0)
    #computation of quantities, assuming fractional payments
    payments = rep(1 / k,n * k)
    probs = numeric(n * k)
    times = m + seq(from = 0, to = (n - 1 / k),by = 1 / k)
    if (payment == "immediate")
      times = times + 1 / k
    # pxyzt() already accepts a full vector/matrix of times (it dispatches
    # to the vectorised pxt()/.pxtCpp() kernel per table). Calling it once
    # with all `times` avoids length(times) redundant R/S4-level calls
    # (argument re-validation, status/fractional checks, etc.) that were
    # previously repeated on every iteration for identical inputs.
    probs <- pxyzt(
      tablesList = tablesList, x = x,
      t = matrix(times, nrow = length(times), ncol = numTables),
      status = status
    )
    discounts = (1 + interest) ^ -times #prima asteriskato
    #out<-sum(payments*discounts*probs)
    if (type == "EV") {
      out <-
        presentValue(
          cashFlows = payments, timeIds = times, interestRates = interest, probabilities =
            probs,power = power
        )
      #out=.C("add3", x=as.double(payments), y=as.double(discounts),z=as.double(probs),n=as.integer(length(probs)),out=numeric(1))$out
    } else	if (type == "ST") {
      out = rLifeContingenciesXyz(
        n = 1,lifecontingency = "axyz", tablesList = tablesList, x = x,t = n,i =
          i, m = m,k = k, status = status, payment = payment
      )
    }
    return(out)
  }

#tablesList=list(soa08Act,soa08Act);x=c(67,65);n=20;k=11

# objectX=soa08Act
# objectY=soa08Act
# tx=65
# ty=63
# n=10

# aX=axn(soa08Act, x=tx, n=n)
# aY=axn(soa08Act, x=ty, n=n)
# axynJ=axyn(tablex=objectX,tabley=objectY, x=tx, y=ty,n=n, status="joint")
# axynL=axyn(objectX,objectY, x=tx,  y=ty,n=n, status="last", type="EV")
# axynL
# (aX+aY-axynJ)-axynL #minimum departure

#function to obtain the Life Insurance
#actuarialtable: an actuarial actuarialtable object
#x: beginnin life age
#m: deferring term
#type: output requested: default expected value



#' @rdname endowment_trio
#'
#' @param m Deferment (years). Default 0. Vector accepted (for \code{Axn}
#'   and \code{axn}).
#' @param k Fractional periods per year (\eqn{k \ge 1}); must be scalar.
#'   Default 1. \code{k = Inf} gives the continuous insurance or annuity
#'   (uniform distribution of deaths for \code{Axn}/\code{AExn}, where
#'   \eqn{\bar A^1 = (i/\delta) A^1}; with a rate curve
#'   \eqn{\int P(0,t)\, f(t)\, dt} by numerical integration, the density of
#'   the time of death \eqn{f} being constant within each year of age).
#' @param ... Extra arguments forwarded to \code{\link{pxt}} /
#'   \code{\link{qxt}} (e.g. a different fractional-age assumption).
#'
#' @details
#' \strong{Axn} — Life insurance (term / whole life) with fractional claim
#' times, vectorized in \code{x}, \code{n} and \code{m} (recycled to a
#' common length); \code{k} must be scalar.
#'
#' @export
Axn <- function(actuarialtable, x, n, i = actuarialtable@interest, m,
                    k = 1, type = "EV", power = 1, ...)
{
  #checks
  if (!inherits(actuarialtable, c("lifetable","actuarialtable")))
    stop("Error! Only lifetable, actuarialtable classes are accepted")
  
  type <- testtyperesarg(type)
  if (is.function(i) && type != "EV")
    stop("an interest rate curve needs type = \"EV\"")
  
  #class(object) %in% c("lifetable","actuarialtable") 
  if (missing(x))
    stop("Missing x")
  if(length(k) > 1)
  {
    k <- k[1]
    warning("k should be of length 1, taking the first value")
  }
  if (missing(m))
    m <- 0
  .checkNum(x, "x", "Axn", finite = TRUE); .checkNum(m, "m", "Axn", finite = TRUE)
  if (!missing(n)) .checkNum(n, "n", "Axn")
  .checkNum(k, "k", "Axn", min = 1); .checkRate(i, "Axn")
  if (is.infinite(k)) # continuous insurance, uniform distribution of deaths
  {
    .lcCheckApprox(type, i)
    return(.lcContinuousInsurance(actuarialtable, x = x,
                                  n = if (missing(n)) NULL else n, i = i,
                                  m = m, power = power))
  }
  if (missing(n))
  {
    #put zero if x+m > omega+1
    n <- pmax(ceiling((getOmega(actuarialtable) + 1 - x - m) * k) / k, 0)
  }
  if (any(x < 0, n < 0, m < 0))
    stop("Check x, n or m")

  if(length(x) <= 0)
    stop("x is of length zero")
  # Historical copy of a pxt() check that referenced the time vector `t`;
  # here the time dimension is carried by n, which is the quantity to guard.
  if(length(n) <= 0)
    stop("n is of length zero")

  ntot <- max(length(n), length(x), length(m))
  if(length(n) != length(x) || length(n) != length(m))
  {
    if(length(m) != ntot && length(m) > 1)
      warning("m argument has been recycled to match the maximum length of x, m and n")
    if(length(n) != ntot && length(n) > 1)
      warning("n argument has been recycled to match the maximum length of x, m and n")
    if(length(x) != ntot && length(x) > 1)
      warning("x argument has been recycled to match the maximum length of x, m and n")
    m <- rep(m, length.out=ntot)
    n <- rep(n, length.out=ntot)
    x <- rep(x, length.out=ntot)
    if(any(is.infinite(x), is.infinite(n), is.infinite(m)))
      stop("infinite values provided in x, n or m")
    if(any(x < 0, n < 0, m < 0))
      stop("(strictly) negative values provided in x, n or m")
  }


  if (type == "EV")
  {
    single_Axn <- function(j)
    {  
      if(n[j] <= 0)
        return(0)
      #the payment is fixed
      payments <- rep(1, n[j] * k)
      times <- m[j] + seq(from = 0, to = (n[j]-1/k), by = 1/k)
      probs <- pxt(actuarialtable, x=x[j], t=times, ...) * qxt(actuarialtable, x=x[j]+times, t=1/k, ...)
      presentValue(payments, timeIds=(times + 1/k), interestRates=i, 
                   probabilities=probs, power=power)
    }
    out <- sapply(1:ntot, single_Axn)
    
    
  } else if (type == "ST") {
    
    rng_Axn <- function(j)
      rLifeContingencies(
        n = 1, lifecontingency = "Axn", object = actuarialtable, 
        x = x[j], t = n[j], i = i, m = m[j], k = k)
    out <- sapply(1:ntot, rng_Axn)
  } else
    stop("wrong result type")
  out  
}

Axyn <- function(tablex, x,tabley, y, n,i, m, k = 1, status = "joint", type = "EV")
  {
    .Deprecated("Axyzn")
    out <- numeric(1)
    if (any(missing(tablex),missing(tabley)))
      stop("Error! Need tables")
    if (any(missing(x),missing(y)))
      stop("Error! Need ages!")
    type <- testtyperesarg(type)
    status <- teststatusarg(status)
    
    if (k < 1)
      stop("Error! Periods in a year shall be no less than 1")
    if (missing(m))
      m = 0
    if (missing(n))
      n = max(getOmega(tablex) - x,getOmega(tabley) - y) - m - 1
    
    if (tablex@interest != tabley@interest) {
      warning("Interest rates differ between tablex and tabley; using their average")
    }
    if (!missing(i))
      interest = i
    else
      interest = 0.5 * (tablex@interest + tabley@interest) #i an interest rate is provided the provided interest rate overrides the actuarialtable interest rate
    
    if (n == 0)
      return(0)
    if (any(x < 0,y < 0,m < 0,n < 0))
      stop("Error! Negative parameters")
    
    #perform calculations
    
    payments = rep(1,n * k)
    times = m + seq(from = 0, to = (n - 1 / k),by = 1 / k)
    startAgex = x
    startAgey = y
    tablesList = list(tablex, tabley)
    probs <- .qxyznt(
      tablesList = tablesList, x = c(startAgex, startAgey), n = times,
      t = 1 / k, status = status
    )
    discounts = (1 + interest) ^ -(times + 1 / k)
    
    if (type == "EV") {
      out <- sum(payments * discounts * probs)
    } else if (type == "ST") {
      out = 0
      for (i in 1:length(times))
      {
        out = ((1 + interest) ^ -(times[i] + 1 / k)) * rbinom(n = 1, size = 1, prob =
                                                                probs[i])
        if (out > 0)
          break
      }
    }
    #warning("Warning: this function in deprecated. Use Axyzn instead!")
    return(out)
  }


Axyzn <- function(tablesList, x, n,i, m, k = 1, status = "joint", type = "EV",power =
             1)
  {
    out = numeric(1)
    #initial checkings
    .checkTablesList(tablesList, "Axyzn", needInterest = missing(i))
    numTables = length(tablesList)
    .checkAges(x, tablesList, "Axyzn")
    if (!missing(m)) .checkNum(m, "m", "Axyzn", finite = TRUE, scalar = TRUE)
    if (!missing(n)) .checkNum(n, "n", "Axyzn", finite = TRUE, scalar = TRUE)
    if (!missing(i)) .checkRate(i, "Axyzn", curve = FALSE)
    .checkNum(k, "k", "Axyzn", finite = TRUE, scalar = TRUE)
    .checkNum(power, "power", "Axyzn", finite = TRUE, scalar = TRUE)
    type <- testtyperesarg(type)
    status <- teststatusarg(status)
    
    if (k < 1)
      stop("Error! Periods in a year shall be no less than 1")
    if (missing(m))
      m = 0
    
    if (missing(n)) {
      n = 0
      for (j in 1:numTables)
        n = (max(n,(getOmega(tablesList[[j]]) - x[j])))
      n = n - m - 1
#       n = n - m + 1 #Rosa patch
    }
    
    if (!missing(i))
      interest = i
    else {
      temp = 0
      for (j in 1:numTables)
        temp = temp + tablesList[[j]]@interest
      interest = temp / numTables
    }
    
    if (n == 0)
      return(0)
    if (any(x < 0,m < 0,n < 0))
      stop("Error! Negative parameters")
    
    #perform calculations
    
    payments = rep(1,n * k)
    times = m + seq(from = 0, to = (n - 1 / k),by = 1 / k)
    
    # .qxyznt() now accepts the whole `times` vector at once (see patch to
    # 3_demographicFunctions.R) instead of being called n*k times.
    probs <- .qxyznt(
      tablesList = tablesList, x = x, n = times, t = 1 / k, status = status
    )
    discounts = (1 + interest) ^ -(times + 1 / k)
    
    if (type == "EV") {
      out <- sum(((payments * discounts) ^ power) * probs)
      #out=.C("add3", x=as.double(payments), y=as.double(discounts),z=as.double(probs),n=as.integer(length(payments)),out=numeric(1))$out
    } else if (type == "ST") {
      out = 0
      out = rLifeContingenciesXyz(
        n = 1,lifecontingency = "Axyz",
        tablesList = tablesList, x = x,t = n,i = i, m = m,k = k,status = status
      )
    }
    return(out)
  }

#Axyzn(tablesList, x, n, status="joint", type="ST")


# tablex=soa08Act
# tabley=soa08Act
# x=65
# y=63
# n=10
# i=0.06
# m=0
#
# Ax=Axn(soa08Act, x=x,n=n)
# Ay=Axn(soa08Act, x=y,n=n)
# AxynJ=Axyn(tablex=soa08Act, x=x,tabley=soa08Act, y=y, n=n,i=i, m=m, k=1, status="joint", type="EV")
# AxynL=Axyn(tablex=soa08Act, x=x,tabley=soa08Act, y=y, n=n,i=i, m=m, k=1, status="last", type="EV")
# AxynJ
# AxynL
#Ax+Ay-AxynJ


#n-year term whole life
#recursive function
# actuarialtable=soa08Act
# x=50
# n=10
# i=0.06
# m=0
# k=2
#' Life insurance with arithmetic-variation benefit
#'
#' Two term life insurances whose benefit varies arithmetically over the
#' coverage period, both with optional deferment \code{m} and \code{k}
#' fractional claim times (claims settled at the end of each sub-period):
#' \itemize{
#'   \item \strong{IAxn} — \emph{increasing} arithmetic term insurance
#'         (benefit grows linearly with time);
#'   \item \strong{DAxn} — \emph{decreasing} arithmetic term insurance
#'         (benefit declines linearly with time).
#' }
#'
#' @param actuarialtable A \code{lifetable} or \code{actuarialtable} object.
#' @param x Attained age at inception.
#' @param n Coverage length in years. If missing, defaults to
#'   \code{getOmega(actuarialtable) - x - m}.
#' @param i Annual effective interest rate. Defaults to
#'   \code{actuarialtable@interest}.
#' @param m Deferment (years). Default 0.
#' @param k Fractional periods per year (\eqn{k \ge 1}). Default 1.
#' @param type Output type: \code{"EV"} (expected value, default) or
#'   \code{"ST"} (one stochastic realization drawn with
#'   \code{\link{rLifeContingencies}}).
#' @param power Power applied to the discounted payoff before expectation
#'   (default 1). Used to compute higher moments.
#'
#' @return A numeric scalar: the APV, or one simulated realization when
#'   \code{type = "ST"}.
#'
#' @details
#' Let \eqn{t_j = m + (j-1)/k} for \eqn{j=1,\dots,nk} and
#' \eqn{v = (1+i)^{-1}}. With fractional claims at end-of-sub-period:
#'
#' \strong{IAxn} — increasing arithmetic term, benefit \eqn{j/k} at \eqn{t_j}:
#' \deqn{\mathrm{IA}_{\overline{n}|}^{(k)} = \sum_{j=1}^{nk}
#'       \frac{j}{k}\, v^{t_j + 1/k}\; {}_{t_j}p_x\; q_{x+t_j}^{(1/k)}.}
#'
#' \strong{DAxn} — decreasing arithmetic term, benefit \eqn{n - (j-1)/k} at
#' \eqn{t_j}:
#' \deqn{\mathrm{DA}_{\overline{n}|}^{(k)} = \sum_{j=1}^{nk}
#'       \Big(n - \frac{j-1}{k}\Big)\, v^{t_j + 1/k}\;
#'       {}_{t_j}p_x\; q_{x+t_j}^{(1/k)}.}
#'
#' Both expressions call \code{\link{pxt}} and
#' \code{\link{qxt}(\dots, t = 1/k)} just as \code{\link{Axn}} does for the
#' level benefit case.
#'
#' @section Fractional timing conventions:
#' For insurance benefits in this package, fractional claims are placed at
#' the \emph{end} of each sub-period (at \eqn{t_j + 1/k}). This matches the
#' implementation that multiplies survival to \eqn{t_j} by the fractional
#' death probability over the next sub-period:
#' \deqn{v^{t_j + 1/k}\; {}_{t_j}p_x\; q_{x+t_j}^{(1/k)}.}
#' Annuities, by contrast, carry a payment-timing flag (\code{"immediate"}
#' vs \code{"due"}) that changes the evaluation times; insurance here always
#' uses end-of-sub-period timing.
#'
#' @references Bowers, N. L., Gerber, H. U., Hickman, J. C., Jones, D. A.,
#'   Nesbitt, C. J. (1997). \emph{Actuarial Mathematics}, 2nd ed., SOA.
#'
#' @seealso \code{\link{Axn}} (level benefit), \code{\link{AExn}},
#'   \code{\link{Exn}}, \code{\link{axn}}
#'
#' @examples
#' ## Setup (legacy examples)
#' data(soaLt)
#' soa08Act <- with(soaLt,
#'   new("actuarialtable", interest = 0.06, x = x, lx = Ix, name = "SOA2008"))
#'
#' ## IAxn: increasing arithmetic term, 10 years, age 25 (legacy)
#' IAxn(actuarialtable = soa08Act, x = 25, n = 10)
#'
#' ## More examples (k > 1 and deferment)
#' IAxn(actuarialtable = soa08Act, x = 40, n = 20, k = 12)       # monthly
#' IAxn(actuarialtable = soa08Act, x = 40, n = 15, m = 5, k = 4) # deferred 5y, quarterly
#'
#' @family life-contingency APVs
#' @name arithmetic_variation_insurances
#' @aliases IAxn DAxn
#' @rdname arithmetic_variation_insurances
#' @export
IAxn <- function(actuarialtable, x, n,i = actuarialtable@interest, m = 0, k = 1, type =
             "EV",power = 1)
  {
    out <- numeric(1)
    if (missing(actuarialtable))
      stop("Error! Need an actuarial actuarialtable")
    if (missing(m))
      m = 0
    if (missing(x))
      stop("Error! Need age!")
    type <- testtyperesarg(type)
    
    .checkTable(actuarialtable, "IAxn", mdt = TRUE, name = "actuarialtable")
    .checkNum(x, "x", "IAxn", finite = TRUE, scalar = TRUE)
    .checkNum(m, "m", "IAxn", finite = TRUE, scalar = TRUE)
    if (!missing(n)) .checkNum(n, "n", "IAxn", finite = TRUE, scalar = TRUE)
    .checkRate(i, "IAxn", curve = FALSE)
    .checkNum(k, "k", "IAxn", finite = TRUE, scalar = TRUE, min = 1)
    .checkNum(power, "power", "IAxn", finite = TRUE, scalar = TRUE)
    interest <- i
    if (missing(n))
      n = getOmega(actuarialtable) - x - m #n=getOmega(actuarialtable)-x-m-1
    if (n < 0)
      stop("Error! Negative parameters")
    if (n == 0)
      return(0)
    
    #we have n*k possible payment times
    payments = seq(from = 1 / k, to = n, by = 1 / k)
    probs = numeric(n * k)
    times = m + seq(from = 0, to = (n - 1 / k),by = 1 / k)
    startAge = x #we start from x
    # pxt()/qxt() already accept vector `t` (and recycle scalar x), so a
    # single vectorised call replaces length(times) separate R/S4 calls.
    probs <- pxt(object = actuarialtable, x = startAge, t = times) *
      qxt(object = actuarialtable, x = startAge + times, t = 1 / k)
    discounts = (1 + interest) ^ -(times + 1 / k)
    
    if (type == "EV") {
      #		payments=seq(from=1, to=n, by=1)
      #		probs=numeric(n)
      #		times=m+seq(from=0, to=(n-1),by=1)
      #		for(i in 1:length(times)) probs[i]=(pxt(actuarialtable, x,times[i])*qxt(actuarialtable,
      #								x+times[i],1))
      #		discounts=(1+interest)^-(times+1)
      out <- sum(((payments * discounts) ^ power) * probs)
    } else if (type == "ST") {
      out = rLifeContingencies(
        n = 1,lifecontingency = "IAxn", object = actuarialtable, x = x,t = n,i =
          interest, m = m,k = k
      ) #!fix: prima = 1
    }
    return(out)
  }

#' @rdname arithmetic_variation_insurances
#'
#' @examples
#' ## DAxn: decreasing arithmetic term, 10 years, age 25 (legacy)
#' DAxn(actuarialtable = soa08Act, x = 25, n = 10)
#' ## More examples (k > 1 and deferment)
#' DAxn(actuarialtable = soa08Act, x = 45, n = 10, k = 2)         # semiannual
#' DAxn(actuarialtable = soa08Act, x = 45, n = 12, m = 3, k = 12) # deferred 3y, monthly
#'
#' @export
DAxn <- function(actuarialtable, x, n,i = actuarialtable@interest, m = 0, k = 1, type =
             "EV",power = 1)
  {
    out <- numeric(1)
    if (missing(actuarialtable))
      stop("Error! Need an actuarial actuarialtable")
    if (missing(x))
      stop("Error! Need age!")
    type <- testtyperesarg(type)
    if (missing(m))
      m = 0
    .checkTable(actuarialtable, "DAxn", mdt = TRUE, name = "actuarialtable")
    .checkNum(x, "x", "DAxn", finite = TRUE, scalar = TRUE)
    .checkNum(m, "m", "DAxn", finite = TRUE, scalar = TRUE)
    if (!missing(n)) .checkNum(n, "n", "DAxn", finite = TRUE, scalar = TRUE)
    .checkRate(i, "DAxn", curve = FALSE)
    .checkNum(k, "k", "DAxn", finite = TRUE, scalar = TRUE, min = 1)
    .checkNum(power, "power", "DAxn", finite = TRUE, scalar = TRUE)
    interest <- i
    if (missing(n))
      n = getOmega(actuarialtable) - x - m #n=getOmega(actuarialtable)-x-m-1
    if (n < 0)
      stop("Error! Negative parameters")
    if (n == 0)
      return(0)
    
    
    payments = seq(from = n, to = 1 / k, by = -1 / k)
    probs = numeric(n * k)
    times = m + seq(from = 0, to = (n - 1 / k),by = 1 / k)
    startAge = x #we start from x
    probs <- pxt(object = actuarialtable, x = startAge, t = times) *
      qxt(object = actuarialtable, x = startAge + times, t = 1 / k)
    discounts = (1 + interest) ^ -(times + 1 / k)
    
    if (type == "EV") {
      out <- sum(((payments * discounts) ^ power) * probs)
    } else if (type == "ST")
    {
      out = rLifeContingencies(
        n = 1,lifecontingency = "DAxn",
        object = actuarialtable, x = x,t = n,i = interest, m = m,k = k
      )
    }
    return(out)
  }

# n=100000
# lifecontingency="DAxn"
# actuarialtable=soa08Act
# object=actuarialtable
# x=40
# t=20
# i=soa08Act@interest
# m=0
# k=1

# outs<-rLifeContingencies(n,lifecontingency, object, x,t,i=i,
# m=m,k=k, parallel=TRUE)
# APV=IAxn(object, x=x,n=t, k=k)
# mean(outs)
# APV
# t.test(x=outs, mu=APV)



#n-year increasing
#recursive function
Iaxn <- function(actuarialtable, x, n,i = actuarialtable@interest, m = 0, type =
             "EV", power = 1)
  {
    out <- numeric(1)
    if (missing(actuarialtable))
      stop("Error! Need an actuarial actuarialtable")
    type <- testtyperesarg(type)
    if (missing(m))
      m = 0
    if (missing(x))
      stop("Error! Need age!")
    #m is set equal to zero at the moment
    .checkTable(actuarialtable, "Iaxn", mdt = TRUE, name = "actuarialtable")
    .checkNum(x, "x", "Iaxn", finite = TRUE, scalar = TRUE)
    .checkNum(m, "m", "Iaxn", finite = TRUE, scalar = TRUE)
    if (!missing(n)) .checkNum(n, "n", "Iaxn", finite = TRUE, scalar = TRUE)
    .checkRate(i, "Iaxn", curve = FALSE)
    .checkNum(power, "power", "Iaxn", finite = TRUE, scalar = TRUE)
    interest <- i
    if (missing(n))
      n = getOmega(actuarialtable) - x - m #n=getOmega(actuarialtable)-x-m-1
    if (n < 0)
      stop("Error! Negative parameters")
    if (n == 0)
      return(0)
    
    if (type == "ST")   # one draw of the present value
      return(rLifeContingencies(n = 1, lifecontingency = "Iaxn",
                                object = actuarialtable, x = x, t = n,
                                i = interest, m = m, k = 1))
    #i an interest rate is provided the provided interest rate overrides the
    #actuarialtable interest rate
    payments = seq(from = 1, to = n, by = 1)
    times = m + seq(from = 0, to = (n - 1),by = 1)
    # pxt() accetta gia' un vettore di tempi: una sola chiamata al posto
    # di length(times) chiamate scalari.
    probs <- pxt(actuarialtable, x, times)
    discounts = (1 + interest) ^ -(times)
    out <- sum(((payments * discounts) ^ power) * probs)
    return(out)
  }



#' @rdname endowment_trio
#'
#' @details
#' \strong{AExn} — \code{n}-year endowment insurance, computed as
#' \code{Axn(..., n, k) + Exn(..., n)}. Vectorised over \code{x}, \code{n}
#' and \code{i}; a zero-term endowment pays 1 immediately. When all
#' contracts share the same interest rate, \code{Axn}/\code{Exn} are
#' called once with the full vector of ages/terms; otherwise the loop runs
#' contract by contract (\code{Axn} takes a single scalar \code{i}).
#'
#' @export
AExn <- function(actuarialtable, x, n,i = actuarialtable@interest, k = 1, type =
             "EV",power = 1)
  {
    if (missing(actuarialtable))
      stop("Error! Need an actuarial actuarialtable")
    if (missing(x))
      stop("Error! Need age!")
    type <- testtyperesarg(type)
    .checkTable(actuarialtable, "AExn")
    if (!is.numeric(k) || anyNA(k) || any(k < 1))
      stop("Error! Periods in a year shall be no less than 1")
    if (any(x < 0, na.rm = TRUE) || (!missing(n) && any(n < 0, na.rm = TRUE)))
      stop("Error! Negative parameters")
    .checkNum(x, "x", "AExn")
    if (!missing(n)) .checkNum(n, "n", "AExn")
    .checkRate(i, "AExn")
    if (any(is.infinite(k)) && type != "EV")
      stop("continuous values are available for type = \"EV\" only")
    if (missing(n))
      n <- getOmega(actuarialtable) - x - 1
    if (any(x < 0, n < 0))
      stop("Error! Negative parameters")
    if (is.function(i)) { # interest rate curve
      if (type != "EV") stop("an interest rate curve needs type = \"EV\"")
      ntot <- max(length(x), length(n))
      x <- rep_len(x, ntot)
      n <- rep_len(n, ntot)
      out <- rep(1, ntot)
      idx <- which(n > 0)
      if (length(idx))
        out[idx] <- Axn(actuarialtable, x = x[idx], n = n[idx], i = i, m = 0,
                        k = k, power = power) +
          Exn(actuarialtable, x = x[idx], n = n[idx], i = i, power = power)
      return(out)
    }
    # x, n and i are recycled to a common length: one value per contract
    ntot <- max(length(x), length(n), length(i))
    if (min(length(x), length(n), length(i)) == 0L)
      return(numeric(0))
    x <- rep_len(x, ntot)
    n <- rep_len(n, ntot)
    interest <- rep_len(i, ntot)
    out <- numeric(ntot)
    # a zero-term endowment pays 1 immediately
    zero <- n == 0
    out[zero] <- 1
    idx <- which(!zero)
    if (length(idx) == 0L)
      return(out)

    if (type == "EV") {
      if (length(unique(interest[idx])) == 1L) {
        out[idx] <-
          Axn(
            actuarialtable = actuarialtable, x = x[idx], n = n[idx], i = interest[idx[1]],
            m = 0, k = k, type = "EV", power = power
          ) + Exn(
            actuarialtable = actuarialtable, x = x[idx], n = n[idx], i = interest[idx],
            type = "EV", power = power
          )
      } else {
        # Axn takes a single interest rate: evaluate contract by contract
        out[idx] <- vapply(idx, function(j)
          Axn(
            actuarialtable = actuarialtable, x = x[j], n = n[j], i = interest[j],
            m = 0, k = k, type = "EV", power = power
          ) + Exn(
            actuarialtable = actuarialtable, x = x[j], n = n[j], i = interest[j],
            type = "EV", power = power
          ), numeric(1))
      }
    } else if (type == "ST") {
      out[idx] <- vapply(idx, function(j)
        rLifeContingencies(
          n = 1, lifecontingency = "AExn",
          object = actuarialtable, x = x[j], t = n[j], i = interest[j], k = k
        ), numeric(1))
    }
    return(out)
  }


#x=35
#t=30
#n=200000
#object=soa08Act
#lifecontingency="EAxn"
#i=0.06
#out<-rLifeContingencies(n=20000,lifecontingency="Axn", object=soa08Act, x=35,
#		t=30,i=0.06,k=1, parallel=TRUE)
