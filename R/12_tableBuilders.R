#############################################################################
###
###   Building and adjusting life tables:
###   - lifetableFromLaw(): a table from a parametric mortality law;
###   - adjustTable(): extra mortality (multiplicative qx, age rating,
###     additive force of mortality).
###

.lcLawCumHazard <- function(law, params)
{
  need <- function(nm) {
    miss <- setdiff(nm, names(params))
    if (length(miss))
      stop("law '", law, "' needs the parameter(s) ", paste(miss, collapse = ", "))
    vals <- unlist(params[nm])
    if (any(!is.finite(vals)) || any(lengths(params[nm]) != 1L))
      stop("parameters must be single finite numbers")
    vals
  }
  switch(law,
    makeham = {
      p <- need(c("A", "B", "c"))
      if (p[["B"]] <= 0 || p[["c"]] <= 1 || p[["A"]] < -p[["B"]])
        stop("Makeham needs B > 0, c > 1 and A + B > 0")
      function(x) p[["A"]] * x + p[["B"]] * (p[["c"]]^x - 1) / log(p[["c"]])
    },
    gompertz = {
      p <- need(c("B", "c"))
      if (p[["B"]] <= 0 || p[["c"]] <= 1)
        stop("Gompertz needs B > 0 and c > 1")
      function(x) p[["B"]] * (p[["c"]]^x - 1) / log(p[["c"]])
    },
    weibull = {
      p <- need(c("k", "n"))
      if (p[["k"]] <= 0 || p[["n"]] <= -1)
        stop("Weibull needs k > 0 and n > -1")
      function(x) p[["k"]] * x^(p[["n"]] + 1) / (p[["n"]] + 1)
    },
    demoivre = {
      p <- need("omega")
      function(x) {
        out <- rep(Inf, length(x))
        ok <- x < p[["omega"]]
        out[ok] <- -log1p(-x[ok] / p[["omega"]])
        out
      }
    },
    exponential = {
      p <- need("mu")
      if (p[["mu"]] <= 0) stop("the constant force mu must be positive")
      function(x) p[["mu"]] * x
    },
    stop("unknown law"))
}

#' Life table from a parametric mortality law
#'
#' Builds a \code{lifetable} (or an \code{actuarialtable} when an interest rate
#' is given) whose survivors follow a parametric law for the force of
#' mortality \eqn{\mu_x}.
#'
#' @param law One of \code{"makeham"} (\eqn{\mu_x = A + B c^x}),
#'   \code{"gompertz"} (\eqn{\mu_x = B c^x}), \code{"weibull"}
#'   (\eqn{\mu_x = k x^n}), \code{"demoivre"} (\eqn{\mu_x = 1/(\omega - x)}),
#'   \code{"exponential"} (\eqn{\mu_x = \mu}), or a function returning the
#'   force of mortality at a vector of ages (integrated numerically).
#' @param params A named list (or vector) of parameters: \code{A}, \code{B},
#'   \code{c} for Makeham; \code{B}, \code{c} for Gompertz; \code{k},
#'   \code{n} for Weibull; \code{omega} for de Moivre; \code{mu} for the
#'   exponential law. Ignored when \code{law} is a function.
#' @param x Consecutive integer ages of the table. Ages with no survivors are
#'   dropped.
#' @param radix Number of lives at the first age.
#' @param interest Optional interest rate; if given an \code{actuarialtable} is
#'   returned.
#' @param name Name of the table.
#'
#' @details The survivors are \eqn{l_x = l_{x_0} \exp\left(-\int_{x_0}^{x}\mu_s\,ds\right)},
#' computed in closed form for the built-in laws.
#'
#' @return A \code{lifetable} or \code{actuarialtable} object.
#' @seealso \code{\link{sultAct}}, \code{\link{adjustTable}}
#' @references Dickson, D.C.M., Hardy, M.R., Waters, H.R. (2013),
#'   \emph{Actuarial Mathematics for Life Contingent Risks}, 2nd ed., Cambridge
#'   University Press, section 2.7.
#' @examples
#' # the Standard Ultimate Life Table (see also data(sultAct))
#' sult <- lifetableFromLaw("makeham", list(A = 0.00022, B = 2.7e-6, c = 1.124),
#'                          x = 20:130, interest = 0.05)
#' axn(sult, 65)
#' # a custom force of mortality
#' lt <- lifetableFromLaw(function(x) 0.0001 + 0.00003 * exp(0.1 * x), x = 0:110)
#' exn(lt, 40)
#' @export
lifetableFromLaw <- function(law = c("makeham", "gompertz", "weibull",
                             "demoivre", "exponential"), params = list(),
                             x = 0:130, radix = 100000, interest = NULL,
                             name = NULL)
{
  if (length(x) < 2L || any(diff(x) != 1) || any(x < 0) || any(x != round(x)))
    stop("x must be consecutive non-negative integer ages")
  if (length(radix) != 1L || !is.finite(radix) || radix <= 0)
    stop("radix must be a positive number")
  params <- as.list(params)
  if (is.function(law)) {
    mu <- law
    lawName <- "custom law"
    steps <- vapply(seq_len(length(x) - 1L), function(j)
      stats::integrate(function(s) mu(s), x[j], x[j + 1L])$value, numeric(1))
    if (any(!is.finite(steps)) || any(steps < 0))
      stop("the force of mortality must be finite and non-negative")
    H <- c(0, cumsum(steps))
  } else {
    lawName <- match.arg(law)
    cumH <- .lcLawCumHazard(lawName, params)
    H <- cumH(x) - cumH(x[1L])
  }
  lx <- radix * exp(-H)
  keep <- is.finite(lx) & lx > 0
  if (sum(keep) < 2L)
    stop("the law leaves fewer than two ages with survivors")
  keep <- seq_len(max(which(keep)))   # trailing ages only
  x <- x[keep]; lx <- lx[keep]
  if (is.null(name))
    name <- paste("Life table from", lawName)
  if (is.null(interest))
    new("lifetable", x = x, lx = lx, name = name)
  else
    new("actuarialtable", x = x, lx = lx, interest = interest, name = name)
}

#' Extra mortality: adjust a life table
#'
#' Returns a copy of a life table with substandard (or preferred) mortality,
#' combining an age rating, a multiplicative factor on \eqn{q_x} and an
#' additive constant force of mortality.
#'
#' @param object A \code{lifetable} or \code{actuarialtable} object.
#' @param qxMultiplier Factor applied to \eqn{q_x} (capped at 1). A single
#'   number or one value per age of the table.
#' @param ageShift Integer age rating: \eqn{q_x} is replaced by
#'   \eqn{q_{x+s}}. Ages beyond the table get \eqn{q = 1}.
#' @param addForce Additional constant force of mortality, so that
#'   \eqn{p_x} becomes \eqn{p_x e^{-c}}. A single number or one value per
#'   age.
#' @param name Name of the new table; by default the original name with a
#'   suffix.
#'
#' @details The adjustments are applied in the order age shift, multiplier,
#' additive force. The radix and the ages of the original table are kept; an
#' \code{actuarialtable} keeps its interest rate.
#'
#' @return An object of the same class as \code{object}.
#' @seealso \code{\link{lifetableFromLaw}}
#' @references Dickson, D.C.M., Hardy, M.R., Waters, H.R. (2013),
#'   \emph{Actuarial Mathematics for Life Contingent Risks}, 2nd ed., Cambridge
#'   University Press, section 3.10.
#' @examples
#' data(soa08Act)
#' # 150% mortality, a 3-year age rating, or an extra force of 0.005
#' Axn(adjustTable(soa08Act, qxMultiplier = 1.5), 50)
#' Axn(adjustTable(soa08Act, ageShift = 3), 50)
#' Axn(adjustTable(soa08Act, addForce = 0.005), 50)
#' Axn(soa08Act, 50)
#' @export
adjustTable <- function(object, qxMultiplier = 1, ageShift = 0, addForce = 0,
                        name = NULL)
{
  if (!inherits(object, c("lifetable", "actuarialtable")))
    stop("Error! Only lifetable, actuarialtable classes are accepted")
  x <- object@x
  nx <- length(x)
  if (!length(qxMultiplier) %in% c(1L, nx) || !length(addForce) %in% c(1L, nx))
    stop("qxMultiplier and addForce must have length 1 or one value per age")
  if (any(!is.finite(qxMultiplier)) || any(qxMultiplier < 0))
    stop("qxMultiplier must be finite and non-negative")
  if (any(!is.finite(addForce)))
    stop("addForce must be finite")
  if (length(ageShift) != 1L || ageShift != round(ageShift))
    stop("ageShift must be a single integer")
  q <- qxt(object, x, 1)
  q[is.na(q)] <- 1
  if (ageShift != 0) {
    idx <- seq_len(nx) + ageShift
    q <- ifelse(idx > nx, 1, q[pmax(idx, 1L)])
  }
  q <- pmin(1, q * qxMultiplier)
  p <- (1 - q) * exp(-addForce)
  if (any(p > 1))
    stop("a negative addForce gives survival probabilities above 1")
  lx <- object@lx[1L] * c(1, cumprod(p))[seq_len(nx)]
  if (is.null(name))
    name <- paste(object@name, "(adjusted)")
  if (inherits(object, "actuarialtable"))
    new("actuarialtable", x = x, lx = lx, interest = object@interest, name = name)
  else
    new("lifetable", x = x, lx = lx, name = name)
}
