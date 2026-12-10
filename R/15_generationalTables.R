#############################################################################
###
###   Generational (cohort) and projected period life tables:
###   - generationalTable(): base table plus mortality improvement rates;
###   - cohortTable(): diagonal of a matrix of projected rates (ages x years),
###     e.g. a StMoMo or demography forecast.
###

.lcTableOut <- function(x, q, radix, interest, name)
{
  q[is.na(q)] <- 1
  q <- pmin(pmax(q, 0), 1)
  lx <- radix * c(1, cumprod(1 - q))[seq_along(q)]
  keep <- seq_len(max(which(lx > 0)))
  if (is.null(interest))
    new("lifetable", x = x[keep], lx = lx[keep], name = name)
  else
    new("actuarialtable", x = x[keep], lx = lx[keep], interest = interest,
        name = name)
}

#' Generational life table from mortality improvement rates
#'
#' Projects a base life table with annual mortality improvement rates and
#' returns the cohort table of a birth year (or the period table of a
#' calendar year).
#'
#' @param object Base \code{lifetable} or \code{actuarialtable}, giving the
#'   mortality rates of calendar year \code{baseYear}.
#' @param improvement Annual improvement rates \eqn{AI_x}: a single number, a
#'   vector with one value per age of \code{object}, or a matrix with one row
#'   per age and one column per calendar year (column names are the years).
#'   For years outside the columns the nearest column is used.
#' @param baseYear Calendar year of the base table.
#' @param birthYear Birth year of the cohort.
#' @param year Calendar year of a period table; used instead of
#'   \code{birthYear}.
#' @param interest Interest rate of the result; by default that of
#'   \code{object} if it is an \code{actuarialtable}.
#' @param name Name of the result.
#'
#' @details The mortality rate at age \eqn{x} in calendar year \eqn{y} is
#' \deqn{q_x(y) = q_x(\textrm{base}) \prod_{t=b+1}^{y} (1 - AI_x(t))}
#' (with the reciprocal product for \eqn{y < b}, where \eqn{b} is
#' \code{baseYear}). The cohort born in year \eqn{c} uses
#' \eqn{q_x(c + x)}; a period table uses \eqn{q_x(y)} at every age.
#'
#' @return A \code{lifetable} or \code{actuarialtable} over the ages of
#'   \code{object}.
#' @seealso \code{\link{cohortTable}}, \code{\link{adjustTable}}
#' @examples
#' data(soa08Act)
#' # 1.5% yearly improvement at all ages, base year 2020
#' coh1960 <- generationalTable(soa08Act, 0.015, baseYear = 2020, birthYear = 1960)
#' coh1990 <- generationalTable(soa08Act, 0.015, baseYear = 2020, birthYear = 1990)
#' c(axn(coh1960, 65), axn(coh1990, 65), axn(soa08Act, 65))
#' # period table for 2040
#' axn(generationalTable(soa08Act, 0.015, baseYear = 2020, year = 2040), 65)
#' @export
generationalTable <- function(object, improvement, baseYear, birthYear = NULL,
                              year = NULL, interest = NULL, name = NULL)
{
  if (!inherits(object, "lifetable"))
    stop("object must be a lifetable or actuarialtable")
  if (missing(baseYear) || length(baseYear) != 1L)
    stop("baseYear must be a single year")
  if (is.null(birthYear) == is.null(year))
    stop("give exactly one of birthYear (cohort table) or year (period table)")
  x <- object@x
  nx <- length(x)
  q0 <- qxt(object, x, 1)
  if (is.matrix(improvement)) {
    if (nrow(improvement) != nx)
      stop("an improvement matrix needs one row per age of the base table")
    years <- suppressWarnings(as.numeric(colnames(improvement)))
    if (is.null(colnames(improvement)) || anyNA(years))
      stop("the columns of an improvement matrix must be named by year")
    AI <- function(t) {           # rates for calendar year t, all ages
      improvement[, which.min(abs(years - t))]
    }
  } else {
    if (!length(improvement) %in% c(1L, nx))
      stop("improvement must have length 1 or one value per age")
    imp <- rep_len(improvement, nx)
    AI <- function(t) imp
  }
  # cumulative factor from baseYear to calendar year y, for age index j
  factor <- function(j, y) {
    if (y == baseYear) return(1)
    ts <- if (y > baseYear) (baseYear + 1):y else (y + 1):baseYear
    f <- prod(vapply(ts, function(t) 1 - AI(t)[j], numeric(1)))
    if (y > baseYear) f else 1 / f
  }
  calYear <- if (!is.null(birthYear)) birthYear + x else rep(year, nx)
  q <- vapply(seq_len(nx), function(j) q0[j] * factor(j, calYear[j]), numeric(1))
  if (any(vapply(seq_len(nx), function(j) any(AI(calYear[j])[j] >= 1),
                 logical(1))))
    stop("improvement rates must be lower than 1")
  if (is.null(interest) && is(object, "actuarialtable"))
    interest <- object@interest
  if (is.null(name))
    name <- if (!is.null(birthYear)) paste0(object@name, ", cohort ", birthYear)
            else paste0(object@name, ", period ", year)
  .lcTableOut(x, q, object@lx[1L], interest, name)
}

#' Cohort life table from projected mortality rates
#'
#' Extracts the cohort of a birth year from a matrix of projected mortality
#' rates by age and calendar year, such as the rates forecast by StMoMo or
#' demography.
#'
#' @param rates Matrix of mortality rates, one row per age and one column per
#'   calendar year; row names are the (consecutive integer) ages and column
#'   names the years.
#' @param birthYear Birth year of the cohort.
#' @param type \code{"qx"} for one-year death probabilities or \code{"mx"} for
#'   central death rates, converted with \eqn{q = 1 - e^{-m}}.
#' @param radix Number of lives at the first age.
#' @param interest Optional interest rate; if given an \code{actuarialtable}
#'   is returned.
#' @param name Name of the result.
#'
#' @details The rate at age \eqn{x} is read in calendar year
#' \code{birthYear + x}. Years outside the matrix use the nearest column (the
#' first or the last projected year), and a warning says how many ages were
#' affected.
#'
#' @return A \code{lifetable} or \code{actuarialtable}.
#' @seealso \code{\link{generationalTable}}
#' @examples
#' ages <- 60:100; years <- 2020:2070
#' m <- outer(ages, years, function(a, y) 0.00005 * exp(0.095 * a) * 0.985^(y - 2020))
#' dimnames(m) <- list(ages, years)
#' coh <- cohortTable(m, birthYear = 1960, type = "mx", interest = 0.02)
#' axn(coh, 65)
#' @export
cohortTable <- function(rates, birthYear, type = c("qx", "mx"), radix = 100000,
                        interest = NULL, name = NULL)
{
  type <- match.arg(type)
  if (!is.matrix(rates) || is.null(rownames(rates)) || is.null(colnames(rates)))
    stop("rates must be a matrix with ages as row names and years as column names")
  ages <- suppressWarnings(as.numeric(rownames(rates)))
  years <- suppressWarnings(as.numeric(colnames(rates)))
  if (anyNA(ages) || anyNA(years))
    stop("row and column names must be numeric ages and years")
  if (length(ages) > 1L && any(diff(ages) != 1))
    stop("ages must be consecutive integers")
  if (length(birthYear) != 1L)
    stop("birthYear must be a single year")
  y <- birthYear + ages
  col <- vapply(y, function(t) which.min(abs(years - t)), integer(1))
  out <- sum(y < min(years) | y > max(years))
  if (out > 0)
    warning(out, " age(s) fall outside the projected years and use the nearest year")
  r <- rates[cbind(seq_along(ages), col)]
  q <- if (type == "mx") 1 - exp(-r) else r
  if (is.null(name)) name <- paste("Cohort", birthYear)
  .lcTableOut(ages, q, radix, interest, name)
}
