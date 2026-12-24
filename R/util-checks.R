###
###   Uniform argument checks for the exported functions (issue #95).
###   Every message names the function and the argument. Only inputs that
###   used to return NaN, numeric(0) or a cryptic error are rejected: valid
###   inputs give the same results as before.
###

.lcFail <- function(fn, msg) stop(fn, "(): ", msg, call. = FALSE)

# object must be a lifetable/actuarialtable (optionally also an mdt)
.checkTable <- function(object, fn, mdt = FALSE, name = "object")
{
  ok <- inherits(object, c("lifetable", "actuarialtable")) ||
    (mdt && methods::is(object, "mdt"))
  if (!ok)
    .lcFail(fn, paste0("'", name, "' must be a lifetable or actuarialtable",
                       if (mdt) " or an mdt" else "", " object"))
  invisible(TRUE)
}

# numeric, non-empty, no missing values; optional bounds and finiteness
.checkNum <- function(value, name, fn, nonNegative = TRUE, finite = FALSE,
                      scalar = FALSE, min = NULL, positive = FALSE)
{
  if ((is.numeric(value) || is.logical(value)) && anyNA(value))
    .lcFail(fn, sprintf("'%s' contains missing values", name))
  if (!is.numeric(value) || !length(value))
    .lcFail(fn, sprintf("'%s' must be a non-empty numeric vector", name))
  if (scalar && length(value) != 1L)
    .lcFail(fn, sprintf("'%s' must be a single number", name))
  if (finite && any(!is.finite(value)))
    .lcFail(fn, sprintf("'%s' must be finite", name))
  if (nonNegative && any(value < 0))
    .lcFail(fn, sprintf("Negative values are not allowed in '%s'", name))
  if (positive && any(value <= 0))
    .lcFail(fn, sprintf("'%s' must be greater than 0", name))
  if (!is.null(min) && any(value < min))
    .lcFail(fn, sprintf("'%s' must not be lower than %g", name, min))
  invisible(TRUE)
}

# interest rate: finite numbers greater than -1, or a rate curve where the
# function supports it (curve = TRUE); a single number if scalar = TRUE.
# bounded = FALSE accepts any finite rate: the financial functions are used as
# objective functions of nlm() or optim() to find a yield, and the search can
# step below -1, where an error would stop it.
.checkRate <- function(i, fn, curve = TRUE, scalar = FALSE, name = "i",
                       bounded = TRUE)
{
  if (is.function(i))
  {
    if (!curve)
      .lcFail(fn, paste0("a rate curve is not supported, '", name, "' must be numeric"))
    return(invisible(TRUE))
  }
  if (!is.numeric(i) || !length(i) || anyNA(i) || any(!is.finite(i)))
    .lcFail(fn, paste0("the interest rate '", name, "' must be finite numbers",
                       if (curve) " or a rate curve"))
  if (bounded && any(i <= -1))
    .lcFail(fn, paste0("the interest rate '", name, "' must be greater than -1"))
  if (scalar && length(i) != 1L)
    .lcFail(fn, paste0("the interest rate '", name, "' must be a single number"))
  invisible(TRUE)
}

# object must be an mdt
.checkMdt <- function(object, fn)
{
  if (!methods::is(object, "mdt"))
    .lcFail(fn, "Need an mdt object in 'object'")
  invisible(TRUE)
}

# list of tables of a multiple life function; when the rate is taken from the
# tables (needInterest = TRUE) each of them must have one
.checkTablesList <- function(tablesList, fn, needInterest = FALSE)
{
  if (!is.list(tablesList) || !length(tablesList) ||
      !all(vapply(tablesList, inherits, logical(1),
                  what = c("lifetable", "actuarialtable"))))
    .lcFail(fn, paste("'tablesList' must be a non-empty list of lifetable or",
                      "actuarialtable objects"))
  if (needInterest &&
      !all(vapply(tablesList, methods::is, logical(1), "actuarialtable")))
    .lcFail(fn, paste("the interest rate 'i' is needed when a table is not",
                      "an actuarialtable"))
  invisible(TRUE)
}

# one age for each life
.checkAges <- function(x, tablesList, fn)
{
  .checkNum(x, "x", fn, finite = TRUE)
  if (length(x) != length(tablesList))
    .lcFail(fn, paste("the length of 'x' does not match with the number of",
                      "lives (tables)"))
  invisible(TRUE)
}

.checkFlag <- function(value, name, fn)
{
  if (!is.logical(value) || length(value) != 1L || is.na(value))
    .lcFail(fn, sprintf("'%s' must be TRUE or FALSE", name))
  invisible(TRUE)
}

# argument of an elementwise conversion (rates and probabilities): numeric,
# within the bounds. Missing values are allowed and propagate to the result,
# as in the arithmetic of R.
.checkElements <- function(value, name, fn, above = -Inf, below = Inf,
                           from = -Inf, to = Inf)
{
  allNA <- is.logical(value) && all(is.na(value))
  if (!is.numeric(value) && !allNA)
    .lcFail(fn, sprintf("'%s' must be numeric", name))
  v <- value[!is.na(value)]
  if (any(is.infinite(v)))
    .lcFail(fn, sprintf("'%s' must be finite", name))
  if (any(v <= above))
    .lcFail(fn, sprintf("'%s' must be greater than %g", name, above))
  if (any(v >= below))
    .lcFail(fn, sprintf("'%s' must be lower than %g", name, below))
  if (any(v < from | v > to))
    .lcFail(fn, if (is.finite(to))
      sprintf("'%s' must be between %g and %g", name, from, to) else
      sprintf("'%s' must not be lower than %g", name, from))
  invisible(TRUE)
}

# nominal2Real(), real2Nominal(): the rate of a period (i/k if perPeriod, i
# otherwise) must be above -1 for interest, below 1 for discount
.checkConversion <- function(i, k, type, fn, perPeriod)
{
  if (!is.character(type) || length(type) != 1L ||
      !(type %in% c("interest", "nominal", "discount")))
    .lcFail(fn, "'type' must be \"interest\" or \"nominal\" (discount)")
  .checkNum(k, "k", fn, finite = TRUE, positive = TRUE)
  .checkElements(i, "i", fn)
  rate <- if (perPeriod) i / k else i
  name <- if (perPeriod) "i/k" else "i"
  if (type == "interest") .checkElements(rate, name, fn, above = -1) else
    .checkElements(rate, name, fn, below = 1)
  invisible(TRUE)
}

# rate, deferment and frequency of the simulation functions
.checkPvArgs <- function(i, m, k, fn)
{
  .checkRate(i, fn, curve = FALSE, scalar = TRUE)
  .checkNum(m, "m", fn, finite = TRUE, scalar = TRUE)
  .checkNum(k, "k", fn, finite = TRUE, scalar = TRUE, min = 1)
}
