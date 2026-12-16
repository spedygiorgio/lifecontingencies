###
###   Uniform argument checks for the exported functions (issue #95).
###   Every message names the function and the argument. Only inputs that
###   used to return NaN, numeric(0) or a cryptic error are rejected: valid
###   inputs give the same results as before.
###

.lcFail <- function(fn, msg) stop(fn, "(): ", msg, call. = FALSE)

# object must be a lifetable/actuarialtable (optionally also an mdt)
.checkTable <- function(object, fn, mdt = FALSE)
{
  ok <- inherits(object, c("lifetable", "actuarialtable")) ||
    (mdt && methods::is(object, "mdt"))
  if (!ok)
    .lcFail(fn, paste0("'object' must be a lifetable or actuarialtable",
                       if (mdt) " or an mdt" else "", " object"))
  invisible(TRUE)
}

# numeric, non-empty, no missing values; optional bounds and finiteness
.checkNum <- function(value, name, fn, nonNegative = TRUE, finite = FALSE,
                      scalar = FALSE, min = NULL)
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
  if (!is.null(min) && any(value < min))
    .lcFail(fn, sprintf("'%s' must not be lower than %g", name, min))
  invisible(TRUE)
}

# interest rate: a rate curve, or finite numbers greater than -1
.checkRate <- function(i, fn)
{
  if (is.function(i)) return(invisible(TRUE))
  if (!is.numeric(i) || !length(i) || anyNA(i) || any(!is.finite(i)))
    .lcFail(fn, "the interest rate 'i' must be finite numbers or a rate curve")
  if (any(i <= -1))
    .lcFail(fn, "the interest rate 'i' must be greater than -1")
  invisible(TRUE)
}
