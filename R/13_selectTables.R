#############################################################################
###
###   Select and ultimate life tables, and the SOA XTbML import.
###
###   A selecttable stores select mortality rates q_[x]+j (one row per age at
###   selection, one column per select duration) and an ultimate table.
###   selectLife() turns it into an ordinary (actuarial) life table for a life
###   selected at age [x], so every function of the package applies to it.
###

#' Select and ultimate life table
#'
#' S4 class for a select-and-ultimate life table.
#'
#' @slot x Consecutive integer ages at selection.
#' @slot selectQ Matrix of select mortality rates: row \code{j} and column
#'   \code{d} hold \eqn{q_{[x_j]+d-1}}.
#' @slot ultimate The ultimate table, a \code{lifetable} or
#'   \code{actuarialtable}.
#' @slot name Name of the table.
#' @seealso \code{\link{selectTable}}, \code{\link{selectLife}}
#' @export
setClass("selecttable",
         slots = c(x = "numeric", selectQ = "matrix", ultimate = "lifetable",
                   name = "character"))

setValidity("selecttable", function(object) {
  check <- character(0)
  x <- object@x; q <- object@selectQ
  if (length(x) != nrow(q))
    check <- c(check, "one row of selectQ is needed per age at selection")
  if (length(x) > 1 && any(diff(x) != 1))
    check <- c(check, "ages at selection must be consecutive integers")
  if (any(x != round(x)) || any(x < 0))
    check <- c(check, "ages at selection must be non-negative integers")
  if (ncol(q) < 1L)
    check <- c(check, "selectQ needs at least one select duration")
  if (any(is.na(q)) || any(q < 0 | q > 1))
    check <- c(check, "select rates must lie in [0, 1]")
  if (length(x) && max(x) + ncol(q) > max(object@ultimate@x))
    check <- c(check, "the ultimate table must cover the ages after the select period")
  if (length(x) && min(x) + ncol(q) < min(object@ultimate@x))
    check <- c(check, "the ultimate table starts after the end of the select period")
  if (length(check)) check else TRUE
})

#' @rdname selecttable-class
#' @param object A \code{selecttable} object.
#' @export
setMethod("show", "selecttable", function(object) {
  cat("Select and ultimate table:", object@name, "\n")
  cat("Ages at selection:", min(object@x), "-", max(object@x),
      "; select period:", ncol(object@selectQ), "years\n")
  cat("Ultimate table:", object@ultimate@name,
      "(ages", min(object@ultimate@x), "-", max(object@ultimate@x), ")\n")
  if (is(object@ultimate, "actuarialtable"))
    cat("Interest rate:", object@ultimate@interest, "\n")
  invisible(object)
})

#' Create a select and ultimate table
#'
#' @param x Consecutive integer ages at selection.
#' @param selectQ Matrix of select mortality rates, one row per age in
#'   \code{x} and one column per select duration: element \code{[j, d]} is
#'   \eqn{q_{[x_j]+d-1}}. A vector is taken as a one-year select period.
#' @param ultimate A \code{lifetable} or \code{actuarialtable} with the
#'   ultimate mortality.
#' @param name Name of the table.
#'
#' @return A \code{\linkS4class{selecttable}} object.
#' @seealso \code{\link{selectLife}}, \code{\link{readXTbML}}
#' @references Dickson, D.C.M., Hardy, M.R., Waters, H.R. (2013),
#'   \emph{Actuarial Mathematics for Life Contingent Risks}, 2nd ed., Cambridge
#'   University Press, sections 3.7--3.9.
#' @examples
#' # The Standard Select Survival Model: SULT ultimate mortality, two-year
#' # select period with mu_[x]+s = 0.9^(2 - s) mu_(x+s)
#' data(sultAct)
#' mu <- function(a) 0.00022 + 2.7e-6 * 1.124^a
#' qsel <- t(sapply(20:80, function(a) sapply(0:1, function(j)
#'   1 - exp(-integrate(function(s) 0.9^(2 - s) * mu(a + s), j, j + 1)$value))))
#' sssm <- selectTable(20:80, qsel, sultAct, name = "Standard Select Survival Model")
#' sssm
#' # annuity for a life selected at 65 and for a life now 65 selected at 64
#' axn(selectLife(sssm, 65), 65)
#' axn(selectLife(sssm, 64), 65)
#' axn(sultAct, 65)
#' @export
selectTable <- function(x, selectQ, ultimate, name = "Select table")
{
  if (!inherits(ultimate, "lifetable"))
    stop("ultimate must be a lifetable or actuarialtable object")
  if (is.null(dim(selectQ)))
    selectQ <- matrix(selectQ, ncol = 1L)
  selectQ <- unname(as.matrix(selectQ))
  storage.mode(selectQ) <- "double"
  new("selecttable", x = as.numeric(x), selectQ = selectQ, ultimate = ultimate,
      name = name)
}

#' Life table of a life selected at a given age
#'
#' Turns a select and ultimate table into an ordinary table for a life
#' selected at age \eqn{[x]}: select rates for the select period, ultimate rates
#' afterwards. All actuarial functions of the package then give select values,
#' for example \code{axn(selectLife(st, 50), 50)} is \eqn{\ddot a_{[50]}} and
#' \code{axn(selectLife(st, 50), 51)} is \eqn{\ddot a_{[50]+1}}.
#'
#' @param object A \code{\linkS4class{selecttable}}.
#' @param x Age at selection (a single value in \code{object@x}).
#' @param interest Interest rate. By default that of the ultimate table if it
#'   is an \code{actuarialtable}; if neither is available a \code{lifetable}
#'   is returned.
#'
#' @details Following the usual presentation of select tables, the select
#' survivors are obtained backwards from the ultimate ones,
#' \eqn{l_{[x]+d} = l_{x+d}} and \eqn{l_{[x]+j} = l_{[x]+j+1}/p_{[x]+j}}, so the
#' ultimate ages keep the survivors of the ultimate table.
#'
#' @return A \code{lifetable} or \code{actuarialtable} with ages from \code{x}
#'   to the last age of the ultimate table.
#' @seealso \code{\link{selectTable}}
#' @examples
#' # see selectTable()
#' @export
selectLife <- function(object, x, interest = NULL)
{
  if (!is(object, "selecttable"))
    stop("object must be a selecttable")
  if (length(x) != 1L || !(x %in% object@x))
    stop("x must be a single age at selection of the table")
  ult <- object@ultimate
  d <- ncol(object@selectQ)
  qsel <- object@selectQ[match(x, object@x), ]
  ultAges <- ult@x[ult@x >= x + d]
  lUlt <- ult@lx[ult@x >= x + d]
  lsel <- numeric(d)
  nxt <- lUlt[1L]
  for (j in d:1) {
    p <- 1 - qsel[j]
    if (p <= 0) stop("a select survival probability is zero")
    lsel[j] <- nxt / p
    nxt <- lsel[j]
  }
  ages <- c(x + 0:(d - 1), ultAges)
  lx <- c(lsel, lUlt)
  if (is.null(interest) && is(ult, "actuarialtable"))
    interest <- ult@interest
  nm <- paste0(object@name, " [", x, "]")
  if (is.null(interest))
    new("lifetable", x = ages, lx = lx, name = nm)
  else
    new("actuarialtable", x = ages, lx = lx, interest = interest, name = nm)
}

# ---- XTbML ---------------------------------------------------------------

.xtbmlTag <- function(txt, tag)
{
  m <- regmatches(txt, regexpr(paste0("<", tag, "[^>]*>(.*?)</", tag, ">"),
                               txt, perl = TRUE))
  if (!length(m)) return(NA_character_)
  trimws(sub(paste0("^<", tag, "[^>]*>(.*?)</", tag, ">$"), "\\1", m, perl = TRUE))
}

.xtbmlY <- function(txt)
{
  ys <- regmatches(txt, gregexpr('<Y t="([^"]+)">([^<]*)</Y>', txt, perl = TRUE))[[1]]
  if (!length(ys)) return(NULL)
  t <- as.numeric(sub('<Y t="([^"]+)">.*', "\\1", ys))
  v <- suppressWarnings(as.numeric(sub('.*">([^<]*)</Y>', "\\1", ys)))
  data.frame(t = t, value = v)
}

#' Read a mortality table in XTbML format
#'
#' Reads a table in the SOA XML table format (XTbML), as distributed by the
#' SOA Mortality and Other Rate Tables site (\url{https://mort.soa.org}).
#'
#' @param file Path (or connection) to an XTbML file.
#' @param interest Optional interest rate; if given, the life tables returned
#'   are \code{actuarialtable} objects.
#' @param radix Number of lives at the first age of the ultimate table.
#' @param raw If \code{TRUE} the parsed tables are returned as a list of data
#'   frames without building table objects.
#'
#' @details An XTbML file holds one or more \code{<Table>} elements. A table
#' indexed by age alone is read as mortality rates \eqn{q_x}; a table indexed
#' by age at selection and duration is read as select rates. With one
#' age-indexed table a \code{lifetable} is returned; with a select table
#' followed by its ultimate table, a \code{\linkS4class{selecttable}}; otherwise
#' (or with \code{raw = TRUE}) a list with the name and the tables in long
#' format. Values are divided by \eqn{10^s} where \eqn{s} is the table's
#' \code{ScalingFactor}. The parser handles the age and duration layouts used by
#' mortality tables; other content types should be read with \code{raw = TRUE}.
#'
#' @return A \code{lifetable}/\code{actuarialtable}, a
#'   \code{\linkS4class{selecttable}} or a list.
#' @seealso \code{\link{selectTable}}
#' @examples
#' f <- system.file("extdata", "sssm-example.xml", package = "lifecontingencies")
#' st <- readXTbML(f, interest = 0.05)
#' st
#' axn(selectLife(st, 60), 60)
#' str(readXTbML(f, raw = TRUE), max.level = 1)
#' @export
readXTbML <- function(file, interest = NULL, radix = 100000, raw = FALSE)
{
  txt <- paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = " ")
  if (!grepl("<XTbML", txt, fixed = TRUE))
    stop("not an XTbML file")
  name <- .xtbmlTag(txt, "TableName")
  blocks <- regmatches(txt, gregexpr("<Table>.*?</Table>", txt, perl = TRUE))[[1]]
  if (!length(blocks)) stop("no <Table> element found")
  tables <- lapply(blocks, function(b) {
    sf <- suppressWarnings(as.numeric(.xtbmlTag(b, "ScalingFactor")))
    scale <- if (is.na(sf)) 1 else 10^(-sf)
    vals <- .xtbmlTag(b, "Values")
    inner <- regmatches(vals, gregexpr('<Axis t="([^"]+)">(.*?)</Axis>', vals,
                                       perl = TRUE))[[1]]
    if (length(inner)) {      # select: issue age x duration
      out <- do.call(rbind, lapply(inner, function(a) {
        age <- as.numeric(sub('^<Axis t="([^"]+)">.*', "\\1", a))
        y <- .xtbmlY(a)
        data.frame(age = age, duration = y$t, value = y$value * scale)
      }))
      attr(out, "kind") <- "select"
    } else {
      y <- .xtbmlY(vals)
      if (is.null(y)) stop("a table has no values")
      out <- data.frame(age = y$t, value = y$value * scale)
      attr(out, "kind") <- "ultimate"
    }
    out
  })
  kinds <- vapply(tables, attr, character(1), "kind")
  if (raw || !(identical(kinds, "ultimate") ||
               identical(kinds, c("select", "ultimate"))))
    return(list(name = name, tables = tables))

  ultDf <- tables[[length(tables)]]
  ultDf <- ultDf[!is.na(ultDf$value), ]
  ultDf <- ultDf[order(ultDf$age), ]
  if (any(diff(ultDf$age) != 1))
    stop("ultimate ages are not consecutive")
  q <- pmin(pmax(ultDf$value, 0), 1)
  lx <- radix * c(1, cumprod(1 - q))[seq_along(q)]
  keep <- lx > 0
  ult <- if (is.null(interest))
    new("lifetable", x = ultDf$age[keep], lx = lx[keep], name = name)
  else
    new("actuarialtable", x = ultDf$age[keep], lx = lx[keep],
        interest = interest, name = name)
  if (length(tables) == 1L)
    return(ult)

  sel <- tables[[1L]]
  sel <- sel[!is.na(sel$value), ]
  ages <- sort(unique(sel$age))
  durs <- sort(unique(sel$duration))
  qsel <- matrix(NA_real_, length(ages), length(durs))
  qsel[cbind(match(sel$age, ages), match(sel$duration, durs))] <- sel$value
  if (anyNA(qsel)) stop("the select table is incomplete")
  selectTable(ages, qsel, ult, name = name)
}
