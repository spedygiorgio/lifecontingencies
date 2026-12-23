#############################################################################
###
###   Discrete-time multi-state models (issue #93), e.g. healthy - disabled -
###   dead. The model is a non-homogeneous Markov chain stored in a
###   "markovchainList" of the optional markovchain package, one chain per
###   age, named after the age:
###   - mdtToMarkovchainList(): from one mdt per transient state;
###   - tpxij(): t-year transition probabilities;
###   - apvMultistate(), reserveMultistate(): discrete Thiele recursion.
###   The calculations use plain matrices: markovchain provides the class,
###   its validity checks and the simulation (rmarkovchain()).
###

#' Multi-state model from multiple decrement tables
#'
#' Builds the annual transition matrices of a discrete-time multi-state model
#' (e.g. healthy - disabled - dead) from one \code{\linkS4class{mdt}} for each
#' transient state. Each decrement of a table is a transition to another
#' state; states without a table are absorbing.
#'
#' @param tables Named list of \code{mdt} objects, one for each transient
#'   state. The names are the names of the states.
#' @param to Destination of the decrements: a named list with, for each state
#'   in \code{tables}, a character vector whose names are decrements and whose
#'   values are states. A decrement that is not listed leads to the state
#'   bearing its own name; with \code{to = NULL} this holds for all of them.
#' @param ages Consecutive integer ages, one transition matrix each. By
#'   default the ages supplied by the user when the tables were created that
#'   are common to all the tables and have survivors in each of them.
#' @param name Name of the resulting object.
#'
#' @details The function needs the optional \pkg{markovchain} package and
#'   stops with an informative error if it is not installed.
#'
#'   The probability of moving from state \eqn{i} to state \eqn{j} between
#'   ages \eqn{x} and \eqn{x + 1} is \eqn{d^{(j)}_x / l_x}, read from the table
#'   of state \eqn{i}: at most one transition a year is recorded, so the
#'   tables must give the state occupied at the end of the year. Transition
#'   probabilities depend on the age only, not on the time spent in the state.
#'
#'   Unlike \code{as(object, "markovchainList")}, which converts a single
#'   \code{mdt} and makes every decrement absorbing, a state reached through a
#'   decrement can be left again if it has its own table.
#'
#' @return A \code{markovchainList} with one \code{markovchain} for each age,
#'   named after the age. It can be passed to \code{\link{tpxij}},
#'   \code{\link{apvMultistate}} and \code{\link{reserveMultistate}}, or to
#'   \code{markovchain::rmarkovchain()} to simulate the model.
#'
#' @seealso \code{\link{tpxij}}, \code{\link{apvMultistate}},
#'   \code{\linkS4class{mdt}}
#'
#' @examples
#' healthy <- new("mdt", name = "healthy", table = data.frame(x = 60:62,
#'   lx = c(1000, 900, 790), dead = c(20, 25, 30), disability = c(80, 85, 90)))
#' disabled <- new("mdt", name = "disabled", table = data.frame(x = 60:62,
#'   lx = c(1000, 800, 620), dead = c(100, 90, 80), recovery = c(100, 90, 70)))
#' if (requireNamespace("markovchain", quietly = TRUE)) {
#'   hdd <- mdtToMarkovchainList(
#'     tables = list(healthy = healthy, disabled = disabled),
#'     to = list(healthy = c(disability = "disabled"),
#'               disabled = c(recovery = "healthy")))
#'   hdd[[1]]
#' }
#' @export
mdtToMarkovchainList <- function(tables, to = NULL, ages = NULL,
                                 name = "multi-state model")
{
  fn <- "mdtToMarkovchainList"
  .require_markovchain(fn)
  from <- names(tables)
  if (!is.list(tables) || !length(tables) || is.null(from) ||
      anyNA(from) || any(from == "") || anyDuplicated(from) ||
      !all(vapply(tables, methods::is, logical(1), class2 = "mdt")))
    .lcFail(fn, "'tables' must be a list of mdt objects with distinct names, one for each transient state")
  dest <- .msDestinations(tables, to, fn)
  states <- unique(c(from, unlist(dest, use.names = FALSE)))

  if (is.null(ages)) {
    ages <- Reduce(intersect, lapply(tables, function(tb)
      intersect(.mdtSuppliedAges(tb), tb@table$x[tb@table$lx > 0])))
    if (!length(ages)) .lcFail(fn, "the tables have no age in common")
    ages <- sort(ages)
  }
  .checkNum(ages, "ages", fn, finite = TRUE)
  if (any(ages %% 1 != 0) || any(diff(ages) != 1))
    .lcFail(fn, "'ages' must be consecutive integers")

  P <- lapply(ages, function(a) {
    m <- diag(length(states))
    dimnames(m) <- list(states, states)
    m
  })
  for (s in from) {
    tb <- tables[[s]]@table
    r <- match(ages, tb$x)
    bad <- is.na(r) | !(tb$lx[r] > 0)
    if (any(bad))
      .lcFail(fn, sprintf("the table of state '%s' has no survivors at age %s",
                          s, paste(ages[bad], collapse = ", ")))
    for (h in seq_along(ages)) {
      P[[h]][s, s] <- 0
      for (d in names(dest[[s]])) {
        j <- dest[[s]][[d]]
        P[[h]][s, j] <- P[[h]][s, j] + tb[[d]][r[h]] / tb$lx[r[h]]
      }
      # rounding may push the total slightly above one
      P[[h]][s, s] <- max(0, 1 - sum(P[[h]][s, ]))
    }
  }
  methods::new("markovchainList", name = name,
    markovchains = lapply(seq_along(ages), function(h)
      methods::new("markovchain", transitionMatrix = P[[h]],
                   name = as.character(ages[h]))))
}

# destination state of every decrement of every table
.msDestinations <- function(tables, to, fn)
{
  if (!is.null(to) && (!is.list(to) || is.null(names(to)) ||
                       anyDuplicated(names(to)) ||
                       !all(names(to) %in% names(tables))))
    .lcFail(fn, "'to' must be a list named with the states in 'tables'")
  out <- lapply(names(tables), function(s) {
    decs <- getDecrements(tables[[s]])
    dest <- stats::setNames(decs, decs)
    map <- to[[s]]
    if (!is.null(map)) {
      if (!is.character(map) || anyNA(map) || is.null(names(map)) ||
          anyDuplicated(names(map)) || !all(names(map) %in% decs))
        .lcFail(fn, sprintf("to[['%s']] must be a character vector named with the decrements of its table: %s",
                            s, paste(decs, collapse = ", ")))
      dest[names(map)] <- map
    }
    if (any(dest == s))
      .lcFail(fn, sprintf("a decrement of state '%s' cannot lead to the same state", s))
    dest
  })
  stats::setNames(out, names(tables))
}

# transition matrices (by row) for ages x, ..., x + n - 1, looked up by the
# name of the chains; n = NULL takes all the ages from x on
.msMatrices <- function(object, x, n, fn)
{
  .require_markovchain(fn)
  if (!methods::is(object, "markovchainList") || !length(object@markovchains))
    .lcFail(fn, "'object' must be a non-empty markovchainList")
  .checkNum(x, "x", fn, finite = TRUE, scalar = TRUE)
  if (x %% 1 != 0) .lcFail(fn, "'x' must be an integer age")
  chains <- object@markovchains
  states <- chains[[1]]@states
  if (!all(vapply(chains, function(m) identical(m@states, states), logical(1))))
    .lcFail(fn, "all the chains must have the same states in the same order")
  nm <- vapply(chains, function(m) m@name, character(1))
  if (is.null(n)) {
    n <- 0
    while (as.character(x + n) %in% nm) n <- n + 1
    if (n == 0) .lcFail(fn, sprintf("no chain is named after age %g", x))
  }
  .checkNum(n, "n", fn, finite = TRUE, scalar = TRUE)
  if (n %% 1 != 0) .lcFail(fn, "durations must be whole numbers of years")
  need <- as.character(x + seq_len(n) - 1)
  if (!all(need %in% nm))
    .lcFail(fn, paste("no chain is named after age",
                      paste(setdiff(need, nm), collapse = ", ")))
  if (anyDuplicated(nm[nm %in% need]))
    .lcFail(fn, "several chains are named after the same age")
  P <- lapply(match(need, nm), function(j) {
    m <- chains[[j]]@transitionMatrix
    if (!chains[[j]]@byrow) m <- t(m)
    dimnames(m) <- list(states, states)
    m
  })
  list(P = P, n = n, states = states)
}

.msState <- function(s, states, name, fn)
{
  if (!is.character(s) || length(s) != 1L || !s %in% states)
    .lcFail(fn, sprintf("'%s' must be one of the states: %s", name,
                        paste(states, collapse = ", ")))
  invisible(TRUE)
}

#' Transition probabilities of a multi-state model
#'
#' Probability that a life aged \code{x} in state \code{from} is in state
#' \code{to} after \code{t} years, \eqn{{}_tp_x^{ij}}, obtained as the product
#' of the annual transition matrices.
#'
#' @param object A \code{markovchainList} with one chain for each age, named
#'   after the age, as returned by \code{\link{mdtToMarkovchainList}}.
#' @param x Integer age.
#' @param t Whole number of years; several values are allowed when both
#'   \code{from} and \code{to} are given.
#' @param from,to Names of the initial and final state. If omitted, all the
#'   states are returned.
#'
#' @details \code{tpxij(object, x, t, "healthy", "healthy")} is the
#'   probability of being healthy after \code{t} years, including the lives
#'   that left the state and came back, not that of staying healthy all along.
#'
#' @return A vector along \code{t} if both \code{from} and \code{to} are given;
#'   otherwise a vector named with the omitted state, or the whole matrix
#'   (initial states by row) if both are omitted.
#'
#' @references Finan, M.B. \emph{A Reading of the Theory of Life Contingency
#'   Models: A Preparation for Exam MLC/3L}, section 74.
#' @seealso \code{\link{mdtToMarkovchainList}}, \code{\link{apvMultistate}}
#' @examples
#' healthy <- new("mdt", name = "healthy", table = data.frame(x = 60:62,
#'   lx = c(1000, 900, 790), dead = c(20, 25, 30), disability = c(80, 85, 90)))
#' disabled <- new("mdt", name = "disabled", table = data.frame(x = 60:62,
#'   lx = c(1000, 800, 620), dead = c(100, 90, 80), recovery = c(100, 90, 70)))
#' if (requireNamespace("markovchain", quietly = TRUE)) {
#'   hdd <- mdtToMarkovchainList(
#'     tables = list(healthy = healthy, disabled = disabled),
#'     to = list(healthy = c(disability = "disabled"),
#'               disabled = c(recovery = "healthy")))
#'   tpxij(hdd, x = 60, t = 2)
#'   tpxij(hdd, x = 60, t = 0:3, from = "healthy", to = "disabled")
#' }
#' @export
tpxij <- function(object, x, t = 1, from = NULL, to = NULL)
{
  fn <- "tpxij"
  .checkNum(t, "t", fn, finite = TRUE)
  if (any(t %% 1 != 0)) .lcFail(fn, "'t' must be a whole number of years")
  full <- is.null(from) || is.null(to)
  if (full && length(t) != 1L)
    .lcFail(fn, "several values of 't' need both 'from' and 'to'")
  ms <- .msMatrices(object, x, max(t), fn)
  if (!is.null(from)) .msState(from, ms$states, "from", fn)
  if (!is.null(to)) .msState(to, ms$states, "to", fn)

  Q <- diag(length(ms$states))
  dimnames(Q) <- list(ms$states, ms$states)
  if (full) {
    for (P in ms$P) Q <- Q %*% P
    if (!is.null(from)) return(Q[from, ])
    if (!is.null(to)) return(Q[, to])
    return(Q)
  }
  p <- numeric(ms$n + 1)
  p[1] <- Q[from, to]
  for (h in seq_len(ms$n)) {
    Q <- Q %*% ms$P[[h]]
    p[h + 1] <- Q[from, to]
  }
  p[t + 1]
}

# n x states matrix of the amounts paid at the start of each year
.msStateFlows <- function(b, n, states, fn, name = "stateBenefits")
{
  out <- matrix(0, n, length(states), dimnames = list(NULL, states))
  if (is.null(b)) return(out)
  nm <- if (is.matrix(b)) colnames(b) else names(b)
  if (!is.numeric(b) || any(!is.finite(b)) || is.null(nm) ||
      anyDuplicated(nm) || !all(nm %in% states) ||
      (is.matrix(b) && nrow(b) != n))
    .lcFail(fn, sprintf("'%s' must be a finite numeric vector named with states, or a matrix with one row for each of the %d years and states as column names",
                        name, as.integer(n)))
  out[, nm] <- if (is.matrix(b)) b else rep(b, each = n)
  out
}

# list of n matrices (states x states) of the amounts paid on transition
.msTransitionFlows <- function(B, n, states, fn)
{
  zero <- matrix(0, length(states), length(states),
                 dimnames = list(states, states))
  if (is.null(B)) return(rep(list(zero), n))
  one <- function(m) {
    if (!is.matrix(m) || !is.numeric(m) || any(!is.finite(m)) ||
        is.null(rownames(m)) || is.null(colnames(m)) ||
        anyDuplicated(rownames(m)) || anyDuplicated(colnames(m)) ||
        !all(c(rownames(m), colnames(m)) %in% states))
      .lcFail(fn, "'transitionBenefits' must be a finite numeric matrix with states as row names (from) and column names (to), or a list of them")
    zero[rownames(m), colnames(m)] <- m
    zero
  }
  if (!is.list(B)) return(rep(list(one(B)), n))
  if (length(B) != n)
    .lcFail(fn, sprintf("a list of 'transitionBenefits' needs one matrix for each of the %d years",
                        as.integer(n)))
  lapply(B, one)
}

# Discrete Thiele recursion, for all the states at once:
#   V_t = c_t + v_t * (rowSums(P_t * B_t) + P_t V_{t+1}),   V_n = 0,
# with c_t the flows at the start of the year, B_t those on transition and
# v_t the discount factor from t + 1 to t. Rows of the result: t = 0, ..., n.
.msThiele <- function(P, C, B, i)
{
  n <- length(P)
  V <- matrix(0, n + 1, ncol(C), dimnames = list(0:n, colnames(C)))
  D <- .lcDisc(i, 0:n)
  for (h in rev(seq_len(n)))
    V[h, ] <- C[h, ] + D[h + 1] / D[h] *
      (rowSums(P[[h]] * B[[h]]) + drop(P[[h]] %*% V[h + 1, ]))
  V
}

.msCheckRate <- function(i, fn)
{
  .checkRate(i, fn)
  if (!is.function(i) && length(i) != 1L)
    .lcFail(fn, "the interest rate 'i' must be a single number or a rate curve")
  invisible(TRUE)
}

#' Actuarial present values and reserves of a multi-state model
#'
#' \code{apvMultistate()} gives the actuarial present value of amounts paid
#' while a life is in a state and on the transitions between states;
#' \code{reserveMultistate()} gives the net premium reserve in each state.
#' Both use the discrete-time version of Thiele's recursion.
#'
#' @inheritParams tpxij
#' @param x Integer age at inception.
#' @param n Term in years. By default, all the ages available in
#'   \code{object} from \code{x} on.
#' @param i Annual effective interest rate, or a rate curve as in
#'   \code{\link{premium}}.
#' @param stateBenefits Amounts paid at the start of each year to a life in a
#'   given state: a vector named with the states (level amounts) or a matrix
#'   with \code{n} rows, one for each year, and states as column names. States
#'   that are not named receive nothing.
#' @param transitionBenefits Amounts paid at the end of the year in which a
#'   transition takes place: a matrix with states as row names (from) and
#'   column names (to), or a list of \code{n} such matrices, one for each
#'   year. Missing states receive nothing. An amount on the diagonal is paid
#'   at the end of each year to a life still in the state.
#' @param from State at inception; by default the first state of
#'   \code{object}.
#' @param t Times since inception, whole numbers from 0 to \code{n}, at which
#'   the reserves are required.
#' @param premium Annual premium. If \code{NULL}, the premium given by the
#'   equivalence principle for a life in state \code{from} at inception.
#' @param premiumStates States in which the premium is due; by default
#'   \code{from}. In the other states premiums are waived.
#' @param premiumTerm Number of years in which premiums are due (default
#'   \code{n}).
#'
#' @details The recursion for the value in state \eqn{i} at time \eqn{t} is
#'   \deqn{{}_tV^{(i)} = c^{(i)}_t + v \sum_j p^{ij}_{x+t}
#'   \left(b^{(ij)}_t + {}_{t+1}V^{(j)}\right),}
#'   with \eqn{c} the amounts paid in the state, less premiums, and \eqn{b}
#'   those paid on transition. As in \code{\link{reserve}}, the reserve at
#'   \eqn{t} is computed before the payments due at \eqn{t}, premium included,
#'   and may be negative. The reserve at \code{n} is 0.
#'
#'   Reserves are conditional on the state occupied, whether or not it can be
#'   reached at time \eqn{t}; expenses are not modelled.
#'
#'   The equivalence premium is the ratio of two calls to
#'   \code{apvMultistate()}: the value of the benefits and that of 1 paid in
#'   \code{premiumStates} (see the examples).
#'
#' @return \code{apvMultistate()}: a number. \code{reserveMultistate()}: a
#'   matrix with one row for each \code{t} and one column for each state.
#'
#' @references Finan, M.B. \emph{A Reading of the Theory of Life Contingency
#'   Models: A Preparation for Exam MLC/3L}, section 75.
#'
#'   Dickson, D.C.M., Hardy, M.R., Waters, H.R. \emph{Actuarial Mathematics
#'   for Life Contingent Risks}, chapter 8.
#' @seealso \code{\link{mdtToMarkovchainList}}, \code{\link{tpxij}},
#'   \code{\link{premium}}, \code{\link{reserve}}
#' @examples
#' healthy <- new("mdt", name = "healthy", table = data.frame(x = 60:62,
#'   lx = c(1000, 900, 790), dead = c(20, 25, 30), disability = c(80, 85, 90)))
#' disabled <- new("mdt", name = "disabled", table = data.frame(x = 60:62,
#'   lx = c(1000, 800, 620), dead = c(100, 90, 80), recovery = c(100, 90, 70)))
#' if (requireNamespace("markovchain", quietly = TRUE)) {
#'   hdd <- mdtToMarkovchainList(
#'     tables = list(healthy = healthy, disabled = disabled),
#'     to = list(healthy = c(disability = "disabled"),
#'               disabled = c(recovery = "healthy")))
#'   # 100 a year while disabled, 1000 on death from any state
#'   death <- matrix(1000, 2, 1,
#'                   dimnames = list(c("healthy", "disabled"), "dead"))
#'   benefits <- apvMultistate(hdd, x = 60, n = 3, i = 0.03,
#'                             stateBenefits = c(disabled = 100),
#'                             transitionBenefits = death)
#'   annuity <- apvMultistate(hdd, x = 60, n = 3, i = 0.03,
#'                            stateBenefits = c(healthy = 1))
#'   benefits / annuity   # premium, paid while healthy
#'   reserveMultistate(hdd, x = 60, n = 3, i = 0.03,
#'                     stateBenefits = c(disabled = 100),
#'                     transitionBenefits = death)
#' }
#' @export
apvMultistate <- function(object, x, n = NULL, i, stateBenefits = NULL,
                          transitionBenefits = NULL, from = NULL)
{
  fn <- "apvMultistate"
  .msCheckRate(i, fn)
  ms <- .msMatrices(object, x, n, fn)
  if (is.null(from)) from <- ms$states[1]
  .msState(from, ms$states, "from", fn)
  C <- .msStateFlows(stateBenefits, ms$n, ms$states, fn)
  B <- .msTransitionFlows(transitionBenefits, ms$n, ms$states, fn)
  .msThiele(ms$P, C, B, i)[[1, from]]
}

#' @rdname apvMultistate
#' @export
reserveMultistate <- function(object, x, n = NULL, t = NULL, i,
                              stateBenefits = NULL, transitionBenefits = NULL,
                              premium = NULL, premiumStates = from,
                              premiumTerm = n, from = NULL)
{
  fn <- "reserveMultistate"
  .msCheckRate(i, fn)
  ms <- .msMatrices(object, x, n, fn)
  n <- ms$n
  states <- ms$states
  if (is.null(from)) from <- states[1]
  .msState(from, states, "from", fn)
  if (is.null(t)) t <- 0:n
  .checkNum(t, "t", fn, finite = TRUE)
  if (any(t %% 1 != 0) || any(t > n))
    .lcFail(fn, "'t' must be whole numbers not greater than 'n'")
  .checkNum(premiumTerm, "premiumTerm", fn, finite = TRUE, scalar = TRUE)
  if (premiumTerm %% 1 != 0 || premiumTerm > n)
    .lcFail(fn, "'premiumTerm' must be a whole number not greater than 'n'")
  if (!is.character(premiumStates) || !length(premiumStates) ||
      !all(premiumStates %in% states))
    .lcFail(fn, paste("'premiumStates' must be among the states:",
                      paste(states, collapse = ", ")))

  C <- .msStateFlows(stateBenefits, n, states, fn)
  B <- .msTransitionFlows(transitionBenefits, n, states, fn)
  one <- .msStateFlows(NULL, n, states, fn)
  one[seq_len(premiumTerm), premiumStates] <- 1
  benefits <- .msThiele(ms$P, C, B, i)
  annuity <- .msThiele(ms$P, one, .msTransitionFlows(NULL, n, states, fn), i)
  if (is.null(premium)) {
    if (annuity[1, from] <= 0)
      .lcFail(fn, "no premium can be paid from state 'from': supply 'premium'")
    premium <- benefits[1, from] / annuity[1, from]
  } else {
    .checkNum(premium, "premium", fn, nonNegative = FALSE, finite = TRUE,
              scalar = TRUE)
  }
  (benefits - premium * annuity)[t + 1, , drop = FALSE]
}
