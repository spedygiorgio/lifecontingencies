library(testthat)
library(lifecontingencies)

context("premium() and reserve(): product-based interface")

data("soa08Act", package = "lifecontingencies", envir = environment())
tb <- soa08Act
S <- 100000
L <- expenseLoading(alpha = 0.04, beta = 0.05, gamma = 0.002)

# independent reference: explicit sums over the life table (k = 1)
brute <- function(x, n, i = tb@interest) {
  v <- 1 / (1 + i)
  tp <- c(1, pxt(tb, x, 1:n))                 # t p_x, t = 0..n
  q <- 1 - pxt(tb, x + 0:(n - 1), 1)          # q_{x+t}
  list(term = sum(v^(1:n) * tp[1:n] * q),
       pure = v^n * tp[n + 1],
       adue = sum(v^(0:(n - 1)) * tp[1:n]))
}

test_that("net premiums match explicit sums over the life table", {
  b <- brute(40, 20)
  expect_equal(premium(tb, "term", x = 40, n = 20, benefit = S),
               S * b$term / b$adue, tolerance = 1e-10)
  expect_equal(premium(tb, "pureEndowment", x = 40, n = 20, benefit = S),
               S * b$pure / b$adue, tolerance = 1e-10)
  expect_equal(premium(tb, "endowment", x = 40, n = 20, benefit = S),
               S * (b$term + b$pure) / b$adue, tolerance = 1e-10)
})

test_that("values agree with the published Illustrative Life Table at 6%", {
  # Bowers et al., Actuarial Mathematics, Appendix 2A: 1000 P_40 = 10.89,
  # 1000 10V_40 = 1000 (1 - a''_50 / a''_40) = 104.60
  expect_equal(1000 * premium(tb, "wholeLife", x = 40), 10.89, tolerance = 1e-3)
  expect_equal(1000 * reserve(tb, "wholeLife", x = 40, t = 10), 104.60,
               tolerance = 1e-3)
})

test_that("gross premium follows the (alpha, beta, gamma) equation", {
  A <- AExn(tb, 40, 20); a <- axn(tb, 40, 20)
  expect_equal(premium(tb, "endowment", x = 40, n = 20, benefit = S, expenses = L),
               S * (A + 0.04 + 0.002 * a) / (0.95 * a), tolerance = 1e-12)
  expect_equal(premium(tb, "endowment", x = 40, n = 20, benefit = S,
                       expenses = expenseLoading()),
               premium(tb, "endowment", x = 40, n = 20, benefit = S))
})

test_that("premium() is vectorised and handles single and fractional premiums", {
  x <- c(30, 40, 50)
  expect_equal(premium(tb, "term", x = x, n = 20, benefit = S),
               vapply(x, function(a) premium(tb, "term", x = a, n = 20, benefit = S),
                      numeric(1)))
  expect_equal(premium(tb, "endowment", x = 40, n = 20, premiumTerm = 0),
               AExn(tb, 40, 20))
  expect_equal(premium(tb, "endowment", x = 40, n = 20, premiumFrequency = 12),
               AExn(tb, 40, 20) / axn(tb, 40, 20, k = 12))
  expect_equal(premium(tb, "annuity", x = 40, m = 25, benefit = 12000,
                       premiumTerm = 0),
               12000 * axn(tb, 40, m = 25))
})

products <- list(
  list(product = "endowment", n = 20),
  list(product = "term", n = 20),
  list(product = "pureEndowment", n = 20),
  list(product = "wholeLife"),
  list(product = "wholeLife", premiumTerm = 10),
  list(product = "annuity", m = 25),
  list(product = "endowment", n = 20, premiumTerm = 0)
)

test_that("prospective, retrospective and recursive reserves agree", {
  for (p in products) for (basis in c("net", "gross", "zillmer")) {
    r <- sapply(c("prospective", "retrospective", "recursive"), function(mt)
      do.call(reserve, c(list(tb, x = 40, t = 0:12, benefit = S, expenses = L,
                              basis = basis, method = mt), p)))
    info <- paste(p$product, basis)
    expect_equal(r[, "retrospective"], r[, "prospective"], tolerance = 1e-9,
                 info = info)
    expect_equal(r[, "recursive"], r[, "prospective"], tolerance = 1e-9,
                 info = info)
  }
})

test_that("reserves at inception and at maturity", {
  expect_equal(reserve(tb, "endowment", x = 40, n = 20, t = 0, benefit = S), 0,
               tolerance = 1e-8)
  expect_equal(reserve(tb, "endowment", x = 40, n = 20, t = 0, benefit = S,
                       expenses = L, basis = "gross"), -0.04 * S)
  expect_equal(reserve(tb, "endowment", x = 40, n = 20, t = 0, benefit = S,
                       expenses = L, basis = "zillmer"), -0.04 * S)
  expect_equal(reserve(tb, "endowment", x = 40, n = 20, t = 20, benefit = S), S)
  expect_equal(reserve(tb, "term", x = 40, n = 20, t = 20, benefit = S), 0)
})

test_that("Zillmer reserve: relations with the net and gross reserves", {
  t <- 0:20
  net <- reserve(tb, "endowment", x = 40, n = 20, t = t, benefit = S)
  zil <- reserve(tb, "endowment", x = 40, n = 20, t = t, benefit = S,
                 expenses = L, basis = "zillmer")
  # net reserve less the unamortised Zillmer amount
  expect_equal(zil, net - 0.04 * S * axn(tb, 40 + t, 20 - t) / axn(tb, 40, 20),
               tolerance = 1e-10)
  # zero Zillmer rate gives the net reserve
  expect_equal(reserve(tb, "endowment", x = 40, n = 20, t = t, benefit = S,
                       expenses = expenseLoading(alpha = 0.04, zillmer = 0),
                       basis = "zillmer"), net)
  # with premiums over the whole term the gross reserve equals the Zillmer one
  expect_equal(reserve(tb, "endowment", x = 40, n = 20, t = t, benefit = S,
                       expenses = L, basis = "gross"), zil, tolerance = 1e-9)
  # once premiums stop, the Zillmer reserve equals the net reserve
  wl <- function(b) reserve(tb, "wholeLife", x = 40, t = 10:15, benefit = S,
                            premiumTerm = 10, expenses = L, basis = b)
  expect_equal(wl("zillmer"), wl("net"))
})

test_that("a premium supplied by the user is used as given", {
  P <- premium(tb, "endowment", x = 40, n = 20, benefit = S)
  expect_equal(reserve(tb, "endowment", x = 40, n = 20, t = 5, benefit = S,
                       premium = P + 100),
               reserve(tb, "endowment", x = 40, n = 20, t = 5, benefit = S) -
                 100 * axn(tb, 45, 15))
})

test_that("input validation", {
  expect_error(premium(tb, "endowment", x = 40), "term n")
  expect_error(premium(tb, "endowment", x = 40, n = 10, premiumTerm = 15),
               "premium term")
  expect_error(premium(tb, "endowment", x = 40, n = 10, i = c(0.03, 0.04)),
               "single number")
  expect_error(premium(tb, "endowment", x = 40, n = 10, expenses = list(alpha = 0.1)),
               "expenseLoading")
  expect_error(reserve(tb, "endowment", x = 40, n = 10, t = 11), "between 0")
  expect_error(reserve(tb, "endowment", x = c(40, 50), n = 10, t = 1),
               "one contract")
  expect_error(reserve(tb, "endowment", x = 40, n = 10, t = 1, k = 12,
                       method = "recursive"), "k = 1")
  expect_error(expenseLoading(beta = 1), "beta")
  expect_error(expenseLoading(alpha = -0.01), "non-negative")
  expect_warning(expenseLoading(alpha = 0.02, zillmer = 0.03), "Zillmer rate")
  expect_output(print(L), "acquisition")
})

# ---- loss variance (Hattendorf) -------------------------------------------

# exact variance by enumerating the curtate future lifetime from time s
brute_var <- function(product, x, n = NULL, m = 0, s = 0, gross = FALSE) {
  i <- tb@interest; v <- 1 / (1 + i); om <- getOmega(tb)
  P <- premium(tb, product, x, n = n, m = m, benefit = S,
               expenses = if (gross) L else NULL)
  if (is.null(n)) n <- om + 1 - x - m
  pT <- if (product == "annuity") m else n
  ks <- 0:(om + 1 - (x + s))
  prob <- c(1, pxt(tb, x + s, ks[-1])) * (1 - pxt(tb, x + s + ks, 1))
  loss <- vapply(ks, function(k) {
    j <- 0:k; tt <- s + j
    sum(v^j[tt < pT]) * -P * (if (gross) 1 - L$beta else 1) +
      (if (gross) sum(v^j[tt < n + m]) * L$gamma * S else 0) +
      (if (product %in% c("endowment", "term", "wholeLife") && s + k < n)
        S * v^(k + 1) else 0) +
      (if (product %in% c("endowment", "pureEndowment") && s + k >= n)
        S * v^(n - s) else 0) +
      (if (product == "annuity") S * sum(v^j[tt >= m & tt < m + n]) else 0)
  }, numeric(1))
  mu <- sum(prob * loss); sum(prob * (loss - mu)^2)
}

test_that("Hattendorf matches the exact variance of the loss", {
  cases <- list(list("endowment", n = 20), list("term", n = 20),
                list("pureEndowment", n = 20), list("wholeLife"),
                list("annuity", m = 25))
  for (cs in cases) for (s in c(0, 7)) for (g in c(FALSE, TRUE)) {
    args <- list(product = cs[[1]], x = 40, n = cs$n, m = if (is.null(cs$m)) 0 else cs$m)
    hv <- do.call(lossVariance, c(list(tb), args, list(t = s, benefit = S,
                  expenses = L, basis = if (g) "gross" else "net")))
    expect_equal(hv, do.call(brute_var, c(args, list(s = s, gross = g))),
                 tolerance = 1e-10, info = paste(cs[[1]], s, g))
  }
})

test_that("loss variance: closed forms and limits", {
  d <- tb@interest / (1 + tb@interest)
  P <- premium(tb, "wholeLife", x = 40, benefit = S)
  expect_equal(lossVariance(tb, "wholeLife", x = 40, benefit = S),
               (S + P / d)^2 * (Axn(tb, 40, power = 2) - Axn(tb, 40)^2))
  P <- premium(tb, "endowment", x = 40, n = 20, benefit = S)
  expect_equal(lossVariance(tb, "endowment", x = 40, n = 20, benefit = S),
               (S + P / d)^2 * (AExn(tb, 40, 20, power = 2) - AExn(tb, 40, 20)^2))
  expect_equal(lossVariance(tb, "endowment", x = 40, n = 20, t = 20), 0)
  expect_error(lossVariance(tb, "term", x = 40, n = 20, t = 2.5), "integer")
})

# ---- full preliminary term -------------------------------------------------

test_that("full preliminary term reserves", {
  fpt <- reserve(tb, "wholeLife", x = 40, t = 0:10, benefit = S, basis = "fpt")
  expect_equal(fpt[1:2], c(0, 0))
  expect_equal(fpt[-1], reserve(tb, "wholeLife", x = 41, t = 0:9, benefit = S))
  # first-year premium buys one-year term cover: equivalence at issue
  alpha <- S * Axn(tb, 40, 1)
  beta <- premium(tb, "wholeLife", x = 41, benefit = S)
  expect_equal(S * Axn(tb, 40) - alpha - beta * Exn(tb, 40, 1) * axn(tb, 41), 0,
               tolerance = 1e-8)
  # FPT reserve is below the net level-premium reserve
  net <- reserve(tb, "endowment", x = 40, n = 20, t = 1:19, benefit = S)
  f <- reserve(tb, "endowment", x = 40, n = 20, t = 1:19, benefit = S, basis = "fpt")
  expect_true(all(f <= net))
  for (mt in c("retrospective", "recursive"))
    expect_equal(reserve(tb, "endowment", x = 40, n = 20, t = c(0, 1, 5, 20),
                         benefit = S, basis = "fpt", method = mt),
                 reserve(tb, "endowment", x = 40, n = 20, t = c(0, 1, 5, 20),
                         benefit = S, basis = "fpt"), tolerance = 1e-9)
  expect_error(reserve(tb, "annuity", x = 40, m = 20, t = 3, basis = "fpt"),
               "insurance")
  expect_error(reserve(tb, "endowment", x = 40, n = 20, t = 3, premiumTerm = 0,
                       basis = "fpt"), "two years")
  expect_error(reserve(tb, "endowment", x = 40, n = 20, t = 0.5, basis = "fpt"),
               "first policy year")
})
