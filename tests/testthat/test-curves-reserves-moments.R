library(testthat)
library(lifecontingencies)

context("Rate curves in reserves, second moments, lossVariance() and continuous values (#90)")

data("soa08Act", package = "lifecontingencies", envir = environment())
data("sultAct", package = "lifecontingencies", envir = environment())
tb <- soa08Act
flat <- rateCurve(c(1, 10, 30), rep(0.06, 3))
sw <- smithWilson(c(1, 2, 5, 10, 20), c(0.030, 0.031, 0.029, 0.028, 0.027),
                  ufr = 0.033, alpha = 0.12)
lin <- rateCurve(c(1, 5, 10, 20), c(0.02, 0.025, 0.03, 0.035), "linear")
products <- list(
  list(product = "endowment", n = 20),
  list(product = "term", n = 15),
  list(product = "pureEndowment", n = 10),
  list(product = "wholeLife", n = NULL),
  list(product = "annuity", n = 10, m = 5))

test_that("a flat curve gives the single-rate results", {
  ld <- expenseLoading(alpha = 0.02, beta = 0.03, gamma = 0.001)
  for (pr in products) {
    m <- if (is.null(pr$m)) 0 else pr$m
    for (meth in c("prospective", "retrospective", "recursive"))
      for (b in c("net", "gross", "zillmer"))
        expect_equal(
          reserve(tb, pr$product, x = 45, n = pr$n, m = m, t = c(0, 2.5, 7),
                  i = flat, k = 4, premiumFrequency = 12, expenses = ld,
                  basis = b, method = meth),
          reserve(tb, pr$product, x = 45, n = pr$n, m = m, t = c(0, 2.5, 7),
                  i = 0.06, k = 4, premiumFrequency = 12, expenses = ld,
                  basis = b, method = meth),
          tolerance = 1e-10, info = paste(pr$product, meth, b))
    expect_equal(lossVariance(tb, pr$product, x = 45, n = pr$n, m = m,
                              t = c(0, 3), i = flat, k = 2),
                 lossVariance(tb, pr$product, x = 45, n = pr$n, m = m,
                              t = c(0, 3), i = 0.06, k = 2),
                 tolerance = 1e-10, info = pr$product)
  }
  expect_equal(A2xn(tb, 40, 20, i = flat), A2xn(tb, 40, 20, i = 0.06),
               tolerance = 1e-12)
  expect_equal(AE2xn(tb, 40, 20, i = flat), AE2xn(tb, 40, 20, i = 0.06),
               tolerance = 1e-12)
  expect_equal(a2xn(tb, 65, 20, i = flat, k = 12),
               a2xn(tb, 65, 20, i = 0.06, k = 12), tolerance = 1e-12)
  # continuous values (UDD) by quadrature on the curve
  expect_equal(axn(tb, 40, 20, i = flat, k = Inf),
               axn(tb, 40, 20, i = 0.06, k = Inf), tolerance = 1e-10)
  expect_equal(Axn(tb, 40, 20, i = flat, k = Inf),
               Axn(tb, 40, 20, i = 0.06, k = Inf), tolerance = 1e-10)
  expect_equal(AExn(tb, 40, 20, i = flat, k = Inf),
               AExn(tb, 40, 20, i = 0.06, k = Inf), tolerance = 1e-10)
  expect_equal(axn(tb, 65, i = flat, k = Inf, m = 5),
               axn(tb, 65, i = 0.06, k = Inf, m = 5), tolerance = 1e-10)
  expect_equal(Axn(tb, 30, i = flat, k = Inf, power = 2),
               Axn(tb, 30, i = 0.06, k = Inf, power = 2), tolerance = 1e-10)
})

test_that("the three reserve methods agree under a curve", {
  ld <- expenseLoading(alpha = 0.03, beta = 0.04, beta1 = 0.3, gamma = 0.002)
  tt <- c(0, 0.5, 1, 4.25, 9.99, 10)
  for (crv in list(sw, lin))
    for (pr in products) {
      m <- if (is.null(pr$m)) 0 else pr$m
      for (b in c("net", "gross", "zillmer")) {
        V <- sapply(c("prospective", "retrospective", "recursive"), function(mt)
          reserve(tb, pr$product, x = 50, n = pr$n, m = m, t = tt, i = crv,
                  k = 12, premiumFrequency = 4, expenses = ld, basis = b,
                  method = mt))
        expect_equal(V[, 2], V[, 1], tolerance = 1e-9, info = paste(pr$product, b))
        expect_equal(V[, 3], V[, 1], tolerance = 1e-9, info = paste(pr$product, b))
      }
      # with a premium that is not the equivalence premium, recursive and
      # retrospective still agree
      expect_equal(
        reserve(tb, pr$product, x = 50, n = pr$n, m = m, t = tt, i = crv,
                premium = 0.05, method = "recursive"),
        reserve(tb, pr$product, x = 50, n = pr$n, m = m, t = tt, i = crv,
                premium = 0.05, method = "retrospective"), tolerance = 1e-9)
    }
})

test_that("second moments under a curve: P(0,t)^2 discounting", {
  df <- function(t) (1 + sw(t))^(-t)
  # term insurance: E[Z^2] = sum P(0,k+1)^2 kp q
  k <- 0:19
  pr <- pxt(tb, 40, k) * qxt(tb, 40 + k, 1)
  expect_equal(A2xn(tb, 40, 20, i = sw), sum(df(k + 1)^2 * pr), tolerance = 1e-12)
  expect_equal(AE2xn(tb, 40, 20, i = sw),
               sum(df(k + 1)^2 * pr) + df(20)^2 * pxt(tb, 40, 20), tolerance = 1e-12)
  # annuity: E[Y^2] by enumeration of the curtate lifetime
  K <- 0:9
  cum <- cumsum(df(K))
  probLast <- pxt(tb, 65, K) - pxt(tb, 65, K + 1)
  probLast[10] <- pxt(tb, 65, 9)
  expect_equal(a2xn(tb, 65, 10, i = sw), sum(cum^2 * probLast), tolerance = 1e-12)
})

test_that("lossVariance() under a curve equals the variance of the loss by enumeration", {
  df <- function(t) (1 + sw(t))^(-t)
  for (pr in c("endowment", "term", "wholeLife")) {
    n <- if (pr == "wholeLife") getOmega(tb) + 1 - 60 else 15
    P <- premium(tb, pr, x = 60, n = if (pr == "wholeLife") NULL else n, i = sw)
    K <- 0:(n - 1)
    # loss if death in year K+1: benefit at K+1 minus premiums at 0..K
    prem <- cumsum(df(K)) * P
    L <- df(K + 1) - prem
    pK <- pxt(tb, 60, K) * qxt(tb, 60 + K, 1)
    pK[is.na(pK)] <- 0
    # survival to n: the endowment pays 1, the term insurance nothing
    surv <- pxt(tb, 60, n); if (is.na(surv)) surv <- 0
    L <- c(L, (pr == "endowment") * df(n) - sum(df(K)) * P)
    pK <- c(pK, surv)
    EL <- sum(pK * L)
    expect_equal(EL, 0, tolerance = 1e-10)
    expect_equal(lossVariance(tb, pr, x = 60, n = if (pr == "wholeLife") NULL else n,
                              i = sw),
                 sum(pK * L^2) - EL^2, tolerance = 1e-10, info = pr)
  }
})

test_that("continuous values on a curve agree with a fine discretisation", {
  # monthly values converge to the continuous ones as k grows (UDD)
  a12 <- axn(sultAct, 60, 20, i = sw, k = 365)
  expect_equal(axn(sultAct, 60, 20, i = sw, k = Inf), a12, tolerance = 2e-4)
  A365 <- Axn(sultAct, 60, 20, i = sw, k = 365)
  expect_equal(Axn(sultAct, 60, 20, i = sw, k = Inf), A365, tolerance = 2e-4)
  expect_error(axn(tb, 65, k = 12, woolhouse = TRUE, i = sw), "single interest")
})
