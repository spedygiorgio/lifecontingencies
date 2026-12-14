library(testthat)
library(lifecontingencies)

context("duration() and convexity() with k-thly compounding (issue #100)")

# Price of the flows as a function of the nominal rate j convertible k-thly
.pv_nominal <- function(cf, t, j, k) sum(cf * (1 + j / k)^(-k * t))

test_that("a single payment at time t has Macaulay duration t for any k", {
  for (k in c(1, 2, 4, 12))
    expect_equal(duration(100, 5, 0.05, k = k), 5)
})

test_that("Macaulay duration is in years: sum(t PV) / PV", {
  for (k in c(1, 2, 4, 12)) {
    t <- (1:(10 * k)) / k
    cf <- 4 / k + 100 * (t == 10)
    pv <- cf * (1 + 0.05 / k)^(-k * t)
    expect_equal(duration(cf, t, 0.05, k = k), sum(t * pv) / sum(pv))
  }
})

test_that("modified duration and convexity match the price derivatives", {
  h <- 1e-5
  for (k in c(1, 2, 4, 12))
    for (n in c(1, 5, 10))
      for (j in c(0.02, 0.05, 0.08))
        for (cpn in c(0, 0.04, 0.08)) {
          t <- (1:(k * n)) / k
          cf <- 100 * cpn / k + 100 * (t == n)
          P <- .pv_nominal(cf, t, j, k)
          up <- .pv_nominal(cf, t, j + h, k)
          dn <- .pv_nominal(cf, t, j - h, k)
          expect_equal(duration(cf, t, j, k, macaulay = FALSE),
                       (dn - up) / (2 * h * P), tolerance = 1e-7)
          expect_equal(convexity(cf, t, j, k),
                       (up - 2 * P + dn) / (h^2 * P), tolerance = 1e-4)
        }
})
