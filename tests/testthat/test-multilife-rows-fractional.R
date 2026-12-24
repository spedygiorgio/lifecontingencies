library(testthat)
library(lifecontingencies)

context("Multiple lives: fractional ages in qxyzt(), one value per row in getLifecontingencyPvXyz()")

data("soa08Act", package = "lifecontingencies", envir = environment())
two <- list(soa08Act, soa08Act)
ages <- c(40, 50)

test_that("qxyzt() uses the fractional age assumption", {
  for (status in c("joint", "last"))
    for (f in c("linear", "hyperbolic", "constant force"))
      expect_equal(qxyzt(two, ages, 0.5, status = status, fractional = f),
                   1 - pxyzt(two, ages, 0.5, status = status, fractional = f))
  # joint life, computed by hand from the single life probabilities
  expect_equal(qxyzt(two, ages, 0.5, fractional = "constant force"),
               1 - prod(sqrt(pxt(soa08Act, ages, 1))))
  # one assumption for each life, and the default
  mixed <- c("linear", "hyperbolic")
  expect_equal(qxyzt(two, ages, 0.5, fractional = mixed),
               1 - pxt(soa08Act, 40, 0.5) *
                 pxt(soa08Act, 50, 0.5, fractional = "hyperbolic"))
  expect_equal(qxyzt(two, ages, 0.5), qxyzt(two, ages, 0.5, fractional = "linear"))
})

test_that("getLifecontingencyPvXyz() gives one value for each row", {
  # ages at death: the lives survive 10 and 5 years, then 20 and 25 years
  deaths <- rbind(c(50, 55), c(60, 75))
  pv <- function(...) getLifecontingencyPvXyz(deaths, tablesList = two, x = ages,
                                              i = 0.03, ...)
  expect_equal(pv("Axyz", t = 30, status = "joint"), 1.03^-c(6, 21))
  expect_equal(pv("Axyz", t = 30, status = "last"), 1.03^-c(11, 26))
  due <- function(last) sum(1.03^-(0:last))
  expect_equal(pv("axyz", t = 30, status = "joint"), c(due(5), due(20)))
  expect_equal(pv("axyz", t = 30, status = "last"), c(due(10), due(25)))
})

test_that("getLifecontingencyPvXyz() agrees with rLifeContingenciesXyz()", {
  n <- 200
  # different last ages, to test also the default term
  short <- new("actuarialtable", x = soa08Act@x[1:91], lx = soa08Act@lx[1:91],
               interest = 0.06, name = "short")
  tables <- list(short, soa08Act)
  for (status in c("joint", "last")) for (type in c("Axyz", "axyz")) {
    set.seed(1)
    sim <- rLifeContingenciesXyz(n, type, tables, x = ages, status = status)
    set.seed(1)
    deaths <- sweep(rLifexyz(n, tables, x = ages, type = "Kx"), 2, ages, "+")
    expect_equal(getLifecontingencyPvXyz(deaths, type, tables, x = ages,
                                         status = status), sim)
  }
})
