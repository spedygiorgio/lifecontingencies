library(testthat)
library(lifecontingencies)

context("Systematic argument validation (#95)")

data("soa08Act", package = "lifecontingencies", envir = environment())
tb <- soa08Act
mdt0 <- NULL
utils::capture.output(mdt0 <- suppressMessages(new("mdt", name = "v", table = data.frame(
  x = 50:52, lx = c(1000, 900, 780), d1 = c(60, 70, 80), d2 = c(40, 50, 60)))))

test_that("pxt(), qxt(), dxt(): non-numeric, missing and negative arguments", {
  for (f in list(pxt, qxt, dxt)) {
    expect_error(f(tb, x = "40", t = 1), "'x' must be a non-empty numeric")
    expect_error(f(tb, x = NA_real_, t = 1), "'x' contains missing values")
    expect_error(f(tb, x = 40, t = NA), "'t'")
    expect_error(f(tb, x = numeric(0), t = 1), "non-empty")
    expect_error(f(tb, x = -1, t = 1), "egative|domain")
    expect_error(f(tb, x = 40, t = -1), "egative|domain")
    expect_error(f(mdt0, x = 50, t = NA), "'t'")
    expect_error(f("table", x = 40, t = 1), "Only lifetable")
  }
})

test_that("exn(): scalar age and term", {
  expect_error(exn(tb, x = c(40, 50)), "single number")
  expect_error(exn(tb, x = NA_real_), "missing values")
  expect_error(exn(tb, x = 40, n = -2), "Negative")
  expect_error(exn(list(), 40), "Need lifetable")
})

test_that("Exn(), Axn(), AExn(), axn(): ages, terms, k and interest rate", {
  expect_error(Exn("tb", 40, 10, i = 0.05), "'object' must be")
  expect_error(Exn(tb, NA, 10), "'x' contains missing")
  expect_error(Exn(tb, 40, -1), "Negative")
  expect_error(Exn(tb, 40, 10, i = -1), "greater than -1")
  expect_error(Exn(tb, 40, 10, i = NA), "interest rate")
  expect_error(Exn(tb, 40, 10, i = "5%"), "interest rate")
  for (f in list(Axn, axn)) {
    expect_error(f(tb, x = NA), "'x' contains missing")
    expect_error(f(tb, x = Inf), "'x' must be finite")
    expect_error(f(tb, x = 40, n = NA), "'n'")
    expect_error(f(tb, x = 40, m = -1), "Negative")
    expect_error(f(tb, x = 40, k = 0.5), "'k' must not be lower than 1")
    expect_error(f(tb, x = 40, i = -2), "greater than -1")
  }
  expect_error(AExn("tb", 40, 10), "'object' must be")
  expect_error(AExn(tb, 40, NA), "'n' contains missing")
  expect_error(AExn(tb, 40, 10, i = -1.5), "greater than -1")
  expect_error(AExn(tb, c(40, -1), 10), "Negative")
  expect_error(AExn(tb, 40, 10, k = 0), "Periods")
})

test_that("valid inputs are unaffected", {
  expect_equal(pxt(tb, 40, 0.5), 1 - qxt(tb, 40, 0.5))
  expect_equal(Exn(tb, c(40, 50), 10, i = c(0.03, 0.04)),
               pxt(tb, c(40, 50), 10) * c(1.03, 1.04)^-10)
  expect_equal(axn(tb, 40, 10, i = -0.01) > axn(tb, 40, 10, i = 0), TRUE)
  expect_equal(Axn(tb, 40, k = Inf), Axn(tb, 40) * 0.06 / log(1.06))
})

test_that("premium(), reserve(), lossVariance(): argument checks", {
  expect_error(premium("tb", "term", x = 40, n = 10), "Only lifetable")
  expect_error(premium(tb, "term", x = 40, n = 10, i = -1), "greater than -1")
  expect_error(premium(tb, "term", x = 40, n = 10, i = c(0.03, 0.04)), "single number")
  expect_error(premium(tb, "term", x = 40, n = 10, benefit = NA), "benefit")
  expect_error(premium(tb, "term", x = 40, n = 10, k = 0), "'?k'? must")
  expect_error(premium(tb, "term", x = 40, n = 10, premiumFrequency = 0),
               "premiumFrequency")
  expect_error(premium(tb, "annuity", x = 40, n = 10, payment = "end"), "payment")
  expect_error(premium(tb, "term", x = 40, n = 10, expenses = list(alpha = 1)),
               "expenseLoading")
  expect_error(premium(tb, "term", x = 40, n = 10,
                       decrementBenefits = c(death = 1)), "mdt")
  expect_error(reserve(tb, "term", x = 40, n = 10), "valuation time")
  expect_error(reserve(tb, "term", x = 40, n = 10, t = NA), "finite")
  expect_error(reserve(tb, "term", x = 40, n = 10, t = 11), "between 0")
  expect_error(reserve(tb, "term", x = 40, n = 10, t = 1, premium = NA), "premium")
  expect_error(reserve(tb, "term", x = c(40, 50), n = 10, t = 1), "one contract")
  expect_error(lossVariance(tb, "term", x = 40, n = 10, t = Inf), "finite")
  expect_error(premium(tb, "term", x = 40), "contract term n is required")
  expect_error(premium(tb, "term", x = 40, n = 10, premiumTerm = 11), "premium term")
})
