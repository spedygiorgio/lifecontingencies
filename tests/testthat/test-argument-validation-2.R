library(testthat)
library(lifecontingencies)

context("Argument validation of the remaining functions (#95)")

data("soa08Act", package = "lifecontingencies", envir = environment())
tb <- soa08Act
two <- list(tb, tb)
noRate <- new("lifetable", x = tb@x, lx = tb@lx, name = "no interest rate")
curve <- rateCurve(1:2, c(0.03, 0.04))
mdt1 <- NULL
utils::capture.output(mdt1 <- suppressMessages(new("mdt", name = "v", table = data.frame(
  x = 50:52, lx = c(1000, 900, 780), d1 = c(60, 70, 80), d2 = c(40, 50, 60)))))

test_that("pxyzt(), qxyzt(), exyzt(): tables, ages and times", {
  for (f in list(pxyzt, qxyzt, exyzt)) {
    expect_error(f(tb, 40, 1), "'tablesList' must be")
    expect_error(f(list(), 40, 1), "'tablesList' must be")
    expect_error(f(list(tb, 1), c(40, 50), 1), "'tablesList' must be")
    expect_error(f(two, c(40, NA), 1), "'x' contains missing")
    expect_error(f(two, c("a", "b"), 1), "'x' must be a non-empty numeric")
    expect_error(f(two, c(40, -1), 1), "Negative.*'x'")
    expect_error(f(two, c(40, 50, 60), 1), "does not match")
    expect_error(f(two, c(40, 50), -1), "Negative.*'t'")
    expect_error(f(two, c(40, 50), NA), "'t' contains missing")
  }
  expect_error(exyzt(two, c(40, 50), t = 0), "'t' must not be lower than 1")
  expect_error(exyzt(two, c(40, 50), t = 1:2), "'t' must be a single number")
  # matrices of ages and times, and an infinite term, are still accepted
  expect_length(pxyzt(two, rbind(c(40, 50), c(41, 51)), 1), 2)
  expect_equal(exyzt(two, c(40, 50), t = Inf), exyzt(two, c(40, 50)))
})

test_that("axyzn(), Axyzn(): tables, ages, terms and rate", {
  for (f in list(axyzn, Axyzn)) {
    expect_error(f(tb, 40), "'tablesList' must be")
    expect_error(f(two, c(40, NA)), "'x' contains missing")
    expect_error(f(two, 40), "does not match")
    expect_error(f(two, c(40, 50), n = NA), "'n' contains missing")
    expect_error(f(two, c(40, 50), n = c(5, 10)), "'n' must be a single number")
    expect_error(f(two, c(40, 50), n = Inf), "'n' must be finite")
    expect_error(f(two, c(40, 50), m = -1), "Negative.*'m'")
    expect_error(f(two, c(40, 50), k = NA), "'k' contains missing")
    expect_error(f(two, c(40, 50), k = 0), "Periods in a year")
    expect_error(f(two, c(40, 50), i = -1), "greater than -1")
    expect_error(f(two, c(40, 50), i = curve), "rate curve is not supported")
    expect_error(f(list(tb, noRate), c(40, 50)), "'i' is needed")
    expect_equal(f(list(noRate, noRate), c(40, 50), i = tb@interest),
                 f(two, c(40, 50)))
    expect_equal(f(two, c(40, 50), n = 0), 0)
  }
})

test_that("IAxn(), DAxn(), Iaxn(): one contract, valid term and rate", {
  for (f in list(IAxn, DAxn, Iaxn)) {
    expect_error(f("tb", 40, 5, i = 0.03), "'actuarialtable' must be")
    expect_error(f(tb, NA, 5), "'x' contains missing")
    expect_error(f(tb, c(40, 50), 5), "'x' must be a single number")
    expect_error(f(tb, 40, -5), "Negative.*'n'")
    expect_error(f(tb, 40, Inf), "'n' must be finite")
    expect_error(f(tb, 40, 5, m = -1), "Negative.*'m'")
    expect_error(f(tb, 40, 5, i = -1), "greater than -1")
    expect_error(f(tb, 40, 5, i = curve), "rate curve is not supported")
    # as in Axn() and axn(), nothing is due over a zero term
    expect_equal(f(tb, 40, 0), 0)
    # multiple decrement tables are still accepted
    expect_gt(f(mdt1, 50, 2, i = 0.03), 0)
  }
  expect_error(IAxn(tb, 40, 5, k = 0), "'k' must not be lower than 1")
  expect_error(DAxn(tb, 40, 5, k = 0.5), "'k' must not be lower than 1")
})

test_that("Lxt(), Tx(), mxt(), varxn(), sdxn(), modalAge()", {
  for (f in list(Lxt, Tx, mxt, varxn, sdxn)) {
    expect_error(f("tb", 40), "'object' must be")
    expect_error(f(tb, NA), "'x' contains missing")
    expect_error(f(tb, c(40, 50)), "'x' must be a single number")
    expect_error(f(tb, -5), "Negative.*'x'")
  }
  for (f in list(Lxt, mxt)) {
    expect_error(f(tb, 40, t = 0.5), "'t' must not be lower than 1")
    expect_error(f(tb, 40, t = 1:2), "'t' must be a single number")
  }
  expect_error(Tx(tb, 200), "greater than the last age")
  expect_error(Tx(tb, 40, fxt = "a"), "'fxt'")
  for (f in list(varxn, sdxn)) {
    expect_error(f(tb, 40, n = NA), "'n' contains missing")
    expect_error(f(tb, 40, n = -1), "Negative.*'n'")
  }
  expect_equal(sdxn(tb, 65, type = "complete")^2, varxn(tb, 65, type = "complete"))
  expect_error(modalAge(tb, startAge = NA), "'startAge' contains missing")
  expect_error(modalAge(tb, startAge = 1:2), "'startAge' must be a single number")
  expect_error(modalAge(tb, interpolate = NA), "TRUE or FALSE")
})

test_that("mx2qx(), qx2mx(), probs2lifetable()", {
  expect_error(mx2qx("a"), "'mx' must be numeric")
  expect_error(mx2qx(-0.1), "'mx' must not be lower than 0")
  expect_error(mx2qx(0.1, ax = 2), "'ax' must be between 0 and 1")
  expect_error(qx2mx(1.5), "'qx' must be between 0 and 1")
  # missing values propagate, as in the arithmetic of R
  expect_equal(mx2qx(c(0.1, NA)), c(0.1 / 1.05, NA))
  expect_equal(qx2mx(NA), NA_real_)
  expect_error(probs2lifetable(c(0.9, NA)), "'probs' contains missing")
  expect_error(probs2lifetable(numeric(0)), "non-empty")
  expect_error(probs2lifetable(c(0.9, 0), radix = 0), "'radix' must be greater than 0")
  expect_error(probs2lifetable(c(0.9, 0), type = c("px", "qx")), "single string")
})

test_that("simulation functions", {
  expect_error(rLife(NA, tb), "'n' contains missing")
  expect_error(rLife(-1, tb), "Negative.*'n'")
  expect_error(rLife(2, "tb"), "'object' must be")
  expect_error(rLife(2, tb, x = -1), "Negative.*'x'")
  expect_error(rLife(2, tb, x = 1:2), "'x' must be a single number")
  expect_error(rLife(2, tb, k = 0.5), "'k' must not be lower than 1")
  expect_length(rLife(0, tb), 0)
  expect_error(rLifexyz(2, tb, 40), "'tablesList' must be")
  expect_error(rLifexyz(2, two, 40), "does not match")

  sim <- function(...) rLifeContingencies(2, "Axn", tb, ...)
  expect_error(sim(40, t = NA), "'t' contains missing")
  expect_error(sim(40, t = -5), "Negative.*'t'")
  expect_error(sim(40, t = 5, i = -1), "greater than -1")
  expect_error(sim(40, t = 5, i = c(0.1, 0.2)), "must be a single number")
  expect_error(sim(40, t = 5, m = -1), "Negative.*'m'")
  expect_length(sim(40, t = Inf), 2)

  simXyz <- function(tables, ...) rLifeContingenciesXyz(2, "Axyz", tables, ...)
  expect_error(simXyz(tb, 40, 5), "'tablesList' must be")
  expect_error(simXyz(two, c(40, 50), NA), "'t' contains missing")
  expect_error(simXyz(two, c(40, 50), 5, i = -1), "greater than -1")
  expect_error(simXyz(list(tb, noRate), c(40, 50), 5), "'i' is needed")

  expect_error(getLifecontingencyPv(c(50, 60), "foo", tb, 40, 30), "should be one of")
  expect_error(getLifecontingencyPv("a", "Axn", tb, 40, 30), "'deathsTimeX'")
  expect_error(getLifecontingencyPv(50, "Axn", tb, 40, NA), "'t' contains missing")
  # an unknown time of death gives an unknown present value
  expect_equal(is.na(getLifecontingencyPv(c(50, NA), "Axn", tb, 40, 30)),
               c(FALSE, TRUE))
  expect_error(getLifecontingencyPvXyz(c(50, 55), "Axyz", two, c(40, 50), 30),
               "must be a matrix")
})

test_that("rmdt(): arguments are checked before the markovchain package", {
  expect_error(rmdt(2, "a", 50, 2), "'object' must be")
  expect_error(rmdt(0, mdt1, 50, 2), "'n' must not be lower than 1")
  expect_error(rmdt(2, mdt1, 50.5, 1), "integer age")
  expect_error(rmdt(2, mdt1, getOmega(mdt1), 1), "integer age")
  expect_error(rmdt(2, mdt1, 50, 0), "'t' must not be lower than 1")
  expect_error(rmdt(2, mdt1, 50, 1, t0 = "foo"), "alive, d1, d2")
  expect_error(rmdt(2, mdt1, 50, 1, include.t0 = NA), "TRUE or FALSE")
  skip_if_not_installed("markovchain")
  expect_equal(dim(rmdt(3, mdt1, 50, 2)), c(3, 3))
  expect_equal(dim(rmdt(3, tb, 40, 2)), c(3, 3))
})

test_that("functions on multiple decrement tables", {
  expect_error(qxt.prime.fromMdt(tb, 50, decrement = "d1"), "Need an mdt object")
  expect_error(qxt.prime.fromMdt(mdt1, NA, decrement = "d1"), "'x' contains missing")
  expect_error(qxt.fromQxprime(1.2, 0.1), "'qx.prime' must be between 0 and 1")
  expect_error(qxt.fromQxprime(0.1, 3), "'other.qx.prime' must be between 0 and 1")
  expect_error(qxt.fromQxprime(0.1, 0.1, t = NA), "'t' contains missing")
  expect_equal(qxt.fromQxprime(0.1, numeric(0)), 0.1)
  expect_error(independentRatesFromMdt(tb), "Need an mdt object")
  expect_error(independentRatesFromMdt(mdt1, x = 50, t = NA), "'t' contains missing")
  q <- matrix(c(0.1, 0.2, 0.3, 0.1), 2)
  expect_error(buildMdtFromIndependentRates(50:51, q * 5), "between 0 and 1")
  expect_error(buildMdtFromIndependentRates(50:51, q * NA), "'qx.primes' contains missing")
  expect_error(buildMdtFromIndependentRates(50:51, q, radix = -5), "'radix'")
  for (f in list(Axn.mdt, axn.mdt)) {
    expect_error(f(tb, 50, 2, 0.03), "Needed Mdt")
    expect_error(f(mdt1, NA, 2, 0.03), "'x' contains missing")
    expect_error(f(mdt1, 50, NA, 0.03), "'n' contains missing")
    expect_error(f(mdt1, 50, Inf, 0.03), "'n' must be finite")
    expect_error(f(mdt1, 50, 2, -1), "greater than -1")
  }
  expect_error(Axn.mdt(mdt1, 50, 2, 0.03, benefits = NA), "'benefits' contains missing")
  expect_gt(Axn.mdt(mdt1, 50, 2, curve), 0)
  expect_error(axn.mdt(mdt1, 50, 2, curve), "rate curve is not supported")
  expect_error(axn.mdt(mdt1, 50, 2, 0.03, k = 0), "'k' must be greater than 0")
  expect_error(mdtToLong(tb), "Need an mdt object")
  expect_error(mdtToLong(mdt1, 50, NA), "'t' contains missing")
})

test_that("presentValue(), duration(), convexity()", {
  expect_error(presentValue(c(1, NA), 1:2, 0.03), "'cashFlows' contains missing")
  expect_error(presentValue("a", 1, 0.03), "'cashFlows' must be")
  expect_error(presentValue(c(1, 1), c(1, NA), 0.03), "'timeIds' contains missing")
  expect_error(presentValue(1, 1, NA), "'interestRates' must be finite")
  expect_error(presentValue(1, 1, 0.03, NA), "'probabilities' contains missing")
  expect_error(presentValue(1, 1, 0.03, power = 1:2), "'power' must be a single number")
  expect_equal(presentValue(numeric(0), numeric(0), 0.03), 0)
  expect_equal(presentValue(c(-1, 1), 0:1, 0.03), 1 / 1.03 - 1)
  for (f in list(duration, convexity)) {
    expect_error(f(c(1, NA), 1:2, 0.03), "'cashFlows' contains missing")
    expect_error(f(c(1, 1), 1:2, 0.03, k = 0), "'k' must be greater than 0")
    expect_error(f(c(1, 1), 1:2, curve), "'i' must be")
  }
  expect_error(duration(c(1, 1), 1:2, 0.03, macaulay = NA), "TRUE or FALSE")
})

test_that("annuities certain", {
  for (f in list(annuity, decreasingAnnuity, increasingAnnuity, Isn, accumulatedValue)) {
    expect_error(f(NA, 5), "interest rate 'i'")
    expect_error(f(0.03, -2), "Negative.*'n'")
    expect_error(f(0.03, NA), "'n' contains missing")
    expect_error(f(0.03, c(5, 6)), "'n' must be a single number")
    expect_equal(f(0.03, 0), 0)
  }
  for (f in list(annuity, Isn, accumulatedValue))
    expect_error(f(curve, 2), "rate curve is not supported")
  for (f in list(decreasingAnnuity, increasingAnnuity, Isn))
    expect_error(f(0.03, Inf), "'n' must be finite")
  expect_error(annuity(0.03, 5, k = 0), "'k' must not be lower than 1")
  expect_error(annuity(0.03, 5, m = -1), "Negative.*'m'")
  expect_equal(annuity(0.05, Inf), 20)
  expect_equal(annuity(c(0.03, 0.04), 2), 1 / 1.03 + 1 / 1.04^2)
})

test_that("the search of a yield can step on rates below -1", {
  # Broverman's example in demo(financialMath): nlm() tries rates below -1
  npv <- function(p) presentValue(c(rep(-1000, 5), rep(500, 15)), 0:19, p)^2
  irr <- suppressWarnings(nlm(npv, 0.05)$estimate)
  expect_equal(npv(irr), 0, tolerance = 1e-3)
  price <- function(y) (100 * (1 + y)^-5 + 5 * annuity(i = y, n = 5) - 95.45)^2
  yield <- suppressWarnings(nlm(price, 0.05)$estimate)
  expect_equal(price(yield), 0, tolerance = 1e-3)
  expect_equal(presentValue(1, 1, -3), -0.5)
})

test_that("conversions of rates", {
  expect_error(nominal2Real(0.1, 0), "'k' must be greater than 0")
  expect_error(nominal2Real(0.1, Inf), "'k' must be finite")
  expect_error(nominal2Real(0.1, 12, "foo"), "'type' must be")
  expect_error(nominal2Real(-13, 12), "'i/k' must be greater than -1")
  expect_error(real2Nominal(-1, 12), "'i' must be greater than -1")
  expect_error(real2Nominal(1.5, 12, "nominal"), "'i' must be lower than 1")
  expect_error(convertible2Effective("a"), "'i' must be numeric")
  expect_error(effective2Convertible(0.1, -2), "'k'")
  expect_error(intensity2Interest("a"), "'intensity' must be numeric")
  expect_error(interest2Intensity(-1), "'i' must be greater than -1")
  expect_error(interest2Discount(-1), "'i' must be greater than -1")
  expect_error(discount2Interest(1), "'d' must be lower than 1")
  # a nominal rate below -1 is valid as long as i/k is above -1
  expect_equal(nominal2Real(-6, 12), 0.5^12 - 1)
  # missing values propagate, as in the arithmetic of R
  expect_equal(discount2Interest(c(0.1, NA)), c(1 / 9, NA))
  expect_equal(nominal2Real(c(0.12, NA), 12), c(1.01^12 - 1, NA))
})
