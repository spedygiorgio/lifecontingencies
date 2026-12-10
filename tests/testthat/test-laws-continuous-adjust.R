library(testthat)
library(lifecontingencies)

context("lifetableFromLaw(), sultAct, continuous and Woolhouse values, adjustTable()")

data("sultAct", package = "lifecontingencies", envir = environment())
data("soa08Act", package = "lifecontingencies", envir = environment())

mk <- list(A = 0.00022, B = 2.7e-6, c = 1.124)
S_mk <- function(a) exp(-mk$A * a - mk$B / log(mk$c) * (mk$c^a - 1))
delta <- log(1.05)

test_that("sultAct reproduces the published SOA SULT", {
  expect_s4_class(sultAct, "actuarialtable")
  expect_equal(sultAct@interest, 0.05)
  expect_equal(range(sultAct@x), c(20, 130))
  expect_equal(round(sultAct@lx[sultAct@x == 100], 1), 6248.2)
  expect_equal(round(axn(sultAct, 65), 4), 13.5498)
  expect_equal(round(Axn(sultAct, 65), 5), 0.35477)
  expect_equal(round(axn(sultAct, 20), 4), 19.9664)
  expect_equal(sultAct@lx, 100000 * S_mk(20:130) / S_mk(20))
})

test_that("lifetableFromLaw: closed forms of the built-in laws", {
  lt <- lifetableFromLaw("gompertz", list(B = 2.7e-6, c = 1.124), x = 20:120)
  expect_s4_class(lt, "lifetable")
  expect_false(is(lt, "actuarialtable"))
  expect_equal(lt@lx, lifetableFromLaw("makeham", list(A = 0, B = 2.7e-6, c = 1.124),
                                       x = 20:120)@lx)
  ex <- lifetableFromLaw("exponential", list(mu = 0.02), x = 0:100)
  expect_equal(pxt(ex, 0:50, 1), rep(exp(-0.02), 51))
  dm <- lifetableFromLaw("demoivre", list(omega = 100), x = 0:120)
  expect_equal(max(dm@x), 99)                   # no survivors at 100
  expect_equal(qxt(dm, 0:98, 1), 1 / (100 - 0:98))
  wb <- lifetableFromLaw("weibull", list(k = 1e-6, n = 3), x = 0:110)
  expect_equal(pxt(wb, 50, 10), exp(-1e-6 * (60^4 - 50^4) / 4))
  # a custom force of mortality is integrated numerically
  cu <- lifetableFromLaw(function(x) mk$A + mk$B * mk$c^x, x = 20:130,
                         interest = 0.05)
  expect_equal(cu@lx, sultAct@lx, tolerance = 1e-8)
  expect_equal(lifetableFromLaw("makeham", mk, x = 20:130, radix = 1)@lx,
               sultAct@lx / 100000)
})

test_that("lifetableFromLaw: input validation", {
  expect_error(lifetableFromLaw("makeham", list(A = 0.0002, B = 2e-6)), "needs")
  expect_error(lifetableFromLaw("gompertz", list(B = 1e-5, c = 0.9)), "c > 1")
  expect_error(lifetableFromLaw("exponential", list(mu = 0.01), x = c(0, 2, 3)),
               "consecutive")
  expect_error(lifetableFromLaw("exponential", list(mu = 0.01), radix = -1), "radix")
  expect_error(lifetableFromLaw("gamma", list()), "should be one of")
})

exact_abar <- function(y, n = Inf)
  integrate(function(t) exp(-delta * t) * S_mk(y + t) / S_mk(y),
            0, min(n, 130 - y))$value
exact_Abar <- function(y, n = Inf)
  integrate(function(t) exp(-delta * t) * S_mk(y + t) / S_mk(y) *
              (mk$A + mk$B * mk$c^(y + t)), 0, min(n, 130 - y))$value

test_that("continuous values (k = Inf) under UDD", {
  for (y in c(30, 50, 65, 80)) {
    expect_equal(Axn(sultAct, y, k = Inf), exact_Abar(y), tolerance = 1e-3)
    expect_equal(axn(sultAct, y, k = Inf), exact_abar(y), tolerance = 1e-3)
  }
  # UDD identities
  expect_equal(Axn(sultAct, 50, 20, k = Inf), 0.05 / delta * Axn(sultAct, 50, 20))
  expect_equal(axn(sultAct, 50, 20, k = Inf),
               (1 - AExn(sultAct, 50, 20, k = Inf)) / delta)
  expect_equal(axn(sultAct, 40, m = 25, k = Inf),
               Exn(sultAct, 40, 25) * axn(sultAct, 65, k = Inf))
  expect_equal(Axn(sultAct, c(40, 50), 20, k = Inf),
               c(Axn(sultAct, 40, 20, k = Inf), Axn(sultAct, 50, 20, k = Inf)))
  # second moment: 2A-bar = (i2 / 2 delta) 2A
  expect_equal(Axn(sultAct, 50, k = Inf, power = 2),
               (1.05^2 - 1) / (2 * delta) * Axn(sultAct, 50, power = 2))
  expect_error(axn(sultAct, 65, k = Inf, type = "ST"), "EV")
  expect_error(AExn(sultAct, 65, 10, k = Inf, type = "ST"), "EV")
  expect_error(Axn(sultAct, 65, k = Inf, i = c(0.03, 0.04)), "single interest")
})

test_that("Woolhouse's approximation", {
  # continuous annuity: Woolhouse is much closer to the exact value than UDD
  for (y in c(30, 50, 65)) {
    expect_equal(axn(sultAct, y, k = Inf, woolhouse = TRUE), exact_abar(y),
                 tolerance = 1e-5)
  }
  expect_equal(axn(sultAct, 65, 20, k = Inf, woolhouse = TRUE), exact_abar(65, 20),
               tolerance = 1e-5)
  # k = 1 gives the annual annuity; monthly Woolhouse is close to UDD
  expect_equal(axn(sultAct, 50, 20, woolhouse = TRUE), axn(sultAct, 50, 20))
  expect_equal(axn(sultAct, 65, k = 12, woolhouse = TRUE), axn(sultAct, 65, k = 12),
               tolerance = 1e-3)
  # arrears = advance - (1/k) (mEx - m+nEx)
  expect_equal(axn(sultAct, 65, 10, k = 12, woolhouse = TRUE, payment = "arrears"),
               axn(sultAct, 65, 10, k = 12, woolhouse = TRUE) -
                 (1 - Exn(sultAct, 65, 10)) / 12)
})

test_that("adjustTable(): extra mortality", {
  same <- adjustTable(soa08Act)
  expect_s4_class(same, "actuarialtable")
  expect_equal(same@lx, soa08Act@lx)
  expect_equal(same@interest, soa08Act@interest)
  ages <- 30:80
  expect_equal(qxt(adjustTable(soa08Act, qxMultiplier = 1.5), ages, 1),
               1.5 * qxt(soa08Act, ages, 1))
  expect_equal(qxt(adjustTable(soa08Act, ageShift = 3), ages, 1),
               qxt(soa08Act, ages + 3, 1))
  expect_equal(pxt(adjustTable(soa08Act, addForce = 0.005), ages, 1),
               pxt(soa08Act, ages, 1) * exp(-0.005))
  # multipliers are capped at q = 1; insurance values increase with mortality
  big <- adjustTable(soa08Act, qxMultiplier = 1000)
  expect_true(all(qxt(big, ages, 1) <= 1))
  expect_gt(Axn(adjustTable(soa08Act, qxMultiplier = 2), 50), Axn(soa08Act, 50))
  lt <- adjustTable(new("lifetable", x = 0:3, lx = c(100, 90, 50, 10), name = "t"),
                    qxMultiplier = 0.5)
  expect_s4_class(lt, "lifetable")
  expect_equal(lt@lx[2], 95)
  expect_error(adjustTable(soa08Act, ageShift = 1.5), "integer")
  expect_error(adjustTable(soa08Act, qxMultiplier = c(1, 2)), "length")
  expect_error(adjustTable(soa08Act, addForce = -1), "above 1")
})
