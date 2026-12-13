library(testthat)
library(lifecontingencies)

context("Published worked examples for premium(), reserve() and lossVariance()")

# Regression tests of the product-based interface (premium(), reserve(),
# lossVariance(), expenseLoading()) against worked examples whose answers are
# printed in the sources below. Every value is reproduced with the package
# functions only: no hand-written actuarial formulas.
#
# Sources
# [F]   M. B. Finan, "A Reading of the Theory of Life Contingency Models:
#       A Preparation for Exam MLC/3L", Arkansas Tech University, 2011.
#       Examples marked (SOA) in the book are past SOA exam questions.
# [SOA] Society of Actuaries, Exam FAM-L sample questions and solutions,
#       October 2022 (2022-10-exam-fam-l-quest.pdf / -sol.pdf).
#
# Tables: soa08Act is the Illustrative Life Table (i = 6%); sultAct is the
# Standard Ultimate Life Table (i = 5%). Examples on analytical laws use
# lifetableFromLaw().
#
# Tolerances. A figure printed with d decimals is matched to half a unit of
# the last decimal (expect_book). When the source rounds intermediate values
# (for instance A_x to 4 or 5 decimals) the tolerance is widened to the
# effect of that rounding, and the reason is given next to the test.
#
# Discrepancies with the printed answers, all due to arithmetic slips in the
# source and not to the package (the package value is confirmed by redoing
# the book's own steps with unrounded table values):
# - [F] 41.6 and 41.7: the text describes a death benefit of 50000, but the
#   printed premiums are those of a pure endowment (the numerator is the
#   single premium of the pure endowment, 10360.94). In 41.7 the printed
#   division is also wrong: 10360.94 / 7.2517 = 1428.75, not 1420.76.
# - [F] 47.5: 0.66575 - 0.0318 * 0.84214 is 0.6390, not 0.636; the term
#   reserve is 0.1709, not 0.1678.
# - [F] 47.6 and 47.7: A_{70:10} = 0.295 + 0.33037 is 0.6254, not 0.8254;
#   the reserves are 0.3553 and 0.4346, not 0.5554 and 0.6347.
# - [F] 52.2: the premium uses A50 in place of a50 in a_{40:10}
#   (printed 21.9739 against 41.9207), and 30V uses A60 in place of A70
#   (age 40 + 30 = 70): 2000 * A70 = 1029.90, not 738.26.
# - [F] 70.4 (f): the printed expense reserve 0.00098 is rounding noise.
#   With a constant percentage and per-policy expense the expense premium
#   covers the expenses year by year, so the gross and net reserves
#   coincide.
#
# Examples not reproducible with the current product interface (not bugs,
# features the interface does not model): death benefits payable at the
# moment of death ([F] 49.2; [SOA] 6.22, 6.49, 7.9, 7.33), non-level
# benefits or premiums ([F] 50.x, 52.1; [SOA] 6.14, 7.1, 7.4), expenses at
# the end of the year ([SOA] 6.37) and modified reserves other than FPT
# ([SOA] 7.35, 7.40).
#
# First-year percent-of-premium expenses different from renewal ones
# ([F] 71.1, 71.4; [SOA] 6.9, 6.34, 6.43, 6.56, 7.10, 7.19, 7.20) are now
# modelled with expenseLoading(beta1 = ...) and tested in
# test-premium-first-year-expenses.R.

data("soa08Act", package = "lifecontingencies", envir = environment())
data("sultAct", package = "lifecontingencies", envir = environment())
ilt <- soa08Act
sult <- sultAct

expect_book <- function(computed, published, digits) {
  tol <- 0.5 * 10^(-digits) + 1e-9
  expect_true(all(abs(computed - published) <= tol),
              info = paste0("computed ", paste(signif(computed, 8), collapse = ", "),
                            ", published ", paste(published, collapse = ", ")))
}

# --------------------------------------------------------------------------
# Net premiums
# --------------------------------------------------------------------------

test_that("[F] 41.2, 41.4: whole life on (36) and 20-year term on (50), ILT", {
  expect_book(premium(ilt, "wholeLife", x = 36), 0.008811, 6)
  expect_book(premium(ilt, "term", x = 50, n = 20), 0.01155, 5)
})

test_that("[F] 41.3: 30-pay whole life of 50000 on (30), constant force", {
  # mu = 0.03, delta = 0.05
  tb <- lifetableFromLaw("exponential", list(mu = 0.03), x = 0:1500,
                         interest = exp(0.05) - 1)
  # the book rounds A30 to 0.3657: tolerance 50000 * 0.00005 / 11.83
  expect_equal(premium(tb, "wholeLife", x = 30, benefit = 50000,
                       premiumTerm = 30), 1545.89, tolerance = 0.25,
               scale = 1)
})

test_that("[F] 41.5: 5-pay 10-year term of 5000, constant force", {
  # mu = 0.05, delta = 0.10; the book rounds A to 0.2461 and a to 3.788
  tb <- lifetableFromLaw("exponential", list(mu = 0.05), x = 0:1000,
                         interest = exp(0.10) - 1)
  expect_equal(premium(tb, "term", x = 30, n = 10, benefit = 5000,
                       premiumTerm = 5), 324.84, tolerance = 0.1, scale = 1)
})

test_that("[F] 41.6, 41.7: 20-year pure endowment of 50000 on (40), de Moivre", {
  # omega = 110, v = 0.94. See the header: the printed premiums are those
  # of a pure endowment.
  tb <- lifetableFromLaw("demoivre", list(omega = 110), x = 0:110,
                         interest = 1 / 0.94 - 1)
  expect_book(premium(tb, "pureEndowment", x = 40, n = 20, benefit = 50000,
                      premiumTerm = 0), 10360.94, 2)
  # 41.6: the book rounds a_{40:20} to 10.565
  expect_equal(premium(tb, "pureEndowment", x = 40, n = 20, benefit = 50000),
               980.69, tolerance = 0.05, scale = 1)
  # 41.7: 10 premiums; the book's a_{40:10} = 7.2517 (rounded) and its
  # division is wrong, so check the premium through the printed annuity
  P10 <- premium(tb, "pureEndowment", x = 40, n = 20, benefit = 50000,
                 premiumTerm = 10)
  expect_equal(10360.94 / P10, 7.2517, tolerance = 2e-3, scale = 1)
})

test_that("[F] 41.9, 41.10: 20-year endowment, constant force mu = 0.02", {
  tb <- lifetableFromLaw("exponential", list(mu = 0.02), x = 0:2000,
                         interest = exp(0.05) - 1)
  expect_book(premium(tb, "endowment", x = 40, n = 20, benefit = 10000),
              409.64, 2)
  # variance of the loss at issue: the book rounds A to 0.4565 and 2A to
  # 0.2348 (printed 8939903.78), relative effect about 5e-4
  expect_equal(lossVariance(tb, "endowment", x = 40, n = 20, benefit = 10000),
               8939903.78, tolerance = 1e-3)
  # 41.10: 10 premiums, benefit 50000
  expect_equal(premium(tb, "endowment", x = 40, n = 20, benefit = 50000,
                       premiumTerm = 10), 3065.28, tolerance = 0.05,
               scale = 1)
})

test_that("[SOA 7.24] expense loading of a whole life of 1,000,000 on (50), SULT", {
  # the solution divides the rounded A50 = 0.18931 by a50 = 17.0245
  expect_equal(premium(sult, "wholeLife", x = 50, benefit = 1e6), 11119.86,
               tolerance = 0.5, scale = 1)
  expect_equal(11800 - premium(sult, "wholeLife", x = 50, benefit = 1e6),
               680, tolerance = 0.5, scale = 1)
})

# --------------------------------------------------------------------------
# Gross premiums with expenses (expenseLoading)
# --------------------------------------------------------------------------

test_that("[F] 70.3 (SOA): whole life of 100000 on (35) with expenses, ILT", {
  # 10% of premium (beta), 25 per policy plus 2.50 per 1000 a year (gamma)
  ld <- expenseLoading(beta = 0.10, gamma = (25 + 250) / 1e5)
  expect_book(1000 * premium(ilt, "wholeLife", x = 35), 8.36, 2)
  # the book plugs in the rounded 1000 P35 = 8.36, i.e. G = (836 + 275) / 0.9;
  # with the unrounded P35 = 0.0083624 the premium is higher by
  # 1e5 * (P35 - 0.00836) / 0.9, about 0.27
  G <- premium(ilt, "wholeLife", x = 35, benefit = 1e5, expenses = ld)
  P <- premium(ilt, "wholeLife", x = 35, benefit = 1e5)
  expect_equal(G, (P + 275) / 0.9, tolerance = 1e-10)
  expect_equal(G - 1e5 * (P / 1e5 - 0.00836) / 0.9, 1234.44, tolerance = 0.005,
               scale = 1)
  expect_equal(G, 1234.44, tolerance = 0.3, scale = 1)
})

test_that("[F] 70.4: whole life of 1000 on (45): premiums and reserves, ILT", {
  ld <- expenseLoading(beta = 0.10, gamma = 3 / 1000)
  P <- premium(ilt, "wholeLife", x = 45, benefit = 1000)
  G <- premium(ilt, "wholeLife", x = 45, benefit = 1000, expenses = ld)
  # the book rounds a45 = 14.1121 and A45 = 0.20120
  expect_equal(P, 14.2573, tolerance = 5e-4, scale = 1)
  expect_equal(G, 19.1747, tolerance = 5e-4, scale = 1)
  expect_equal(G - P, 4.9174, tolerance = 5e-4, scale = 1)
  V <- reserve(ilt, "wholeLife", x = 45, benefit = 1000, t = 1)
  VG <- reserve(ilt, "wholeLife", x = 45, benefit = 1000, t = 1,
                expenses = ld, basis = "gross")
  expect_equal(V, 11.1606, tolerance = 5e-4, scale = 1)
  expect_equal(VG, 11.1661, tolerance = 6e-3, scale = 1)
  # expense reserve: exactly zero, the book's 0.00098 is rounding noise
  expect_equal(VG - V, 0, tolerance = 1e-10, scale = 1)
})

test_that("[SOA 6.19] gross premium and loss variance, whole life of 1 on (50), SULT", {
  # expenses 0.20 at the start of year 1 and 0.01 at the start of each
  # renewal year: gamma = 0.01 every year plus alpha = 0.19 at issue
  ld <- expenseLoading(alpha = 0.19, gamma = 0.01)
  expect_book(premium(sult, "wholeLife", x = 50, expenses = ld), 0.03228, 5)
  expect_book(lossVariance(sult, "wholeLife", x = 50, expenses = ld,
                           basis = "gross"), 0.033, 3)
})

test_that("[SOA 6.54] standard deviation of the loss, whole life of 200000 on (45), SULT", {
  # the solution rounds 2A45 = 0.03463 and A45 = 0.15161 (printed 25439)
  sdL <- sqrt(lossVariance(sult, "wholeLife", x = 45, benefit = 2e5))
  expect_equal(sdL, 25439, tolerance = 5e-4)
  # closest answer choice
  choices <- c(25440, 30440, 35440, 40440, 45440)
  expect_equal(choices[which.min(abs(choices - sdL))], 25440)
})

# --------------------------------------------------------------------------
# Net premium reserves
# --------------------------------------------------------------------------

test_that("[F] 47.1, 47.4 (SOA): whole life reserves at year 10, ILT", {
  expect_book(reserve(ilt, "wholeLife", x = 60, t = 10), 0.2311, 4)
  # Lottery Life: premiums net of 20% expenses, see the book
  P <- premium(ilt, "wholeLife", x = 25, benefit = 1000,
               expenses = expenseLoading(beta = 0.2)) * 0.2
  expect_book(P, 1.258, 3)
  expect_book(reserve(ilt, "wholeLife", x = 25, benefit = 1000 * 0.2, t = 10,
                      premium = 0.8 * P), 10.25, 2)
})

test_that("[F] 47.5: 20-year term on (75), 5V, ILT", {
  expect_book(premium(ilt, "term", x = 75, n = 20), 0.0805, 4)
  # printed 0.1678 comes from an arithmetic slip (see header); redoing the
  # book's own steps gives 0.639 - 0.0805 * 5.8163 = 0.1708
  expect_equal(reserve(ilt, "term", x = 75, n = 20, t = 5), 0.1708,
               tolerance = 5e-4, scale = 1)
})

test_that("[F] 47.6, 47.7: 20-year endowment on (60), 10V, ILT", {
  expect_book(premium(ilt, "endowment", x = 60, n = 20), 0.0408, 4)
  expect_book(premium(ilt, "endowment", x = 60, n = 20, premiumTerm = 15),
              0.04573, 5)
  # printed 0.5554 and 0.6347 use A_{70:10} = 0.8254 instead of 0.6254
  expect_equal(reserve(ilt, "endowment", x = 60, n = 20, t = 10),
               0.6254 - 0.0408 * 6.6185, tolerance = 5e-4, scale = 1)
  expect_equal(reserve(ilt, "endowment", x = 60, n = 20, premiumTerm = 15,
                       t = 10), 0.6254 - 0.04573 * 4.1708, tolerance = 2e-4,
               scale = 1)
})

test_that("[F] 47.8 (SOA): 3-year endowment of 10000 on (50), i = 3%", {
  qx <- c(0.00832, 0.00911, 0.01, 1)  # q52 and q53 do not affect the contract
  lx <- 1e5 * cumprod(c(1, 1 - qx))[1:4]
  tb <- new("actuarialtable", x = 50:53, lx = lx, interest = 0.03)
  V <- reserve(tb, "endowment", x = 50, n = 3, benefit = 1e4, t = 1:2)
  expect_book(V, c(3209, 6539), 0)
  # the book derives P = 3169.74 from the rounded 2V = 6539
  expect_book(premium(tb, "endowment", x = 50, n = 3, benefit = 1e4),
              3169.74, 0)
  expect_equal(lossVariance(tb, "endowment", x = 50, n = 3, benefit = 1e4,
                            premium = 3169.74), 453895, tolerance = 2,
               scale = 1)
})

test_that("[F] 47.9: 20-year deferred annuity-due on (55), 10V, ILT", {
  expect_book(premium(ilt, "annuity", x = 55, m = 20), 0.1293, 4)
  expect_book(reserve(ilt, "annuity", x = 55, m = 20, t = 10), 1.98, 2)
})

test_that("[F] 49.1: whole life on (60) with true quarterly premiums, 10V, UDD, ILT", {
  # the book rounds i / i(4) = 1.0223
  expect_equal(reserve(ilt, "wholeLife", x = 60, t = 10, premiumFrequency = 4),
               0.23419, tolerance = 2e-5, scale = 1)
})

test_that("[F] 52.2: 10-pay whole life of 2000 on (40), ILT", {
  # premium and 30V printed with slips (see header); checked against the
  # values the book's formulas give with the ILT
  P <- premium(ilt, "wholeLife", x = 40, benefit = 2000, premiumTerm = 10)
  expect_equal(P, 2000 * 0.16132 / 7.6966, tolerance = 2e-3, scale = 1)
  V1 <- reserve(ilt, "wholeLife", x = 40, benefit = 2000, premiumTerm = 10,
                t = 1)
  # forward recursion, as in the book, with q40 = 0.00278
  expect_equal(V1, (P * 1.06 - 2000 * 0.00278) / (1 - 0.00278),
               tolerance = 0.01, scale = 1)
  expect_book(reserve(ilt, "wholeLife", x = 40, benefit = 2000,
                      premiumTerm = 10, t = 30), 2000 * 0.51495, 2)
})

test_that("[F] 54.1: 20-year endowment on (50) at the fractional duration 10.7, ILT", {
  V <- reserve(ilt, "endowment", x = 50, n = 20, t = c(10, 11, 10.7))
  # the book rounds A_{50:20} and A_{60:10} to 5 decimals
  expect_equal(V[1:2], c(0.35537, 0.40234), tolerance = 2e-5, scale = 1)
  # UDD between integer ages: printed 0.39782 (intermediates rounded)
  expect_equal(V[3], 0.39782, tolerance = 2e-5, scale = 1)
  # the three methods agree at the fractional duration
  for (mt in c("retrospective", "recursive"))
    expect_equal(reserve(ilt, "endowment", x = 50, n = 20, t = 10.7,
                         method = mt), V[3], tolerance = 1e-10)
})

test_that("[SOA 7.8] select life (70): net premium policy value at year 1", {
  # q_[70]+k = (0.7 + 0.1 k) q_{70+k}, k = 0, 1, 2; SULT afterwards
  ages <- 70:max(sult@x)
  q <- qxt(sult, ages[-length(ages)], 1)
  q[1:3] <- q[1:3] * c(0.7, 0.8, 0.9)
  sel <- new("actuarialtable", x = ages, lx = 1e5 * cumprod(c(1, 1 - q)),
             interest = 0.05)
  expect_book(premium(sel, "wholeLife", x = 70, benefit = 1000), 35.168, 3)
  # prospective 29.85, retrospective 29.86 in the solution (rounding)
  for (mt in c("prospective", "retrospective", "recursive"))
    expect_equal(reserve(sel, "wholeLife", x = 70, benefit = 1000, t = 1,
                         premium = 35.168, method = mt), 29.855,
                 tolerance = 0.01, scale = 1)
})

test_that("[SOA 7.30] 10-pay whole life of 10000 on (25): E[L10] at 5% and 0%", {
  P <- premium(sult, "wholeLife", x = 25, benefit = 1e4, premiumTerm = 10)
  V5 <- reserve(sult, "wholeLife", x = 25, benefit = 1e4, premiumTerm = 10,
                t = 10)
  V0 <- reserve(sult, "wholeLife", x = 25, benefit = 1e4, premiumTerm = 10,
                t = 10, i = 0, premium = P)
  expect_equal(V5, 965.30, tolerance = 0.05, scale = 1)
  expect_equal(V0, 1e4, tolerance = 1e-8, scale = 1)
  expect_equal(V0 - V5, 9034.70, tolerance = 0.05, scale = 1)
})

# --------------------------------------------------------------------------
# Full preliminary term
# --------------------------------------------------------------------------

test_that("[SOA 7.13] FPT reserve of a 30-year endowment of 1000 on (40), SULT", {
  V <- reserve(sult, "endowment", x = 40, n = 30, benefit = 1000,
               t = c(0, 1, 10), basis = "fpt")
  expect_equal(V[1:2], c(0, 0))
  # renewal premium: net premium of a 29-year endowment on (41)
  expect_book(premium(sult, "endowment", x = 41, n = 29), 0.01622, 5)
  # 1000 [A_{50:20} - P a_{50:20}] = 180 (solution, rounded P = 0.01622)
  expect_equal(V[3], 180, tolerance = 0.5, scale = 1)
  expect_equal(V[3], 1000 * (0.38844 - 0.01622 * 12.8428), tolerance = 0.1,
               scale = 1)
})
