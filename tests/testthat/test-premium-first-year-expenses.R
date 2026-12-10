library(testthat)
library(lifecontingencies)

context("First-year percent-of-premium expenses (expenseLoading(beta1 = ...))")

# Expenses proportional to the gross premium with a first-year rate (beta1)
# different from the renewal rate (beta), e.g. first-year commissions.
#
# Published examples reproduced below (answers printed in the sources):
# [F]   M. B. Finan, "A Reading of the Theory of Life Contingency Models:
#       A Preparation for Exam MLC/3L", Arkansas Tech University, 2011,
#       section 71.
# [SOA] Society of Actuaries, Exam FAM-L sample questions and solutions,
#       October 2022, questions 6.9, 6.34, 6.43, 6.56, 7.10, 7.19, 7.20.
#
# Mapping of the exam expense bases (sum insured S): first-year and renewal
# percentages of premium -> beta1 and beta; renewal per-policy and per-mille
# expenses e_r paid every year of the contract -> gamma = e_r / S; the excess
# e_1 - e_r of the first-year ones -> alpha = (e_1 - e_r) / S.
#
# Tolerances: the SOA solutions round SULT values to 4-5 decimals; each
# tolerance below is the effect of that rounding on the printed answer.

data("soa08Act", package = "lifecontingencies", envir = environment())
data("sultAct", package = "lifecontingencies", envir = environment())
sult <- sultAct

expect_book <- function(computed, published, tol) {
  expect_true(all(abs(computed - published) <= tol),
              info = paste0("computed ", signif(computed, 10),
                            ", published ", published))
}

# --------------------------------------------------------------------------
# API and backward compatibility
# --------------------------------------------------------------------------

test_that("beta1 defaults to beta and leaves premiums and reserves unchanged", {
  old <- expenseLoading(alpha = 0.04, beta = 0.05, gamma = 0.002)
  new <- expenseLoading(alpha = 0.04, beta = 0.05, gamma = 0.002, beta1 = 0.05)
  expect_equal(old$beta1, 0.05)
  expect_identical(premium(soa08Act, "endowment", x = 40, n = 20, expenses = old),
                   premium(soa08Act, "endowment", x = 40, n = 20, expenses = new))
  # objects built before beta1 existed (no beta1 element) still work
  legacy <- structure(list(alpha = 0.04, beta = 0.05, gamma = 0.002,
                           zillmer = 0.04), class = "expenseLoading")
  expect_equal(premium(soa08Act, "endowment", x = 40, n = 20, expenses = legacy),
               premium(soa08Act, "endowment", x = 40, n = 20, expenses = old))
  expect_equal(reserve(soa08Act, "endowment", x = 40, n = 20, t = 0:20,
                       expenses = legacy, basis = "gross"),
               reserve(soa08Act, "endowment", x = 40, n = 20, t = 0:20,
                       expenses = old, basis = "gross"))
  expect_output(print(legacy), "beta")
})

test_that("beta1 is validated", {
  expect_error(expenseLoading(beta1 = 1), "lower than 1")
  expect_error(expenseLoading(beta1 = -0.1), "non-negative")
  expect_error(expenseLoading(beta1 = c(0.1, 0.2)), "single numbers")
  expect_output(print(expenseLoading(beta = 0.05, beta1 = 0.5)), "beta1")
})

test_that("closed form: first-year extra cost on the first-year instalments", {
  ld <- expenseLoading(alpha = 0.01, beta = 0.03, beta1 = 0.35, gamma = 0.002)
  for (f in c(1, 4, 12)) {
    G <- premium(sult, "endowment", x = 40, n = 15, premiumFrequency = f,
                 expenses = ld)
    aP <- axn(sult, x = 40, n = 15, k = f)
    aP1 <- axn(sult, x = 40, n = 1, k = f)
    A <- AExn(sult, x = 40, n = 15)
    aN <- axn(sult, x = 40, n = 15)
    # equivalence principle with every flow written out
    expect_equal(G * aP, A + 0.01 + 0.002 * aN + 0.03 * G * aP +
                   (0.35 - 0.03) * G * aP1, tolerance = 1e-10)
  }
  # single premium: beta1 is the rate on that premium
  G0 <- premium(sult, "endowment", x = 40, n = 15, premiumTerm = 0,
                expenses = ld)
  expect_equal(G0 * (1 - 0.35), AExn(sult, x = 40, n = 15) + 0.01 +
                 0.002 * axn(sult, x = 40, n = 15), tolerance = 1e-10)
})

test_that("gross reserves with beta1: methods agree, start at -alpha, end at S", {
  ld <- expenseLoading(alpha = 0.01, beta = 0.03, beta1 = 0.30, gamma = 0.001)
  tt <- c(0, 0.5, 1, 3.25, 10)
  V <- sapply(c("prospective", "retrospective", "recursive"), function(mt)
    reserve(sult, "endowment", x = 40, n = 10, t = tt, premiumFrequency = 12,
            expenses = ld, basis = "gross", method = mt))
  expect_equal(V[, 1], V[, 2], tolerance = 1e-10)
  expect_equal(V[, 1], V[, 3], tolerance = 1e-10)
  expect_equal(unname(V[1, 1]), -0.01)
  expect_equal(unname(V[5, 1]), 1)
  # the net and Zillmer bases do not depend on beta1
  ld0 <- expenseLoading(alpha = 0.01, beta = 0.03, gamma = 0.001)
  for (b in c("net", "zillmer"))
    expect_equal(reserve(sult, "endowment", x = 40, n = 10, t = 0:10,
                         expenses = ld, basis = b),
                 reserve(sult, "endowment", x = 40, n = 10, t = 0:10,
                         expenses = ld0, basis = b))
  # the gross loss at issue has zero mean under the equivalence principle
  expect_true(is.finite(lossVariance(sult, "endowment", x = 40, n = 10,
                                     expenses = ld, basis = "gross")))
})

# --------------------------------------------------------------------------
# Finan, section 71 (Illustrative Life Table / constant mortality)
# --------------------------------------------------------------------------

test_that("[F] 71.1: expense policy fee of a whole life on (45), ILT", {
  # 40% / 10% of premium, 1.0 / 0.5 per 1000, 5.0 / 2.5 per policy, S = 1000.
  # The policy fee is the part of the gross premium due to per-policy expenses.
  withFee <- expenseLoading(alpha = (2.5 + 0.5) / 1000, beta = 0.10,
                            beta1 = 0.40, gamma = (2.5 + 0.5) / 1000)
  noFee <- expenseLoading(alpha = 0.5 / 1000, beta = 0.10, beta1 = 0.40,
                          gamma = 0.5 / 1000)
  fee <- premium(soa08Act, "wholeLife", x = 45, benefit = 1000,
                 expenses = withFee) -
    premium(soa08Act, "wholeLife", x = 45, benefit = 1000, expenses = noFee)
  expect_book(fee, 3.05, 0.005)
})

test_that("[F] 71.4 (SOA): whole life of 100000 with a_x = 10.8, i = 4%", {
  # constant survival probability chosen so that a-due_x = 10.8 at 4%
  p <- 1.04 * (1 - 1 / 10.8)
  tb <- new("lifetable", x = 0:300, lx = 1e12 * p^(0:300))
  expect_equal(axn(tb, x = 0, i = 0.04), 10.8, tolerance = 1e-8)
  # 50% / 4% of premium, 2.0 / 0.5 per 1000, 150 / 25 per policy
  ld <- expenseLoading(alpha = (150 - 25) / 1e5 + (2.0 - 0.5) / 1000,
                       beta = 0.04, beta1 = 0.50,
                       gamma = 25 / 1e5 + 0.5 / 1000)
  expect_book(premium(tb, "wholeLife", x = 0, i = 0.04, benefit = 1e5,
                      expenses = ld), 6009.95, 0.005)
})

# --------------------------------------------------------------------------
# SOA FAM-L sample questions, October 2022 (SULT, i = 5%)
# --------------------------------------------------------------------------

test_that("[SOA 6.9] 10-pay 20-year term of 100000 on (50)", {
  # commissions 40% / 10%, taxes 2%, maintenance 75 then 25 (20 years)
  ld <- expenseLoading(alpha = 50 / 1e5, beta = 0.12, beta1 = 0.42,
                       gamma = 25 / 1e5)
  expect_book(premium(sult, "term", x = 50, n = 20, premiumTerm = 10,
                      benefit = 1e5, expenses = ld), 646.86, 0.005)
})

test_that("[SOA 6.34] whole life on (61): benefit given a premium of 500", {
  ld <- expenseLoading(beta = 0.03, beta1 = 0.15)
  # no per-policy expenses: the gross premium is proportional to the benefit
  B <- 500 / premium(sult, "wholeLife", x = 61, expenses = ld)
  expect_book(B, 23294, 0.5)
})

test_that("[SOA 6.43] 5-pay 10-year term of 200000 on (30)", {
  # taxes 5%, commissions 30% / 10%, maintenance 8 then 4 per policy
  ld <- expenseLoading(alpha = 4 / 2e5, beta = 0.15, beta1 = 0.35,
                       gamma = 4 / 2e5)
  expect_equal(axn(sult, x = 30, n = 5), 4.5431, tolerance = 1e-5)
  # the solution rounds 200000 * A^1_{30:10} = 590.58 to 590:
  # 0.58 / 3.66 = 0.16 on the premium
  expect_book(premium(sult, "term", x = 30, n = 10, premiumTerm = 5,
                      benefit = 2e5, expenses = ld), 171.07, 0.2)
})

test_that("[SOA 6.56] 20-year endowment of 1000000 on (35)", {
  # 55% + 150 in year 1, 5% + 50 afterwards
  ld <- expenseLoading(alpha = 100 / 1e6, beta = 0.05, beta1 = 0.55,
                       gamma = 50 / 1e6)
  # A_{35:20} rounded to 5 decimals: 1e6 * 0.000005 / 11.87 = 0.42
  expect_book(premium(sult, "endowment", x = 35, n = 20, benefit = 1e6,
                      expenses = ld), 32053.20, 0.45)
})

test_that("[SOA 7.10] expense policy value at time 5, whole life on (45)", {
  # commissions 60% / 2%, administration 500 then 50
  ld <- expenseLoading(alpha = 450 / 1e5, beta = 0.02, beta1 = 0.60,
                       gamma = 50 / 1e5)
  G <- premium(sult, "wholeLife", x = 45, benefit = 1e5, expenses = ld)
  expect_book(G, 977.60, 0.005)
  Vg <- reserve(sult, "wholeLife", x = 45, t = 5, benefit = 1e5,
                expenses = ld, basis = "gross", premium = 977.60)
  Vn <- reserve(sult, "wholeLife", x = 45, t = 5, benefit = 1e5)
  # A50 and a50 rounded to 5 and 4 decimals: about 0.5 on the reserves
  expect_book(Vg, 3471.93, 0.5)
  expect_book(Vn, 4443.66, 0.5)
  expect_book(Vg - Vn, -972, 0.5)
})

test_that("[SOA 7.19] gross policy value just after the second premium", {
  # 300 + 50% of the first premium, 10% of renewal premiums
  ld <- expenseLoading(alpha = 300 / 1e5, beta = 0.10, beta1 = 0.50)
  G <- premium(sult, "wholeLife", x = 40, benefit = 1e5, expenses = ld)
  # printed G = 765.2347 from A40 = 0.12106 and a40 = 18.4578 (rounded)
  expect_book(G, 765.2347, 0.005)
  # reserve() at t = 1 is valued just before the premium due at 1:
  # add the premium net of its renewal expenses
  V <- reserve(sult, "wholeLife", x = 40, t = 1, benefit = 1e5,
               expenses = ld, basis = "gross") + (1 - 0.10) * G
  expect_book(V, 723, 0.5)
})

test_that("[SOA 7.20] gross premium minus FPT reserve at time 1, whole life on (35)", {
  # 30% + 300 in year 1, 4% + 30 afterwards, S = 1000
  ld <- expenseLoading(alpha = 270 / 1000, beta = 0.04, beta1 = 0.30,
                       gamma = 30 / 1000)
  G <- premium(sult, "wholeLife", x = 35, benefit = 1000, expenses = ld)
  expect_book(G, 52.12, 0.005)
  R <- reserve(sult, "wholeLife", x = 35, t = 1, benefit = 1000,
               expenses = ld, basis = "gross")
  S <- reserve(sult, "wholeLife", x = 35, t = 1, benefit = 1000, basis = "fpt")
  # the solution uses G rounded to 52.12: 0.002 * 18.88 = 0.04
  expect_book(R - S, -277.23, 0.05)
})
