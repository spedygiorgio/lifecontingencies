library(testthat)
library(lifecontingencies)

context("SOA FAM-L sample questions on the 1.6.4 features (#94)")

# Society of Actuaries, Exam FAM-L sample questions and solutions, October
# 2022 (SULT, i = 5%). The questions below exercise the features added in
# 1.6.4: select tables (selectTable/selectLife), extra mortality
# (adjustTable), continuous benefits and m-thly premiums under UDD,
# Woolhouse, gross premiums with expenses, loss variance and policy values.
# The solutions round SULT values to 4-5 decimals: the tolerance is the
# effect of that rounding on the printed answer.
#
# Not reproduced: 4.5 and 6.45 (percentiles of the present value, not a
# package function); 7.9 and 7.33 (reserves of semi-continuous contracts:
# reserve() pays death benefits at the end of the 1/k-th of year).

data("sultAct", package = "lifecontingencies", envir = environment())
sult <- sultAct

expect_book <- function(computed, published, tol) {
  expect_true(all(abs(computed - published) <= tol),
              info = paste0("computed ", signif(computed, 10),
                            ", published ", published))
}

test_that("[SOA 4.19] one-year select period at 80% of the SULT, whole life on [80]", {
  q80 <- qxt(sult, 80, 1)
  st <- selectTable(80, 0.8 * q80, sult)
  A <- Axn(selectLife(st, 80), 80, i = 0.05)
  expect_book(1e5 * A, 59051, 0.5)
})

test_that("[SOA 5.5] annuity-due of 100 with an extra force of 0.05 at age 45", {
  extra <- ifelse(sult@x == 45, 0.05, 0)
  tb <- adjustTable(sult, addForce = extra)
  # printed 17.00 from a46 = 17.6706 (4 decimals)
  expect_book(100 * axn(tb, 45), 1700, 0.5)
})

test_that("[SOA 6.22] monthly net premium, continuous whole life of 100000 on (45)", {
  # death benefit at the moment of death (k = Inf, UDD), 20 years of monthly
  # premiums (exact monthly annuity under UDD)
  P <- premium(sult, "wholeLife", x = 45, benefit = 1e5, k = Inf,
               premiumTerm = 20, premiumFrequency = 12)
  expect_book(P / 12, 102.41, 0.005)
})

test_that("[SOA 6.49] monthly gross premium, continuous whole life of 100000 on (40)", {
  # initial expense 200, 4% of every premium
  ld <- expenseLoading(alpha = 200 / 1e5, beta = 0.04)
  G <- premium(sult, "wholeLife", x = 40, benefit = 1e5, k = Inf,
               premiumTerm = 20, premiumFrequency = 12, expenses = ld)
  expect_book(G, 1033.92, 0.05)
  expect_book(G / 12, 86.16, 0.005)
})

test_that("[SOA 6.25] deferred monthly annuity valued with Woolhouse", {
  # 1000 a month from 65 (issued at 55), annual premiums for 10 years,
  # 300 a year of expenses for life, expected loss at issue -800.
  # The solution uses the two-term Woolhouse formula a(12) = a - 11/24;
  # axn(woolhouse = TRUE) also has the third term in (delta + mu).
  a65 <- axn(sult, 65)
  EPV <- 12000 * Exn(sult, 55, 10) * (a65 - 11 / 24) + 300 * axn(sult, 55)
  expect_book(EPV, 98042.83, 1)
  expect_book((EPV + 800) / axn(sult, 55, 10), 12326, 0.5)
  # third Woolhouse term, with mu_65 estimated from p64 and p65
  mu65 <- -(log(pxt(sult, 64, 1)) + log(pxt(sult, 65, 1))) / 2
  expect_equal(axn(sult, 65, k = 12, woolhouse = TRUE),
               a65 - 11 / 24 - 143 / 1728 * (log(1.05) + mu65), tolerance = 1e-10)
})

test_that("[SOA 6.54] standard deviation of the loss of a whole life of 200000 on (45)", {
  sdL <- sqrt(lossVariance(sult, "wholeLife", x = 45, benefit = 2e5))
  # the solution rounds 2A45 to 0.03463: +-5e-6 moves the result by about 3
  expect_book(sdL, 25439, 3)
})

test_that("[SOA 7.8] policy value at time 1 for a life selected at 70", {
  # q_[70]+k = (0.7 + 0.1 k) q_70+k for k = 0, 1, 2; whole life of 1000,
  # net premium 35.168
  qsel <- (0.7 + 0.1 * (0:2)) * qxt(sult, 70:72, 1)
  st <- selectTable(70, matrix(qsel, nrow = 1), sult)
  tb <- selectLife(st, 70, interest = 0.05)
  V <- sapply(c("prospective", "recursive"), function(mt)
    reserve(tb, "wholeLife", x = 70, t = 1, benefit = 1000,
            premium = 35.168, method = mt))
  # printed 29.85 (prospective, rounded A71 and a71) and 29.86 (recursive)
  expect_book(V, 29.86, 0.015)
  expect_book(premium(tb, "wholeLife", x = 70, benefit = 1000), 35.168, 0.0005)
})
