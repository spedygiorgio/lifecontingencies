library(testthat)
library(lifecontingencies)

context("premium(), reserve(), lossVariance() on mdt (#92) and on several lives (#91)")

data("soa08Act", package = "lifecontingencies", envir = environment())
data("sultAct", package = "lifecontingencies", envir = environment())

quietMdt <- function(df, name = "test") {
  out <- NULL
  utils::capture.output(out <- suppressMessages(new("mdt", name = name, table = df)))
  out
}

# --------------------------------------------------------------------------
# Multiple decrement tables
# --------------------------------------------------------------------------

test_that("[F] 69.1: premium of a 3-year term paying on one cause only", {
  # Finan (2014), Example 69.1: 20000 on cause 'doc' (the printed solution
  # uses that column), i = 10%: premium 1250
  m <- quietMdt(data.frame(x = 16:18, lx = c(20000, 17600, 14520),
                           da = c(1300, 1870, 2380), doc = c(1100, 1210, 1331)))
  expect_equal(premium(m, "term", x = 16, n = 3, i = 0.10, benefit = 20000,
                       decrementBenefits = c(doc = 1)), 1250)
  # by default every decrement pays the benefit
  expect_equal(premium(m, "term", x = 16, n = 3, i = 0.10),
               premium(m, "term", x = 16, n = 3, i = 0.10,
                       decrementBenefits = c(da = 1, doc = 1)))
})

test_that("[F] 69.2 (SOA): reserve 2V = 11.091, benefits 2000 and 1000", {
  # 4-year term on (40); the table starts at 41, so 2V is the reserve at
  # t = 1 of the remaining 3-year cover issued at 41; premium 34, v = 0.95
  m <- quietMdt(data.frame(x = 41:43, lx = c(800, 776, 752), d1 = 8, d2 = 16))
  i <- 1 / 0.95 - 1
  db <- c(d1 = 1, d2 = 0.5)
  expect_equal(round(reserve(m, "term", x = 41, n = 3, t = 1, i = i,
                             benefit = 2000, decrementBenefits = db,
                             premium = 34), 3), 11.091)
})

test_that("[F] 69.3 (SOA): E[1L | K(55) > 1] = 16.72", {
  q1 <- c(.002, .005, .008); q2 <- c(.02, .04, .06)
  l <- 100000 * cumprod(c(1, 1 - (q1 + q2)[1:2]))
  m <- quietMdt(data.frame(x = 55:57, lx = l, d1 = l * q1, d2 = l * q2))
  expect_equal(round(reserve(m, "term", x = 55, n = 3, t = 1, i = 0.06,
                             benefit = 2000,
                             decrementBenefits = c(d1 = 1, d2 = 0.5),
                             premium = 50), 2), 16.72)
})

test_that("a one-decrement mdt gives the results of the life table", {
  tb <- sultAct
  ages <- 20:100
  lx <- tb@lx[match(ages, tb@x)]
  md <- quietMdt(data.frame(x = ages, lx = lx, death = -diff(c(lx, 0))))
  for (pr in c("endowment", "term", "pureEndowment")) {
    expect_equal(premium(md, pr, x = 40, n = 20, i = 0.05, k = 4,
                         premiumFrequency = 12),
                 premium(tb, pr, x = 40, n = 20, k = 4, premiumFrequency = 12),
                 tolerance = 1e-10)
    expect_equal(reserve(md, pr, x = 40, n = 20, t = c(0, 7.5, 20), i = 0.05),
                 reserve(tb, pr, x = 40, n = 20, t = c(0, 7.5, 20)),
                 tolerance = 1e-10)
    expect_equal(lossVariance(md, pr, x = 40, n = 20, i = 0.05, t = c(0, 5)),
                 lossVariance(tb, pr, x = 40, n = 20, t = c(0, 5)),
                 tolerance = 1e-10)
  }
  expect_equal(premium(md, "annuity", x = 60, m = 5, n = 10, i = 0.05,
                       premiumTerm = 0),
               premium(tb, "annuity", x = 60, m = 5, n = 10, premiumTerm = 0),
               tolerance = 1e-10)
})

test_that("on an mdt premiums match Axn.mdt / axn.mdt and the methods agree", {
  valdez <- quietMdt(data.frame(
    x = 50:54, lx = c(4832555, 4821937, 4810206, 4797185, 4782737),
    heart = c(5168, 5363, 5618, 5929, 6277),
    accidents = c(1157, 1206, 1443, 1679, 2152),
    other = c(4293, 5162, 5960, 6840, 7631)))
  db <- c(heart = 1, accidents = 2)
  P <- premium(valdez, "term", x = 50, n = 4, i = 0.04, decrementBenefits = db)
  expect_equal(P, Axn.mdt(valdez, 50, 4, 0.04, c("heart", "accidents"), c(1, 2)) /
                 axn.mdt(valdez, 50, 4, 0.04), tolerance = 1e-12)
  ld <- expenseLoading(alpha = 0.01, beta = 0.05, gamma = 0.001)
  for (b in c("net", "gross", "zillmer")) {
    V <- sapply(c("prospective", "retrospective", "recursive"), function(mt)
      reserve(valdez, "endowment", x = 50, n = 4, t = c(0, 1, 2.5, 4),
              i = 0.04, k = 2, premiumFrequency = 4, expenses = ld, basis = b,
              decrementBenefits = db, method = mt))
    expect_equal(V[, 2], V[, 1], tolerance = 1e-10)
    expect_equal(V[, 3], V[, 1], tolerance = 1e-10)
  }
  expect_error(premium(valdez, "term", x = 50.5, n = 2, i = 0.04), "integer age")
  expect_error(premium(valdez, "term", x = 50, n = 2, i = 0.04,
                       decrementBenefits = c(cancer = 1)), "named")
  expect_error(premium(valdez, "term", x = 50, n = 2), "interest rate i is required")
})

test_that("lossVariance() on an mdt equals the variance of the loss by enumeration", {
  m <- quietMdt(data.frame(x = 41:43, lx = c(800, 776, 752), d1 = 8, d2 = 16))
  i <- 0.05; v <- 1 / (1 + i)
  db <- c(d1 = 1, d2 = 0)       # decrement 2 (e.g. lapse) pays nothing
  P <- premium(m, "term", x = 41, n = 3, i = i, decrementBenefits = db)
  lx <- c(800, 776, 752, 752 - 24)
  # outcomes: cause 1 in year k (pays 1 at k), cause 2 in year k, survival
  L1 <- v^(1:3) - P * cumsum(v^(0:2))
  L2 <- -P * cumsum(v^(0:2))
  L3 <- -P * sum(v^(0:2))
  pr1 <- rep(8, 3) / 800; pr2 <- rep(16, 3) / 800; pr3 <- lx[4] / 800
  EL <- sum(pr1 * L1) + sum(pr2 * L2) + pr3 * L3
  expect_equal(EL, 0, tolerance = 1e-12)
  VarL <- sum(pr1 * L1^2) + sum(pr2 * L2^2) + pr3 * L3^2
  expect_equal(lossVariance(m, "term", x = 41, n = 3, i = i,
                            decrementBenefits = db), VarL, tolerance = 1e-12)
})

# --------------------------------------------------------------------------
# Several lives: joint-life and last-survivor status
# --------------------------------------------------------------------------

test_that("one table in a list gives the single-life results", {
  tb <- soa08Act
  ld <- expenseLoading(alpha = 0.02, beta = 0.03, gamma = 0.001)
  expect_equal(premium(list(tb), "endowment", x = 40, n = 20, expenses = ld),
               premium(tb, "endowment", x = 40, n = 20, expenses = ld),
               tolerance = 1e-10)
  expect_equal(reserve(list(tb), "wholeLife", x = 40, t = c(0, 10, 25.5),
                       expenses = ld, basis = "gross", k = 12),
               reserve(tb, "wholeLife", x = 40, t = c(0, 10, 25.5),
                       expenses = ld, basis = "gross", k = 12),
               tolerance = 1e-10)
})

test_that("joint-life and last-survivor premiums match Axyzn / axyzn", {
  L <- list(soa08Act, soa08Act)
  for (st in c("joint", "last")) {
    A <- Axyzn(L, c(60, 65), i = 0.06, status = st)
    a <- axyzn(L, c(60, 65), i = 0.06, status = st)
    expect_equal(premium(L, "wholeLife", x = c(60, 65), status = st), A / a,
                 tolerance = 1e-10)
    expect_equal(premium(L, "annuity", x = c(60, 65), m = 5, status = st,
                         premiumTerm = 0),
                 axyzn(L, c(60, 65), m = 5, i = 0.06, status = st),
                 tolerance = 1e-10)
  }
  # joint + last = single(x) + single(y) for the insurance APVs (single premiums)
  sp <- function(obj, x, st = "joint") premium(obj, "term", x = x, n = 10,
                                                status = st, premiumTerm = 0)
  expect_equal(sp(L, c(60, 65), "joint") + sp(L, c(60, 65), "last"),
               sp(soa08Act, 60) + sp(soa08Act, 65), tolerance = 1e-10)
})

test_that("on several lives the three reserve methods agree", {
  L <- list(soa08Act, sultAct)
  ld <- expenseLoading(alpha = 0.02, beta = 0.03, beta1 = 0.2, gamma = 0.001)
  for (st in c("joint", "last"))
    for (b in c("net", "gross", "zillmer")) {
      V <- sapply(c("prospective", "retrospective", "recursive"), function(mt)
        reserve(L, "endowment", x = c(50, 55), n = 15, t = c(0, 3, 7.5, 15),
                i = 0.05, status = st, k = 4, premiumFrequency = 2,
                expenses = ld, basis = b, method = mt))
      expect_equal(V[, 2], V[, 1], tolerance = 1e-10)
      expect_equal(V[, 3], V[, 1], tolerance = 1e-10)
    }
  # FPT on a joint-life term insurance
  expect_equal(reserve(L, "term", x = c(50, 55), n = 10, t = 1, i = 0.05,
                       basis = "fpt"), 0)
  expect_error(premium(L, "term", x = 50, n = 10, i = 0.05), "one age")
  expect_error(premium(L, "term", x = c(50, 55), n = 10, i = 0.05,
                       status = "both"), "arg")
})
