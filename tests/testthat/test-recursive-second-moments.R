## Recursive reserves with fractional payments and non-integer t, second
## moments (A2xn, AE2xn, a2xn) and Hattendorf's variance of the loss.

data(soa08Act)
tb <- soa08Act
load <- expenseLoading(alpha = 0.04, beta = 0.05, gamma = 0.002)
methods3 <- c("prospective", "retrospective", "recursive")

reserves3 <- function(...)
  sapply(methods3, function(mt) reserve(tb, method = mt, ...))

test_that("the three methods agree with k > 1, fractional premiums and any t", {
  cases <- list(
    list("endowment", x = 40, n = 20, k = 4, premiumFrequency = 12),
    list("term", x = 35, n = 25, k = 12, premiumFrequency = 2),
    list("wholeLife", x = 40, premiumTerm = 10, k = 12, premiumFrequency = 4),
    list("pureEndowment", x = 30, n = 15, premiumFrequency = 4),
    list("annuity", x = 40, m = 5, n = 10, k = 12, payment = "arrears",
         premiumTerm = 5, premiumFrequency = 12),
    list("annuity", x = 60, k = 4, premiumTerm = 0))
  for (cs in cases) for (b in c("net", "gross", "zillmer")) {
    tt <- c(0, 0.3, 1, 2.5, 4.99, 5, 7.25, 9.5)
    r <- do.call(reserves3, c(cs, list(t = tt, benefit = 1000,
                                       expenses = load, basis = b)))
    expect_equal(r[, "retrospective"], r[, "prospective"], tolerance = 1e-8,
                 info = paste(cs[[1]], b))
    expect_equal(r[, "recursive"], r[, "prospective"], tolerance = 1e-8,
                 info = paste(cs[[1]], b))
  }
})

test_that("at payment dates the reserve equals the composition of APVs", {
  # monthly premiums, quarterly death benefits: t on both payment grids
  P <- premium(tb, "endowment", x = 40, n = 20, k = 4, premiumFrequency = 12)
  for (s in c(1, 3.5, 10.25)) {
    direct <- AExn(tb, x = 40 + s, n = 20 - s, k = 4) -
      P * axn(tb, x = 40 + s, n = 20 - s, k = 12)
    expect_equal(reserve(tb, "endowment", x = 40, n = 20, t = s, k = 4,
                         premiumFrequency = 12, method = "recursive"),
                 direct, tolerance = 1e-9)
  }
})

test_that("the recursion starts from the acquisition cost on the gross basis", {
  expect_equal(reserve(tb, "endowment", x = 40, n = 20, t = 0, benefit = 1000,
                       expenses = load, basis = "gross", method = "recursive"),
               -40)
  # with a non-equivalence premium the recursion equals the retrospective
  r <- reserves3("endowment", x = 40, n = 20, t = c(3, 7.5), benefit = 1000,
                 premium = 60, k = 12, premiumFrequency = 12)
  expect_equal(r[, "recursive"], r[, "retrospective"], tolerance = 1e-8)
  expect_false(isTRUE(all.equal(r[, "recursive"], r[, "prospective"])))
})

test_that("second moments of insurances use the doubled force of interest", {
  i2 <- 1.06^2 - 1
  expect_equal(A2xn(tb, 50), Axn(tb, 50, i = i2), tolerance = 1e-12)
  expect_equal(A2xn(tb, 50, 10, k = 12), Axn(tb, 50, 10, i = i2, k = 12),
               tolerance = 1e-12)
  expect_equal(AE2xn(tb, c(30, 40), 20), AExn(tb, c(30, 40), 20, i = i2),
               tolerance = 1e-12)
  expect_error(AE2xn(tb, 40), "term n")
})

test_that("a2xn agrees with (2A - A^2) / d^2 for immediate-start annuities", {
  d <- 0.06 / 1.06
  expect_equal(a2xn(tb, 65) - axn(tb, 65)^2,
               (A2xn(tb, 65) - Axn(tb, 65)^2) / d^2, tolerance = 1e-9)
  expect_equal(a2xn(tb, 65, 10) - axn(tb, 65, 10)^2,
               (AE2xn(tb, 65, 10) - AExn(tb, 65, 10)^2) / d^2,
               tolerance = 1e-9)
  # vectorised over x
  expect_equal(a2xn(tb, c(60, 70), 10), c(a2xn(tb, 60, 10), a2xn(tb, 70, 10)))
  expect_equal(a2xn(tb, 50, 0), 0)
})

test_that("a2xn matches a brute-force enumeration for deferred annuities", {
  x <- 50; m <- 10; n <- 5; k <- 4; v <- 1 / 1.06
  for (pay in c("advance", "arrears")) {
    times <- m + (0:(n * k - 1)) / k + if (pay == "arrears") 1 / k else 0
    S <- pxt(tb, x, times)
    probLast <- S - c(S[-1], 0)
    EY2 <- sum(probLast * cumsum(v^times / k)^2)
    expect_equal(a2xn(tb, x, n, m = m, k = k, payment = pay), EY2)
    # the mean from the same enumeration is axn
    expect_equal(sum(probLast * cumsum(v^times / k)),
                 axn(tb, x, n, m = m, k = k, payment = pay), tolerance = 1e-10)
  }
})

test_that("Hattendorf's variance matches the closed forms", {
  d <- 0.06 / 1.06
  P <- premium(tb, "wholeLife", x = 40)
  expect_equal(lossVariance(tb, "wholeLife", x = 40, t = 0),
               (1 + P / d)^2 * (A2xn(tb, 40) - Axn(tb, 40)^2),
               tolerance = 1e-8)
  P <- premium(tb, "endowment", x = 40, n = 20)
  expect_equal(lossVariance(tb, "endowment", x = 40, n = 20, t = 0),
               (1 + P / d)^2 * (AE2xn(tb, 40, 20) - AExn(tb, 40, 20)^2),
               tolerance = 1e-8)
  # single-premium deferred annuity: the loss variance is Var(Y)
  for (pay in c("advance", "arrears"))
    expect_equal(lossVariance(tb, "annuity", x = 50, m = 10, n = 15, k = 12,
                              payment = pay, premiumTerm = 0, t = 0),
                 a2xn(tb, 50, 15, m = 10, k = 12, payment = pay) -
                   axn(tb, 50, 15, m = 10, k = 12, payment = pay)^2,
                 tolerance = 1e-8)
})

test_that("Hattendorf's variance matches an enumeration at a fractional t", {
  x <- 40; n <- 20; S <- 1000; s0 <- 3.5; v <- 1 / 1.06
  P <- premium(tb, "term", x = x, n = n, k = 12, premiumFrequency = 12,
               benefit = S)
  tt <- seq(s0, n, by = 1 / 12)
  Sv <- pxt(tb, x, tt) / pxt(tb, x, s0)
  probs <- Sv[-length(Sv)] - Sv[-1]
  L <- vapply(seq_along(probs), function(j)
    S * v^(tt[j + 1] - s0) - P / 12 * sum(v^(tt[1:j] - s0)), numeric(1))
  Ls <- -P / 12 * sum(v^(tt[-length(tt)] - s0))
  pS <- Sv[length(Sv)]
  EL <- sum(probs * L) + pS * Ls
  VL <- sum(probs * L^2) + pS * Ls^2 - EL^2
  expect_equal(lossVariance(tb, "term", x = x, n = n, t = s0, k = 12,
                            premiumFrequency = 12, benefit = S), VL,
               tolerance = 1e-8)
  expect_equal(reserve(tb, "term", x = x, n = n, t = s0, k = 12,
                       premiumFrequency = 12, benefit = S), EL,
               tolerance = 1e-8)
  expect_equal(lossVariance(tb, "term", x = x, n = n, t = n, benefit = S), 0)
})
