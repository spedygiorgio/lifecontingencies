library(testthat)
library(lifecontingencies)

context("Minor residuals: supplied ages of an mdt, Iaxn variates")

data("soa08Act", package = "lifecontingencies", envir = environment())

quietMdt <- function(df) {
  out <- NULL
  utils::capture.output(out <- suppressMessages(new("mdt", name = "t", table = df)))
  out
}

valdezDf <- data.frame(
  x = 50:54, lx = c(4832555, 4821937, 4810206, 4797185, 4782737),
  heart = c(5168, 5363, 5618, 5929, 6277),
  accidents = c(1157, 1206, 1443, 1679, 2152),
  other = c(4293, 5162, 5960, 6840, 7631))

test_that("independentRatesFromMdt() defaults to the ages supplied", {
  m <- quietMdt(valdezDf)
  expect_equal(attr(m@table, "suppliedAges"), 50:54)
  # the table is completed down to 0 and up to 55, but the default skips
  # those synthetic ages
  expect_true(min(m@table$x) == 0 && max(m@table$x) == 55)
  r <- independentRatesFromMdt(m)
  expect_equal(rownames(r), as.character(50:54))
  expect_equal(r, independentRatesFromMdt(m, x = 50:54))
  # a table given from age 0 (no x column) keeps every age but the last
  m0 <- quietMdt(data.frame(d1 = c(150, 160, 160), d2 = c(50, 75, 85)))
  expect_equal(rownames(independentRatesFromMdt(m0)),
               as.character(head(m0@table$x, -1)))
})

test_that("mdt objects saved before 1.6.4 keep the old default", {
  m <- quietMdt(valdezDf)
  old <- m
  attr(old@table, "suppliedAges") <- NULL  # as an object saved with an older version
  r <- independentRatesFromMdt(old)
  expect_equal(rownames(r), as.character(head(m@table$x, -1)))
})

test_that("Iaxn variates: unbiased and consistent with Iaxn()", {
  set.seed(42)
  sims <- rLifeContingencies(n = 20000, lifecontingency = "Iaxn",
                             object = soa08Act, x = 60, t = 10, m = 2)
  apv <- Iaxn(soa08Act, x = 60, n = 10, m = 2)
  expect_gt(t.test(sims, mu = apv)$p.value, 0.001)
  # exact check of the payoff: death in year K + 1 after 60
  pv <- lifecontingencies:::.fIaxnVec(60 + c(0, 2, 3, 20), y = 60, n = 10,
                                      i = 0.06, m = 2)
  v <- 1 / 1.06
  expect_equal(pv, c(0, 1 * v^2, 1 * v^2 + 2 * v^3,
                     sum((1:10) * v^(2 + 0:9))))
  # second moment by enumeration agrees with the simulation
  K <- 0:60
  pK <- pxt(soa08Act, 60, K) * qxt(soa08Act, 60 + K, 1)
  pK[is.na(pK)] <- 0
  m2 <- sum(pK * lifecontingencies:::.fIaxnVec(60 + K, 60, 10, 0.06, 2)^2)
  expect_equal(mean(sims^2), m2, tolerance = 0.03)
  # the exact expectation by enumeration equals Iaxn()
  expect_equal(sum(pK * lifecontingencies:::.fIaxnVec(60 + K, 60, 10, 0.06, 2)),
               apv, tolerance = 1e-10)
  expect_length(Iaxn(soa08Act, 60, 10, type = "ST"), 1)
  expect_error(rLifeContingencies(10, "Iaxn", soa08Act, 60, 10, k = 2), "k = 1")
})
