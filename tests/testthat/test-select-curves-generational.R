library(testthat)
library(lifecontingencies)

context("Select tables, XTbML, rate curves, generational tables")

data("sultAct", package = "lifecontingencies", envir = environment())
data("soa08Act", package = "lifecontingencies", envir = environment())

# Standard Select Survival Model (Dickson, Hardy and Waters, 2013, 3.9)
mu <- function(a) 0.00022 + 2.7e-6 * 1.124^a
sssmQ <- function(ages) t(sapply(ages, function(a) sapply(0:1, function(j)
  1 - exp(-integrate(function(s) 0.9^(2 - s) * mu(a + s), j, j + 1)$value))))
sssm <- selectTable(20:80, sssmQ(20:80), sultAct, name = "SSSM")
xml <- system.file("extdata", "sssm-example.xml", package = "lifecontingencies")

# ---- select tables ---------------------------------------------------------

test_that("selectLife(): select rates, then the ultimate table", {
  l60 <- selectLife(sssm, 60)
  expect_s4_class(l60, "actuarialtable")
  expect_equal(l60@interest, 0.05)
  expect_equal(qxt(l60, 60:61, 1), sssm@selectQ[sssm@x == 60, ])
  # ultimate ages keep the survivors of the ultimate table
  expect_equal(l60@lx[l60@x >= 62], sultAct@lx[sultAct@x >= 62])
  # select lives are healthier: larger annuities, smaller insurances
  expect_gt(axn(l60, 60), axn(sultAct, 60))
  expect_lt(Axn(l60, 60), Axn(sultAct, 60))
  # [x]+2 is ultimate
  expect_equal(axn(l60, 62), axn(sultAct, 62))
  # select survival matches the integral of the select force
  expect_equal(pxt(l60, 60, 2),
               exp(-integrate(function(s) 0.9^(2 - s) * mu(60 + s), 0, 2)$value))
  # works with premiums and reserves
  expect_lt(premium(selectLife(sssm, 40), "term", 40, n = 20),
            premium(sultAct, "term", 40, n = 20))
  expect_error(selectLife(sssm, 90), "age at selection")
  expect_output(show(sssm), "select period: 2 years")
})

test_that("selectTable(): validation", {
  expect_error(selectTable(20:21, matrix(0.1, 3, 2), sultAct), "one row")
  expect_error(selectTable(20:21, matrix(2, 2, 2), sultAct), "\\[0, 1\\]")
  expect_error(selectTable(c(20, 22), matrix(0.1, 2, 2), sultAct), "consecutive")
  expect_error(selectTable(128:129, matrix(0.1, 2, 2), sultAct), "cover")
  one <- selectTable(20:30, rep(0.0001, 11), sultAct)
  expect_equal(ncol(one@selectQ), 1)
})

# ---- XTbML ---------------------------------------------------------------

test_that("readXTbML() reads a select and ultimate table", {
  st <- readXTbML(xml, interest = 0.05)
  expect_s4_class(st, "selecttable")
  expect_equal(st@x, 20:80)
  expect_equal(st@selectQ, sssm@selectQ, tolerance = 1e-9)
  expect_equal(qxt(st@ultimate, 20:129, 1), qxt(sultAct, 20:129, 1),
               tolerance = 1e-9)
  expect_equal(axn(selectLife(st, 60), 60), axn(selectLife(sssm, 60), 60),
               tolerance = 1e-8)
  raw <- readXTbML(xml, raw = TRUE)
  expect_equal(raw$name, "Standard Select Survival Model (example)")
  expect_equal(vapply(raw$tables, attr, character(1), "kind"),
               c("select", "ultimate"))
  expect_s4_class(readXTbML(xml), "selecttable")
})

test_that("readXTbML(): ultimate-only tables and scaling factor", {
  f <- tempfile(fileext = ".xml")
  writeLines(c('<XTbML version="1.0"><ContentClassification>',
               '<TableName>Toy</TableName></ContentClassification>',
               '<Table><MetaData><ScalingFactor>3</ScalingFactor></MetaData>',
               '<Values><Axis><Y t="0">100</Y><Y t="1">200</Y><Y t="2">500</Y>',
               '<Y t="3">1000</Y></Axis></Values></Table></XTbML>'), f)
  lt <- readXTbML(f, radix = 1000)
  expect_s4_class(lt, "lifetable")
  expect_equal(lt@x, 0:3)
  expect_equal(lt@lx, c(1000, 900, 720, 360))
  writeLines("<foo/>", f)
  expect_error(readXTbML(f), "not an XTbML")
})

# ---- rate curves ---------------------------------------------------------

sw <- smithWilson(c(1, 2, 5, 10, 20), c(0.030, 0.031, 0.029, 0.028, 0.027),
                  ufr = 0.033, alpha = 0.12)

test_that("Smith-Wilson: exact fit and convergence to the UFR", {
  expect_s3_class(sw, "rateCurve")
  expect_equal(sw(c(1, 2, 5, 10, 20)), c(0.030, 0.031, 0.029, 0.028, 0.027),
               tolerance = 1e-10)
  df <- function(t) (1 + sw(t))^(-t)
  expect_equal(df(150) / df(151) - 1, 0.033, tolerance = 1e-5)
  expect_true(is.finite(sw(0)))
  expect_output(print(sw), "Smith-Wilson")
  expect_error(smithWilson(c(1, 1), c(0.01, 0.02), ufr = 0.03), "increasing")
  expect_error(smithWilson(1:2, c(0.01, 0.02), ufr = 0.03, alpha = 0), "alpha")
})

test_that("rateCurve(): interpolation", {
  cv <- rateCurve(c(1, 5, 10), c(0.02, 0.03, 0.035))
  expect_equal(cv(c(1, 5, 10)), c(0.02, 0.03, 0.035))
  # flat forward: log discount factor linear between knots
  L <- function(t) t * log1p(cv(t))
  expect_equal(L(3), (L(1) + L(5)) / 2)
  lin <- rateCurve(c(1, 5, 10), c(0.02, 0.03, 0.035), method = "linear")
  expect_equal(lin(c(3, 20)), c(0.025, 0.035))
})

test_that("a flat curve reproduces the scalar interest rate", {
  flat <- rateCurve(c(1, 50), c(0.06, 0.06))
  tb <- soa08Act
  expect_equal(axn(tb, 65, 20, i = flat), axn(tb, 65, 20))
  expect_equal(axn(tb, 65, 20, k = 12, i = flat), axn(tb, 65, 20, k = 12))
  expect_equal(Axn(tb, 40, i = flat), Axn(tb, 40))
  expect_equal(AExn(tb, c(40, 50), 20, i = flat), AExn(tb, c(40, 50), 20))
  expect_equal(Exn(tb, 40, c(10, 20), i = flat), Exn(tb, 40, c(10, 20)))
  expect_equal(presentValue(c(1, 1), c(1, 2), flat), presentValue(c(1, 1), c(1, 2), 0.06))
  expect_equal(premium(tb, "endowment", 40, 20, i = flat), premium(tb, "endowment", 40, 20))
  expect_equal(reserve(tb, "endowment", 40, 20, t = 0:20, i = flat),
               reserve(tb, "endowment", 40, 20, t = 0:20), tolerance = 1e-10)
  expect_equal(reserve(tb, "wholeLife", 40, t = c(0, 3, 10), i = flat, basis = "fpt"),
               reserve(tb, "wholeLife", 40, t = c(0, 3, 10), basis = "fpt"),
               tolerance = 1e-10)
})

test_that("curves: valuation with forward rates and unsupported cases", {
  tb <- soa08Act
  # one-year annuity-certain-like check: Exn with a curve uses the spot rate
  expect_equal(Exn(tb, 40, 10, i = sw), pxt(tb, 40, 10) * (1 + sw(10))^(-10))
  # reserve at t: flows discounted with P(t + u) / P(t)
  df <- function(t) (1 + sw(t))^(-t)
  P <- premium(tb, "pureEndowment", 40, 20, i = sw, benefit = 1)
  expect_equal(reserve(tb, "pureEndowment", 40, 20, t = 20, i = sw), 1)
  V5 <- reserve(tb, "pureEndowment", 40, 20, t = 5, i = sw)
  manual <- pxt(tb, 45, 15) * df(20) / df(5) -
    P * sum(pxt(tb, 45, 0:14) * df(5 + 0:14) / df(5))
  expect_equal(V5, manual, tolerance = 1e-10)
  expect_equal(reserve(tb, "endowment", 40, 20, t = 0, i = sw), 0, tolerance = 1e-9)
  # retrospective/recursive reserves, lossVariance() and continuous values
  # accept a curve since issue #90 (see test-curves-reserves-moments.R);
  # Woolhouse still needs a single rate
  expect_error(axn(tb, 65, k = 12, woolhouse = TRUE, i = sw), "single interest")
  expect_error(Axn(tb, 65, i = sw, type = "ST"), "EV")
})

# ---- generational tables -------------------------------------------------

test_that("generationalTable(): improvement rates", {
  tb <- soa08Act
  g <- generationalTable(tb, 0.015, baseYear = 2020, birthYear = 1960)
  expect_s4_class(g, "actuarialtable")
  ages <- 30:90
  expect_equal(qxt(g, ages, 1), qxt(tb, ages, 1) * 0.985^(1960 + ages - 2020))
  expect_gt(axn(g, 65), axn(tb, 65))
  expect_equal(generationalTable(tb, 0, baseYear = 2020, birthYear = 1950)@lx, tb@lx)
  expect_equal(generationalTable(tb, 0.01, baseYear = 2020, year = 2020)@lx, tb@lx)
  per <- generationalTable(tb, 0.01, baseYear = 2020, year = 2030)
  expect_equal(qxt(per, ages, 1), qxt(tb, ages, 1) * 0.99^10)
  # a constant matrix of rates equals the scalar case
  M <- matrix(0.015, length(tb@x), 2, dimnames = list(NULL, c(2021, 2022)))
  expect_equal(generationalTable(tb, M, 2020, birthYear = 1960)@lx, g@lx)
  # earlier years undo the improvement
  old <- generationalTable(tb, 0.015, baseYear = 2020, year = 2010)
  expect_equal(qxt(old, 50, 1), qxt(tb, 50, 1) / 0.985^10)
  expect_error(generationalTable(tb, 0.01, 2020), "exactly one")
  expect_error(generationalTable(tb, c(0.01, 0.02), 2020, birthYear = 1960), "length")
})

test_that("cohortTable(): diagonal of projected rates", {
  ages <- 60:100; years <- 2020:2070
  m <- outer(ages, years, function(a, y) 0.00005 * exp(0.095 * a) * 0.985^(y - 2020))
  dimnames(m) <- list(ages, years)
  coh <- cohortTable(m, birthYear = 1960, type = "mx", interest = 0.02)
  expect_s4_class(coh, "actuarialtable")
  expect_equal(qxt(coh, 60:99, 1),
               1 - exp(-m[cbind(1:40, match(1960 + 60:99, years))]))
  qcoh <- cohortTable(1 - exp(-m), birthYear = 1960)
  expect_equal(qcoh@lx, coh@lx)
  expect_warning(cohortTable(m, birthYear = 1950), "outside")
  expect_error(cohortTable(unname(m), 1960), "row names")
})
