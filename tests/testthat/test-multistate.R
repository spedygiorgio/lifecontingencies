## Discrete-time multi-state models (issue #93). The model is stored in a
## markovchainList of the optional markovchain package.

library(testthat)
library(lifecontingencies)

quietMdt <- function(name, table) {
  capture.output(out <- new("mdt", name = name, table = table))
  out
}

ages <- 40:59
# mdt from annual decrement probabilities
mdtFromProbs <- function(q, name) {
  lx <- 1e6 * cumprod(c(1, 1 - rowSums(q)))[seq_along(ages)]
  quietMdt(name, data.frame(x = ages, lx = lx, q * lx))
}
healthyQ <- cbind(dead = 0.001 * 1.09^(ages - 40),
                  disability = 0.003 * 1.10^(ages - 40))
disabledQ <- function(recovery)
  cbind(dead = 0.01 * 1.07^(ages - 40), recovery = recovery)
healthyMdt <- mdtFromProbs(healthyQ, "healthy")
destinations <- list(healthy = c(disability = "disabled"),
                     disabled = c(recovery = "healthy"))

if (!requireNamespace("markovchain", quietly = TRUE)) {

  test_that("markovchain missing: the functions stop with a clear message", {
    msg <- "requires the optional 'markovchain' package"
    expect_error(mdtToMarkovchainList(list(healthy = healthyMdt)), msg)
    expect_error(tpxij(NULL, 40), msg)
    expect_error(apvMultistate(NULL, 40, i = 0.03), msg)
    expect_error(reserveMultistate(NULL, 40, i = 0.03), msg)
  })

} else {

  model <- function(recovery)
    mdtToMarkovchainList(
      list(healthy = healthyMdt,
           disabled = mdtFromProbs(disabledQ(recovery), "disabled")),
      to = destinations)
  noRecovery <- model(0)
  recovery <- model(0.1)

  # chain from a list of matrices, one for each age from x on
  chainOf <- function(P, states, x = 0)
    new("markovchainList", name = "test",
        markovchains = lapply(seq_along(P), function(h)
          new("markovchain", name = as.character(x + h - 1),
              transitionMatrix = matrix(P[[h]], length(states), byrow = TRUE,
                                        dimnames = list(states, states)))))

  test_that("mdtToMarkovchainList() reads the probabilities of the tables", {
    expect_s4_class(recovery, "markovchainList")
    expect_equal(vapply(recovery@markovchains, function(m) m@name, ""),
                 as.character(ages))
    P <- recovery[[6]]@transitionMatrix     # age 45
    expect_equal(rownames(P), c("healthy", "disabled", "dead"))
    expect_equal(P["healthy", ],
                 c(healthy = 1 - sum(healthyQ[6, ]),
                   disabled = healthyQ[[6, "disability"]],
                   dead = healthyQ[[6, "dead"]]))
    expect_equal(P["disabled", "healthy"], 0.1)
    expect_equal(P["dead", ], c(healthy = 0, disabled = 0, dead = 1))
  })

  test_that("decrements lead by default to the state with their name", {
    byName <- mdtToMarkovchainList(list(healthy = healthyMdt), ages = 40:44)
    expect_length(byName@markovchains, 5)
    expect_equal(byName[[1]]@states, c("healthy", "dead", "disability"))
    # two decrements to the same state are summed
    merged <- mdtToMarkovchainList(list(healthy = healthyMdt),
      to = list(healthy = c(dead = "out", disability = "out")))
    expect_equal(merged[[1]]@transitionMatrix["healthy", "out"],
                 sum(healthyQ[1, ]))
  })

  test_that("without recovery the results are those of the mdt", {
    x <- 40; n <- 20; i <- 0.03
    expect_equal(tpxij(noRecovery, x, 0:n, "healthy", "healthy"),
                 sapply(0:n, function(t) pxt(healthyMdt, x, t)))
    benefits <- matrix(c(1000, 500), 1,
                       dimnames = list("healthy", c("dead", "disabled")))
    multiples <- c(dead = 1, disability = 0.5)
    apv <- apvMultistate(noRecovery, x, n, i, transitionBenefits = benefits)
    expect_equal(apv, 1000 * Axn.mdt(healthyMdt, x = x, n = n, i = i,
                                     decrement = names(multiples),
                                     benefits = unname(multiples)))
    annuity <- apvMultistate(noRecovery, x, n, i,
                             stateBenefits = c(healthy = 1))
    expect_equal(annuity, axn.mdt(healthyMdt, x = x, n = n, i = i))
    expect_equal(apv / annuity,
                 premium(healthyMdt, "term", x = x, n = n, i = i,
                         benefit = 1000, decrementBenefits = multiples))
    expect_equal(
      unname(reserveMultistate(noRecovery, x, n, t = 1:19, i = i,
                               transitionBenefits = benefits,
                               premiumTerm = 10)[, "healthy"]),
      reserve(healthyMdt, "term", x = x, n = n, t = 1:19, i = i,
              benefit = 1000, premiumTerm = 10,
              decrementBenefits = multiples))
  })

  test_that("rate curves are accepted, as in reserve()", {
    curve <- function(t) 0.02 + 0.001 * t
    benefits <- matrix(1000, 1, 1, dimnames = list("healthy", "dead"))
    expect_equal(
      unname(reserveMultistate(noRecovery, 40, 20, t = 1:19, i = curve,
                               transitionBenefits = benefits)[, "healthy"]),
      reserve(healthyMdt, "term", x = 40, n = 20, t = 1:19, i = curve,
              benefit = 1000, decrementBenefits = c(dead = 1)))
  })

  test_that("with recovery the recursion equals the sum over the payments", {
    n <- 20; v <- 1 / 1.03
    p <- tpxij(recovery, 40, 0:(n - 1), "healthy", "disabled")
    expect_equal(apvMultistate(recovery, 40, i = 0.03,
                               stateBenefits = c(disabled = 12000)),
                 12000 * sum(v^(0:(n - 1)) * p))
    V <- reserveMultistate(recovery, 40, n, i = 0.03,
                           stateBenefits = c(disabled = 12000))
    expect_equal(dim(V), c(21L, 3L))
    expect_equal(V["0", "healthy"], 0)
    expect_equal(unname(V["20", ]), c(0, 0, 0))
    expect_equal(V["19", "disabled"], 12000)
    # without premiums the reserve at inception is the value of the benefits
    expect_equal(reserveMultistate(recovery, 40, n, t = 0, i = 0.03,
                                   stateBenefits = c(disabled = 12000),
                                   premium = 0)[[1, "disabled"]],
                 apvMultistate(recovery, 40, n, 0.03,
                               stateBenefits = c(disabled = 12000),
                               from = "disabled"))
  })

  test_that("the result can be simulated by rmarkovchain()", {
    set.seed(93)
    sim <- markovchain::rmarkovchain(20000, recovery, t0 = "healthy",
                                     what = "matrix")
    p <- tpxij(recovery, 40, 20, "healthy")
    freq <- table(factor(sim[, 20], levels = names(p))) / nrow(sim)
    expect_true(all(abs(freq - p) < 4 * sqrt(p * (1 - p) / nrow(sim))))
  })

  # Source: M. B. Finan, "A Reading of the Theory of Life Contingency Models:
  # A Preparation for Exam MLC/3L", sections 74 and 75. Values compared at the
  # number of decimals printed in the book.
  expect_book <- function(computed, published, digits)
    expect_true(all(abs(computed - published) <= 0.5 * 10^(-digits) + 1e-9))

  ccrc <- chainOf(list(c(0.7, 0.2, 0.1, 0.1, 0.6, 0.3, 0, 0, 1),
                       c(0.5, 0.3, 0.2, 0.0, 0.4, 0.6, 0, 0, 1),
                       c(0.3, 0.2, 0.5, 0.0, 0.2, 0.8, 0, 0, 1),
                       c(0, 0, 1, 0, 0, 1, 0, 0, 1)),
                  c("independent", "healthCenter", "gone"))

  test_that("Finan Example 74.3: two- and four-year probabilities", {
    expect_equal(unname(tpxij(ccrc, 0, 2)),
                 matrix(c(0.35, 0.29, 0.36, 0.05, 0.27, 0.68, 0, 0, 1), 3,
                        byrow = TRUE))
    expect_equal(tpxij(ccrc, 0, 4, to = "gone"),
                 c(independent = 1, healthCenter = 1, gone = 1))
  })

  test_that("Finan Example 74.4: deaths among 100 lives in two years", {
    m <- chainOf(rep(list(c(0.7, 0.2, 0.1, 0.1, 0.65, 0.25, 0, 0, 1)), 2),
                 c("healthy", "disabled", "dead"))
    p <- tpxij(m, 0, 2, "healthy")
    expect_equal(unname(p), c(0.51, 0.27, 0.22))
    expect_book(100 * p[["dead"]] * (1 - p[["dead"]]), 17.16, 2)
  })

  test_that("Finan Example 75.2: death benefit for a disabled life", {
    st <- c("active", "disabled", "withdrawn", "dead")
    m <- chainOf(rep(list(c(0.4, 0.2, 0.3, 0.1, 0.2, 0.5, 0, 0.3,
                            0, 0, 1, 0, 0, 0, 0, 1)), 3), st)
    B <- matrix(1000, 2, 1, dimnames = list(c("active", "disabled"), "dead"))
    expect_book(apvMultistate(m, 1, 2, 0.05, transitionBenefits = B,
                              from = "disabled"), 439.91, 2)
  })

  test_that("Finan Example 75.3: premiums while in independent living", {
    expect_book(apvMultistate(ccrc, 0, 4, 0.25,
                              stateBenefits = c(independent = 1)), 1.8378, 4)
  })

  test_that("Finan Example 75.4: last-survivor term insurance", {
    st <- c("both", "wife", "husband", "none")
    m <- chainOf(rep(list(c(0.95, 0.02, 0.02, 0.01, 0, 0.9, 0, 0.1,
                            0, 0, 0.85, 0.15, 0, 0, 0, 1)), 2), st, x = 60)
    B <- matrix(100, 3, 1, dimnames = list(st[1:3], "none"))
    premiums <- apvMultistate(m, 60, 2, 0.05,
      stateBenefits = c(both = 1, wife = 1, husband = 1))
    benefits <- apvMultistate(m, 60, 2, 0.05, transitionBenefits = B)
    expect_book(premiums, 1.943, 3)
    # the book prints 2.270, that is 2.27 (exact value 2.2676), and carries
    # the rounding into the premium 1.1683 (exact value 1.1671)
    expect_book(benefits, 2.27, 2)
    expect_equal(benefits / premiums, 1.1683, tolerance = 2e-3)
    V <- reserveMultistate(m, 60, 2, i = 0.05, transitionBenefits = B,
                           premiumStates = st[1:3])
    expect_equal(V["0", "both"], 0)
  })

  test_that("Finan Example 75.5: driver reclassification reserve", {
    Q <- lapply(0:4, function(n)
      c(0.7, 0.3, 0.4, 0.6) + c(0.1, -0.1, -0.2, 0.2) / (n + 1))
    m <- chainOf(Q, c("preferred", "standard"))
    cost <- lapply(0:1, function(k)
      matrix(10 * 1.1^k, 1, 1, dimnames = list("standard", "preferred")))
    premium <- apvMultistate(m, 3, 2, 0.15, transitionBenefits = cost,
                             from = "standard") /
      apvMultistate(m, 3, 2, 0.15, stateBenefits = c(standard = 1),
                    from = "standard")
    expect_book(premium, 3.1879, 4)
    V <- reserveMultistate(m, 3, 2, t = 1, i = 0.15,
                           transitionBenefits = cost, from = "standard")
    # the book uses the premium rounded to 4 decimals
    expect_equal(V[[1, "standard"]], 0.25558, tolerance = 2e-4)
  })

  # Source: Society of Actuaries, ALTAM sample questions (2023), question 28
  # (Fall 2018 written-answer examination, question 1).
  test_that("SOA ALTAM sample question 28: healthy - sick - dead", {
    P <- lapply(0:9, function(k)
      c(0.9 - 0.01 * k, 0.05, 0.05 + 0.01 * k,
        0.7 - 0.01 * k, 0.20, 0.10 + 0.01 * k, 0, 0, 1))
    m <- chainOf(P, c("healthy", "sick", "dead"), x = 60)
    expect_equal(tpxij(m, 60, 2, "healthy", "sick"), 0.055)
    death <- matrix(1, 2, 1, dimnames = list(c("healthy", "sick"), "dead"))
    insurance <- function(from)
      apvMultistate(m, 62, 8, 0.06, transitionBenefits = death, from = from)
    annuity <- function(from, state)
      apvMultistate(m, 62, 8, 0.06, stateBenefits = setNames(1, state),
                    from = from)
    # one unit in the last digit: 0.466664 here, 0.46667 in the question
    expect_lt(abs(insurance("healthy") - 0.46667), 1e-5)
    expect_book(insurance("sick"), 0.49680, 5)
    expect_book(annuity("healthy", "healthy"), 4.7328, 4)
    expect_book(annuity("healthy", "sick"), 0.2533, 4)
    expect_book(annuity("sick", "healthy"), 3.3340, 4)
    expect_book(annuity("sick", "sick"), 1.4060, 4)
    V <- reserveMultistate(m, 60, 10, t = 2:3, i = 0.06, premium = 5000,
                           stateBenefits = c(healthy = 150, sick = 150),
                           transitionBenefits = 50000 * death)
    # the solution works with the rounded values above (417.415 and 8881)
    expect_lt(abs(V[["2", "healthy"]] - 417.415), 0.5)
    expect_lt(abs(V[["2", "sick"]] - 8881), 0.5)
    expect_book(V[["3", "healthy"]], 1788, 0)
  })

  test_that("amounts can change by year and column-stochastic chains work", {
    byYear <- cbind(independent = c(1, 2, 3, 4))
    p <- tpxij(ccrc, 0, 0:3, "independent", "independent")
    expect_equal(apvMultistate(ccrc, 0, 4, 0.25, stateBenefits = byYear),
                 sum((1:4) * p / 1.25^(0:3)))
    byCol <- ccrc
    byCol@markovchains <- lapply(ccrc@markovchains, function(m)
      new("markovchain", name = m@name, byrow = FALSE,
          transitionMatrix = t(m@transitionMatrix)))
    expect_equal(tpxij(byCol, 0, 2), tpxij(ccrc, 0, 2))
  })

  test_that("invalid arguments are rejected", {
    expect_error(mdtToMarkovchainList(healthyMdt), "'tables'")
    expect_error(mdtToMarkovchainList(list(healthyMdt)), "'tables'")
    expect_error(mdtToMarkovchainList(list(healthy = healthyMdt),
      to = list(healthy = c(lapse = "out"))), "decrements of its table")
    expect_error(mdtToMarkovchainList(list(healthy = healthyMdt),
      to = list(healthy = c(dead = "healthy"))), "same state")
    expect_error(mdtToMarkovchainList(list(healthy = healthyMdt),
      ages = c(40, 42)), "consecutive")
    expect_error(mdtToMarkovchainList(list(healthy = healthyMdt),
      ages = 98:99), "no survivors")
    expect_error(tpxij(recovery, 40, 1.5), "whole number")
    expect_error(tpxij(recovery, 40, 1:2), "need both")
    expect_error(tpxij(recovery, 40, 21), "age 60")
    expect_error(tpxij(recovery, 40, 1, "ill", "dead"), "'from'")
    expect_error(apvMultistate(recovery, 40, i = 0.03,
      stateBenefits = c(ill = 1)), "'stateBenefits'")
    expect_error(apvMultistate(recovery, 40, i = 0.03,
      transitionBenefits = matrix(1, 1, 1)), "'transitionBenefits'")
    expect_error(apvMultistate(recovery, 40, i = c(0.03, 0.04)), "single")
    expect_error(reserveMultistate(recovery, 40, 10, t = 11, i = 0.03), "'t'")
    expect_error(reserveMultistate(recovery, 40, 10, i = 0.03,
      from = "dead", premiumStates = "healthy"), "no premium")
    mixed <- recovery
    mixed@markovchains[[2]] <- ccrc@markovchains[[1]]
    expect_error(tpxij(mixed, 40, 1), "same states")
  })
}
