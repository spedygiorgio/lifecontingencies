library(lifecontingencies)
data(soa08Act)


# Legacy reference implementations (kept outside the package namespace).
legacy <- new.env(parent = asNamespace("lifecontingencies"))
sys.source(system.file("reference", "legacy-reference.R", package = "lifecontingencies"),
           envir = legacy)

# Legacy actuarial accuracy comparisons and performance measurements.
# These are development benchmarks and are intentionally not run by testthat.
axn_old_x <- Vectorize(legacy$axnold, "x")
axn_old_n <- Vectorize(legacy$axnold, "n")
Axn_old_x <- Vectorize(legacy$Axnold, "x")
Axn_old_n <- Vectorize(legacy$Axnold, "n")

stopifnot(all.equal(axn(soa08Act, x = 1:100, payment = "advance"),
                    axn_old_x(soa08Act, x = 1:100, payment = "advance")))
stopifnot(all.equal(Axn(soa08Act, x = 1:100), Axn_old_x(soa08Act, x = 1:100)))

nrep <- 10
rbind(
  axn_new = system.time(replicate(nrep, axn(soa08Act, x = 1:100, payment = "advance"))),
  axn_old = system.time(replicate(nrep, axn_old_x(soa08Act, x = 1:100, payment = "advance"))),
  Axn_new = system.time(replicate(nrep, Axn(soa08Act, x = 1:100))),
  Axn_old = system.time(replicate(nrep, Axn_old_x(soa08Act, x = 1:100)))
)[, 1:3]
