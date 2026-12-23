# Actuarial present values and reserves of a multi-state model

`apvMultistate()` gives the actuarial present value of amounts paid
while a life is in a state and on the transitions between states;
`reserveMultistate()` gives the net premium reserve in each state. Both
use the discrete-time version of Thiele's recursion.

## Usage

``` r
apvMultistate(
  object,
  x,
  n = NULL,
  i,
  stateBenefits = NULL,
  transitionBenefits = NULL,
  from = NULL
)

reserveMultistate(
  object,
  x,
  n = NULL,
  t = NULL,
  i,
  stateBenefits = NULL,
  transitionBenefits = NULL,
  premium = NULL,
  premiumStates = from,
  premiumTerm = n,
  from = NULL
)
```

## Arguments

- object:

  A `markovchainList` with one chain for each age, named after the age,
  as returned by
  [`mdtToMarkovchainList`](https://spedygiorgio.github.io/lifecontingencies/reference/mdtToMarkovchainList.md).

- x:

  Integer age at inception.

- n:

  Term in years. By default, all the ages available in `object` from `x`
  on.

- i:

  Annual effective interest rate, or a rate curve as in
  [`premium`](https://spedygiorgio.github.io/lifecontingencies/reference/premium.md).

- stateBenefits:

  Amounts paid at the start of each year to a life in a given state: a
  vector named with the states (level amounts) or a matrix with `n`
  rows, one for each year, and states as column names. States that are
  not named receive nothing.

- transitionBenefits:

  Amounts paid at the end of the year in which a transition takes place:
  a matrix with states as row names (from) and column names (to), or a
  list of `n` such matrices, one for each year. Missing states receive
  nothing. An amount on the diagonal is paid at the end of each year to
  a life still in the state.

- from:

  State at inception; by default the first state of `object`.

- t:

  Times since inception, whole numbers from 0 to `n`, at which the
  reserves are required.

- premium:

  Annual premium. If `NULL`, the premium given by the equivalence
  principle for a life in state `from` at inception.

- premiumStates:

  States in which the premium is due; by default `from`. In the other
  states premiums are waived.

- premiumTerm:

  Number of years in which premiums are due (default `n`).

## Value

`apvMultistate()`: a number. `reserveMultistate()`: a matrix with one
row for each `t` and one column for each state.

## Details

The recursion for the value in state \\i\\ at time \\t\\ is
\$\${}\_tV^{(i)} = c^{(i)}\_t + v \sum_j p^{ij}\_{x+t}
\left(b^{(ij)}\_t + {}\_{t+1}V^{(j)}\right),\$\$ with \\c\\ the amounts
paid in the state, less premiums, and \\b\\ those paid on transition. As
in
[`reserve`](https://spedygiorgio.github.io/lifecontingencies/reference/reserve.md),
the reserve at \\t\\ is computed before the payments due at \\t\\,
premium included, and may be negative. The reserve at `n` is 0.

Reserves are conditional on the state occupied, whether or not it can be
reached at time \\t\\; expenses are not modelled.

The equivalence premium is the ratio of two calls to `apvMultistate()`:
the value of the benefits and that of 1 paid in `premiumStates` (see the
examples).

## References

Finan, M.B. *A Reading of the Theory of Life Contingency Models: A
Preparation for Exam MLC/3L*, section 75.

Dickson, D.C.M., Hardy, M.R., Waters, H.R. *Actuarial Mathematics for
Life Contingent Risks*, chapter 8.

## See also

[`mdtToMarkovchainList`](https://spedygiorgio.github.io/lifecontingencies/reference/mdtToMarkovchainList.md),
[`tpxij`](https://spedygiorgio.github.io/lifecontingencies/reference/tpxij.md),
[`premium`](https://spedygiorgio.github.io/lifecontingencies/reference/premium.md),
[`reserve`](https://spedygiorgio.github.io/lifecontingencies/reference/reserve.md)

## Examples

``` r
healthy <- new("mdt", name = "healthy", table = data.frame(x = 60:62,
  lx = c(1000, 900, 790), dead = c(20, 25, 30), disability = c(80, 85, 90)))
#> Added fictional decrement below last x and completed x and lx until zero.... 
#> Completed the table at top, all decrements on first cause 
disabled <- new("mdt", name = "disabled", table = data.frame(x = 60:62,
  lx = c(1000, 800, 620), dead = c(100, 90, 80), recovery = c(100, 90, 70)))
#> Added fictional decrement below last x and completed x and lx until zero.... 
#> Completed the table at top, all decrements on first cause 
if (requireNamespace("markovchain", quietly = TRUE)) {
  hdd <- mdtToMarkovchainList(
    tables = list(healthy = healthy, disabled = disabled),
    to = list(healthy = c(disability = "disabled"),
              disabled = c(recovery = "healthy")))
  # 100 a year while disabled, 1000 on death from any state
  death <- matrix(1000, 2, 1,
                  dimnames = list(c("healthy", "disabled"), "dead"))
  benefits <- apvMultistate(hdd, x = 60, n = 3, i = 0.03,
                            stateBenefits = c(disabled = 100),
                            transitionBenefits = death)
  annuity <- apvMultistate(hdd, x = 60, n = 3, i = 0.03,
                           stateBenefits = c(healthy = 1))
  benefits / annuity   # premium, paid while healthy
  reserveMultistate(hdd, x = 60, n = 3, i = 0.03,
                    stateBenefits = c(disabled = 100),
                    transitionBenefits = death)
}
#>         healthy disabled dead
#> 0 -1.421085e-14 490.1352    0
#> 1 -4.306610e+00 377.8374    0
#> 2 -8.132385e+00 225.2740    0
#> 3  0.000000e+00   0.0000    0
```
