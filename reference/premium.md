# Premium of a life insurance product

Computes the net (pure) or gross (expense-loaded) premium of a standard
life product from the equivalence principle, composing
[`Axn`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md),
[`Exn`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md),
[`AExn`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md)
and
[`axn`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md).
The insured status can be a single life, a group of lives (joint-life or
last-survivor status) or a life subject to several decrements (multiple
decrement table).

## Usage

``` r
premium(
  actuarialtable,
  product = c("endowment", "term", "pureEndowment", "wholeLife", "annuity"),
  x,
  n = NULL,
  i = NULL,
  benefit = 1,
  m = 0,
  k = 1,
  premiumTerm = NULL,
  premiumFrequency = 1,
  expenses = NULL,
  payment = "advance",
  status = "joint",
  decrementBenefits = NULL
)
```

## Arguments

- actuarialtable:

  A `lifetable` or `actuarialtable` object; a list of such tables for a
  contract on several lives (with one age per table in `x` and the
  `status`); or an `mdt` object for a contract exposed to several
  decrements (see `decrementBenefits`).

- product:

  One of `"endowment"` (mista), `"term"` (temporanea caso morte),
  `"pureEndowment"` (capitale differito), `"wholeLife"` (vita intera) or
  `"annuity"` (rendita vitalizia, possibly deferred and temporary).

- x:

  Age at inception; for a list of tables, a vector with one age per
  life.

- n:

  Contract term. Required for `"endowment"`, `"term"` and
  `"pureEndowment"`; for `"wholeLife"` it defaults to the whole
  remaining lifetime; for `"annuity"` it is the payment period of the
  annuity after the deferment (lifelong if `NULL`).

- i:

  Interest rate: a single number or a curve of spot rates built with
  [`rateCurve`](https://spedygiorgio.github.io/lifecontingencies/reference/rateCurve.md)
  or
  [`smithWilson`](https://spedygiorgio.github.io/lifecontingencies/reference/smithWilson.md).
  With a curve, every flow is discounted to inception with the spot rate
  of its date, so reserves at time `t` use the forward rates implied at
  `t`. If `NULL` (default), the interest rate of the table (of the first
  table of a list); required for an `mdt`.

- benefit:

  Sum insured, or the annual amount for an annuity.

- m:

  Deferment period, used by `"annuity"` only.

- k:

  Number of benefit payments (or fractions of the year at which death
  benefits are paid) per year.

- premiumTerm:

  Number of years over which premiums are paid. Defaults to `n` (to the
  deferment `m` for annuities). `0` means a single premium.

- premiumFrequency:

  Number of premium instalments per year.

- expenses:

  `NULL` for the net premium, or an object built with
  [`expenseLoading`](https://spedygiorgio.github.io/lifecontingencies/reference/expenseLoading.md)
  for the gross premium.

- payment:

  Annuity payment timing for `"annuity"`: `"advance"` (default) or
  `"arrears"`.

- status:

  For a list of tables: `"joint"` (default, the status fails at the
  first death) or `"last"` (last survivor, it fails at the last death).
  Ignored otherwise.

- decrementBenefits:

  For an `mdt`: a numeric vector named with decrements of the table,
  giving the benefit paid on each decrement as a multiple of `benefit`.
  Decrements not listed pay nothing and simply end the contract (e.g.
  lapses without surrender value). If `NULL` (default), every decrement
  pays `benefit`.

## Value

A numeric vector of premiums.

## Details

Let \\A\\ be the value at inception of the benefit per unit of `benefit`
and \\\ddot a^{P}\\ the annuity-due over the premium term paid
`premiumFrequency` times a year (equal to 1 for a single premium). The
net premium is \\P = S A / \ddot a^{P}\\; the gross premium is described
in
[`expenseLoading`](https://spedygiorgio.github.io/lifecontingencies/reference/expenseLoading.md).

The returned value is the *annual* premium: with `premiumFrequency = f`
each instalment is \\P/f\\. For a single premium (`premiumTerm = 0`) it
is the single premium.

The function is vectorised over `x`, `n`, `m` and `premiumTerm` for a
single life table.

**Several lives and multiple decrements.** With a list of tables or an
`mdt` the premium is obtained from the same cash flows used by
[`reserve`](https://spedygiorgio.github.io/lifecontingencies/reference/reserve.md),
valued at inception (one contract at a time). The survival probabilities
are those of the status: the product of the survival probabilities for
`"joint"`, one minus the product of the death probabilities for
`"last"`, the total survival of the `mdt`. The death benefit is paid
when the status fails (at the first or last death) or, on an `mdt`, on
each decrement according to `decrementBenefits`; survival benefits and
annuities are paid while the status is intact. On an `mdt` ages must be
integers tabulated in the table and fractional durations use linear
interpolation of each decrement within the year (UDD). With a single
table in a list the results are those of the single table.

## References

Dickson, D.C.M., Hardy, M.R., Waters, H.R. (2013), *Actuarial
Mathematics for Life Contingent Risks*, 2nd ed., Cambridge University
Press, chapters 6–7.

## See also

[`reserve`](https://spedygiorgio.github.io/lifecontingencies/reference/reserve.md),
[`expenseLoading`](https://spedygiorgio.github.io/lifecontingencies/reference/expenseLoading.md)

## Examples

``` r
data(soa08Act)
# net annual premium of a 20-year endowment, sum insured 100000
premium(soa08Act, "endowment", x = 40, n = 20, benefit = 100000)
#> [1] 2842.116
# gross premium with acquisition, collection and administration loadings
load <- expenseLoading(alpha = 0.04, beta = 0.05, gamma = 0.002)
premium(soa08Act, "endowment", x = 40, n = 20, benefit = 100000,
        expenses = load)
#> [1] 3560.227
# monthly instalments, premiums for 10 years only
premium(soa08Act, "wholeLife", x = 40, benefit = 100000,
        premiumTerm = 10, premiumFrequency = 12) / 12
#> [1] 179.6825
# single premium of an annuity of 12000 a year deferred 25 years
premium(soa08Act, "annuity", x = 40, m = 25, benefit = 12000,
        premiumTerm = 0)
#> [1] 22385.21
# joint-life and last-survivor whole life insurance on (60) and (65)
premium(list(soa08Act, soa08Act), "wholeLife", x = c(60, 65),
        benefit = 100000, status = "joint")
#> [1] 6173.775
premium(list(soa08Act, soa08Act), "wholeLife", x = c(60, 65),
        benefit = 100000, status = "last")
#> [1] 2281.072
# double decrement table: 2000 on decrement 1, 1000 on decrement 2
dd <- new("mdt", name = "double decrement", table = data.frame(
  x = 41:43, lx = c(800, 776, 752), d1 = 8, d2 = 16))
#> Added fictional decrement below last x and completed x and lx until zero.... 
#> Completed the table at top, all decrements on first cause 
premium(dd, "term", x = 41, n = 3, i = 0.05, benefit = 2000,
        decrementBenefits = c(d1 = 1, d2 = 0.5))
#> [1] 39.23399
```
