# Premium of a life insurance product

Computes the net (pure) or gross (expense-loaded) premium of a standard
single-life product from the equivalence principle, composing
[`Axn`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md),
[`Exn`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md),
[`AExn`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md)
and
[`axn`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md).

## Usage

``` r
premium(
  actuarialtable,
  product = c("endowment", "term", "pureEndowment", "wholeLife", "annuity"),
  x,
  n = NULL,
  i = actuarialtable@interest,
  benefit = 1,
  m = 0,
  k = 1,
  premiumTerm = NULL,
  premiumFrequency = 1,
  expenses = NULL,
  payment = "advance"
)
```

## Arguments

- actuarialtable:

  A `lifetable` or `actuarialtable` object.

- product:

  One of `"endowment"` (mista), `"term"` (temporanea caso morte),
  `"pureEndowment"` (capitale differito), `"wholeLife"` (vita intera) or
  `"annuity"` (rendita vitalizia, possibly deferred and temporary).

- x:

  Age at inception.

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
  With a curve, reserves are valued prospectively with the forward rates
  implied at time `t`.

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

The function is vectorised over `x`, `n`, `m` and `premiumTerm`.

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
```
