# Variance of the future loss (Hattendorf's theorem)

Computes the variance of the prospective loss at time `t`, conditional
on survival to `t`, for the products of
[`premium`](https://spedygiorgio.github.io/lifecontingencies/reference/premium.md)
and
[`reserve`](https://spedygiorgio.github.io/lifecontingencies/reference/reserve.md).
Its expectation is the prospective reserve.

## Usage

``` r
lossVariance(
  actuarialtable,
  product = c("endowment", "term", "pureEndowment", "wholeLife", "annuity"),
  x,
  n = NULL,
  t = 0,
  i = NULL,
  benefit = 1,
  m = 0,
  k = 1,
  premiumTerm = NULL,
  premiumFrequency = 1,
  expenses = NULL,
  basis = c("net", "gross", "zillmer"),
  premium = NULL,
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

- t:

  Time since inception (in years) at which the reserve is computed, \\0
  \le t \le n + m\\. Can be a vector.

- i:

  Interest rate: a single number or a rate curve.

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

- basis:

  `"net"`, `"gross"` or `"zillmer"`, as in
  [`reserve`](https://spedygiorgio.github.io/lifecontingencies/reference/reserve.md).

- premium:

  Annual premium actually charged. If `NULL` (default) it is computed
  with
  [`premium`](https://spedygiorgio.github.io/lifecontingencies/reference/premium.md)
  on the chosen basis.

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

A numeric vector of variances, one per value of `t`.

## Details

Over the grid of payment dates used by
[`reserve`](https://spedygiorgio.github.io/lifecontingencies/reference/reserve.md)
(step \\h\\ from \\s\\ to \\s+h\\), Hattendorf's theorem gives
\$\$\mathrm{Var}(L_t) = \sum\_{s \ge t} v^{2(s+h-t)}\\
{}\_{s-t}p\_{x+t}\\ p\\q\\\left(b - {}\_{s+h}V - E\_{s+h}\right)^2,\$\$
where \\b\\ is the death benefit valued at \\s+h\\, \\{}\_{s+h}V\\ the
prospective reserve, \\E\_{s+h}\\ the payments in arrears and \\p =
1-q\\ the survival probability over the step. It holds for any premium,
not only the equivalence premium. With a rate curve the discount factors
\\v^{h}\\ become the forward discount factors \\P(0,s+h)/P(0,s)\\. On an
`mdt` the one-step term \\p\\q\\(b - V - E)^2\\ becomes the variance of
the value at the end of the step over all the outcomes (each decrement
with its benefit, survival with \\V + E\\); several lives use the
survival of the status. With the default `basis = "net"` and `t = 0` it
is the variance of the loss at issue of the net premium.

## References

Dickson, D.C.M., Hardy, M.R., Waters, H.R. (2013), *Actuarial
Mathematics for Life Contingent Risks*, 2nd ed., Cambridge University
Press, chapters 6–7.

## See also

[`reserve`](https://spedygiorgio.github.io/lifecontingencies/reference/reserve.md),
[`secondMoments`](https://spedygiorgio.github.io/lifecontingencies/reference/secondMoments.md)

## Examples

``` r
data(soa08Act)
# standard deviation of the loss at issue of a whole life policy
sqrt(lossVariance(soa08Act, "wholeLife", x = 40, t = 0, benefit = 1000))
#> [1] 179.281
# it agrees with (1 + P/d)^2 (2A - A^2)
P <- premium(soa08Act, "wholeLife", x = 40)
d <- 0.06 / 1.06
1000 * (1 + P / d) * sqrt(A2xn(soa08Act, 40) - Axn(soa08Act, 40)^2)
#> [1] 179.281
# term insurance: the variance falls as the contract runs off
lossVariance(soa08Act, "term", x = 40, n = 20, t = c(0, 5, 10, 15),
             benefit = 1000, k = 12, premiumFrequency = 12)
#> [1] 34289.92 41063.14 44817.14 37748.87
```
