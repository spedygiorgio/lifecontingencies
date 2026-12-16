# Reserve of a life insurance product

Computes the policy value (mathematical reserve) at time `t` of a
standard life product, on a net, gross (inventory) or Zillmer basis,
with the prospective, retrospective or recursive method. As in
[`premium`](https://spedygiorgio.github.io/lifecontingencies/reference/premium.md),
the insured status can be a single life, several lives or a multiple
decrement table.

## Usage

``` r
reserve(
  actuarialtable,
  product = c("endowment", "term", "pureEndowment", "wholeLife", "annuity"),
  x,
  n = NULL,
  t,
  i = NULL,
  benefit = 1,
  m = 0,
  k = 1,
  premiumTerm = NULL,
  premiumFrequency = 1,
  expenses = NULL,
  basis = c("net", "gross", "zillmer", "fpt"),
  method = c("prospective", "retrospective", "recursive"),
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

- basis:

  `"net"` (riserva pura), `"gross"` (riserva di inventario: future gross
  premiums against future benefits and expenses), `"zillmer"` (net
  reserve less the unamortised Zillmer amount) or `"fpt"` (full
  preliminary term).

- method:

  `"prospective"`, `"retrospective"` or `"recursive"`. The three agree
  when the premium satisfies the equivalence principle on the same
  basis.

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

A numeric vector of reserves, one per value of `t`.

## Details

With remaining values at age \\x+t\\:

- net: \\{}\_tV = S A\_{x+t} - P \ddot a^{P}\_{x+t}\\;

- gross: \\{}\_tV = S (A\_{x+t} + \gamma \ddot a^{n}\_{x+t}) - (1-\beta)
  P' \ddot a^{P}\_{x+t}\\, which equals \\-\alpha S\\ at inception (with
  a first-year rate \\\beta_1 \neq \beta\\, see
  [`expenseLoading`](https://spedygiorgio.github.io/lifecontingencies/reference/expenseLoading.md),
  the premiums due in the first year are taken net of \\\beta_1\\
  instead of \\\beta\\);

- zillmer: \\{}\_tV^{Z} = {}\_tV^{net} - Z S\\ \ddot a^{P}\_{x+t}/\ddot
  a^{P}\_{x}\\, where \\Z\\ is the Zillmer rate. It equals \\-Z S\\ at
  inception and the net reserve once premiums have stopped. Regulation
  may require flooring it at zero;

- fpt (full preliminary term): the first-year premium only buys one-year
  term cover, \\S A^1\_{x:\overline{1}\|}\\, and the renewal premium is
  the net premium of the same contract issued at \\x+1\\ for \\n-1\\
  years with one year less of premiums. Hence \\{}\_0V^{FPT} =
  {}\_1V^{FPT} = 0\\ and \\{}\_tV^{FPT}\_x = {}\_{t-1}V\_{x+1}\\ for \\t
  \ge 1\\. It applies to insurance products with at least two years of
  premiums; expenses are ignored and reserves inside the first policy
  year are not provided.

All three methods evaluate the same cash flows, anchored at inception:
premium instalments at multiples of `1/premiumFrequency`, administration
costs at integer durations, annuity payments at multiples of `1/k` after
the deferment, and death benefits paid at the end of the `1/k`-th of
year of death. The prospective reserve values the future flows given
survival to `t`; the retrospective reserve accumulates the past flows
with interest and survivorship. The recursive method applies Fackler's
recursion \$\$({}\_sV - C_s)(1+i)^{h} = q\\ b + p\\({}\_{s+h}V +
E\_{s+h})\$\$ over the grid of all payment dates (and the requested
`t`), where \\C_s\\ are the flows paid at \\s\\ (premiums with a minus
sign), \\E\_{s+h}\\ the annuity payments in arrears, \\b\\ the death
benefit valued at \\s+h\\, and \\p = 1 - q\\ the survival probability
over the step. It starts from the reserve just after inception
(\\-\alpha S\\ on the gross basis, \\-Z S\\ on the Zillmer basis, 0
otherwise), so it equals the retrospective reserve for any premium. It
works with any `k`, `premiumFrequency` and non-integer `t`.

At a payment date the reserve is computed just before the payments due
in advance and just after those due in arrears. Between payment dates
the reserve accrues with interest and survivorship.

When survival to `t` is negligible (in the far tail of the table) the
retrospective and recursive reserves lose accuracy, because rounding
errors are divided by the survival probability; the prospective method
is stable.

The value at the maturity date is the reserve just before the survival
benefit is paid (the sum insured for endowments, 0 for term insurance).

With an interest rate curve all flows are discounted to inception with
\\P(0,s) = (1 + r(s))^{-s}\\: the retrospective reserve accumulates with
\\1/P(0,t)\\ and each recursive step uses the forward discount factor
\\P(0,s+h)/P(0,s)\\, so the three methods still agree.

On several lives or an `mdt` the reserve is conditional on the status
being intact at `t` (for an `mdt`, on no decrement having occurred). For
a last-survivor contract this is the reserve given that at least one
life is alive, averaged over the cases "both alive" and "one alive";
reserves by state belong to a multi-state model.

## References

Dickson, D.C.M., Hardy, M.R., Waters, H.R. (2013), *Actuarial
Mathematics for Life Contingent Risks*, 2nd ed., Cambridge University
Press, chapter 7.

## See also

[`premium`](https://spedygiorgio.github.io/lifecontingencies/reference/premium.md),
[`expenseLoading`](https://spedygiorgio.github.io/lifecontingencies/reference/expenseLoading.md)

## Examples

``` r
data(soa08Act)
load <- expenseLoading(alpha = 0.04, beta = 0.05, gamma = 0.002)
# net and Zillmer reserves of a 20-year endowment, yearly
reserve(soa08Act, "endowment", x = 40, n = 20, t = 0:20, benefit = 100000)
#>  [1] 9.094947e-13 2.742148e+03 5.637952e+03 8.696546e+03 1.192777e+04
#>  [6] 1.534226e+04 1.895151e+04 2.276806e+04 2.680554e+04 3.107891e+04
#> [11] 3.560458e+04 4.040067e+04 4.548727e+04 5.088671e+04 5.662396e+04
#> [16] 6.272705e+04 6.922758e+04 7.616136e+04 8.356913e+04 9.149751e+04
#> [21] 1.000000e+05
reserve(soa08Act, "endowment", x = 40, n = 20, t = 0:20, benefit = 100000,
        expenses = load, basis = "zillmer")
#>  [1]  -4000.000  -1148.166   1863.470   5044.408   8404.883  11955.948
#>  [7]  15709.575  19678.782  23877.765  28322.065  33028.761  38016.700
#> [13]  43306.762  48922.179  54888.919  61236.128  67996.679  75207.809
#> [19]  82911.899  91157.407 100000.000
# the three methods agree
sapply(c("prospective", "retrospective", "recursive"), function(mt)
  reserve(soa08Act, "term", x = 40, n = 20, t = 7, benefit = 100000,
          method = mt))
#>   prospective retrospective     recursive 
#>      1699.103      1699.103      1699.103 
```
