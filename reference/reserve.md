# Reserve of a life insurance product

Computes the policy value (mathematical reserve) at time `t` of a
standard single-life product, on a net, gross (inventory) or Zillmer
basis, with the prospective, retrospective or recursive method.

## Usage

``` r
reserve(
  actuarialtable,
  product = c("endowment", "term", "pureEndowment", "wholeLife", "annuity"),
  x,
  n = NULL,
  t,
  i = actuarialtable@interest,
  benefit = 1,
  m = 0,
  k = 1,
  premiumTerm = NULL,
  premiumFrequency = 1,
  expenses = NULL,
  basis = c("net", "gross", "zillmer"),
  method = c("prospective", "retrospective", "recursive"),
  premium = NULL,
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

- t:

  Time since inception (in years) at which the reserve is computed, \\0
  \le t \le n + m\\. Can be a vector.

- i:

  Interest rate (a single number).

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
  premiums against future benefits and expenses) or `"zillmer"` (net
  reserve less the unamortised Zillmer amount).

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

## Value

A numeric vector of reserves, one per value of `t`.

## Details

With remaining values at age \\x+t\\:

- net: \\{}\_tV = S A\_{x+t} - P \ddot a^{P}\_{x+t}\\;

- gross: \\{}\_tV = S (A\_{x+t} + \gamma \ddot a^{n}\_{x+t}) - (1-\beta)
  P' \ddot a^{P}\_{x+t}\\, which equals \\-\alpha S\\ at inception;

- zillmer: \\{}\_tV^{Z} = {}\_tV^{net} - Z S\\ \ddot a^{P}\_{x+t}/\ddot
  a^{P}\_{x}\\, where \\Z\\ is the Zillmer rate. It equals \\-Z S\\ at
  inception and the net reserve once premiums have stopped. Regulation
  may require flooring it at zero.

The retrospective reserve accumulates past premiums less past benefits
and expenses with interest and survivorship. The recursive method
applies Fackler's recursion \\({}\_tV + P_t - E_t)(1+i) = q\_{x+t}
b\_{t+1} + p\_{x+t}\\{}\_{t+1}V\\ year by year from inception; it
requires `k = 1`, `premiumFrequency = 1` and integer `t`.

The value at the maturity date is the reserve just before the survival
benefit is paid (the sum insured for endowments, 0 for term insurance).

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
#>  [1]      0.000   2742.148   5637.952   8696.546  11927.772  15342.257
#>  [7]  18951.515  22768.060  26805.543  31078.908  35604.578  40400.674
#> [13]  45487.271  50886.711  56623.960  62727.047  69227.576  76161.355
#> [19]  83569.134  91497.507 100000.000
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
