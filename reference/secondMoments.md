# Second moments of present values

`A2xn` returns \\{}^2A\\, the second moment of the present value of a
term (or whole life) insurance, `AE2xn` the second moment of the present
value of an endowment insurance, and `a2xn` the second moment
\\E\[Y^2\]\\ of the present value \\Y\\ of a life annuity of 1 per year,
possibly deferred and temporary. With
[`Axn`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md),
[`AExn`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md)
and
[`axn`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md)
they give the variance of the present value, e.g.
`A2xn(...) - Axn(...)^2`.

## Usage

``` r
A2xn(actuarialtable, x, n, i = actuarialtable@interest, m = 0, k = 1)

AE2xn(actuarialtable, x, n, i = actuarialtable@interest, k = 1)

a2xn(
  actuarialtable,
  x,
  n,
  i = actuarialtable@interest,
  m = 0,
  k = 1,
  payment = "advance"
)
```

## Arguments

- actuarialtable:

  A `lifetable` or `actuarialtable` object.

- x:

  Age of the insured.

- n:

  Coverage term (payment period after the deferment for `a2xn`). If
  missing, the insurance (or annuity) is lifelong; required by `AE2xn`.

- i:

  Interest rate: a single number or a rate curve
  ([`rateCurve`](https://spedygiorgio.github.io/lifecontingencies/reference/rateCurve.md)),
  in which case each payment is discounted with the square of its
  discount factor \\P(0,t)^2\\.

- m:

  Deferment period (`A2xn` and `a2xn`).

- k:

  Number of fractions of the year: insurances pay at the end of the
  \\1/k\\-th of year of death, annuities pay \\1/k\\ each \\1/k\\-th of
  year.

- payment:

  Annuity timing for `a2xn`: `"advance"` (default) or `"arrears"`.

## Value

A numeric vector of second moments.

## Details

For insurances the second moment equals the actuarial present value at
the doubled force of interest \\2\delta\\, i.e. at the rate
\\(1+i)^2-1\\: `A2xn` and `AE2xn` call `Axn` and `AExn` with
`power = 2`, and are vectorised in the same way.

`a2xn` enumerates the \\1/k\\-th of year of death: if the last payment
received is the \\l\\-th, \\Y\\ is the discounted sum of the first \\l\\
payments. This holds for deferred annuities too, where the textbook
identity \\\mathrm{Var}(Y) = ({}^2A - A^2)/d^2\\ does not apply. Note
that \\E\[Y^2\]\\ is *not* the annuity at the doubled force of interest
(\\{}^2\ddot a\\) and differs from `axn(..., power = 2)`, which squares
each discounted payment. `a2xn` is vectorised over `x`, `n` and `m`.

## References

Dickson, D.C.M., Hardy, M.R., Waters, H.R. (2013), *Actuarial
Mathematics for Life Contingent Risks*, 2nd ed., Cambridge University
Press, chapters 4–5.

## See also

[`Axn`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md),
[`AExn`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md),
[`axn`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md),
[`lossVariance`](https://spedygiorgio.github.io/lifecontingencies/reference/lossVariance.md)

## Examples

``` r
data(soa08Act)
# variance of the present value of a whole life insurance at 50
A2xn(soa08Act, x = 50) - Axn(soa08Act, x = 50)^2
#> [1] 0.03273148
# standard deviation of a 20-year endowment, monthly death benefits
sqrt(AE2xn(soa08Act, x = 40, n = 20, k = 12) -
     AExn(soa08Act, x = 40, n = 20, k = 12)^2)
#> [1] 0.0892739
# standard deviation of a whole life annuity-due at 65 ...
sqrt(a2xn(soa08Act, x = 65) - axn(soa08Act, x = 65)^2)
#> [1] 3.646738
# ... agrees with sqrt(2A - A^2) / d
d <- 0.06 / 1.06
sqrt(A2xn(soa08Act, x = 65) - Axn(soa08Act, x = 65)^2) / d
#> [1] 3.646738
```
