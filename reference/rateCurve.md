# Term structure of interest rates

Builds a curve of annually compounded spot rates from rates observed at
a set of maturities. The curve is a function of the time to maturity and
can be used as the interest rate `i` of the actuarial functions.

## Usage

``` r
rateCurve(maturities, rates, method = c("flatForward", "linear"))
```

## Arguments

- maturities:

  Increasing positive maturities (years).

- rates:

  Annually compounded spot rates at `maturities`.

- method:

  `"flatForward"` (default: log discount factors are interpolated
  linearly, i.e. forward rates are constant between maturities and the
  last forward rate is extrapolated) or `"linear"` (spot rates
  interpolated linearly, constant beyond the end points).

## Value

A function of class `"rateCurve"` returning the spot rate for each time
to maturity \\t\\; discount factors are \\(1+r(t))^{-t}\\.

## See also

[`smithWilson`](https://spedygiorgio.github.io/lifecontingencies/reference/smithWilson.md)

## Examples

``` r
curve <- rateCurve(c(1, 5, 10, 20), c(0.020, 0.025, 0.030, 0.032))
curve(c(0.5, 1, 7, 30))
#> [1] 0.02000000 0.02000000 0.02785416 0.03266753
data(soa08Act)
# actuarial values discounted with the curve instead of a flat rate
axn(soa08Act, x = 65, n = 20, i = curve)
#> [1] 11.4743
premium(soa08Act, "endowment", x = 40, n = 20, i = curve, benefit = 1000)
#> [1] 37.32789
```
