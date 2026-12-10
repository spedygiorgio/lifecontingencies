# Smith-Wilson yield curve

Fits and extrapolates a yield curve with the Smith-Wilson method used by
EIOPA for the Solvency II risk-free rates, from zero-coupon spot rates.

## Usage

``` r
smithWilson(maturities, rates, ufr, alpha = 0.1)
```

## Arguments

- maturities:

  Increasing positive maturities of the liquid rates.

- rates:

  Annually compounded zero-coupon spot rates at `maturities`.

- ufr:

  Ultimate forward rate (annually compounded).

- alpha:

  Convergence speed parameter (\\\alpha \> 0\\).

## Value

A `"rateCurve"` function, see
[`rateCurve`](https://spedygiorgio.github.io/lifecontingencies/reference/rateCurve.md).

## Details

With \\\omega = \log(1 + UFR)\\ and the Wilson function \$\$W(t,u) =
e^{-\omega(t+u)}\left(\alpha\min(t,u) - \tfrac12 e^{-\alpha\max(t,u)}
\left(e^{\alpha\min(t,u)} - e^{-\alpha\min(t,u)}\right)\right),\$\$ the
discount factors are \\P(t) = e^{-\omega t} + \sum_j \zeta_j W(t,
u_j)\\, where \\\zeta\\ solves \\W\zeta = m - \mu\\ with market prices
\\m_j = (1 + r_j)^{-u_j}\\ and \\\mu_j = e^{-\omega u_j}\\. The curve
fits the input rates exactly and its forward rates converge to the UFR.
This is the zero-coupon form of the method; EIOPA's production curve
also adjusts swap rates for credit risk and calibrates \\\alpha\\ so
that the forward rate is within one basis point of the UFR at the
convergence point.

## References

EIOPA (2023), *Technical documentation of the methodology to derive
EIOPA's risk-free interest rate term structures*, section 7. Smith, A.,
Wilson, T. (2001), *Fitting yield curves with long term constraints*,
Bacon & Woodrow.

## Examples

``` r
sw <- smithWilson(c(1, 2, 5, 10, 20), c(0.030, 0.031, 0.029, 0.028, 0.027),
                  ufr = 0.033, alpha = 0.12)
sw(c(1, 20, 60, 120))
#> [1] 0.03000000 0.02700000 0.03024822 0.03162016
data(soa08Act)
Axn(soa08Act, x = 40, i = sw)
#> [1] 0.3819582
```
