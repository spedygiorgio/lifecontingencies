# Premiums and reserves

[`premium()`](https://spedygiorgio.github.io/lifecontingencies/reference/premium.md)
and
[`reserve()`](https://spedygiorgio.github.io/lifecontingencies/reference/reserve.md)
value standard single-life contracts from a description of the product.
They compose the elementary functions
[`Axn()`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md),
[`Exn()`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md),
[`AExn()`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md)
and
[`axn()`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md),
so premium and reserve always share the same technical basis.

``` r
library(lifecontingencies)
data(soa08Act)  # SOA Illustrative Life Table, i = 6%
S <- 100000     # sum insured
```

## Premiums

The net annual premium of a 20-year endowment on a life aged 40, by hand
and with
[`premium()`](https://spedygiorgio.github.io/lifecontingencies/reference/premium.md):

``` r
S * AExn(soa08Act, x = 40, n = 20) / axn(soa08Act, x = 40, n = 20)
#> [1] 2842.116
premium(soa08Act, "endowment", x = 40, n = 20, benefit = S)
#> [1] 2842.116
```

`product` can be `"endowment"`, `"term"`, `"pureEndowment"`,
`"wholeLife"` or `"annuity"` (with deferment `m`). Premiums can be
limited (`premiumTerm`), single (`premiumTerm = 0`) or paid in
instalments (`premiumFrequency`; the function returns the annual
amount).

``` r
premium(soa08Act, "wholeLife", x = 40, benefit = S, premiumTerm = 10)
#> [1] 2096.034
premium(soa08Act, "annuity", x = 40, m = 25, benefit = 12000, premiumTerm = 0)
#> [1] 22385.21
```

Expense loadings follow the continental convention: acquisition $\alpha$
(on the sum insured, at inception), collection $\beta$ (on each premium)
and administration $\gamma$ (on the sum insured, yearly). The gross
premium solves
$P\prime{\ddot{a}}^{P} = SA + \alpha S + \beta P\prime{\ddot{a}}^{P} + \gamma S\,{\ddot{a}}^{n}$.

``` r
load <- expenseLoading(alpha = 0.04, beta = 0.05, gamma = 0.002)
premium(soa08Act, "endowment", x = 40, n = 20, benefit = S, expenses = load)
#> [1] 3560.227
```

Costs proportional to the premium can have a different rate in the first
policy year, such as first-year commissions: `beta1` replaces `beta` on
the premiums due in the first year. The premium still enters the
equivalence equation linearly, so it is solved in closed form.

``` r
load1 <- expenseLoading(alpha = 0.01, beta = 0.05, beta1 = 0.40, gamma = 0.002)
premium(soa08Act, "endowment", x = 40, n = 20, benefit = S, expenses = load1)
#> [1] 3398.175
```

## Reserves

[`reserve()`](https://spedygiorgio.github.io/lifecontingencies/reference/reserve.md)
takes the same description plus the valuation time `t` and a basis:
`"net"`, `"gross"` (inventory reserve, $- \alpha S$ at inception) or
`"zillmer"` (net reserve less the unamortised Zillmer amount; the rate
defaults to $\alpha$).

``` r
t <- 0:20
res <- sapply(c("net", "gross", "zillmer"), function(b)
  reserve(soa08Act, "endowment", x = 40, n = 20, t = t, benefit = S,
          expenses = load, basis = b))
matplot(t, res, type = "l", lty = 1:3, col = 1, xlab = "t", ylab = "reserve")
legend("topleft", colnames(res), lty = 1:3, bty = "n")
```

![](premiums-and-reserves_files/figure-html/reserves-1.png)

The prospective, retrospective and recursive (Fackler) methods evaluate
the same cash flows, anchored at inception, so they agree for any `k`,
`premiumFrequency` and time `t`, also between two payment dates:

``` r
sapply(c("prospective", "retrospective", "recursive"), function(m)
  reserve(soa08Act, "endowment", x = 40, n = 20, t = c(7.25, 10), benefit = S,
          k = 12, premiumFrequency = 12, method = m))
#>      prospective retrospective recursive
#> [1,]    23825.37      23825.37  23825.37
#> [2,]    35693.78      35693.78  35693.78
```

A commercial premium can be supplied with `premium =`: the recursion
still matches the retrospective reserve, while the prospective one
values the future cash flows only, so the two differ.

Two further tools are available. `basis = "fpt"` gives the full
preliminary term reserve, where the first-year premium only buys
one-year term cover, and
[`lossVariance()`](https://spedygiorgio.github.io/lifecontingencies/reference/lossVariance.md)
measures the risk around the reserve with Hattendorf’s theorem. For a
whole life policy with net premium it equals
$(1 + P/d)^{2}\,\left( {}^{2}A_{x} - A_{x}^{2} \right)$, computed with
the second moment
[`A2xn()`](https://spedygiorgio.github.io/lifecontingencies/reference/secondMoments.md):

``` r
reserve(soa08Act, "wholeLife", x = 40, t = c(1, 5, 10), benefit = S, basis = "fpt")
#> [1]    0.000 3910.793 9666.193
sqrt(lossVariance(soa08Act, "endowment", x = 40, n = 20, t = c(0, 10), benefit = S))
#> [1] 12754.893  8229.373
P <- premium(soa08Act, "wholeLife", x = 40)
d <- 0.06 / 1.06
c(formula    = (1 + P / d)^2 * (A2xn(soa08Act, 40) - Axn(soa08Act, 40)^2),
  hattendorf = lossVariance(soa08Act, "wholeLife", x = 40))
#>    formula hattendorf 
#> 0.03214167 0.03214167
```

The results match the textbook values for the Illustrative Life Table
(Bowers et al. 1997), $1000\, P_{40} = 10.89$ and
$1000\,{}_{10}V_{40} = 104.60$:

``` r
1000 * c(premium(soa08Act, "wholeLife", x = 40),
         reserve(soa08Act, "wholeLife", x = 40, t = 10))
#> [1]  10.88807 104.59737
```

## References

Bowers, N. L., D. A. Jones, H. U. Gerber, C. J. Nesbitt, and J. C.
Hickman. 1997. *Actuarial Mathematics, 2nd Edition*. Society of
Actuaries.
