# Premiums and reserves

``` r
library(lifecontingencies)
data(soa08Act)  # SOA Illustrative Life Table, i = 6%
S <- 100000     # sum insured
```

Premiums and reserves are compositions of the elementary actuarial
values already in the package:
[`Axn()`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md)
(term insurance),
[`Exn()`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md)
(pure endowment),
[`AExn()`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md)
(endowment) and
[`axn()`](https://spedygiorgio.github.io/lifecontingencies/reference/endowment_trio.md)
(life annuities). This vignette shows the composition first, then the
product-based interface
[`premium()`](https://spedygiorgio.github.io/lifecontingencies/reference/premium.md)
/
[`reserve()`](https://spedygiorgio.github.io/lifecontingencies/reference/reserve.md)
that performs it, adds expense loadings and the Zillmer reserve, and
checks the results three ways.

## From elementary values to a premium

By the equivalence principle the net annual premium of a 20-year
endowment on a life aged 40 equalises the expected present values of
benefits and premiums:
$P\,{\ddot{a}}_{40:\overline{20}|} = S\, A_{40:\overline{20}|}$.

``` r
S * AExn(soa08Act, x = 40, n = 20) / axn(soa08Act, x = 40, n = 20)
#> [1] 2842.116
```

[`premium()`](https://spedygiorgio.github.io/lifecontingencies/reference/premium.md)
does the same from a description of the product:

``` r
premium(soa08Act, "endowment", x = 40, n = 20, benefit = S)
#> [1] 2842.116
```

The available products are

| `product`         | contract                      | benefit value  |
|-------------------|-------------------------------|----------------|
| `"endowment"`     | mista                         | `AExn(x, n)`   |
| `"term"`          | temporanea caso morte         | `Axn(x, n)`    |
| `"pureEndowment"` | capitale differito            | `Exn(x, n)`    |
| `"wholeLife"`     | vita intera                   | `Axn(x)`       |
| `"annuity"`       | rendita vitalizia (differita) | `axn(x, n, m)` |

Premiums can be limited (`premiumTerm`), single (`premiumTerm = 0`) or
fractional (`premiumFrequency`); the function returns the *annual*
premium and is vectorised over the age and the terms.

``` r
premium(soa08Act, "wholeLife", x = 40, benefit = S, premiumTerm = 10)
#> [1] 2096.034
premium(soa08Act, "endowment", x = 40, n = 20, benefit = S, premiumTerm = 0)
#> [1] 33426.85
premium(soa08Act, "endowment", x = 40, n = 20, benefit = S,
        premiumFrequency = 12) / 12  # monthly instalment
#> [1] 243.8185
premium(soa08Act, "term", x = c(30, 40, 50), n = 20, benefit = S)
#> [1]  245.2384  511.2706 1154.5101
premium(soa08Act, "annuity", x = 40, m = 25, benefit = 12000)  # paid during deferment
#> [1] 1728.432
```

## Expense loadings

[`expenseLoading()`](https://spedygiorgio.github.io/lifecontingencies/reference/expenseLoading.md)
describes the continental loadings: acquisition costs $\alpha$ (fraction
of the sum insured, at inception), collection costs $\beta$ (fraction of
each gross premium) and administration costs $\gamma$ (fraction of the
sum insured per year, for the whole term). The gross premium solves
$$P\prime\,{\ddot{a}}^{P} = SA + \alpha S + \beta P\prime{\ddot{a}}^{P} + \gamma S\,{\ddot{a}}^{n}.$$

``` r
load <- expenseLoading(alpha = 0.04, beta = 0.05, gamma = 0.002)
load
#> Expense loadings (fractions of the sum insured unless stated)
#>   alpha   (acquisition, at inception) : 0.04
#>   beta    (collection, of each premium): 0.05
#>   gamma   (administration, per year)   : 0.002
#>   zillmer (Zillmer rate)               : 0.04
premium(soa08Act, "endowment", x = 40, n = 20, benefit = S, expenses = load)
#> [1] 3560.227
```

## Reserves

[`reserve()`](https://spedygiorgio.github.io/lifecontingencies/reference/reserve.md)
takes the same description plus the valuation time `t` and a `basis`:

- `"net"`: future benefits less future net premiums (riserva pura);
- `"gross"`: future benefits and expenses less future gross premiums net
  of collection costs (riserva di inventario); it equals $- \alpha S$ at
  inception;
- `"zillmer"`: the net reserve less the unamortised Zillmer amount,
  ${}_{t}V^{Z} = {}_{t}V - ZS\,{\ddot{a}}_{x + t}^{P}/{\ddot{a}}_{x}^{P}$,
  where the Zillmer rate $Z$ defaults to $\alpha$.

``` r
t <- 0:20
res <- sapply(c("net", "gross", "zillmer"), function(b)
  reserve(soa08Act, "endowment", x = 40, n = 20, t = t, benefit = S,
          expenses = load, basis = b))
head(round(res, 2))
#>           net    gross  zillmer
#> [1,]     0.00 -4000.00 -4000.00
#> [2,]  2742.15 -1148.17 -1148.17
#> [3,]  5637.95  1863.47  1863.47
#> [4,]  8696.55  5044.41  5044.41
#> [5,] 11927.77  8404.88  8404.88
#> [6,] 15342.26 11955.95 11955.95
matplot(t, res, type = "l", lty = 1:3, col = 1, xlab = "t", ylab = "reserve")
legend("topleft", colnames(res), lty = 1:3, bty = "n")
abline(h = 0, col = "grey")
```

![](premiums-and-reserves_files/figure-html/reserves-1.png)

With premiums payable for the whole term, the gross and the Zillmer
reserves coincide (with $Z = \alpha$). For a limited-premium whole life
policy they differ, and the Zillmer reserve joins the net reserve when
premiums stop:

``` r
sapply(c("net", "gross", "zillmer"), function(b)
  reserve(soa08Act, "wholeLife", x = 40, premiumTerm = 10, t = c(5, 10, 15),
          benefit = S, expenses = load, basis = b))
#>           net     gross   zillmer
#> [1,] 10837.04  9652.504  8535.291
#> [2,] 24904.75 27558.114 24904.749
#> [3,] 30514.31 32969.467 30514.305
```

Regulation usually requires the Zillmer reserve to be floored at zero
(`pmax(v, 0)`); the function returns the unfloored value.

## Three methods, one answer

The prospective, retrospective and recursive (Fackler) methods agree
whenever the premium satisfies the equivalence principle on the same
basis, which makes them a useful check:

``` r
sapply(c("prospective", "retrospective", "recursive"), function(m)
  reserve(soa08Act, "term", x = 40, n = 20, t = c(5, 10), benefit = S,
          expenses = load, basis = "zillmer", method = m))
#>      prospective retrospective  recursive
#> [1,]  -2118.8678    -2118.8678 -2118.8678
#> [2,]   -398.7347     -398.7347  -398.7347
```

The three methods evaluate the same cash flows, anchored at inception,
so they also agree with monthly death benefits, fractional premiums and
at any time between two payment dates:

``` r
sapply(c("prospective", "retrospective", "recursive"), function(m)
  reserve(soa08Act, "endowment", x = 40, n = 20, t = c(2.5, 7.25, 13.9),
          benefit = S, k = 12, premiumFrequency = 12, expenses = load,
          basis = "gross", method = m))
#>      prospective retrospective recursive
#> [1,]    3356.484      3356.484  3356.484
#> [2,]   20628.894     20628.894 20628.894
#> [3,]   54411.233     54411.233 54411.233
```

A premium different from the equivalence one (for example a commercial
premium) can be passed through `premium =`. The recursion then still
matches the retrospective reserve (both accumulate the past cash flows),
while the prospective reserve values the future ones, so the two differ.

## Variance of the loss

The second moments
[`A2xn()`](https://spedygiorgio.github.io/lifecontingencies/reference/secondMoments.md),
[`AE2xn()`](https://spedygiorgio.github.io/lifecontingencies/reference/secondMoments.md)
and
[`a2xn()`](https://spedygiorgio.github.io/lifecontingencies/reference/secondMoments.md)
give the variance of present values. For a whole life policy with net
premium the variance of the loss at issue is
$(1 + P/d)^{2}\,\left( {}^{2}A_{x} - A_{x}^{2} \right)$, and
[`lossVariance()`](https://spedygiorgio.github.io/lifecontingencies/reference/lossVariance.md)
(Hattendorf’s theorem) returns the same value for any product and any
time:

``` r
P <- premium(soa08Act, "wholeLife", x = 40)
d <- 0.06 / 1.06
c(formula    = (1 + P / d)^2 * (A2xn(soa08Act, 40) - Axn(soa08Act, 40)^2),
  hattendorf = lossVariance(soa08Act, "wholeLife", x = 40, t = 0))
#>    formula hattendorf 
#> 0.03214167 0.03214167
sqrt(lossVariance(soa08Act, "term", x = 40, n = 20, t = c(0, 5, 10, 15),
                  benefit = S, k = 12, premiumFrequency = 12))
#> [1] 18517.54 20264.04 21170.06 19429.07
```

## Check against published values

For the Illustrative Life Table at 6% the classic textbook values
(Bowers et al. 1997) are $1000\, P_{40} = 10.89$ and
$1000\,{}_{10}V_{40} = 104.60$:

``` r
1000 * premium(soa08Act, "wholeLife", x = 40)
#> [1] 10.88807
1000 * reserve(soa08Act, "wholeLife", x = 40, t = 10)
#> [1] 104.5974
```

## References

Bowers, N. L., D. A. Jones, H. U. Gerber, C. J. Nesbitt, and J. C.
Hickman. 1997. *Actuarial Mathematics, 2nd Edition*. Society of
Actuaries.
