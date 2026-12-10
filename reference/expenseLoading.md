# Expense loadings for premiums and reserves

Builds the expense loadings used by
[`premium`](https://spedygiorgio.github.io/lifecontingencies/reference/premium.md)
and
[`reserve`](https://spedygiorgio.github.io/lifecontingencies/reference/reserve.md),
following the continental \\(\alpha, \beta, \gamma)\\ convention.

## Usage

``` r
expenseLoading(alpha = 0, beta = 0, gamma = 0, zillmer = alpha, beta1 = beta)
```

## Arguments

- alpha:

  Acquisition costs, as a fraction of the sum insured, incurred once at
  inception.

- beta:

  Collection costs (or renewal commissions), as a fraction of each gross
  premium.

- gamma:

  Administration costs, as a fraction of the sum insured per year,
  payable in advance for the whole contract term while the insured is
  alive.

- zillmer:

  Zillmer rate, as a fraction of the sum insured, used by the Zillmer
  reserve. Defaults to `alpha` (full zillmerisation); set a lower value
  when regulation caps the rate.

- beta1:

  Costs proportional to the gross premiums paid in the first policy year
  (typically first-year commissions plus premium taxes), as a fraction
  of each such premium. Defaults to `beta`, i.e. the same rate in every
  year. It replaces `beta` on the premium instalments due in \\\[0,
  1)\\; for a single premium it is the rate on that premium.

## Value

An object of class `"expenseLoading"` (a named list).

## Details

With sum insured \\S\\, benefit value \\A\\ per unit of sum insured,
premium annuity \\\ddot a^{P}\\ (over the premium term) and
administration annuity \\\ddot a^{n}\\ (over the contract term), the
gross premium \\P'\\ solves \$\$P'\\\ddot a^{P} = S A + \alpha S + \beta
P' \ddot a^{P} + \gamma S \ddot a^{n},\$\$ that is \$\$P' = S\\\frac{A +
\alpha + \gamma\\\ddot a^{n}}{(1-\beta)\\\ddot a^{P}}.\$\$

When the first-year rate \\\beta_1\\ differs from \\\beta\\, the extra
cost \\(\beta_1 - \beta) P'\\ on the premiums of the first year is added
to the outgo. The gross premium still enters linearly, so the
equivalence equation is solved in closed form: \$\$P' = S\\\frac{A +
\alpha + \gamma\\\ddot a^{n}}{(1-\beta)\\\ddot a^{P} - (\beta_1 -
\beta)\\\ddot a^{P,1}},\$\$ where \\\ddot a^{P,1}\\ is the value of the
premium instalments due in the first year (\\\ddot
a^{(f)}\_{x:\overline{1}\|}\\ with \\f\\ instalments a year, 1 for a
single premium). The denominator is always positive because \\\beta,
\beta_1 \< 1\\.

Typical exam-style expense bases map as follows, with sum insured \\S\\:
first-year and renewal percentages of premium go to `beta1` and `beta`;
renewal per-policy and per-mille expenses \\e_r\\ (paid every year of
the contract) give `gamma` \\= e_r/S\\; the excess \\e_1 - e_r\\ of the
first-year ones gives `alpha` \\= (e_1 - e_r)/S\\.

## See also

[`premium`](https://spedygiorgio.github.io/lifecontingencies/reference/premium.md),
[`reserve`](https://spedygiorgio.github.io/lifecontingencies/reference/reserve.md)

## Examples

``` r
expenseLoading(alpha = 0.04, beta = 0.05, gamma = 0.002)
#> Expense loadings (fractions of the sum insured unless stated)
#>   alpha   (acquisition, at inception) : 0.04
#>   beta    (collection, of each premium): 0.05
#>   gamma   (administration, per year)   : 0.002
#>   zillmer (Zillmer rate)               : 0.04
# 40% of the first-year premiums (commission), 10% of renewal premiums,
# 75 per policy in year 1 and 25 a year afterwards, sum insured 100000
expenseLoading(alpha = 50 / 1e5, beta = 0.10, beta1 = 0.40,
               gamma = 25 / 1e5)
#> Expense loadings (fractions of the sum insured unless stated)
#>   alpha   (acquisition, at inception) : 0.0005
#>   beta    (collection, of each premium): 0.1
#>   beta1   (of first-year premiums)     : 0.4
#>   gamma   (administration, per year)   : 0.00025
#>   zillmer (Zillmer rate)               : 0.0005
```
