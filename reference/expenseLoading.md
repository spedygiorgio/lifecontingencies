# Expense loadings for premiums and reserves

Builds the expense loadings used by
[`premium`](https://spedygiorgio.github.io/lifecontingencies/reference/premium.md)
and
[`reserve`](https://spedygiorgio.github.io/lifecontingencies/reference/reserve.md),
following the continental \\(\alpha, \beta, \gamma)\\ convention.

## Usage

``` r
expenseLoading(alpha = 0, beta = 0, gamma = 0, zillmer = alpha)
```

## Arguments

- alpha:

  Acquisition costs, as a fraction of the sum insured, incurred once at
  inception.

- beta:

  Collection costs, as a fraction of each gross premium.

- gamma:

  Administration costs, as a fraction of the sum insured per year,
  payable in advance for the whole contract term while the insured is
  alive.

- zillmer:

  Zillmer rate, as a fraction of the sum insured, used by the Zillmer
  reserve. Defaults to `alpha` (full zillmerisation); set a lower value
  when regulation caps the rate.

## Value

An object of class `"expenseLoading"` (a named list).

## Details

With sum insured \\S\\, benefit value \\A\\ per unit of sum insured,
premium annuity \\\ddot a^{P}\\ (over the premium term) and
administration annuity \\\ddot a^{n}\\ (over the contract term), the
gross premium \\P'\\ solves \$\$P'\\\ddot a^{P} = S A + \alpha S + \beta
P' \ddot a^{P} + \gamma S \ddot a^{n},\$\$ that is \$\$P' = S\\\frac{A +
\alpha + \gamma\\\ddot a^{n}}{(1-\beta)\\\ddot a^{P}}.\$\$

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
```
