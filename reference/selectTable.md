# Create a select and ultimate table

Create a select and ultimate table

## Usage

``` r
selectTable(x, selectQ, ultimate, name = "Select table")
```

## Arguments

- x:

  Consecutive integer ages at selection.

- selectQ:

  Matrix of select mortality rates, one row per age in `x` and one
  column per select duration: element `[j, d]` is \\q\_{\[x_j\]+d-1}\\.
  A vector is taken as a one-year select period.

- ultimate:

  A `lifetable` or `actuarialtable` with the ultimate mortality.

- name:

  Name of the table.

## Value

A
[`selecttable`](https://spedygiorgio.github.io/lifecontingencies/reference/selecttable-class.md)
object.

## References

Dickson, D.C.M., Hardy, M.R., Waters, H.R. (2013), *Actuarial
Mathematics for Life Contingent Risks*, 2nd ed., Cambridge University
Press, sections 3.7–3.9.

## See also

[`selectLife`](https://spedygiorgio.github.io/lifecontingencies/reference/selectLife.md),
[`readXTbML`](https://spedygiorgio.github.io/lifecontingencies/reference/readXTbML.md)

## Examples

``` r
# The Standard Select Survival Model: SULT ultimate mortality, two-year
# select period with mu_[x]+s = 0.9^(2 - s) mu_(x+s)
data(sultAct)
mu <- function(a) 0.00022 + 2.7e-6 * 1.124^a
qsel <- t(sapply(20:80, function(a) sapply(0:1, function(j)
  1 - exp(-integrate(function(s) 0.9^(2 - s) * mu(a + s), j, j + 1)$value))))
sssm <- selectTable(20:80, qsel, sultAct, name = "Standard Select Survival Model")
sssm
#> Select and ultimate table: Standard Select Survival Model 
#> Ages at selection: 20 - 80 ; select period: 2 years
#> Ultimate table: SOA Standard Ultimate Life Table (ages 20 - 130 )
#> Interest rate: 0.05 
# annuity for a life selected at 65 and for a life now 65 selected at 64
axn(selectLife(sssm, 65), 65)
#> [1] 13.56444
axn(selectLife(sssm, 64), 65)
#> [1] 13.55351
axn(sultAct, 65)
#> [1] 13.54979
```
