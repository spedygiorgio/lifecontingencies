# Life table from a parametric mortality law

Builds a `lifetable` (or an `actuarialtable` when an interest rate is
given) whose survivors follow a parametric law for the force of
mortality \\\mu_x\\.

## Usage

``` r
lifetableFromLaw(
  law = c("makeham", "gompertz", "weibull", "demoivre", "exponential"),
  params = list(),
  x = 0:130,
  radix = 1e+05,
  interest = NULL,
  name = NULL
)
```

## Arguments

- law:

  One of `"makeham"` (\\\mu_x = A + B c^x\\), `"gompertz"` (\\\mu_x = B
  c^x\\), `"weibull"` (\\\mu_x = k x^n\\), `"demoivre"` (\\\mu_x =
  1/(\omega - x)\\), `"exponential"` (\\\mu_x = \mu\\), or a function
  returning the force of mortality at a vector of ages (integrated
  numerically).

- params:

  A named list (or vector) of parameters: `A`, `B`, `c` for Makeham;
  `B`, `c` for Gompertz; `k`, `n` for Weibull; `omega` for de Moivre;
  `mu` for the exponential law. Ignored when `law` is a function.

- x:

  Consecutive integer ages of the table. Ages with no survivors are
  dropped.

- radix:

  Number of lives at the first age.

- interest:

  Optional interest rate; if given an `actuarialtable` is returned.

- name:

  Name of the table.

## Value

A `lifetable` or `actuarialtable` object.

## Details

The survivors are \\l_x = l\_{x_0}
\exp\left(-\int\_{x_0}^{x}\mu_s\\ds\right)\\, computed in closed form
for the built-in laws.

## References

Dickson, D.C.M., Hardy, M.R., Waters, H.R. (2013), *Actuarial
Mathematics for Life Contingent Risks*, 2nd ed., Cambridge University
Press, section 2.7.

## See also

[`sultAct`](https://spedygiorgio.github.io/lifecontingencies/reference/sultAct.md),
[`adjustTable`](https://spedygiorgio.github.io/lifecontingencies/reference/adjustTable.md)

## Examples

``` r
# the Standard Ultimate Life Table (see also data(sultAct))
sult <- lifetableFromLaw("makeham", list(A = 0.00022, B = 2.7e-6, c = 1.124),
                         x = 20:130, interest = 0.05)
axn(sult, 65)
#> [1] 13.54979
# a custom force of mortality
lt <- lifetableFromLaw(function(x) 0.0001 + 0.00003 * exp(0.1 * x), x = 0:110)
exn(lt, 40)
#> [1] 35.5232
```
