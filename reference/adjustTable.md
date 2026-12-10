# Extra mortality: adjust a life table

Returns a copy of a life table with substandard (or preferred)
mortality, combining an age rating, a multiplicative factor on \\q_x\\
and an additive constant force of mortality.

## Usage

``` r
adjustTable(object, qxMultiplier = 1, ageShift = 0, addForce = 0, name = NULL)
```

## Arguments

- object:

  A `lifetable` or `actuarialtable` object.

- qxMultiplier:

  Factor applied to \\q_x\\ (capped at 1). A single number or one value
  per age of the table.

- ageShift:

  Integer age rating: \\q_x\\ is replaced by \\q\_{x+s}\\. Ages beyond
  the table get \\q = 1\\.

- addForce:

  Additional constant force of mortality, so that \\p_x\\ becomes \\p_x
  e^{-c}\\. A single number or one value per age.

- name:

  Name of the new table; by default the original name with a suffix.

## Value

An object of the same class as `object`.

## Details

The adjustments are applied in the order age shift, multiplier, additive
force. The radix and the ages of the original table are kept; an
`actuarialtable` keeps its interest rate.

## References

Dickson, D.C.M., Hardy, M.R., Waters, H.R. (2013), *Actuarial
Mathematics for Life Contingent Risks*, 2nd ed., Cambridge University
Press, section 3.10.

## See also

[`lifetableFromLaw`](https://spedygiorgio.github.io/lifecontingencies/reference/lifetableFromLaw.md)

## Examples

``` r
data(soa08Act)
# 150% mortality, a 3-year age rating, or an extra force of 0.005
Axn(adjustTable(soa08Act, qxMultiplier = 1.5), 50)
#> [1] 0.3011754
Axn(adjustTable(soa08Act, ageShift = 3), 50)
#> [1] 0.2817206
Axn(adjustTable(soa08Act, addForce = 0.005), 50)
#> [1] 0.2850655
Axn(soa08Act, 50)
#> [1] 0.2490475
```
