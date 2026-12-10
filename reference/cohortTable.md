# Cohort life table from projected mortality rates

Extracts the cohort of a birth year from a matrix of projected mortality
rates by age and calendar year, such as the rates forecast by StMoMo or
demography.

## Usage

``` r
cohortTable(
  rates,
  birthYear,
  type = c("qx", "mx"),
  radix = 1e+05,
  interest = NULL,
  name = NULL
)
```

## Arguments

- rates:

  Matrix of mortality rates, one row per age and one column per calendar
  year; row names are the (consecutive integer) ages and column names
  the years.

- birthYear:

  Birth year of the cohort.

- type:

  `"qx"` for one-year death probabilities or `"mx"` for central death
  rates, converted with \\q = 1 - e^{-m}\\.

- radix:

  Number of lives at the first age.

- interest:

  Optional interest rate; if given an `actuarialtable` is returned.

- name:

  Name of the result.

## Value

A `lifetable` or `actuarialtable`.

## Details

The rate at age \\x\\ is read in calendar year `birthYear + x`. Years
outside the matrix use the nearest column (the first or the last
projected year), and a warning says how many ages were affected.

## See also

[`generationalTable`](https://spedygiorgio.github.io/lifecontingencies/reference/generationalTable.md)

## Examples

``` r
ages <- 60:100; years <- 2020:2070
m <- outer(ages, years, function(a, y) 0.00005 * exp(0.095 * a) * 0.985^(y - 2020))
dimnames(m) <- list(ages, years)
coh <- cohortTable(m, birthYear = 1960, type = "mx", interest = 0.02)
axn(coh, 65)
#> [1] 13.7864
```
