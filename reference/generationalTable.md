# Generational life table from mortality improvement rates

Projects a base life table with annual mortality improvement rates and
returns the cohort table of a birth year (or the period table of a
calendar year).

## Usage

``` r
generationalTable(
  object,
  improvement,
  baseYear,
  birthYear = NULL,
  year = NULL,
  interest = NULL,
  name = NULL
)
```

## Arguments

- object:

  Base `lifetable` or `actuarialtable`, giving the mortality rates of
  calendar year `baseYear`.

- improvement:

  Annual improvement rates \\AI_x\\: a single number, a vector with one
  value per age of `object`, or a matrix with one row per age and one
  column per calendar year (column names are the years). For years
  outside the columns the nearest column is used.

- baseYear:

  Calendar year of the base table.

- birthYear:

  Birth year of the cohort.

- year:

  Calendar year of a period table; used instead of `birthYear`.

- interest:

  Interest rate of the result; by default that of `object` if it is an
  `actuarialtable`.

- name:

  Name of the result.

## Value

A `lifetable` or `actuarialtable` over the ages of `object`.

## Details

The mortality rate at age \\x\\ in calendar year \\y\\ is \$\$q_x(y) =
q_x(\textrm{base}) \prod\_{t=b+1}^{y} (1 - AI_x(t))\$\$ (with the
reciprocal product for \\y \< b\\, where \\b\\ is `baseYear`). The
cohort born in year \\c\\ uses \\q_x(c + x)\\; a period table uses
\\q_x(y)\\ at every age.

## See also

[`cohortTable`](https://spedygiorgio.github.io/lifecontingencies/reference/cohortTable.md),
[`adjustTable`](https://spedygiorgio.github.io/lifecontingencies/reference/adjustTable.md)

## Examples

``` r
data(soa08Act)
# 1.5% yearly improvement at all ages, base year 2020
coh1960 <- generationalTable(soa08Act, 0.015, baseYear = 2020, birthYear = 1960)
coh1990 <- generationalTable(soa08Act, 0.015, baseYear = 2020, birthYear = 1990)
c(axn(coh1960, 65), axn(coh1990, 65), axn(soa08Act, 65))
#> [1] 10.557612 11.883893  9.896928
# period table for 2040
axn(generationalTable(soa08Act, 0.015, baseYear = 2020, year = 2040), 65)
#> [1] 10.76931
```
