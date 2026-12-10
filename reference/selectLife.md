# Life table of a life selected at a given age

Turns a select and ultimate table into an ordinary table for a life
selected at age \\\[x\]\\: select rates for the select period, ultimate
rates afterwards. All actuarial functions of the package then give
select values, for example `axn(selectLife(st, 50), 50)` is \\\ddot
a\_{\[50\]}\\ and `axn(selectLife(st, 50), 51)` is \\\ddot
a\_{\[50\]+1}\\.

## Usage

``` r
selectLife(object, x, interest = NULL)
```

## Arguments

- object:

  A
  [`selecttable`](https://spedygiorgio.github.io/lifecontingencies/reference/selecttable-class.md).

- x:

  Age at selection (a single value in `object@x`).

- interest:

  Interest rate. By default that of the ultimate table if it is an
  `actuarialtable`; if neither is available a `lifetable` is returned.

## Value

A `lifetable` or `actuarialtable` with ages from `x` to the last age of
the ultimate table.

## Details

Following the usual presentation of select tables, the select survivors
are obtained backwards from the ultimate ones, \\l\_{\[x\]+d} =
l\_{x+d}\\ and \\l\_{\[x\]+j} = l\_{\[x\]+j+1}/p\_{\[x\]+j}\\, so the
ultimate ages keep the survivors of the ultimate table.

## See also

[`selectTable`](https://spedygiorgio.github.io/lifecontingencies/reference/selectTable.md)

## Examples

``` r
# see selectTable()
```
