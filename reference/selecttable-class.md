# Select and ultimate life table

S4 class for a select-and-ultimate life table.

## Usage

``` r
# S4 method for class 'selecttable'
show(object)
```

## Arguments

- object:

  A `selecttable` object.

## Slots

- `x`:

  Consecutive integer ages at selection.

- `selectQ`:

  Matrix of select mortality rates: row `j` and column `d` hold
  \\q\_{\[x_j\]+d-1}\\.

- `ultimate`:

  The ultimate table, a `lifetable` or `actuarialtable`.

- `name`:

  Name of the table.

## See also

[`selectTable`](https://spedygiorgio.github.io/lifecontingencies/reference/selectTable.md),
[`selectLife`](https://spedygiorgio.github.io/lifecontingencies/reference/selectLife.md)
