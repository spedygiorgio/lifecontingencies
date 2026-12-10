# Read a mortality table in XTbML format

Reads a table in the SOA XML table format (XTbML), as distributed by the
SOA Mortality and Other Rate Tables site (<https://mort.soa.org>).

## Usage

``` r
readXTbML(file, interest = NULL, radix = 1e+05, raw = FALSE)
```

## Arguments

- file:

  Path (or connection) to an XTbML file.

- interest:

  Optional interest rate; if given, the life tables returned are
  `actuarialtable` objects.

- radix:

  Number of lives at the first age of the ultimate table.

- raw:

  If `TRUE` the parsed tables are returned as a list of data frames
  without building table objects.

## Value

A `lifetable`/`actuarialtable`, a
[`selecttable`](https://spedygiorgio.github.io/lifecontingencies/reference/selecttable-class.md)
or a list.

## Details

An XTbML file holds one or more `<Table>` elements. A table indexed by
age alone is read as mortality rates \\q_x\\; a table indexed by age at
selection and duration is read as select rates. With one age-indexed
table a `lifetable` is returned; with a select table followed by its
ultimate table, a
[`selecttable`](https://spedygiorgio.github.io/lifecontingencies/reference/selecttable-class.md);
otherwise (or with `raw = TRUE`) a list with the name and the tables in
long format. Values are divided by \\10^s\\ where \\s\\ is the table's
`ScalingFactor`. The parser handles the age and duration layouts used by
mortality tables; other content types should be read with `raw = TRUE`.

## See also

[`selectTable`](https://spedygiorgio.github.io/lifecontingencies/reference/selectTable.md)

## Examples

``` r
f <- system.file("extdata", "sssm-example.xml", package = "lifecontingencies")
st <- readXTbML(f, interest = 0.05)
st
#> Select and ultimate table: Standard Select Survival Model (example) 
#> Ages at selection: 20 - 80 ; select period: 2 years
#> Ultimate table: Standard Select Survival Model (example) (ages 20 - 130 )
#> Interest rate: 0.05 
axn(selectLife(st, 60), 60)
#> [1] 14.9134
str(readXTbML(f, raw = TRUE), max.level = 1)
#> List of 2
#>  $ name  : chr "Standard Select Survival Model (example)"
#>  $ tables:List of 2
```
