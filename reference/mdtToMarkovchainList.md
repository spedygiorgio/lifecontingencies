# Multi-state model from multiple decrement tables

Builds the annual transition matrices of a discrete-time multi-state
model (e.g. healthy - disabled - dead) from one
[`mdt`](https://spedygiorgio.github.io/lifecontingencies/reference/mdt-class.md)
for each transient state. Each decrement of a table is a transition to
another state; states without a table are absorbing.

## Usage

``` r
mdtToMarkovchainList(
  tables,
  to = NULL,
  ages = NULL,
  name = "multi-state model"
)
```

## Arguments

- tables:

  Named list of `mdt` objects, one for each transient state. The names
  are the names of the states.

- to:

  Destination of the decrements: a named list with, for each state in
  `tables`, a character vector whose names are decrements and whose
  values are states. A decrement that is not listed leads to the state
  bearing its own name; with `to = NULL` this holds for all of them.

- ages:

  Consecutive integer ages, one transition matrix each. By default the
  ages supplied by the user when the tables were created that are common
  to all the tables and have survivors in each of them.

- name:

  Name of the resulting object.

## Value

A `markovchainList` with one `markovchain` for each age, named after the
age. It can be passed to
[`tpxij`](https://spedygiorgio.github.io/lifecontingencies/reference/tpxij.md),
[`apvMultistate`](https://spedygiorgio.github.io/lifecontingencies/reference/apvMultistate.md)
and
[`reserveMultistate`](https://spedygiorgio.github.io/lifecontingencies/reference/apvMultistate.md),
or to
[`markovchain::rmarkovchain()`](https://rdrr.io/pkg/markovchain/man/rmarkovchain.html)
to simulate the model.

## Details

The function needs the optional markovchain package and stops with an
informative error if it is not installed.

The probability of moving from state \\i\\ to state \\j\\ between ages
\\x\\ and \\x + 1\\ is \\d^{(j)}\_x / l_x\\, read from the table of
state \\i\\: at most one transition a year is recorded, so the tables
must give the state occupied at the end of the year. Transition
probabilities depend on the age only, not on the time spent in the
state.

Unlike `as(object, "markovchainList")`, which converts a single `mdt`
and makes every decrement absorbing, a state reached through a decrement
can be left again if it has its own table.

## See also

[`tpxij`](https://spedygiorgio.github.io/lifecontingencies/reference/tpxij.md),
[`apvMultistate`](https://spedygiorgio.github.io/lifecontingencies/reference/apvMultistate.md),
[`mdt`](https://spedygiorgio.github.io/lifecontingencies/reference/mdt-class.md)

## Examples

``` r
healthy <- new("mdt", name = "healthy", table = data.frame(x = 60:62,
  lx = c(1000, 900, 790), dead = c(20, 25, 30), disability = c(80, 85, 90)))
#> Added fictional decrement below last x and completed x and lx until zero.... 
#> Completed the table at top, all decrements on first cause 
disabled <- new("mdt", name = "disabled", table = data.frame(x = 60:62,
  lx = c(1000, 800, 620), dead = c(100, 90, 80), recovery = c(100, 90, 70)))
#> Added fictional decrement below last x and completed x and lx until zero.... 
#> Completed the table at top, all decrements on first cause 
if (requireNamespace("markovchain", quietly = TRUE)) {
  hdd <- mdtToMarkovchainList(
    tables = list(healthy = healthy, disabled = disabled),
    to = list(healthy = c(disability = "disabled"),
              disabled = c(recovery = "healthy")))
  hdd[[1]]
}
#> 60 
#>  A  3 - dimensional discrete Markov Chain defined by the following states: 
#>  healthy, disabled, dead 
#>  The transition matrix  (by rows)  is defined as follows: 
#>          healthy disabled dead
#> healthy      0.9     0.08 0.02
#> disabled     0.1     0.80 0.10
#> dead         0.0     0.00 1.00
#> 
```
