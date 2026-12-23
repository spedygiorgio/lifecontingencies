# Transition probabilities of a multi-state model

Probability that a life aged `x` in state `from` is in state `to` after
`t` years, \\{}\_tp_x^{ij}\\, obtained as the product of the annual
transition matrices.

## Usage

``` r
tpxij(object, x, t = 1, from = NULL, to = NULL)
```

## Arguments

- object:

  A `markovchainList` with one chain for each age, named after the age,
  as returned by
  [`mdtToMarkovchainList`](https://spedygiorgio.github.io/lifecontingencies/reference/mdtToMarkovchainList.md).

- x:

  Integer age.

- t:

  Whole number of years; several values are allowed when both `from` and
  `to` are given.

- from, to:

  Names of the initial and final state. If omitted, all the states are
  returned.

## Value

A vector along `t` if both `from` and `to` are given; otherwise a vector
named with the omitted state, or the whole matrix (initial states by
row) if both are omitted.

## Details

`tpxij(object, x, t, "healthy", "healthy")` is the probability of being
healthy after `t` years, including the lives that left the state and
came back, not that of staying healthy all along.

## References

Finan, M.B. *A Reading of the Theory of Life Contingency Models: A
Preparation for Exam MLC/3L*, section 74.

## See also

[`mdtToMarkovchainList`](https://spedygiorgio.github.io/lifecontingencies/reference/mdtToMarkovchainList.md),
[`apvMultistate`](https://spedygiorgio.github.io/lifecontingencies/reference/apvMultistate.md)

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
  tpxij(hdd, x = 60, t = 2)
  tpxij(hdd, x = 60, t = 0:3, from = "healthy", to = "disabled")
}
#> [1] 0.0000000 0.0800000 0.1470000 0.2024608
```
