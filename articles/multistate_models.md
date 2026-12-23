# Multi-state models: healthy, disabled, dead

In a multiple decrement table (`mdt`) every exit is final. Disability
income, long-term care and similar covers need more: a disabled life can
die or recover, and premiums and benefits depend on the state occupied.
Four functions deal with this case in discrete time:

| Function                                                                                                       | Purpose                                                                                       |
|----------------------------------------------------------------------------------------------------------------|-----------------------------------------------------------------------------------------------|
| [`mdtToMarkovchainList()`](https://spedygiorgio.github.io/lifecontingencies/reference/mdtToMarkovchainList.md) | joins one `mdt` for each transient state into a chain with one transition matrix for each age |
| [`tpxij()`](https://spedygiorgio.github.io/lifecontingencies/reference/tpxij.md)                               | transition probabilities over several years                                                   |
| [`apvMultistate()`](https://spedygiorgio.github.io/lifecontingencies/reference/apvMultistate.md)               | actuarial present value of amounts paid in a state or on a transition                         |
| [`reserveMultistate()`](https://spedygiorgio.github.io/lifecontingencies/reference/apvMultistate.md)           | net premium reserve in every state                                                            |

The chain is a `markovchainList` of the **markovchain** package
(Spedicato, Giorgio Alfredo 2015), which is optional: install it to use
these functions and to run the code below.

The functions are explained on an examination question with published
answers, then applied to two sets of empirical data: survey data from
the United States, with recovery, and an Italian long-term care table.

## The functions, on a published example

Question 28 of the sample questions for the Society of Actuaries ALTAM
examination (Society of Actuaries 2023), originally in the Fall 2018
examination, has the states healthy, sick and dead. For an age $60 + k$,
$k = 0,\ldots,9$, the annual probabilities are

| from    | healthy        | sick   | dead           |
|---------|----------------|--------|----------------|
| healthy | $0.90 - 0.01k$ | $0.05$ | $0.05 + 0.01k$ |
| sick    | $0.70 - 0.01k$ | $0.20$ | $0.10 + 0.01k$ |

### From tables to a chain: `mdtToMarkovchainList()`

Each transient state needs its own `mdt`, whose decrements are the exits
from that state. The helper below turns annual probabilities into a
table; with observed decrements the `mdt` is created directly from the
counts.

``` r
mdtFromProbs <- function(q, ages, name) {
  lx <- 1e6 * cumprod(c(1, 1 - rowSums(q)))[seq_along(ages)]
  new("mdt", name = name, table = data.frame(x = ages, lx = lx, q * lx))
}
```

``` r
k <- 0:9
healthy <- mdtFromProbs(cbind(sickness = rep(0.05, 10), dead = 0.05 + 0.01 * k),
                        ages = 60 + k, name = "healthy")
sick <- mdtFromProbs(cbind(recovery = 0.70 - 0.01 * k, dead = 0.10 + 0.01 * k),
                     ages = 60 + k, name = "sick")
```

`to` tells which state each decrement leads to. A decrement that is not
listed, here `dead`, leads to the state bearing its own name; `dead` has
no table, hence it is absorbing.

``` r
soa <- mdtToMarkovchainList(
  tables = list(healthy = healthy, sick = sick),
  to = list(healthy = c(sickness = "sick"), sick = c(recovery = "healthy")))
soa[[1]]     # age 60
#> 60 
#>  A  3 - dimensional discrete Markov Chain defined by the following states: 
#>  healthy, sick, dead 
#>  The transition matrix  (by rows)  is defined as follows: 
#>         healthy sick dead
#> healthy     0.9 0.05 0.05
#> sick        0.7 0.20 0.10
#> dead        0.0 0.00 1.00
```

### Transition probabilities: `tpxij()`

`tpxij(object, x, t, from, to)` multiplies the matrices of ages
$x,\ldots,x + t - 1$. The question asks for the probability that a
healthy life aged 60 is sick after two years, 0.055:

``` r
tpxij(soa, x = 60, t = 2, from = "healthy")
#> healthy    sick    dead 
#>  0.8355  0.0550  0.1095
tpxij(soa, x = 60, t = 0:5, from = "healthy", to = "sick")
#> [1] 0.0000000 0.0500000 0.0550000 0.0527750 0.0491870 0.0452152
```

### Present values: `apvMultistate()`

There are two kinds of payment:

- `stateBenefits`, paid at the start of each year to a life in a given
  state;
- `transitionBenefits`, paid at the end of the year in which a
  transition occurs, as a matrix with the state left by row and the
  state entered by column.

The question supplies the following values for a life aged 62, eight
years and an interest rate of 6%. They are reproduced within one unit of
the last digit printed:

``` r
death <- matrix(1, 2, 1, dimnames = list(c("healthy", "sick"), "dead"))
value <- function(from) c(
  insurance = apvMultistate(soa, 62, 8, 0.06, transitionBenefits = death,
                            from = from),
  annuityHealthy = apvMultistate(soa, 62, 8, 0.06,
                                 stateBenefits = c(healthy = 1), from = from),
  annuitySick = apvMultistate(soa, 62, 8, 0.06,
                              stateBenefits = c(sick = 1), from = from))
published <- rbind(healthy = c(0.46667, 4.7328, 0.2533),
                   sick = c(0.49680, 3.3340, 1.4060))
computed <- rbind(healthy = value("healthy"), sick = value("sick"))
round(computed, 5)
#>         insurance annuityHealthy annuitySick
#> healthy   0.46666        4.73283     0.25333
#> sick      0.49680        3.33402     1.40597
max(abs(computed - published))
#> [1] 3.382558e-05
```

### Reserves by state: `reserveMultistate()`

The policy pays 50,000 on death. From the third year the premium is
5,000, waived while sick, and maintenance costs are 150 a year in both
states. Costs that depend on the state can be passed among the
`stateBenefits`, and `premium` sets the premium instead of the
equivalence principle:

``` r
reserveMultistate(soa, x = 60, n = 10, t = 2:3, i = 0.06,
                  stateBenefits = c(healthy = 150, sick = 150),
                  transitionBenefits = 50000 * death,
                  premium = 5000, premiumStates = "healthy")
#>     healthy      sick dead
#> 2  416.9594  8881.114    0
#> 3 1787.6503 10196.893    0
```

The published reserves are 417 (healthy) and 8,881 (sick) at time 2 and
1,788 (healthy) at time 3. The solution finds about 10,200 for a sick
life at time 3 by a recursion on these rounded figures, which explains
the small difference. The amounts change with the policy year if
`stateBenefits` is a matrix with one row for each year, or
`transitionBenefits` a list of matrices.

## Survey data with recovery: Health and Retirement Study

Fong, Shao, and Sherris (2015) estimate the transitions between
functional states of older Americans from the Health and Retirement
Study, 1998-2010. A person is disabled when having difficulty with two
or more activities of daily living. Appendix B of the working paper
(CEPAR 2013/16) prints the observed transitions and the years of
exposure. These are the figures for males:

``` r
hrs <- data.frame(
  age = seq(50, 95, by = 5),
  disability = c(13, 80, 160, 222, 282, 310, 274, 236, 126, 40),
  recovery = c(10, 61, 143, 148, 141, 113, 108, 56, 28, 4),
  deathNondisabled = c(5, 60, 192, 325, 405, 447, 446, 325, 186, 50),
  deathDisabled = c(2, 20, 37, 85, 120, 143, 192, 203, 140, 52),
  yearsNondisabled = c(1742.9, 7039.6, 13611.0, 15504.6, 13182.1,
                       10011.6, 6427.7, 3089.7, 977.9, 169.0),
  yearsDisabled = c(111.5, 454.5, 870.4, 1096.8, 1247.1,
                    1254.5, 1159.5, 921.1, 414.6, 119.9))
colSums(hrs[, 2:5])     # printed totals: 1743, 812, 2441, 994
#>       disability         recovery deathNondisabled    deathDisabled 
#>             1743              812             2441              994
```

Transitions divided by exposure give the intensities, assumed constant
in each age band. No graduation is applied.

``` r
rates <- with(hrs, data.frame(age,
  disability = disability / yearsNondisabled,
  recovery = recovery / yearsDisabled,
  deathNondisabled = deathNondisabled / yearsNondisabled,
  deathDisabled = deathDisabled / yearsDisabled))
round(rates, 4)
#>    age disability recovery deathNondisabled deathDisabled
#> 1   50     0.0075   0.0897           0.0029        0.0179
#> 2   55     0.0114   0.1342           0.0085        0.0440
#> 3   60     0.0118   0.1643           0.0141        0.0425
#> 4   65     0.0143   0.1349           0.0210        0.0775
#> 5   70     0.0214   0.1131           0.0307        0.0962
#> 6   75     0.0310   0.0901           0.0446        0.1140
#> 7   80     0.0426   0.0931           0.0694        0.1656
#> 8   85     0.0764   0.0608           0.1052        0.2204
#> 9   90     0.1288   0.0675           0.1902        0.3377
#> 10  95     0.2367   0.0334           0.2959        0.4337
```

An intensity is not yet an annual probability: during a year a person
may become disabled and recover, or become disabled and die. The matrix
exponential of the intensities accounts for all these paths and gives
the state occupied at the end of the year, which is what the tables must
contain.

``` r
# exp(G) by its power series, adequate for the small intensities used here
expMatrix <- function(G) {
  term <- out <- diag(nrow(G))
  for (j in 1:40) {
    term <- term %*% G / j
    out <- out + term
  }
  out
}
ages <- 50:99
P <- lapply(findInterval(ages, rates$age), function(b) {
  r <- rates[b, ]
  expMatrix(rbind(
    c(-r$disability - r$deathNondisabled, r$disability, r$deathNondisabled),
    c(r$recovery, -r$recovery - r$deathDisabled, r$deathDisabled),
    c(0, 0, 0)))
})
nondisabled <- mdtFromProbs(
  cbind(disability = sapply(P, `[`, 1, 2), dead = sapply(P, `[`, 1, 3)),
  ages, "HRS males, nondisabled")
disabled <- mdtFromProbs(
  cbind(recovery = sapply(P, `[`, 2, 1), dead = sapply(P, `[`, 2, 3)),
  ages, "HRS males, disabled")
hrsChain <- mdtToMarkovchainList(
  tables = list(nondisabled = nondisabled, disabled = disabled),
  to = list(nondisabled = c(disability = "disabled"),
            disabled = c(recovery = "nondisabled")))
```

Twenty years after age 65:

``` r
round(tpxij(hrsChain, x = 65, t = 20), 4)
#>             nondisabled disabled   dead
#> nondisabled      0.3108   0.0666 0.6227
#> disabled         0.2084   0.0544 0.7372
#> dead             0.0000   0.0000 1.0000
```

With an interest rate of zero and one unit paid in a state,
[`apvMultistate()`](https://spedygiorgio.github.io/lifecontingencies/reference/apvMultistate.md)
counts the years started in that state, here from age 65 up to age 100,
with the initial state by column:

``` r
sapply(c("nondisabled", "disabled"), function(from)
  sapply(c(nondisabled = "nondisabled", disabled = "disabled"), function(s)
    apvMultistate(hrsChain, x = 65, i = 0, from = from,
                  stateBenefits = setNames(1, s))))
#>             nondisabled disabled
#> nondisabled   15.346517 7.292314
#> disabled       1.730487 6.168645
```

Consider a cover paying 12,000 at the start of each year of disability
up to age 100, with a level premium due while nondisabled, at 3%. The
contract terms are ours, the probabilities are those of the survey.

``` r
care <- c(disabled = 12000)
hrsPremium <- apvMultistate(hrsChain, x = 65, i = 0.03, stateBenefits = care) /
  apvMultistate(hrsChain, x = 65, i = 0.03, stateBenefits = c(nondisabled = 1))
hrsPremium
#> [1] 1106.585
V <- reserveMultistate(hrsChain, x = 65, t = c(0, 5, 10, 15, 20, 25, 30),
                       i = 0.03, stateBenefits = care)
round(V)
#>    nondisabled disabled dead
#> 0            0    56935    0
#> 5         2439    57550    0
#> 10        4082    56046    0
#> 15        5012    48384    0
#> 20        6267    43662    0
#> 25        5633    34194    0
#> 30        4379    28293    0
```

The level premium builds up a reserve while nondisabled, up to age 85,
because incidence rises with age. For a disabled life the reserve falls
from age 70 on, as higher mortality and the approaching end of the cover
shorten the payments.

Recovery matters. With the same incidence and mortality but no recovery,
the premium would be:

``` r
P0 <- lapply(findInterval(ages, rates$age), function(b) {
  r <- rates[b, ]
  expMatrix(rbind(
    c(-r$disability - r$deathNondisabled, r$disability, r$deathNondisabled),
    c(0, -r$deathDisabled, r$deathDisabled),
    c(0, 0, 0)))
})
noRecovery <- mdtToMarkovchainList(
  tables = list(
    nondisabled = mdtFromProbs(cbind(disabled = sapply(P0, `[`, 1, 2),
                                     dead = sapply(P0, `[`, 1, 3)), ages, "N"),
    disabled = mdtFromProbs(cbind(dead = sapply(P0, `[`, 2, 3)), ages, "F")))
```

``` r
apvMultistate(noRecovery, x = 65, i = 0.03, stateBenefits = care) /
  apvMultistate(noRecovery, x = 65, i = 0.03, stateBenefits = c(nondisabled = 1))
#> [1] 1601.078
```

This is not a tariff: the rates are crude, refer to a survey population
rather than to insured lives, and do not depend on the time already
spent in disability.

## An Italian long-term care table, without recovery

The **markovchain** package distributes, in `ltdItaData.txt`, annual
probabilities by age for the states active, ill and dead, taken from De
Angelis, Paolo and Di Falco, L. (2016). The ill cannot recover. The
columns are the probabilities from active to dead (`pAD`), ill to dead
(`pID`) and active to ill (`pAI`).

``` r
ita <- read.table(system.file("extdata", "ltdItaData.txt",
                              package = "markovchain"),
                  header = TRUE, sep = ";", dec = ".")
ita <- ita[ita$age <= 120, ]
ita[ita$age %in% c(60, 70, 80, 90), ]
#>    age         pAD       pID         pAI       pAA
#> 41  60 0.004910714 0.1751142 0.002037958 0.9930513
#> 51  70 0.011581567 0.1906559 0.006986244 0.9814322
#> 61  80 0.031308787 0.2290261 0.025414794 0.9432764
#> 71  90 0.087963844 0.3303357 0.064708653 0.8473275
```

``` r
itaChain <- mdtToMarkovchainList(tables = list(
  active = mdtFromProbs(cbind(ill = ita$pAI, dead = ita$pAD),
                        ita$age, "active"),
  ill = mdtFromProbs(cbind(dead = ita$pID), ita$age, "ill")))
```

The vignette of **markovchain** estimates by simulation the single
premium, at age 80 and 2%, of a benefit of 12,000 for each year of
illness. The recursion gives it exactly:

``` r
itaSingle <- apvMultistate(itaChain, x = 80, i = 0.02,
                           stateBenefits = c(ill = 12000))
itaSingle
#> [1] 12449.72
```

Since the model is a `markovchainList`, the simulation remains
available, for instance to study the distribution of the cost:

``` r
set.seed(2026)
from80 <- new("markovchainList", name = "from age 80",
              markovchains = itaChain@markovchains[ita$age >= 80])
paths <- markovchain::rmarkovchain(10000, from80, what = "matrix",
                                   t0 = "active", include.t0 = TRUE)
years <- seq_len(length(from80@markovchains))
cost <- drop((paths[, years] == "ill") %*% (12000 * 1.02^-(years - 1)))
c(mean = mean(cost), standardError = sd(cost) / sqrt(length(cost)),
  neverIll = mean(cost == 0))
#>          mean standardError      neverIll 
#>    12635.5695      213.9862        0.5830
quantile(cost, c(0.5, 0.75, 0.95, 0.99))
#>      50%      75%      95%      99% 
#>     0.00 19113.07 56561.51 96356.35
```

Without recovery and with payments on transition only, a single `mdt`
would be enough, and
[`premium()`](https://spedygiorgio.github.io/lifecontingencies/reference/premium.md)
and
[`reserve()`](https://spedygiorgio.github.io/lifecontingencies/reference/reserve.md)
with `decrementBenefits` give the same results.

## Assumptions and limits

- Time is discrete: whole years, amounts in a state paid at the start of
  the year, amounts on transition at the end.
- The Markov property: probabilities depend on the age and the state,
  not on the time spent in the state.
- Reserves are net of expenses, except for costs that are passed as
  `stateBenefits`.
- The accuracy of the results is that of the tables: the intensities of
  a survey or of a portfolio should be graduated before being used in
  practice.

## References

De Angelis, Paolo, and Di Falco, L. 2016. *Assicurazioni sulla salute:
caratteristiche, modelli attuariali e basi tecniche*. Il Mulino. Il
Mulino.

Fong, Joelle H., Adam W. Shao, and Michael Sherris. 2015. “Multistate
Actuarial Models of Functional Disability.” *North American Actuarial
Journal* 19 (1): 41–59. <https://doi.org/10.1080/10920277.2014.978025>.

Society of Actuaries. 2023. “Advanced Long-Term Actuarial Mathematics
(ALTAM): Sample Questions and Solutions.”
<https://www.soa.org/globalassets/assets/files/edu/2023/spring/2023-07-altam-sample-questions.pdf>.

Spedicato, Giorgio Alfredo. 2015. *Markovchain: Discrete Time Markov
Chains Made Easy*.
