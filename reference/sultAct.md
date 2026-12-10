# SOA Standard Ultimate Life Table with interest rate at 5%

The Standard Ultimate Life Table (SULT) of the Society of Actuaries,
used in Dickson, Hardy and Waters (2013) and in the SOA LTAM/ALTAM
examinations, as an `actuarialtable` with interest at 5%.

## Usage

``` r
data(sultAct)
```

## Format

Formal class `actuarialtable` with ages 20 to 130, \\l\_{20} = 100000\\
and `interest = 0.05`.

## Source

Society of Actuaries, *LTAM Standard Ultimate Life Table* (2018),
<https://www.soa.org/globalassets/assets/Files/Edu/2018/ltam-standard-ultimate-life-table.pdf>

## Details

Survivors follow Makeham's law \\\mu_x = A + B c^x\\ with \\A =
0.00022\\, \\B = 2.7 \times 10^{-6}\\, \\c = 1.124\\; the table was
built with
`lifetableFromLaw("makeham", list(A = 0.00022, B = 2.7e-6, c = 1.124), x = 20:130, interest = 0.05)`.

## References

Dickson, D.C.M., Hardy, M.R., Waters, H.R. (2013), *Actuarial
Mathematics for Life Contingent Risks*, 2nd ed., Cambridge University
Press, Appendix D.

## See also

[`lifetableFromLaw`](https://spedygiorgio.github.io/lifecontingencies/reference/lifetableFromLaw.md)

## Examples

``` r
data(sultAct)
axn(sultAct, 65)   # 13.5498 in the published table
#> [1] 13.54979
Axn(sultAct, 65)   # 0.35477
#> [1] 0.3547719
```
