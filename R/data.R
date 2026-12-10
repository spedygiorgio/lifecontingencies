#' @title Italian Health Insurance Data
#' 
#' @description A list of data.frames containing transition probabilities by age (row) and year of projections
#' Transitions are split by males and females, and show probabilities of survival, death 
#' and transitions from Healthy to Disabled
#' 
#' @format a list containing eleven items (data.frames), and an mdt data object (HealthyMaleTable2013)
#' @source Paolo De Angelis, Luigi di Falco (a cura di). Assicurazioni sulla salute: caratteristiche, 
#' modelli attuariali e basi tecniche
"de_angelis_di_falco"

#' @title United States Social Security life tables
#' 
#' @description This data set contains period life tables for years 1990, 2000 and 2007. Both males and 
#' females life tables are reported.
#' @format A \code{data.frame} containing people surviving at the beginning of "age" at 2007, 2000, and 1990
#' split by gender
#' @details Reported age is truncated at the last age with lx>0.
#' @source See \url{https://www.ssa.gov/oact/NOTES/as120/LifeTables_Body.html}
#' @examples
#' data(demoUsa)
#' head(demoUsa)
"demoUsa"

#' @title Society of Actuaries life table
#' @description This table has been used by the classical book Actuarial Mathematics and by the Society 
#' of Actuaries for US professional examinations.
#' @usage data(soaLt)
#' @format A \code{data.frame} with 111 obs on the following 2 variables:
#' \describe{ \item{\code{x}}{a numeric vector} \item{\code{Ix}}{a numeric vector} }
#' @details Early ages have been sourced elsewhere because they are missing from the original data; SOA did not
#' provide population at risk data for certain spans of age (e.g. 1-5, 6-9, 11-14 and 16-19)
#' @references Actuarial Mathematics (Second Edition), 1997, by Bowers, N.L., Gerber, H.U., 
#' Hickman, J.C., Jones, D.A. and Nesbitt, C.J.
#' @examples 
#' data(soaLt)
#' head(soaLt)
"soaLt"

#' @title UK life tables
#' @description AM and AF one year mortality rate. Series of 1992
#' @usage data(demoUk)
#' @format A data frame with 74 observations on the following 3 variables:
#' \describe{ \item{\code{Age}}{Annuitant age} \item{\code{AM92}}{One year mortality rate (males)} \item{\code{AF92}}{One year mortality rate (females)} }
#' @details This data set shows the one year survival rates for males and females 
#' of the 1992 series. It has been taken from the Institute of Actuaries. 
#' The series cannot be directly used to create a life table since neither 
#' rates are not provided for ages below 16 nor for ages over 90. Various 
#' approach can be used to complete the series.
#' @source Institute of Actuaries
#' @references \url{https://www.actuaries.org.uk/learn-and-develop/continuous-mortality-investigation/cmi-mortality-and-morbidity-tables/92-series-tables}
#' @examples
#' data(demoUk)
#' head(demoUk)
"demoUk"

#' @title Japan Mortality Rates for life table construction
#' @description Two yearly mortality rates for each age
#' @usage data(demoJapan)
#' @format A data frame with 110 observations on the following 3 variables.
#' \describe{ \item{\code{JP8587M}}{Male life table} \item{\code{JP8587F}}{Female life table} \item{\code{age}}{Attained age} }
#' @details Downloaded in 2012 from Society of Actuaries (SOA) mortality table web site
#' @source SOA mortality web site
#' @examples
#' data(demoJapan)
#' head(demoJapan)
"demoJapan"

#' @title SOA Standard Ultimate Life Table with interest rate at 5\%
#' @description The Standard Ultimate Life Table (SULT) of the Society of
#' Actuaries, used in Dickson, Hardy and Waters (2013) and in the SOA LTAM/ALTAM
#' examinations, as an \code{actuarialtable} with interest at 5\%.
#' @usage data(sultAct)
#' @format Formal class \code{actuarialtable} with ages 20 to 130,
#' \eqn{l_{20} = 100000} and \code{interest = 0.05}.
#' @details Survivors follow Makeham's law \eqn{\mu_x = A + B c^x} with
#' \eqn{A = 0.00022}, \eqn{B = 2.7 \times 10^{-6}}, \eqn{c = 1.124}; the table
#' was built with \code{lifetableFromLaw("makeham", list(A = 0.00022,
#' B = 2.7e-6, c = 1.124), x = 20:130, interest = 0.05)}.
#' @source Society of Actuaries, \emph{LTAM Standard Ultimate Life Table}
#' (2018), \url{https://www.soa.org/globalassets/assets/Files/Edu/2018/ltam-standard-ultimate-life-table.pdf}
#' @references Dickson, D.C.M., Hardy, M.R., Waters, H.R. (2013),
#' \emph{Actuarial Mathematics for Life Contingent Risks}, 2nd ed., Cambridge
#' University Press, Appendix D.
#' @seealso \code{\link{lifetableFromLaw}}
#' @examples
#' data(sultAct)
#' axn(sultAct, 65)   # 13.5498 in the published table
#' Axn(sultAct, 65)   # 0.35477
"sultAct"
