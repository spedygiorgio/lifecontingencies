#############################################################################
#   Copyright (c) 2018 Giorgio A. Spedicato
#
#   This program is free software; you can redistribute it and/or modify
#   it under the terms of the GNU General Public License as published by
#   the Free Software Foundation; either version 2 of the License, or
#   (at your option) any later version.
#
#   This program is distributed in the hope that it will be useful,
#   but WITHOUT ANY WARRANTY; without even the implied warranty of
#   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
#   GNU General Public License for more details.
#
#   You should have received a copy of the GNU General Public License
#   along with this program; if not, write to the
#   Free Software Foundation, Inc.,
#   59 Temple Place, Suite 330, Boston, MA 02111-1307, USA
#
#############################################################################
###
###         random generator functions
###


# 
# Author: Giorgio A. Spedicato
###############################################################################




##########random variables Tx and Kx generators 

#
#n=100
#object=soa08Act
#x=20
#k=2
#type="Tx"
#modified dxt to return the 1/k fraction of deaths between
#x and t

.dxtk<-function(object, x,t,k){
out=NULL
out=ifelse((x>getOmega(object)),0,dxt(object = object, 
		x=floor(x),t=t)/k)
	return(out)
}



#' @name rLifes
#' @aliases rLifexyz
#' @title Function to generate random future lifetimes
#'
#' @param n Number of variates to generate
#' @param object An object of class lifetable
#' @param x The attained age of subject x, default value is 0
#' @param k Number of periods within the year when it is possible death to happen, default value is 1
#' @param type Either \code{"Tx"} for continuous future lifetime, \code{"Kx"} for curtate future lifetime (can be abbreviated).
#' 
#' @details Under the uniform distribution of deaths assumption the complete future lifetime is the curtate one plus an independent uniform fraction of year, \eqn{T_x=K_x+U} with \eqn{U\sim Unif(0,1)}, hence \eqn{E[T_x]=E[K_x]+0.5}. For \code{type="Tx"} the function returns \eqn{K_x+0.5/k}, i.e. a deterministic mid-period fraction, so only the expected value (not the full distribution) of \eqn{T_x} is reproduced.
#' @references 	Actuarial Mathematics (Second Edition), 1997, by Bowers, N.L., Gerber, H.U., Hickman, J.C., Jones, D.A. and Nesbitt, C.J.
#' @note The function is provided as is, without any warranty regarding the accuracy of calculations. The author disclaims any liability for eventual 	losses arising from direct or indirect use of this software.
#' @seealso \code{\linkS4class{lifetable}}, \code{\link{exn}}
#'
#' @return A numeric vector of n elements.
#'
#' @examples
#' \dontrun{
#' ##get 20000 random future lifetimes for the Soa life table at birth
#' data(soa08Act)
#' lifes=rLife(n=20000,object=soa08Act, x=0, type="Tx")
#' # check if the expected life at birth derived from the life table is statistically equal
#' # to the expected value of the sample
#' t.test(x=lifes, mu=exn(soa08Act, x=0, type="continuous"))
#' }
#' @export
rLife<-function(n,object, x=0,k=1, type="Tx")
{
	if(missing(n)) stop("Error! Needing the n number of variates to return")
	.checkNum(n, "n", "rLife", finite = TRUE, scalar = TRUE)
	.checkTable(object, "rLife")
	.checkNum(x, "x", "rLife", finite = TRUE, scalar = TRUE)
	.checkNum(k, "k", "rLife", finite = TRUE, scalar = TRUE, min = 1)
	if(x>getOmega(object)) stop("Error! x > maximum attainable age")
  type <- testtypelifearg(type)
  
	out=numeric(n)
	const2Add=0
	if(type=="Tx") const2Add=0.5/k # the continuous future lifetime 
	#is the curtate future lifetime + 0.5
	#determine the deaths
	omega=getOmega(object)
	#the sequence of possible death periods 
	#sequence=seq(from=0, to=omega, by=1)
	sequence=seq(from=0, to=omega+1, by=1/k)
	#dx<-sapply(sequence,dxt,object=object,t=1)
	dx<-sapply(sequence,.dxtk,object=object,t=1,k=k)
	#determine the perimeter of x
#	index=which(object@x>=x)
#	x2Sample<-object@x[index]
	index=which(sequence>=x)
	x2Sample<-sequence[index]
	deathsOfSample<-dx[index]
	probsOfDeath<-deathsOfSample/sum(deathsOfSample)	
	out=sample(x=x2Sample,size=n,replace=TRUE, prob=probsOfDeath)+const2Add-x
	return(out)
}

#ciao<-rLife(100000,soa08Act,x=25,type="Kx")
#t.test(x=ciao, mu=exn(soa08Act,25))


#' @rdname rLifes
#'
#' @param tablesList An list of lifetables
#' @examples
#' \dontrun{
#' #assessment of curtate expectation of future lifetime of the joint-life status
#' #generate a sample of lifes
#' data(soaLt)
#' soa08Act=with(soaLt, new("actuarialtable",interest=0.06,x=x,lx=Ix,name="SOA2008"))
#' tables=list(males=soa08Act, females=soa08Act)
#' xVec=c(60,65)
#' test=rLifexyz(n=50000, tablesList = tables,x=xVec,type="Kx")
#' #check first survival status
#' t.test(x=apply(test,1,"min"),mu=exyzt(tablesList=tables, x=xVec,status="joint"))
#' #check last survival status
#' t.test(x=apply(test,1,"max"),mu=exyzt(tablesList=tables, x=xVec,status="last"))
#' }
#' @export
rLifexyz <- function(n,tablesList,x,k=1, type="Tx")
{
	#initial checkings
	.checkNum(n, "n", "rLifexyz", finite = TRUE, scalar = TRUE)
	.checkTablesList(tablesList, "rLifexyz")
	numTables=length(tablesList)
	.checkAges(x, tablesList, "rLifexyz")
	type <- testtypelifearg(type)
	
	outVec <- numeric(0)
	for(i in 1:numTables)
	{
		outI <- numeric(n)
		outI <- rLife(n=n,object=tablesList[[i]],x=x[i],k=k,type=type)
		outVec <- c(outVec,outI)
	}	
	out<- matrix(data=outVec,nrow=n,ncol=numTables,byrow=FALSE)
	return(out)
}


##get 20000 random future lifetimes for the Soa life table at birth
#data(soa08Act)
#lifes=rLife(n=1000000,object=soa08Act, x=0, type="Tx")
###check if the expected life at birth derived from the life tableis statistically equal to the expected value of the sample
##
#t.test(x=lifes, mu=exn(soa08Act, x=0, type="continuous"))
#
#lifes=rLife(n=2000000,object=soa08Act, x=0, type="Tx",k=12)
#t.test(x=lifes, mu=exn(soa08Act, x=0, type="continuous"))
#
#lifes=rLife(n=500000,object=soa08Act, x=50, type="Tx",k=12)
#t.test(x=lifes, mu=exn(soa08Act, x=50, type="continuous"))

#lifes=rLife(n=500000,object=soa08Act, x=50, type="Kx",k=1)
#t.test(x=lifes, mu=exn(soa08Act, x=50, type="curtate"))


#y=absolute policyholder's age
#Tdeath=death period
#n=length of insurance
#m=deferring period
#k=payments' frequency


#pure endowment function
.fExn<-function(Tdeath,y,n, i)
{
	out=ifelse(Tdeath<y+n,0,(1+i)^(-n))
	return(out)
}


#
# x=40
# t=40
# n=50000
# object=soa08Act
# lifecontingency="Exn"
# i=0.06
#
# outs<-rLifeContingencies(n=n,lifecontingency=lifecontingency, object=object, x=x,t=t,i=i, 
#		m=m,k=k, parallel=TRUE)
#APV=Exn(object, x=x, n=t)
#t.test(x=outs, mu=APV)

#term life insurance function
#seems to work
.fAxn<-function(Tdeath,y,n, i, m, k)
{
	out=numeric(1)
	out=ifelse(((Tdeath>=y+m) && (Tdeath<=y+m+n-1/k)),(1+i)^-(Tdeath-y+1/k),0)
	return(out)
}


# x=40
# t=100
# n=50000
# object=soa08Act
# lifecontingency="axn"
# i=0.06
# m=30
# k=12
##
# outs<-rLifeContingencies(n=n,lifecontingency=lifecontingency, object=object, x=x,t=t,i=i, 
#		m=m,k=k, parallel=TRUE)
#APV=Axn(object, x=x, k=k,m=m,i=i)
# mean(outs)
## APV
# t.test(x=outs, mu=APV)


#multiple heads term life insurance function
#seems to work
.fAxyzn<-function(Tdeath,y,n, i, m, k, status)
{
  status <- teststatusarg(status)
	out=numeric(1)
	temp=Tdeath-y
	Tdeath=ifelse(status=="joint",min(temp),max(temp)) #redefines Tdeath
	out=ifelse(((Tdeath>=m) && (Tdeath<=m+n-1/k)),(1+i)^-(Tdeath+1/k),0)
	return(out)
}


#increasing life insurance function

.fIAxn<-function(Tdeath,y,n, i, m, k=1)
{
	out=numeric(1)
	#if policyholder dies in the insured period (y + m  --- y+m+n -1/k
	out=ifelse(((Tdeath>=y+m) && (Tdeath<=y+m+n-1/k)),(Tdeath-(y+m)+1/k)*(1+i)^-(Tdeath-y+1/k),0)
	return(out)
}


#decreasing life insurance function

.fDAxn<-function(Tdeath,y,n, i, m, k=1)
{
	out=numeric(1)
	out=ifelse(((Tdeath>=y+m) && (Tdeath<=y+m+n-1/k)),(n-(Tdeath-(y+m)+1/k))*(1+i)^-(Tdeath-y+1/k),0)
	return(out)
}


#annuity example: DOES NOT WORK
# y = actual age
# Age of death
# n number of payments

#
#lifecontingency="axn"
#object=soa08Act
#x=65
#m=0
#n=10
#k=12
#
#APV=axn(soa08Act, x=x,m=m,n=n,k=k)
#ciao=rLifeContingencies(n=25000,lifecontingency = lifecontingency,object=object,m=m,t=n,x=x,k=k,parallel=TRUE)
#
#t.test(mu=APV, x=ciao)
#mean(ciao)
#APV
#



.faxn<-function(Tdeath,y,n, i, m, k=1, payment="advance")
{
	out=numeric(1)
	payment <- testpaymentarg(payment) # "advance"->"due"; "arrears"->"immediate"
	K=Tdeath-y #number of years to live
		if(K<m) { #if policyholder dies before inception of the annuity
			out=0 #no payment is due
		} else {
		  times=seq(from=m, to=min(m+n-1/k,K),by=1/k) #else it pays from m to the min of m + n - 1/k
      if (payment=="immediate") times = times + 1/k;
 		  out=presentValue(cashFlows=rep(1/k, length(times)), timeIds=times, interestRates=i)
		}
	return(out)
}

#for multiple life contingencies
#
#status="last"
#x=c(20,20)
#tablesList=list(soa08Act,soa08Act)
#k=1
#n=10
#m=0
#
#APV=axyzn(tablesList,x=x,n=n,m=m,k=k,status=status, type="EV")
#APV
#ciao=rLifeContingenciesXyz(n=25000,lifecontingency = "axyz",tablesList=tablesList, x=x,t=n,m=m,k=k,status=status,parallel=TRUE)
#mean(ciao)
#t.test(mu=APV, x=ciao)


#it does not work


.faxyzn<-function(Tdeath,y,n, i, m, k=1,status, payment="advance")
{
	out=numeric(1)
	payment <- testpaymentarg(payment) # "advance"->"due"; "arrears"->"immediate"
	status <- teststatusarg(status)
	
	temp=Tdeath-y
	K=ifelse(status=="joint",min(temp),max(temp))
	if(K<m) { #if policyholder dies before inception of the annuity
				out=0 #no payment is due
			} else {
				times=seq(from=m, to=min(m+n-1/k,K),by=1/k) #else it pays from m to the min of m + n - 1/k
				if (payment=="immediate") times = times + 1/k #copy from univariate
				out=presentValue(cashFlows=rep(1/k, length(times)), timeIds=times, interestRates=i)
			}	
	return(out)
}


# Increasing life annuity-due (Iaxn): payment j at time m + j - 1,
# j = 1..n, while the insured is alive; Tdeath is the (curtate) age at death.
# Vectorised over Tdeath.
.fIaxnVec <- function(Tdeath, y, n, i, m)
{
	K <- floor(Tdeath - y + 1e-10)   # curtate future lifetime
	N <- pmax(pmin(n, K - m + 1), 0)  # number of payments received
	if (n <= 0) return(numeric(length(Tdeath)))
	j <- seq_len(n)
	cumPV <- c(0, cumsum(j * (1 + i)^-(m + j - 1)))
	cumPV[N + 1]
}
.fIaxn <- function(Tdeath, y, n, i, m, k = 1) .fIaxnVec(Tdeath, y, n, i, m)

#n-year endowment insurance function
.fAExn<-function(Tdeath,y,n, i, k)
{
	out=numeric(1)
	out=ifelse(((Tdeath>=y) && (Tdeath<=y+n-1/k)),(1+i)^-(Tdeath-y+1/k),(1+i)^-n)
	return(out)
}



#x=40
#t=10
#n=5000
#object=soa08Act
#lifecontingency="Axn"
#i=0.06
#m=0
#k=1

#' @name rLifeContingencies
#' @aliases rLifeContingenciesXyz
#' @title Function to generate samples from the life contingencies stochastic variables
#'
#' @param n Size of sample
#' @param lifecontingency A character string, either \code{"Exn"}, \code{"Axn"}, 
#' \code{"axn"}, \code{"IAxn"}, \code{"DAxn"}, \code{"AExn"} or
#' \code{"Iaxn"} (increasing annuity-due paying \eqn{j} at time
#' \eqn{m + j - 1}, as \code{\link{Iaxn}}; yearly payments only, \code{k = 1})
#' @param object An \code{actuarialtable} object.
#' @param x Policyholder's age at issue time;  for \code{rLifeContingenciesXyz} a numeric vector of 
#' the same length of \code{object}, containing the policyholders' ages
#' @param t The lenght of the insurance. Must be specified according to the 
#' present value of benefits definition.
#' @param i The interest rate, whose default value is the \code{actuarialtable} interest rate slot value.
#' @param m Deferring period, default value is zero.
#' @param k Fractional payment, default value is 1.
#' @param parallel Request multi-threaded (OpenMP) computation of the per-sample
#'   payoff. This is opt-in twice: it has an effect only if
#'   \code{parallel = TRUE} \emph{and} the option
#'   \code{options(lifecontingencies.openmp = TRUE)} has been set by the user;
#'   otherwise the (already vectorised) sequential kernel is used. It is also a
#'   no-op when the installed binary was built without OpenMP support (see
#'   \code{lifecontingencies:::.hasOpenMP()}). Simulated lifetimes are drawn
#'   in R before the parallel region, so results are identical with and without
#'   parallelisation for a given seed.
#' @param nthreads Number of OpenMP threads used when parallelisation is active.
#'   Defaults to \code{NULL}, which falls back to
#'   \code{getOption("lifecontingencies.nthreads", 2L)}; it is never set
#'   automatically to the number of available cores.
#' @param payment The Payment type, either \code{"advance"} for the annuity due (default)
#' or \code{"arrears"} for the annuity immediate.
#' Alternatively, one can use \code{"due"} or \code{"immediate"}
#' respectively (can be abbreviated).
#'
#' @return A numeric vector
#' @export
#'
#' @examples
#' \dontrun{
#' 	#assumes SOA example life table to be load
#' 	data(soaLt)
#' 	soa08Act=with(soaLt, new("actuarialtable",interest=0.06, x=x,lx=Ix,name="SOA2008"))
#' 	out<-rLifeContingencies(n=1000, lifecontingency="Axn",object=soa08Act, x=40,
#' 	t=getOmega(soa08Act)-40, m=0)
#' 	APV=Axn(soa08Act,x=40)
#' 	#check if out distribution is unbiased
#' 	t.test(x=out, mu=APV)$p.value>0.05
#' }
rLifeContingencies<-function (n, lifecontingency, object, x, t, i = object@interest,
		m = 0, k = 1, parallel = FALSE, nthreads = NULL, payment="advance")
{
  payment <- testpaymentarg(payment) # "advance"->"due"; "arrears"->"immediate"
  lifecontingency <- testlifecontarg(lifecontingency)
  advance <- (payment == "due")  # testpaymentarg(): "advance"->"due", "arrears"->"immediate"

	.checkNum(n, "n", "rLifeContingencies", finite = TRUE, scalar = TRUE)
	.checkTable(object, "rLifeContingencies")
	.checkNum(x, "x", "rLifeContingencies", finite = TRUE, scalar = TRUE)
	if (!missing(t)) .checkNum(t, "t", "rLifeContingencies", scalar = TRUE)
	.checkPvArgs(i, m, k, "rLifeContingencies")

	# Simulate the lifetimes in R before dispatching to the C++ kernel. Doing
	# the draws here (rather than inside C++) keeps set.seed() reproducible
	# whether or not OpenMP ends up being used by .resolve_nthreads() below.
	deathsTimeX = numeric(n)
	if (k == 1)
		deathsTimeX = x + rLife(n = n, object = object, x = x,
				k = k, type = "Kx")
	else deathsTimeX = x + rLife(n = n, object = object, x = x,
				k = k, type = "Tx")

	nt <- .resolve_nthreads(parallel, nthreads)

	if (lifecontingency == "Axn")
		outs <- .fAxnCppVec(deathsTimeX, y = x, n = t, i = i, m = m, k = k, nthreads = nt)
	else if (lifecontingency == "Exn")
		outs <- .fExnCppVec(deathsTimeX, y = x, n = t, i = i, nthreads = nt)
	else if (lifecontingency == "IAxn")
		outs <- .fIAxnCppVec(deathsTimeX, y = x, n = t, i = i, m = m, k = k, nthreads = nt)
	else if (lifecontingency == "DAxn")
		outs <- .fDAxnCppVec(deathsTimeX, y = x, n = t, i = i, m = m, k = k, nthreads = nt)
	else if (lifecontingency == "AExn")
		outs <- .fAExnCppVec(deathsTimeX, y = x, n = t, i = i, k = k, nthreads = nt)
	else if (lifecontingency == "Iaxn") {
		if (k != 1) stop("Iaxn variates are available for yearly payments only (k = 1)")
		if (missing(t))
			t = getOmega(object) - x - m
		outs <- .fIaxnVec(deathsTimeX, y = x, n = t, i = i, m = m)
	}
	else if (lifecontingency == "axn") {
		if (missing(t))
			t = getOmega(object) - x - m
		outs <- .faxnCppVec(deathsTimeX, y = x, n = t, i = i, m = m, k = k,
		                    advance = advance, nthreads = nt)
	} else {
		stop("Unsupported lifecontingency ", lifecontingency)
	}
	return(outs)
}

# x=50
# t=30
# n=50e3
# object=soa08Act
# lifecontingency="IAxn"
# i=0.06
# m=10
# k=12
# 
# outs<-rLifeContingencies(n=n,lifecontingency=lifecontingency, object=object, x=x,t=t,i=i, 
# 		m=m,k=k, parallel=FALSE)
# APV=IAxn(object, x=x,n=t, k=k,m=m)
# mean(outs)
# APV
# t.test(x=outs, mu=APV)
# # 
#  system.time(rLifeContingencies(n,lifecontingency, object, x,t,i=i, m=m,k=k, parallel=FALSE))
#  system.time(rLifeContingenciesR(n,lifecontingency, object, x,t,i=i, m=m,k=k, parallel=FALSE))


#n=10000
#lifecontingency="Axyz"
#tablesList=list(soa08Act,soa08Act)
#x=c(60,60)
#i=0.06
#m=0
#status="joint"
#t=30
#k=1
#
#APV=Axyzn(tablesList=tablesList,x=x,n=t,m=m,k=k,status=status,type="EV")
#ciao<-rLifeContingenciesXyz(n=n,lifecontingency = lifecontingency,tablesList = tablesList,x=x,t=t,m=m,k=k,status=status, 
#		parallel=TRUE)
#APV
#mean(ciao)

#' @rdname rLifeContingencies
#' @param tablesList A list of \code{actuarialtable} objects
#' @param status Either \code{"joint"} for the joint-life status model or \code{"last"} 
#' for the last-survivor status model (can be abbreviated).
#' @examples 
#' \dontrun{
#' data(soa08Act)
#' n=10000
#' lifecontingency="Axyz"
#' tablesList=list(soa08Act,soa08Act)
#' x=c(60,60); i=0.06; m=0; status="joint"; t=30; k=1
#' APV=Axyzn(tablesList=tablesList,x=x,n=t,m=m,k=k,status=status,type="EV")
#' samples<-rLifeContingenciesXyz(n=n,lifecontingency = lifecontingency,tablesList = tablesList,
#' x=x,t=t,m=m,k=k,status=status, parallel=FALSE)
#' APV
#' mean(samples)
#' } 
#' @export

rLifeContingenciesXyz<-function(n,lifecontingency, tablesList, x,t,i,
		m=0,k=1, status="joint", parallel=FALSE, nthreads=NULL, payment="advance")
{
  payment <- testpaymentarg(payment) # "advance"->"due"; "arrears"->"immediate"
  lifecontingency <- testlifecontarg2(lifecontingency)
  status <- teststatusarg(status)
  advance <- (payment == "due")  # testpaymentarg(): "advance"->"due", "arrears"->"immediate"
  joint <- (status == "joint")

	.checkNum(n, "n", "rLifeContingenciesXyz", finite = TRUE, scalar = TRUE)
	.checkTablesList(tablesList, "rLifeContingenciesXyz", needInterest = missing(i))
	.checkAges(x, tablesList, "rLifeContingenciesXyz")
	if (!missing(t)) .checkNum(t, "t", "rLifeContingenciesXyz", scalar = TRUE)
	.checkPvArgs(if (missing(i)) 0 else i, m, k, "rLifeContingenciesXyz")

	numTables=length(tablesList)
	#gets the missing i
	if(missing(i)) {
		temp=0
		for(j in 1:numTables) temp=temp+tablesList[[j]]@interest
		interest=temp/numTables
	} else interest=i #fix giorgio 14-07-2013
	#gets the missing t
	if(missing(t)) {
		t=0
		omega=numeric(numTables)
		for(j in 1:numTables) omega[j]=getOmega(tablesList[[j]])
		temp=omega-x-m
		#t=min(temp) #see below correction 5th Jan 2014
		t <- ifelse(status=="joint",min(temp),max(temp)) #FIX by Kevin Owens
	}

	#fractional payments are handled using continuous lifetime simulation
	#the issue age of each life must be added column-wise: x + <n x numTables matrix> would recycle
	#x down the column-major storage, mixing the ages across lives when they differ
	agesMatrix <- matrix(x, nrow=n, ncol=numTables, byrow=TRUE)
	if(k==1) temp=agesMatrix+rLifexyz(n=n,tablesList=tablesList,x=x, k=k,type="Kx")
	else temp=agesMatrix+rLifexyz(n=n,tablesList=tablesList,x=x,k=k,type="Tx") #this to handle fractional payments (assume continuous...)

	deathsTimeX<-temp
	if (!is.matrix(deathsTimeX)) {
		deathsTimeX <- matrix(deathsTimeX, nrow = n, ncol = numTables)
	}
	storage.mode(deathsTimeX) <- "double"

	nt <- .resolve_nthreads(parallel, nthreads)

	if(lifecontingency=="Axyz")
		outs <- .fAxyznCppVec(deathsTimeX, y = as.double(x), n = t, i = interest,
		                     m = m, k = k, joint = joint, nthreads = nt)
	else if(lifecontingency=="axyz")
		outs <- .faxyznCppVec(deathsTimeX, y = as.double(x), n = t, i = interest,
		                     m = m, k = k, joint = joint, advance = advance,
		                     nthreads = nt)
	else
		stop("Unsupported multi-life lifecontingency ", lifecontingency)

	return(outs)
}

# Resolve the thread count passed to the OpenMP-aware kernels. Parallelism is
# strictly opt-in: it requires parallel = TRUE AND options(lifecontingencies.openmp
# = TRUE), and a binary built with OpenMP. In every other case returns 1.
# The thread count is nthreads, else options(lifecontingencies.nthreads), else 2
# (conservative default, also in line with the CRAN limit of 2 cores).
.resolve_nthreads <- function(parallel, nthreads) {
	if (!isTRUE(parallel)) return(1L)
	if (!isTRUE(getOption("lifecontingencies.openmp", FALSE))) return(1L)
	if (!isTRUE(.hasOpenMP())) return(1L)
	if (is.null(nthreads)) {
		nthreads <- getOption("lifecontingencies.nthreads", 2L)
	}
	nthreads <- suppressWarnings(as.integer(nthreads))
	if (length(nthreads) != 1L || is.na(nthreads) || nthreads < 1L) nthreads <- 1L
	nthreads
}




#functio to obtain the present value of a life contingency function given that the death time of the 
#subject is deathsTimeX (measured from the birth).

getLifecontingencyPv<-function (deathsTimeX, lifecontingency, object, x, t, i = object@interest, 
		m = 0, k = 1,  payment="advance") 
{
  payment <- testpaymentarg(payment) # "advance"->"due"; "arrears"->"immediate"
  lifecontingency <- testlifecontarg(lifecontingency)

	.checkElements(deathsTimeX, "deathsTimeX", "getLifecontingencyPv", from = 0)
	.checkTable(object, "getLifecontingencyPv")
	.checkNum(x, "x", "getLifecontingencyPv", finite = TRUE, scalar = TRUE)
	if (!missing(t)) .checkNum(t, "t", "getLifecontingencyPv", scalar = TRUE)
	.checkPvArgs(i, m, k, "getLifecontingencyPv")
	outs = numeric(length(deathsTimeX))
	if (lifecontingency == "Axn") 
		outs = sapply(deathsTimeX, .fAxn, y = x, n = t, i = i, 
				m = m, k = k)
	else if (lifecontingency == "Exn") 
		outs = sapply(deathsTimeX, .fExn, y = x, n = t, i = i)
	else if (lifecontingency == "IAxn") 
		outs = sapply(deathsTimeX, .fIAxn, y = x, n = t, 
				i = i, m = m, k = k)
	else if (lifecontingency == "DAxn") 
		outs = sapply(deathsTimeX, .fDAxn, y = x, n = t, 
				i = i, m = m, k = k)
	else if (lifecontingency == "AExn") 
		outs = sapply(deathsTimeX, .fAExn, y = x, n = t, 
				i = i, k = k)
	else if (lifecontingency == "Iaxn")
		outs = .fIaxnVec(deathsTimeX, y = x, n = t, i = i, m = m)
	else if (lifecontingency == "axn") {
		if (missing(t)) 
			t = getOmega(object) - x - m
		outs = sapply(deathsTimeX, .faxn, y = x, n = t, i = i, 
				m = m, k = k, payment=payment)
		
	}
	return(outs)
}



getLifecontingencyPvXyz<-function(deathsTimeXyz,lifecontingency, tablesList, x,t,i, 
		m=0,k=1, status="joint", payment="advance")
{
  payment <- testpaymentarg(payment) # "advance"->"due"; "arrears"->"immediate"
  status <- teststatusarg(status)
  lifecontingency <- testlifecontarg2(lifecontingency)

	.checkElements(deathsTimeXyz, "deathsTimeXyz", "getLifecontingencyPvXyz", from = 0)
	if(!is.matrix(deathsTimeXyz))
		.lcFail("getLifecontingencyPvXyz", "'deathsTimeXyz' must be a matrix with one column for each life")
	.checkTablesList(tablesList, "getLifecontingencyPvXyz", needInterest = missing(i))
	.checkAges(x, tablesList, "getLifecontingencyPvXyz")
	if (!missing(t)) .checkNum(t, "t", "getLifecontingencyPvXyz", scalar = TRUE)
	.checkPvArgs(if (missing(i)) 0 else i, m, k, "getLifecontingencyPvXyz")
	numTables=length(tablesList)
	if(ncol(deathsTimeXyz)!=numTables) stop("Error! deathTimeXyz columns should match the number of life tables!")
	#gets the missing i
	if(missing(i)) {
		temp=0
		for(j in 1:numTables) temp=temp+tablesList[[j]]@interest
		interest=temp/numTables
	} else interest=i
	#gets the missing t
	if(missing(t)) {
		t=0
		omega=numeric(numTables)
		for(j in 1:numTables) omega[j]=getOmega(tablesList[[j]])
		temp=omega-x-m
		#a last-survivor status lasts until the longest residual term, as in rLifeContingenciesXyz()
		t=if(status=="joint") min(temp) else max(temp)
	} 	
	
#	temp=matrix(nrow=n, ncol=numTables)
	outs=numeric(nrow(deathsTimeXyz))
		#each row holds the times of death of all the lives: one value per row
		if(lifecontingency=="Axyz") 
			outs=apply(deathsTimeXyz, 1, .fAxyzn,y=x,n=t, i=interest,m=m,k=k,status=status)
		else if(lifecontingency=="axyz") 
		{
			outs=apply(deathsTimeXyz, 1, .faxyzn,y=x,n=t, i=interest,m=m,k=k,status=status,payment=payment)
		}
	return(outs)
}


#testgetLifecontingencyPvXyzAxyz<-getLifecontingencyPvXyz(deathsTimeXyz=matrix(c(50,50,51,43,44,22,12,56,20,24,53,12), ncol=2),
#		lifecontingency = "Axyz",tablesList = list(soa08Act, soa08Act), i = 0.03, t=30,x=c(40,50),m=0, k=1,status="last")
#

#testgetLifecontingencyPvAxn<-getLifecontingencyPV(deathsTimeX = seq(0, 110, by=1), lifecontingency = "Axn", object=soa08Act, 
#		x=40,t=20, m=0, k=1)
#
#testgetLifecontingencyPvaxn<-getLifecontingencyPV(deathsTimeX = seq(0, 110, by=1), lifecontingency = "axn", object=soa08Act, 
#		x=40,t=20, m=0, k=1)


#' Simulate from a multiple decrement table
#' 
#' @param n Number of simulations.
#' @param object The \code{mdt} object to simulate from.
#' @param x the period to simulate from.
#' @param t the period until to simulate.
#' @param t0 initial status (default is "alive").
#' @param include.t0 should initial status to be included (default is TRUE)?
#' @return A matrix with n columns (the length of simulation) and either t (if initial status 
#' is not included) or t+1 rows.
#' @author Giorgio Alfredo Spedicato
#' 
#' @section Details:
#' The function uses \code{rmarkovchain} from the optional markovchain package to simulate the chain: it stops with an informative error if that package is not installed.
#' 
#' @seealso \code{\link{rLifeContingenciesXyz}},\code{\link{rLifeContingencies}}
#' 
#' @examples
#' mdtDf<-data.frame(x=c(0,1,2,3),death=c(100,50,30,10),lapse=c(150,20,2,0))
#' myMdt<-new("mdt",name="example Mdt",table=mdtDf)
#' if (requireNamespace("markovchain", quietly = TRUE)) {
#'   ciao<-rmdt(n=5,object = myMdt,x = 0,t = 4,include.t0=FALSE,t0="alive")
#' }
#' 

rmdt<-function(n=1,object, x=0,t=1,t0="alive", include.t0=TRUE) {
	.checkTable(object, "rmdt", mdt = TRUE)
	.checkNum(n, "n", "rmdt", finite = TRUE, scalar = TRUE, min = 1)
	.checkNum(x, "x", "rmdt", finite = TRUE, scalar = TRUE)
	if (x %% 1 != 0 || x >= getOmega(object))
		.lcFail("rmdt", "'x' must be an integer age lower than the last age of the table")
	.checkNum(t, "t", "rmdt", scalar = TRUE, min = 1)
	states <- c("alive", if (is(object, "mdt")) getDecrements(object) else "death")
	if (!is.character(t0) || length(t0) != 1L || !(t0 %in% states))
		.lcFail("rmdt", paste0("'t0' must be one of the states: ", paste(states, collapse = ", ")))
	.checkFlag(include.t0, "include.t0", "rmdt")
	.require_markovchain("rmdt")
	if (methods::canCoerce(object, "markovchainList")) {
		mcList <- as(object, "markovchainList")
	} else {
		mcList <- .mdt_to_markovchain_list(object)
	}
	initialVal<-rep(t0,n)
	endSim<-min(t,getOmega(object)-x)
	row.names<-character()
  
	if (include.t0==TRUE) {
   
    outMatr<-matrix("",nrow=endSim+1, ncol=n)
    row.names<-c(row.names,x)
    outMatr[1,]<-rep(t0,n)
	} else {
	  outMatr<-matrix("",nrow=endSim, ncol=n)
	}
	#define the maximum go - ahead depth
	for(i in 1:endSim)
	{
    simulations<-character(n)
    #the row names is the state at the beginning of period t+1
		row.names <- c(row.names,mcList[[x+i+1]]@name)  
    for(j in 1:n) {
      #this simulate the transition between period t and period t+1
      simJ <- markovchain::rmarkovchain(n=1,object=mcList[[x+i]],t0=initialVal[j])
      simulations[j] <- simJ
		  
    }
    
		initialVal <- simulations
		if (include.t0==TRUE) outMatr[i+1,]<-simulations else outMatr[i,]<-simulations
	}
  
  rownames(outMatr) <- row.names
  colnames(outMatr) <- 1:n

	return(outMatr)
}


# mdtDf<-data.frame(x=c(0,1,2,3),death=c(100,50,30,10),lapse=c(150,20,2,0))
# 
# myMdt<-new("mdt",name="example Mdt",table=mdtDf)
# 
# ciao<-rmdt(n=10,object = myMdt,x = 0,t = 10,include.t0=FALSE,t0="alive")

#print(ciao)
