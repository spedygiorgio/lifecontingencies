## Legacy reference implementations (NOT part of the package namespace).
##
## These are the original, slow, scalar R implementations of pxt(), qxt(),
## the helper .qxnt(), axn() and Axn(). They were removed from R/ and are kept
## here only as an independent numerical reference for the regression tests
## (tests/testthat/test-legacy-*.R, tests/test-rcpp-backend.R), the benchmarks
## in inst/benchmarks/ and the vignette 'compute-detail'.
##
## Load them with:
##   legacy <- new.env(parent = asNamespace("lifecontingencies"))
##   sys.source(system.file("reference", "legacy-reference.R",
##                          package = "lifecontingencies"), envir = legacy)
## and call e.g. legacy$pxtold(), legacy$axnold(), legacy$Axnold().
## The parent environment gives access to the package internals they use.

## ---- from R/3_demographicFunctions.R ----

#survival probability between age x and x+t
pxtold <- function(object, x, t, fractional = "linear", decrement)
{
  out <- NULL
  #checks
  if (!inherits(object, c("lifetable","actuarialtable","mdt")))
    stop("Error! Only lifetable, actuarialtable or mdt classes are accepted")
  
  fractional <- testfractionnalarg(fractional)
  
  if (is(object,"mdt")) {
    #specific function for multiple decrements
    out <-
      ifelse(
        missing(decrement), 1 - .qxt.mdt(object = object,x = x,t = t),
        1 - .qxt.mdt(object = object,x = x,t = t,decrement = decrement)
      )
    return(out)
  }
  
  #class(object) %in% c("lifetable","actuarialtable") 
  if (missing(x))
    stop("Missing x")
  if (any(x < 0, t < 0))
    stop("Check x or t domain")
  if (missing(t))
    t = 1 #default 1
  omega = getOmega(object)
  #if the starting age is fractional apply probability laws
  if ((x - floor(x)) > 0) {
    integerAge = floor(x)
    excess = x - floor(x)
    texcess_p_floorx <- pxtold(object = object, x = integerAge, 
      fractional=fractional, t = excess + t, decrement = decrement)
    
    excess_p_floorx <- pxtold(object = object, x = integerAge, 
      fractional=fractional, t = excess, decrement = decrement
    )
    out = texcess_p_floorx / excess_p_floorx
    return(out)
  }
  #Rosa Corrales Patch
 # if ((object@lx[omega] > 0) &&
  #    (x + t) == (omega + 1)) {
  #  out <- 1 / object@lx[which(object@x == x)]
  #} else {
    #before x+t>=omega
    if ((x + t) >= omega + 1)
      return(0)

  if((x + t) > omega){ # x + t is between last lx > 0 and 0

    z <- t %% 1 #the fraction of year
    #linearly interpolates if fractional age
    pl <-
      object@lx[which(object@x == floor(t + x))] / object@lx[which(object@x ==
                                                                     x)] # Kevin Owens: fix on this line, moving it out of the linear if statement so it can be used in other assumptions
    if (fractional == "linear") {
      ph <- 0
      out <- z * ph + (1 - z) * pl
    } else if (fractional == "constant force") {
      out <- pl * pxtold(object = object, x = (x + floor(t)),t = 1, fractional=fractional) ^ z # fix on this line
    } else if (fractional == "hyperbolic") {
      out <-
        pl * pxtold(object = object, x = (x + floor(t)),t = 1, fractional=fractional) / (1 - (1 - z) * qxtold(
          object = object, x = (x + floor(t)),t = 1
        )) # Kevin Owens: fix on this line
    }
  }
  else # x + t is less that or equal to omega
    #fractional ages
  {
    if ((t %% 1) == 0)
    { 
      out <-
        object@lx[which(object@x == t + x)] / object@lx[which(object@x == x)]
    }else {
      z <- t %% 1 #the fraction of year
      #linearly interpolates if fractional age
      pl <-
        object@lx[which(object@x == floor(t + x))] / object@lx[which(object@x ==
                                                                       x)] # Kevin Owens: fix on this line, moving it out of the linear if statement so it can be used in other assumptions
      if (fractional == "linear") {
        ph <-
          object@lx[which(object@x == ceiling(t + x))] / object@lx[which(object@x ==
                                                                           x)]
        out <- z * ph + (1 - z) * pl
      } else if (fractional == "constant force") {
        out <- pl * pxtold(object = object, x = (x + floor(t)),t = 1, fractional=fractional) ^ z # fix on this line
      } else if (fractional == "hyperbolic") {
        out <-
          pl * pxtold(object = object, x = (x + floor(t)),t = 1, fractional=fractional) / (1 - (1 - z) * qxtold(
            object = object, x = (x + floor(t)),t = 1, fractional=fractional
          )) # Kevin Owens: fix on this line
      }
    }
  }

  #  }
  return(out)
}

qxtold <- function(object, x, t, fractional="linear", decrement)
{
  out<-NULL
  #checks
  if(!inherits(object, c("lifetable","actuarialtable","mdt"))) 
    stop("Error! Only lifetable, actuarialtable or mdt classes are accepted")
  if(missing(x)) 
    stop("Missing x")
  if(any(x<0,t<0)) 
    stop("Check x or t domain")
  if(missing(t)) 
    t<-1 #default 1
  #complement of pxt
  out <- 1-pxtold(object=object, x=x, t=t, fractional=fractional, decrement=decrement)
  return(out)
}

#probability to die between time n and n+t
.qxnt<-function(object, x,n,t=1,...)
{
	out <- numeric(1)
	out <- pxtold(object=object,x=x,t=n,...)*qxtold(object=object,x=x+n,t=t)
	return(out)
}

## ---- from R/5b_BackupActuarialFunctions.R ----

#function to obtain the annuity
axnold <- function(actuarialtable, x, n, i = actuarialtable@interest, m,
                   k = 1, type = "EV", power = 1, payment = "advance")
{
  interest <- i
  out <- numeric(1)
  if (missing(actuarialtable))
    stop("Error! Need an actuarial actuarialtable")
  type <- testtyperesarg(type)
  payment <- testpaymentarg(payment) # "advance"->"due"; "arrears"->"immediate"
  
  if (missing(x))
    stop("Error! Need age!")
  
  if (x > getOmega(actuarialtable)) {
    out = 0
    return(out)
  }
  if (missing(m))
    m = 0
  if (missing(n))
    n = ceiling((getOmega(actuarialtable) + 1 - x - m) * k) / k #n=getOmega(actuarialtable)-x-m Patch by Reinhold
  if (n == 0) {
    out = 0
    return(out)
  }
  if (any(x < 0,m < 0,n < 0))
    stop("Error! Negative parameters")
  #computation of quantities, assuming fractional payments
  payments = rep(1 / k,n * k)
  probs = numeric(n * k)
  times = m + seq(from = 0, to = (n - 1 / k),by = 1 / k)
  if (payment == "immediate")
    times = times + 1 / k
  
  for (i in 1:length(times))
    probs[i] = pxtold(actuarialtable, x,times[i])
  discounts = (1 + interest) ^ -times #prima era asteriskato
  #out<-sum(payments*discounts*probs)
  if (type == "EV") {
    out <-
      presentValue(
        cashFlows = payments, timeIds = times, interestRates = interest, probabilities =
          probs,power = power
      )
    #out=.C("add3", x=as.double(payments), y=as.double(discounts),z=as.double(probs),n=as.integer(length(probs)),out=numeric(1))$out
  } else if (type == "ST") {
    out = rLifeContingencies(
      n = 1,lifecontingency = "axn",
      object = actuarialtable, x = x,t = n,i = interest, m = m,k = k, payment =
        payment
    )
  }
  return(out)
}


Axnold <- function(actuarialtable, x, n,i = actuarialtable@interest, m, k = 1, type =
                     "EV",power = 1)
{
  out <- numeric(1)
  interest <- i
  if (missing(actuarialtable))
    stop("Error! Need an actuarial actuarialtable")
  type <- testtyperesarg(type)
  
  if (missing(x))
    stop("Error! Need age!")
  if (k < 1)
    stop("Error! Periods in a year shall be no less than 1")
  if (missing(m))
    m <- 0
  if (missing(n))
    n <- ceiling((getOmega(actuarialtable)+1 - x - m) * k) / k  # want n to be a multiple of 1/k
  #       n = getOmega(actuarialtable) - x - m + 1 #Rosa patch
  if (n == 0)
    return(0)
  if (any(x < 0,m < 0,n < 0))
    stop("Error! Negative parameters")
  #we have n*k possible payment times
  payments = rep(1,n * k) #the payment is fixed
  probs = numeric(n * k)
  times = m + seq(from = 0, to = (n - 1 / k),by = 1 / k)
  startAge = x
  
  #for(i in 1:length(times)) probs[i]=(pxt(object=actuarialtable, x=startAge,t=times[i])*qxt(object=actuarialtable, x=startAge+times[i],t=1/k))
  for (i in 1:length(times))
    probs[i] = .qxnt(
      object = actuarialtable, x = startAge,n = times[i],t = 1 / k
    )
  discounts = (1 + interest) ^ -(times + 1 / k) #prima asteriskato
  
  if (type == "EV") {
    #out<-sum(payments*discounts*probs)
    out <-
      presentValue(
        cashFlows = payments, timeIds = (times + 1 / k), interestRates = interest, probabilities =
          probs,power = power
      )
    #out=.C("add3", x=as.double(payments), y=as.double(discounts),z=as.double(probs),n=as.integer(length(payments)),out=numeric(1))$out
  } else if (type == "ST") {
    out = rLifeContingencies(
      n = 1,lifecontingency = "Axn", object = actuarialtable, x = x,t = n,i =
        interest, m = m,k = k
    )
  }
  return(out)
}
