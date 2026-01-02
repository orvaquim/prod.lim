##
setwd('/mnt/disco/data/nedio')


########

## Here log-log
tab.cum.prob <- function(num, den) {
  ## Conditional proportions
  p <- num/den
  
  ## multiplied proportions. So these are cumulative proportions
  ## P <- cumprod(p)
  ## log(P)
  logP <- cumsum(log(p))
  P <- exp(logP)
  
  ## Standard Errors of the proportions
  se.p <- sqrt(p * (1 - p)/den)
  # se.p <- ifelse(se.p == 0, NA, se.p)
  se.p[1] <- NA
  
  ## var(log(P))
  var.log.P <- cumsum((se.p[-1]/p[-1])^2)
  
  ## L = log(-log(P))
  L  <-  log(-logP)
  var.L  <-  cumsum((se.p[-1]/p[-1])^2)/(logP[-1]^2)
  
  lb <- L[-1] - qnorm(0.975) * sqrt(var.L)
  ub <- L[-1] + qnorm(0.975) * sqrt(var.L)
  
  cbind(num = num,
        den = den,
        cum.pe = P,
        lb95.ci = exp(-exp(c(NA, ub))),
        ub95.ci = exp(-exp(c(NA, lb))),
        se.loglog = c(NA, sqrt(var.L)),
        se = c(NA, sqrt(var.L * (exp(-exp(log(-log(P[-1]))) + log(-log(P[-1]))))^2))
  )
}

######
######
## Here logit
tab.cum.prob.logit <- function(num, den) {
  ## Conditional proportions
  p <- num/den
  
  ## multiplied proportions. So these are cumulative proportions
  ## P <- cumprod(p)
  ## log(P)
  logP <- cumsum(log(p))
  P <- exp(logP)
  
  ## Standard Errors of the proportions
  se.p <- sqrt(p * (1 - p)/den)
  # se.p <- ifelse(se.p == 0, NA, se.p)
  se.p[1] <- NA
  
  ## var(log(P))
  var.log.P <- cumsum((se.p[-1]/p[-1])^2)
  
  ## L = log(-log(P))
  L  <-  logP
  var.L  <-  cumsum((se.p[-1]/p[-1])^2)
  var.logit <- var.L * (1/(1 - P[-1])^2)
  #print(cbind(var.L, var.logit))
  ##
  Lo <- log(P/(1 - P))
  lb <- Lo[-1] - qnorm(0.975) * sqrt(var.logit)
  ub <- Lo[-1] + qnorm(0.975) * sqrt(var.logit)
  
  cbind(num = num,
        den = den,
        cum.pe = P,
        lb95.ci = 1/(1 + exp(-c(NA, lb))),
        ub95.ci = 1/(1 + exp(-c(NA, ub))),
        se.logit = c(NA, sqrt(var.logit)),
        se = c(NA, sqrt(var.logit * (exp(-Lo[-1])/(1 + exp(-Lo[-1]))^2)^2))
  )
}

######
###### Maputo City
MM <- tab.cum.prob(num = c(1470, 1323, 20),
             den = c(1470, 1470, 1323))

MM.1 <- tab.cum.prob(num = c(1502, 1323, 20),
                     den = c(1502, 1470, 1323))
MM.1

MMl <- tab.cum.prob.logit(num = c(1470, 1323, 20),
                   den = c(1470, 1470, 1323))

###### Beira City
MB <- tab.cum.prob(num = c(1269, 1171, 23),
             den = c(1269, 1269, 1171))

MB

MBl <- tab.cum.prob.logit(num = c(1269, 1171, 23),
                   den = c(1269, 1269, 1171))

rbind(
  MM[3,], MB[3, ]
)[, -c(1:2)] %>% 
  `rownames<-`(c("Maputo City", "Beira City"))

rbind(
  MMl[3,], MBl[3, ]
)[, -c(1:2)] %>% 
  `rownames<-`(c("Maputo City", "Beira City"))
