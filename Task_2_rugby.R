## Weight statistics for women in England, 2017
mu <- 72.8 ## mean or mu
## source data gives 'standard error of the mean' = sigma/sqrt(n)
## and n = 'unweighted bases'
## following calculates sigma2 from this:
sem <- 0.35
n <- 3710
sigma2 <- (sem*sqrt(n))**2 ## for sigmaˆ2 (from source excel spreadsheet)

#Average is taken of Female Fowards and Female Backs to gain an overall mean
#of the weight of tier 1 female rugby players in 2017.

## Female Tier 1 players in rugby union in 2017
s <- 76.39 ## average, effectively a sample average where n = 171 (from data)
y <- rep(s, times = 193) ## y data set constructed in order to use in following test

#install.packages("BSDA")
library(BSDA)
p <- z.test(y, mu=mu, sigma.x=sqrt(sigma2))$p.value

## This is a two-sided test.
