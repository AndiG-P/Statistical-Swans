## Weight statistics for men in 2019, England
mu <- 85.4 ## mean or mu
## source data gives 'standard error of the mean' = sigma/sqrt(n)
## and n = 'unweighted bases'
## following calculates sigma2 from this:
sem <- 0.41
n <- 3062
sigma2 <- (sem*sqrt(n))**2 ## for sigmaˆ2 (from source excel spreadsheet)

## Male forwards in rugby union in 2019
s <- 91.6 #113.1 ## average, effectively a sample average where n = 171 (from data)
y <- rep(s, times = 144) #171) ## y data set constructed in order to use in following test

#install.packages("BSDA")
library(BSDA)

# one tailed z-test
p <- z.test(y, mu=mu, sigma.x=sqrt(sigma2), alternative = "greater")$p.value
p
