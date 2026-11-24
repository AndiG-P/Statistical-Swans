## Weight statistics for women in England, 2024
mu <- 73.0 ## mean or mu
## source data gives 'standard error of the mean'(sem) = sigma/sqrt(n)
## and n = 'unweighted bases'
## following calculates sigma2 from this:
sem <- 0.35
n <- 3553
sigma2 <- (sem*sqrt(n))**2 ## for sigmaˆ2 (from source excel spreadsheet)

#Average is taken of Women's Six Nations Squad to gain an overall mean
#of the weight of female rugby players in 2026.

## Women's Six Nations Players 2026
y <- c(103,91,94,98,100,90,70,82,87,82,78,84,78,83,82,85,64,55,67,66,67,73,69,
       76,66,73,66,76,65) ## y data set of weights
n <- length(y)
s <- mean(y)

## Bell Graph to visualise the Normal distribution against the observed data
ygrid <- seq(20, 126, length=1000)
plot(ygrid, dnorm(ygrid, mu, sqrt(sigma2)), type="l", 
     xlab="Weight (kg)", ylab="Density N(73.0, 20.86^2)", lwd=2)
points(y, rep(abs(0.004+ rnorm(n, 0, 0.001))))
abline(v=mu + c(-2, 2)*sqrt(sigma2), col=2, lty=2, lwd=2)
#This includes lines to show the 95% interval.
legend("topright", "observed", pch=21)
legend("topleft", "95%", col=2, lty=2, lwd=2)

#Here we simulate 10000 samples from an assumed distribution (the 
#distribution of the general population) and calculate a test stat for 
#each sample. 
NoT <- 10000 #number of MC trials
Ss <- rep(NA,NoT)
for (i in 1:NoT)  {
  Ys <- rnorm(n, mu, sqrt(sigma2))
  Ss[i] <- mean(Ys)
}

#Histogram in here?

p <- mean(Ss < 2*mu - s) + mean(Ss > s)
p

# 2.2 and 2.3 of book - might need to reference code

## This is a two-sided test.

#We can compare p values for different NoT values - p value converges to a 
#constant as NoT increases/variation greatly decreases.
