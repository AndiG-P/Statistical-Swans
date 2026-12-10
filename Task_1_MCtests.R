#Collaborative R project

set.seed(99)

#Simulating the expected number of statisticians who own cats, using Monte Carlo

n = 22 #Number of statisticians

#As of 2026, www.cats.org.uk suggests 27% of households in the UK own a cat.
#We will use 0.27 as the parameter (theta) for this simulation

theta = 0.27

#We will use x and s to denote our observations and test statistic
#s = total number of statisticians who own a cat

s = 10

#We capitalise those letters to represent the random versions of those variables
#We then simulate these usimg built in random variables
#e.g.

X = rbinom(n, 1, theta) 
S = sum(X)

#Monte Carlo method repeats these simulations thousands of times

N = 10000
Ss = rep(NA, N)
for(i in 1:N) {
    Xs <- rbinom(n, 1, theta)
    Ss[i] <- sum(Xs)
}

hist(Ss,
     main = "Histogram of Simulated Statistics",
     xlab = "Number of Statisticians with Cats",
     ylab = "",
     col = "lightblue",
     cex.main = 2,
     cex.lab = 2,
     cex.axis = 2)

# Manually add Y-axis label
mtext("Frequency", side = 2, line = 3.0, cex = 2)

abline(v = 10, col = 2, lty = 2, lwd = 2)

legend("topright", "Observed Statistic",
       col = 2, cex = 1.4, lty = 2,
       lwd = 2, bty = "n")

# Use Ss to work out what proportion of our simulation is > s

pval = mean(Ss >= s)
pval
