#Average is taken of Women's Six Nations Squad to gain an overall mean
#of the weight of female rugby players in 2026.

## Women's Six Nations Players 2026 FORWARDS
f <- c(103,91,94,98,100,90,70,82,87,82,78,84,78,83,82,85) ## yf data set of weights
nf <- length(f)
fbar <- mean(f)
s2f <- var(f)


## Women's Six Nations Players 2026 BACKS
b <- c(64,55,67,66,67,73,69,76,66,73,66,76,65) ## yb data set of weights
nb <- length(b)
bbar <- mean(b)
s2b <- var(b)


## Plotting Forwards vs Backs
plot(b, abs(rnorm(nb, 0, 0.1)), ylim=c(-0.5, 2.25),
     xlim=c(50, 110), xlab="weights (kg)", ylab="", yaxt="n", bty="n", cex.lab=2)
points(f, abs(rnorm(nf, 0.75, 0.1)), col=2, pch=19)
legend("top", c("Backs", "Forwards"), col=1:2, pch=c(21, 19),
       bty="n", horiz=TRUE)


muhat.d <- fbar - bbar

## Simulating using MC
N <- 10000 ## number of MC "trials"
Ss <- rep(NA, N) ## storage for sampled test stats
mu <- 78 ## chosen from Task 2 but actually arbitrary
Muhat.ds <- rep(NA, N)
for(i in 1:N) {
  sigma2fs <- (nf - 1)*s2f/rchisq(1, nf - 1) ## F population (forwards)
  Fs <- rnorm(nf, mu, sqrt(sigma2fs))
  sigma2bs <- (nb - 1)*s2b/rchisq(1, nb - 1) ## B population (backs)
  Bs <- rnorm(nb, mu, sqrt(sigma2bs))
  Muhat.ds[i] <- mean(Fs) - mean(Bs) ## diff in averages
}

## Comparing data set to  MC using a histogram
hist(Muhat.ds, main="", xlim = c(-20,20), cex.lab=2, cex.axis=2)
abline(v=c(muhat.d, -muhat.d), lty=1:2, col=2, lwd=2)
legend("topright", c("muhat.d", "reflect"), col=2, lty=1:2, lwd=2, bty="n", cex = 1.8, inset=c(0.06, 0))

## Now the actual p value
pval.mc <- 2*mean(Muhat.ds > muhat.d)
pval.mc
