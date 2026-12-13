library(tidyverse)

set.seed(1)

epl <- read_csv("epl_player_scraper.csv", show_col_types = FALSE)

#eplsmallsample <- epl_weights |> slice_sample(n = 100)

head(epl$Weight)

epl_weights <- epl |>
  transmute(weight_kg = parse_number(as.character(Weight))) |>
  mutate(weight_kg = na_if(weight_kg, 0)) |>
  filter(!is.na(weight_kg))



ggplot(epl_weights, aes(x = weight_kg)) +
  geom_density(kernel = "gaussian") +
  theme_light() +
  theme(panel.grid = element_blank()) +
  labs(
    x = "Player Weight", 
    y = "Density", 
    title = "Player' Weight Distribution"
  )

ggplot(epl_weights, aes(sample = weight_kg)) +
  stat_qq() +
  stat_qq_line() +
  theme_light() + 
  labs(
    x = "Player Weight", 
    y = "Player Weight Frequency", 
    title = "Player' Weight Distribution"
  )


# Actual test starts.

#x <- eplsmallsample$weight_kg

x <- epl_weights$weight_kg
n = length(x)
Tx = sum(x)
xbar = mean(x)
s2 = var(x)

k <- seq(5, 50, 1)

# As the data is continuous, it is necessary to split it up into select "bins".
# This way, we can calculate expected frequencies from specified distributions before applying the chi-squared test.


gaussian_k_bins_test <- function(k, x, xbar, s2, n) {
  edges <- seq(min(x), max(x), length.out = k+1)
  edges[1] <- -Inf
  edges[k+1] <- Inf
  edges <- unique(edges)
  observations <- as.vector(table(cut(x, edges)))
  
  # here, edges divides the data into k equal intervals
  # cut does most of the work, summing the number of elements in x based on intervals produced from "edges".
  
  observations # shows the frequency of player weights that fall in each equal interval.
  
  o <- p <- rep(NA, k)
  
  for (i in 1:k) {     # finding the set probabilities for each bin in a Gaussian distribution
    p[i] <- pnorm(edges[i + 1], xbar, sqrt(s2)) - pnorm(edges[i], xbar, sqrt(s2))
    o[i] <- sum(x < edges[i+1] & x>= edges[i])
  }
  
  # May generalise later, with probability in set bin = cdf_of_distribution(edge[i+1]) - cdf_of_distribution(edge[i])
  # Mostly just testing if the code/simulation works as intended at the moment.
  
  # Convert into expected counts: 
  
  N <- 10000
  n <- sum(o)
  e <- p*n
  x2 <- sum((o - e)^2 / e) # Calculates our chi-squared statistic for the whole dataset
  
  Osim <- rmultinom(N, size = n, prob = p)
  X2sim <- colSums((Osim - e)^2 / e)
  
  pval <- (sum(X2sim >= x2)+1) / (N+1)
  cval <- quantile(X2sim, 0.95)
  
  return(list(x2 = x2, pval = pval, cval = cval, X2sim = X2sim))
}


gamma_k_bins_test <- function(k, x, xbar, s2, n) {
  edges <- seq(min(x), max(x), length.out = k+1)
  edges[1] <- -Inf
  edges[k+1] <- Inf
  edges <- unique(edges)
  observations <- as.vector(table(cut(x, edges)))
  
  # here, edges divides the data into k equal intervals
  # cut does most of the work, summing the number of elements in x based on intervals produced from "edges".
  
  observations # shows the frequency of player weights that fall in each equal interval.
  
  o <- p <- rep(NA, k)
  
  shape <- xbar^2 / s2
  rate  <- xbar / s2
  
  for (i in 1:k) {     # finding the set probabilities for each bin in a Gaussian distribution
    p[i] <- pgamma(edges[i + 1], shape, rate) - pgamma(edges[i], shape, rate)
    o[i] <- sum(x < edges[i+1] & x>= edges[i])
  }

  # Convert into expected counts: 
  
  N <- 10000
  n <- sum(o)
  e <- p*n
  x2 <- sum((o - e)^2 / e) # Calculates our chi-squared statistic for the whole dataset
  
  Osim <- rmultinom(N, size = n, prob = p)
  X2sim <- colSums((Osim - e)^2 / e)
  
  pval <- (sum(X2sim >= x2)+1) / (N+1)
  cval <- quantile(X2sim, 0.95)
  
  return(list(x2 = x2, pval = pval, cval = cval, X2sim = X2sim))
}

beta_k_bins_test <- function(k, x, n) {
  L <- min(x) - 1
  U <- max(x) + 1
  y <- (x-L)/(U-L)
  ybar  <- mean(y)
  s2  <- var(y)
  cc <- ybar*(1-ybar)/s2-1      # cc is the concentration, or the total of the 2 parameters a and b from the distribution.
  s1 <- ybar*cc
  s2 <- (1-ybar) * cc
  
  edges <- seq(min(x), max(x), length.out = k+1)
  edges[1] <- -Inf
  edges[k+1] <- Inf
  edges <- unique(edges)
  observations <- as.vector(table(cut(x, edges)))
  
  # here, edges divides the data into k equal intervals
  # cut does most of the work, summing the number of elements in x based on intervals produced from "edges".
  
  observations # shows the frequency of player weights that fall in each equal interval.
  
  o <- p <- rep(NA, k)
  
  for (i in 1:k) {     # finding the set probabilities for each bin in a Gaussian distribution
    p[i] <- pbeta((edges[i+1]-L) / (U-L), s1, s2) - pbeta((edges[i]-L) / (U-L), s1, s2)
    o[i] <- sum(x < edges[i+1] & x>= edges[i])
  }
  
  # Convert into expected counts: 
  
  N <- 10000
  n <- sum(o)
  e <- p*n
  x2 <- sum((o - e)^2 / e) # Calculates our chi-squared statistic for the whole dataset
  
  Osim <- rmultinom(N, size = n, prob = p)
  X2sim <- colSums((Osim - e)^2 / e)
  
  pval <- (sum(X2sim >= x2)+1) / (N+1)
  cval <- quantile(X2sim, 0.95)
  
  return(list(x2 = x2, pval = pval, cval = cval, X2sim = X2sim))
}

k <- 5

results_gaus <- sapply(k, gaussian_k_bins_test, x = x, xbar = xbar, s2 = s2, n = n)
results_gamma <- sapply(k, gamma_k_bins_test, x = x, xbar = xbar, s2 = s2, n = n)
results_beta <- sapply(k, beta_k_bins_test, x = x, n = n)

gaussiansingle <- gaussian_k_bins_test(k, x = x, xbar = xbar, s2 = s2, n = n)
gammasingle <- gamma_k_bins_test(k, x = x, xbar = xbar, s2 = s2, n = n)
betasingle <- beta_k_bins_test(k, x = x, n = n)

hist(gaussiansingle$X2sim, freq = FALSE, breaks = 50, 
     xlab = 'Simulated X-Squared', main = 'Gaussian-fitted model',
     cex.lab  = 1.4,
     cex.axis = 1.2,
     cex.main = 1.6)
abline(v = qchisq(0.95, k-3), col = 'red', lwd = 2, lty = 3)
legend("topright",
       legend = c("Chi-Squared 95% critical value",
                  paste0("Simulated p = ", signif(gaussiansingle$pval, 3))),
       col = c("red", NA),
       lty = c(3, NA),
       lwd = c(2, NA),
)

hist(gammasingle$X2sim, freq = FALSE, breaks = 50, 
     xlab = 'Simulated X-Squared', main = 'Gamma-fitted model',
     cex.lab  = 1.4,
     cex.axis = 1.2,
     cex.main = 1.6)
abline(v = qchisq(0.95, k-3), col = 'red', lwd = 2, lty = 3)
legend("topright",
       legend = c("Chi-Squared 95% critical value",
                  paste0("Simulated p = ", signif(gammasingle$pval, 3))),
       col = c("red", NA),
       lty = c(3, NA),
       lwd = c(2, NA),
       )

hist(betasingle$X2sim, freq = FALSE, breaks = 50, 
     xlab = 'Simulated X-Squared', main = 'Beta-fitted model',
     cex.lab  = 1.4,
     cex.axis = 1.2,
     cex.main = 1.6)
abline(v = qchisq(0.95, k-3), col = 'red', lwd = 2, lty = 3)
legend("topright",
       legend = c("Chi-Squared 95% critical value",
                  paste0("Simulated p = ", signif(betasingle$pval, 3))),
       col = c("red", NA),
       lty = c(3, NA),
       lwd = c(2, NA),
)

gaussiansingle$pval
gammasingle$pval
betasingle$pval

# degrees of freedom for all three tests = k - 1 - m, where m is the number of parameters required. 
# In all cases this is 2, so d.f. = k - 3.
