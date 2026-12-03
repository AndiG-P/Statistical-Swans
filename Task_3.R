library(tidyverse)

epl <- read_csv("epl_player_scraper.csv", show_col_types = FALSE)

head(epl$Weight)

epl_weights <- epl |>
  transmute(weight_kg = parse_number(as.character(Weight))) |>
  mutate(weight_kg = na_if(weight_kg, 0)) |>
  filter(!is.na(weight_kg))



ggplot(epl_weights, aes(x = weight_kg)) +
  geom_density(kernel = "gaussian") +
  labs(
    x = "Player Weight", 
    y = "Player Weight Frequency", 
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
  
  e <- p*n
  x2 <- sum((o - e)^2 / e) # Calculates our chi-squared statistic
  
  return(x2)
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
  
  e <- p*n
  x2 <- sum((o - e)^2 / e) # Calculates our chi-squared statistic
  
  return(x2)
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
  
  e <- p*n
  x2 <- sum((o - e)^2 / e) # Calculates our chi-squared statistic
  
  return(x2)
}



results_gaus <- sapply(k, gaussian_k_bins_test, x = x, xbar = xbar, s2 = s2, n = n)
results_gamma <- sapply(k, gamma_k_bins_test, x = x, xbar = xbar, s2 = s2, n = n)
results_beta <- sapply(k, beta_k_bins_test, x = x, n = n)



# degrees of freedom for all three tests = k - 1 - m, where m is the number of parameters required. 
# In all cases this is 2, so d.f. = k - 3.

plot(k, results_gaus,
     xlab = "Number of bins (k)",
     ylab = "Chi-squared statistic",
     ylim = range(results_gaus, qchisq(0.95, k - 3)),
     pch = 19)

lines(k, qchisq(0.95, k - 3), col = "red", lwd = 2)

legend("topleft",
       legend = c("Gaussian X^2", "95% critical value"),
       col = c("black", "red"), pch = c(19, NA), lty = c(NA, 1), lwd = c(NA, 2))

plot(k, results_gamma,
     xlab = "Number of bins (k)",
     ylab = "Chi-squared statistic",
     ylim = range(results_gaus, qchisq(0.95, k - 3)),
     pch = 19)

lines(k, qchisq(0.95, k - 3), col = "red", lwd = 2)

legend("topleft",
       legend = c("Gamma X^2", "95% critical value"),
       col = c("black", "red"), pch = c(19, NA), lty = c(NA, 1), lwd = c(NA, 2))

plot(k, results_beta,
     xlab = "Number of bins (k)",
     ylab = "Chi-squared statistic",
     ylim = range(results_gaus, qchisq(0.95, k - 3)),
     pch = 19)

lines(k, qchisq(0.95, k - 3), col = "red", lwd = 2)

legend("topleft",
       legend = c("Beta X^2", "95% critical value"),
       col = c("black", "red"), pch = c(19, NA), lty = c(NA, 1), lwd = c(NA, 2))

# Conclusions:
# Based on graphs, data far closest to a gamma distribution, actually satisfying a gamma distribution for select values of k-bins.

valid <- results_gamma < qchisq(0.95, k - 3)
valid      # Gives True for 4th test: k = 9, T.S. = 6.46, chi-squared value = 12.59159 (I think)

# Running this test on the other distribution tests does not give any valid bin sizes.
