#Task 1: Testing on statistician's cats.

# Observed data:
x_sum = 10
n = 22

# As of 2026, www.cats.org.uk suggests 27% of households in the UK own a cat. 
# We will take this as our population data.

# H0: p = 0.27       Where p is the probability a statistician owns a cat.
# H1: p != 0.27

# Take significance level as 0.05.

# Assuming H0 is True, 
# Let X be the number of statisticians that own one or more cats, 
# Xbar ~ bin(22, 0.27):

# 10/22 = 0.45455 > 0.27
# P[X >= 10] = 0.0485 > sig. level / 2

# Do not Reject h0, insufficient evidence to suggest that p != (>) 0.27 (pop. probability).

binom.test(10, 22, 0.27) # Verifies the result:

#data:  10 and 22
#number of successes = 10, number of trials = 22, p-value = 0.05749
#alternative hypothesis: true probability of success is not equal to 0.27
#95 percent confidence interval:
#  0.2438619 0.6778952
#sample estimates:
#  probability of success 
#0.4545455 
