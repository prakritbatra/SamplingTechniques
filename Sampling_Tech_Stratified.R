# Input Parameters
N_h <- c(500, 300, 200)       # Sizes of the 3 strata
S_h <- c(10, 15, 20)          # Standard deviations within strata
c_h <- c(5, 10, 15)           # Cost/Time per unit in each strata
V_target <- 1.5               # Desired variance of the mean (Sampling Bias/Precision)
N <- sum(N_h)
W_h <- N_h / N

# 1. Proportional Allocation
n_prop_total <- sum(W_h * S_h^2) / V_target
n_prop_each <- n_prop_total * W_h

# 2. Neyman Allocation
n_neyman_total <- (sum(W_h * S_h))^2 / V_target
n_neyman_each <- n_neyman_total * (N_h * S_h) / sum(N_h * S_h)

# 3. Optimized Allocation (Cost-based)
# Assuming a fixed Budget C for the calculation of n
C_fixed <- 5000 
c0 <- 500 # Overhead
n_opt_total <- (C_fixed - c0) * sum(W_h * S_h / sqrt(c_h)) / sum(W_h * S_h * sqrt(c_h))
n_opt_each <- n_opt_total * (W_h * S_h / sqrt(c_h)) / sum(W_h * S_h / sqrt(c_h))

# Results Table
results <- data.frame(
  Stratum = 1:length(N_h),
  Proportional = round(n_prop_each, 2),
  Neyman = round(n_neyman_each, 2),
  Optimized_Cost = round(n_opt_each, 2)
)

print(results)