
# Actuarial Statistics: n-year Continuous Endowment Assurance

# Force of mortality as a function of age
mu_age <- function(age) {
  ifelse(age < 15, 0.04,
         ifelse(age < 25, 0.08,
                ifelse(age < 35, 0.12, 0.18)))
}

# Assume the life is currently aged 0
# Survival probability for t years
survival <- function(t) {
  exp(-0.04 * pmin(t, 15) -
        0.08 * pmax(pmin(t - 15, 10), 0) -
        0.12 * pmax(pmin(t - 25, 10), 0) -
        0.18 * pmax(t - 35, 0))
}

# Force of mortality at duration t
mu_t <- function(t) {
  mu_age(t)
}

# NSP for n-year continuous endowment assurance
# Benefit = 1000
# Death benefit paid immediately on death
# Survival benefit paid at time n

endowment_NSP <- function(n, delta) {
  
  # Death benefit component
  death_integrand <- function(t) {
    1000 * exp(-delta * t) * survival(t) * mu_t(t)
  }
  
  # Split integration at mortality change points
  breaks <- c(0, 15, 25, 35, n)
  breaks <- sort(unique(breaks[breaks >= 0 & breaks <= n]))
  
  death_value <- 0
  
  if (length(breaks) > 1) {
    for (i in 1:(length(breaks) - 1)) {
      death_value <- death_value +
        integrate(death_integrand,
                  lower = breaks[i],
                  upper = breaks[i + 1])$value
    }
  }
  
  # Survival benefit payable at time n
  survival_value <- 1000 * exp(-delta * n) * survival(n)
  
  # Total endowment assurance NSP
  return(death_value + survival_value)
}

# Values of n and delta
n_values <- 1:10
delta_values <- seq(0.05, 0.10, by = 0.01)

# Calculate premiums for all combinations
results <- expand.grid(
  n = n_values,
  delta = delta_values
)

results$NSP <- mapply(
  endowment_NSP,
  results$n,
  results$delta
)

# Display results
cat("NSP for n-year Endowment Assurance:\n")
print(results)

# Create a premium matrix
NSP_matrix <- matrix(
  results$NSP,
  nrow = length(n_values),
  ncol = length(delta_values),
  dimnames = list(
    paste0("n = ", n_values),
    paste0("delta = ", delta_values)
  )
)

cat("\nNSP Matrix:\n")
print(round(NSP_matrix, 4))

# Plot NSP against n for different force of interest values
matplot(
  n_values,
  NSP_matrix,
  type = "l",
  lty = 1,
  lwd = 2,
  xlab = "Term of Endowment Assurance (n)",
  ylab = "Net Single Premium",
  main = "NSP versus Term of Endowment Assurance"
)

legend(
  "topright",
  legend = colnames(NSP_matrix),
  col = 1:length(delta_values),
  lty = 1,
  lwd = 2
)
