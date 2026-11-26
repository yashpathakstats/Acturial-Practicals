
# Actuarial Statistics: Continuous Life Insurance

# Force of mortality for a life aged 30
mu <- function(t) {
  ifelse(t < 5, 0.12, 0.18)
}

# Survival probability from age 30 for t years
survival <- function(t) {
  exp(-0.12 * pmin(t, 5) - 0.18 * pmax(t - 5, 0))
}

# ------------------------------------------------
# (i) Whole Life Assurance: A-bar_30
# Benefit of 1 payable immediately at death
# Force of interest delta = 0.06
# ------------------------------------------------

delta <- 0.06

integrand <- function(t) {
  exp(-delta * t) * survival(t) * mu(t)
}

# Integrate over the two mortality intervals
Abar_30 <- integrate(integrand, lower = 0, upper = 5)$value +
  integrate(integrand, lower = 5, upper = Inf)$value

cat("Whole Life Assurance A-bar_30 =", Abar_30, "\n")


# ------------------------------------------------
# (ii) n-year Term Assurance
# Benefit = 1000 payable immediately at death
# n = 1, 2, ..., 10
# delta = 0.05, 0.06, ..., 0.10
# ------------------------------------------------

# Function to calculate the NSP
term_NSP <- function(n, delta) {
  
  integrand <- function(t) {
    1000 * exp(-delta * t) * survival(t) * mu(t)
  }
  
  # Split integration at t = 5 if required
  if (n <= 5) {
    value <- integrate(integrand, 0, n)$value
  } else {
    value <- integrate(integrand, 0, 5)$value +
      integrate(integrand, 5, n)$value
  }
  
  return(value)
}

# Values of n and delta
n_values <- 1:10
delta_values <- seq(0.05, 0.10, by = 0.01)

# Calculate NSP for all combinations
results <- expand.grid(
  n = n_values,
  delta = delta_values
)

results$NSP <- mapply(
  term_NSP,
  results$n,
  results$delta
)

# Display results
cat("\nNSP for n-year Term Assurance:\n")
print(results)

# Present results as a matrix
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


# ------------------------------------------------
# Graphical comparison
# ------------------------------------------------

matplot(
  n_values,
  NSP_matrix,
  type = "l",
  lty = 1,
  lwd = 2,
  xlab = "Term of Insurance (n)",
  ylab = "Net Single Premium",
  main = "NSP versus Term of Insurance"
)

legend(
  "topleft",
  legend = colnames(NSP_matrix),
  col = 1:length(delta_values),
  lty = 1,
  lwd = 2
)
