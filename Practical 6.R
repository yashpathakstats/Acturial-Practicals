
# PRACTICAL 6
# Survival Function, Density Function and PDF of T(20)

# 1. Force of mortality
mu <- function(x) {
  ifelse(x < 15, 0.01,
         ifelse(x < 25, 0.02, 0.03))
}

# 2. Survival function S(x)
S <- function(x) {
  ifelse(x < 15,
         exp(-0.01 * x),
         ifelse(x < 25,
                exp(0.15 - 0.02 * x),
                exp(0.40 - 0.03 * x)))
}

# 3. Density function f(x)
f <- function(x) {
  mu(x) * S(x)
}

# 4. PDF of future lifetime T(20)
g <- function(t) {
  ifelse(t < 5,
         0.02 * exp(-0.02 * t),
         0.03 * exp(0.05 - 0.03 * t))
}

# 5. Display values of the functions
cat("Survival function S(x):\n")
print(S(c(0, 10, 15, 20, 25, 30)))

cat("\nDensity function f(x):\n")
print(f(c(0, 10, 15, 20, 25, 30)))

cat("\nPDF of T(20), g(t):\n")
print(g(c(0, 2, 5, 10, 20)))

# 6. Check whether f(x) is a density function
integral_f <- integrate(f, lower = 0, upper = Inf)

cat("\nIntegral of f(x):\n")
print(integral_f)

# 7. Check whether g(t) is a density function
integral_g <- integrate(g, lower = 0, upper = Inf)

cat("\nIntegral of g(t):\n")
print(integral_g)

# 8. Verify the conditions for density functions
if (integral_f$value > 0.99999 &&
    integral_f$value < 1.00001) {
  cat("\nf(x) is a density function.\n")
} else {
  cat("\nf(x) is not a density function.\n")
}

if (integral_g$value > 0.99999 &&
    integral_g$value < 1.00001) {
  cat("g(t) is a density function.\n")
} else {
  cat("g(t) is not a density function.\n")
}

# 9. Plot the survival function
curve(S(x), from = 0, to = 100,
      main = "Survival Function S(x)",
      xlab = "Age (x)", ylab = "S(x)",
      col = "blue", lwd = 2)

# 10. Plot the density function f(x)
curve(f(x), from = 0, to = 100,
      main = "Density Function f(x)",
      xlab = "Age (x)", ylab = "f(x)",
      col = "red", lwd = 2)

curve(g(x), from = 0, to = 100,
      main = "PDF of T(20)",
      xlab = "Future Lifetime (t)",
      ylab = "g(t)",
      col = "darkgreen", lwd = 2)

abline(v = 5, col = "blue", lty = 2)
# Mark the change in mortality rate at t = 5
abline(v = 5, col = "blue", lty = 2)

integrate(f, 0, Inf)
integrate(g, 0, Inf)