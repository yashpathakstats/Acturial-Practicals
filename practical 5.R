# Practical 05

# Mean loss = 0.2
lambda <- 1 / 0.2

# Q1: U(w) = -exp(-2w)
# E[U(w-X)] = -exp(-2w) * lambda/(lambda-2)
# U(w-P) = E[U(w-X)]
P_max <- log(lambda / (lambda - 2)) / 2

cat("Q1: Maximum premium payable =", P_max, "\n")

# Q2: U(w) = -exp(-w)
# E[U(w-X)] = -exp(-w) * lambda/(lambda-1)
# U(w+P) = E[U(w-X)]
P_min <- log(lambda / (lambda - 1))

cat("Q2: Minimum premium acceptable =", P_min, "\n")