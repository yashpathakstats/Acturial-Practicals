
# Actuarial Statistics - Practical Problem 14
# Prospective Reserve under Makeham's Law of Mortality

# ------------------------------------------------
# 1. Given information
# ------------------------------------------------

A <- 0.0007
B <- 0.0001151
C <- 1.096

i <- 0.05
v <- 1 / (1 + i)
d <- i / (1 + i)

A40 <- 0.27975
benefit <- 1000

# ------------------------------------------------
# 2. Makeham's force of mortality
# ------------------------------------------------

mu <- function(x) {
  A + B * C^x
}

# ------------------------------------------------
# 3. Annual probability of death
#
# q_x = 1 - exp(-integral_x^(x+1) mu_s ds)
#
# Under Makeham's law:
# Integral = A + B*C^x*(C-1)/log(C)
# ------------------------------------------------

qx <- function(x) {
  integral_mu <- A + B * C^x * (C - 1) / log(C)
  1 - exp(-integral_mu)
}

px <- function(x) {
  1 - qx(x)
}

# ------------------------------------------------
# 4. Calculate A_x recursively
#
# A_x = v*q_x + v*p_x*A_(x+1)
#
# Given A_40, calculate A_39,...,A_30
# ------------------------------------------------

insurance_values <- numeric(11)
names(insurance_values) <- 30:40

insurance_values["40"] <- A40

for (x in 39:30) {
  insurance_values[as.character(x)] <-
    v * (qx(x) + px(x) *
           insurance_values[as.character(x + 1)])
}

cat("Actuarial present values of whole-life insurance:\n")
print(insurance_values)

# ------------------------------------------------
# 5. Calculate whole-life annuity-due
#
# A_x + d * a_double_dot_x = 1
# ------------------------------------------------

annuity_due <- function(x) {
  (1 - insurance_values[as.character(x)]) / d
}

annuity_values <- sapply(30:40, annuity_due)
names(annuity_values) <- 30:40

cat("\nWhole-life annuity-due values:\n")
print(annuity_values)

# ------------------------------------------------
# 6. Calculate annual net premium
#
# P * annuity_due_30 = Benefit * A_30
# ------------------------------------------------

P <- benefit *
  insurance_values["30"] / annuity_values["30"]

cat("\nAnnual net premium =", P, "\n")

# ------------------------------------------------
# 7. Prospective reserve at duration k
#
# V_k = Benefit*A_(30+k) - P*annuity_due_(30+k)
#
# Reserve is calculated immediately before
# the premium due at duration k.
# ------------------------------------------------

k_values <- 1:10
ages <- 30 + k_values

reserves <- sapply(ages, function(x) {
  benefit * insurance_values[as.character(x)] -
    P * annuity_due(x)
})

# ------------------------------------------------
# 8. Prepare results table
# ------------------------------------------------

results <- data.frame(
  Duration = k_values,
  Age = ages,
  Insurance_APV = as.numeric(
    insurance_values[as.character(ages)]
  ),
  Annuity_Due = as.numeric(
    annuity_values[as.character(ages)]
  ),
  Prospective_Reserve = as.numeric(reserves)
)

results[, 3:5] <- round(results[, 3:5], 6)

cat("\nProspective Reserve Table:\n")
print(results, row.names = FALSE)

# ------------------------------------------------
# 9. Plot prospective reserves
# ------------------------------------------------

plot(
  results$Duration,
  results$Prospective_Reserve,
  type = "b",
  pch = 19,
  xlab = "Duration (k)",
  ylab = "Prospective Reserve",
  main = "Prospective Reserve for Whole-Life Insurance"
)

# ------------------------------------------------
# 10. Display premium and given-value check
# ------------------------------------------------

cat("\nGiven A40 =", A40, "\n")
cat("Calculated A40 =", insurance_values["40"], "\n")
cat("Annual Net Premium =", round(P, 4), "\n")
