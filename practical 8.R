# PRACTICAL 8
# Calculation of Probability of Death at Different Ages

# 1. Define the given survival function
S <- function(x) {
  exp(-0.00133 * (1.07152^x - 1))
}

# 2. Display survival probabilities at different ages
cat("Survival Probabilities:\n")
print(S(c(30, 40, 45, 50, 59, 60, 70)))

# 3. (a) Probability that a person aged 40
# will die in the next decade (between 40 and 50)

p_a <- (S(40) - S(50)) / S(40)

cat("\n(a) Probability of death between ages 40 and 50:\n")
print(p_a)

# 4. (b) Probability that a person aged 30
# will die in their 60th year of age (59 to 60)

p_b <- (S(59) - S(60)) / S(30)

cat("\n(b) Probability of death in the 60th year of age:\n")
print(p_b)

# 5. (c) Probability that a person aged 40
# will die between their 50th and 60th birthdays

p_c <- (S(50) - S(60)) / S(40)

cat("\n(c) Probability of death between ages 50 and 60:\n")
print(p_c)

# 6. (d) Probability that a person aged 40
# will die either between ages 45 and 50
# or between ages 60 and 70

p_d <- ((S(45) - S(50)) +
          (S(60) - S(70))) / S(40)

cat("\n(d) Probability of death between ages 45-50 or 60-70:\n")
print(p_d)

# 7. Display all results together
cat("\n--------- FINAL RESULTS ---------\n")

cat("(a) ", p_a, "\n")
cat("(b) ", p_b, "\n")
cat("(c) ", p_c, "\n")
cat("(d) ", p_d, "\n")