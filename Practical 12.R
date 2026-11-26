
# Actuarial Statistics - Practical 12
# Whole Life Annuity Due and Annuity Immediate
# Monthly payments under UDD assumption

# ------------------------------------------------
# 1. Given information
# ------------------------------------------------

i <- 0.05
v <- 1 / (1 + i)
d <- i / (1 + i)

A50 <- 0.251

ages <- 40:49

# Annual probabilities of death
qx <- c(
  0.0027, 0.0029, 0.0032, 0.0031, 0.0033,
  0.0039, 0.0043, 0.0046, 0.0050, 0.0054
)

names(qx) <- ages

monthly_payment <- 1000
m <- 12

# ------------------------------------------------
# 2. Annual whole-life annuity-due at age 50
#
# A50 + d * a_double_dot_50 = 1
# ------------------------------------------------

annuity_due_50_annual <- (1 - A50) / d

cat("Annual whole-life annuity-due at age 50:",
    annuity_due_50_annual, "\n")

# ------------------------------------------------
# 3. Monthly whole-life annuity-due at age 50
# Using UDD conversion
# ------------------------------------------------

D <- v^(1 / m)

C0 <- sum(D^(0:(m - 1))) / m

C1 <- sum((0:(m - 1)) * D^(0:(m - 1))) / m^2

# Monthly annuity factor with payments of 1/m
annuity_due_50_monthly_factor <-
  C0 * annuity_due_50_annual -
  C1 * A50 / v

# Convert to monthly payments of 1000
annuity_due_50_monthly <-
  monthly_payment * m * annuity_due_50_monthly_factor

cat("Monthly annuity-due value at age 50:",
    annuity_due_50_monthly, "\n")

# ------------------------------------------------
# 4. Survival probability for integer durations
# ------------------------------------------------

survival_integer <- function(x, k) {
  
  if (k == 0) {
    return(1)
  }
  
  relevant_ages <- x:(x + k - 1)
  
  relevant_q <- qx[as.character(relevant_ages)]
  
  prod(1 - relevant_q)
}

# ------------------------------------------------
# 5. Survival probability for fractional durations
# Using UDD
#
# t = k + r, 0 <= r < 1
# ------------------------------------------------

survival_udd <- function(x, t) {
  
  k <- floor(t)
  r <- t - k
  
  p_k <- survival_integer(x, k)
  
  if (abs(r) < 1e-10) {
    return(p_k)
  }
  
  q_current <- qx[as.character(x + k)]
  
  p_k * (1 - r * q_current)
}

# ------------------------------------------------
# 6. Whole-life monthly annuity-due
# Payments at 0, 1/12, 2/12, ...
# ------------------------------------------------

annuity_due <- function(x) {
  
  years_remaining <- 50 - x
  
  # Monthly payments from age x up to age 50
  times <- unlist(
    lapply(
      0:(years_remaining - 1),
      function(k) k + (0:11) / 12
    )
  )
  
  survival_values <- sapply(
    times,
    function(t) survival_udd(x, t)
  )
  
  present_values <- monthly_payment *
    v^times * survival_values
  
  # Value of payments before reaching age 50
  value_before_50 <- sum(present_values)
  
  # Survival probability to age 50
  p_to_50 <- survival_integer(x, years_remaining)
  
  # Discounted continuation value from age 50
  value_after_50 <-
    v^years_remaining *
    p_to_50 *
    annuity_due_50_monthly
  
  value_before_50 + value_after_50
}

# ------------------------------------------------
# 7. Whole-life monthly annuity-immediate
# Payments at 1/12, 2/12, ...
# ------------------------------------------------

annuity_immediate <- function(x) {
  
  # Annuity-immediate = Annuity-due - payment at time 0
  annuity_due(x) - monthly_payment
}

# ------------------------------------------------
# 8. Calculate values for ages 40 to 49
# ------------------------------------------------

results <- data.frame(
  Age = ages,
  Annuity_Due = sapply(ages, annuity_due),
  Annuity_Immediate = sapply(ages, annuity_immediate)
)

# Round results
results$Annuity_Due <- round(results$Annuity_Due, 2)

results$Annuity_Immediate <-
  round(results$Annuity_Immediate, 2)

cat("\nWhole-Life Monthly Annuity Values:\n")
print(results, row.names = FALSE)

# ------------------------------------------------
# 9. Plot the results
# ------------------------------------------------

matplot(
  results$Age,
  results[, c("Annuity_Due", "Annuity_Immediate")],
  type = "b",
  pch = c(16, 17),
  lty = c(1, 2),
  xlab = "Age",
  ylab = "Present Value",
  main = "Whole-Life Monthly Annuity Values"
)

legend(
  "topright",
  legend = c("Annuity Due", "Annuity Immediate"),
  pch = c(16, 17),
  lty = c(1, 2)
)
